-- | LLM telemetry end to end: every producer dialect lands as GenAI conventions with a cost,
-- and Monoscope's own assistant, traced and re-ingested, reads back as one agent run.
module Opentelemetry.GenAISpec (spec) where

import BackgroundJobs qualified
import Control.Lens ((.~), (^.), (^..), (^?))
import Data.Aeson qualified as AE
import Data.Aeson.Lens (key, values, _Number, _String)
import Data.ByteString qualified as BS
import Data.Effectful.Hasql (setTestTime)
import Data.Effectful.LLM qualified as ELLM
import Data.List (lookup)
import Data.ProtoLens (defMessage)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Effectful.Dispatch.Dynamic (interpose)
import Effectful.Error.Static (catchError)
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Apis.LLMLibrary qualified as Library
import Models.Telemetry.Telemetry qualified as Telemetry
import Pages.BodyWrapper (PageCtx (..))
import Pages.Bots.Utils qualified as Bot
import Pages.Components (Deferred (..))
import Pages.GenAIMessages qualified as GenAIMessages
import Pages.LLM qualified as LLM
import Pages.LLMEvals qualified as Evals
import Pages.LLMLibrary qualified as LLMLibrary
import Pages.LogExplorer.Log qualified as Log
import Pages.LogExplorer.LogItem qualified as LogItem
import Pages.Telemetry qualified as TelemetryPage
import Pkg.AI qualified as AI
import Pkg.ChatMessage qualified as Chat
import Pkg.Components.Table (Features (pagination), Pagination (..), Table (..))
import Pkg.Decisions qualified as Decisions
import Pkg.DeriveUtils (AesonText (..))
import Pkg.GenAI qualified as GenAI
import Pkg.TestUtils
import Proto.Opentelemetry.Proto.Logs.V1.Logs qualified as PL
import Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as PLF
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Proto.Opentelemetry.Proto.Trace.V1.Trace_Fields qualified as PTF
import Servant.Server (ServerError (..))
import System.Config (AuthContext (..), EnvConfig (..))
import System.Timeout (timeout)
import UnliftIO.Async (mapConcurrently)
import Web.ApiHandlers qualified as Api
import Web.Wire qualified as Wire
import Web.ApiTypes qualified as ApiT


spec :: Spec
spec = around withTestResources do
  describe "GenAI telemetry" do
    it "maps OpenInference, OpenLLMetry and Vercel AI SDK spans onto the GenAI conventions and prices inference" \tr -> do
      pid <- createTestProject tr "GenAI dialects"
      apiKey <- createTestAPIKey tr pid "genai"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      let emitIn trId n name attrs = ingestSpanLinked tr apiKey trId ("a" <> show n) Nothing name attrs (addUTCTime (fromIntegral n) now)
          emit = emitIn "6e1f"
      emit (1 :: Int) "openinference llm" [("openinference.span.kind", "LLM"), ("llm.model_name", "gpt-4o"), ("llm.token_count.prompt", "1000"), ("llm.token_count.completion", "100"), ("llm.input_messages.0.message.role", "user"), ("llm.input_messages.0.message.content", "Why is checkout slow?"), ("session.id", "conv-1")]
      emitIn "7a2b" 2 "openllmetry chat" [("gen_ai.system", "anthropic"), ("llm.request.type", "chat"), ("gen_ai.request.model", "claude-sonnet-4-5"), ("gen_ai.usage.prompt_tokens", "2000"), ("gen_ai.usage.completion_tokens", "50"), ("gen_ai.usage.cache_read_input_tokens", "1500"), ("gen_ai.completion.0.role", "assistant"), ("gen_ai.completion.0.content", "The pool is exhausted.")]
      -- A producer's own total on the agent span must not be added to its model calls' cost.
      emit 3 "ai.generateText" [("ai.operationId", "ai.generateText"), ("ai.model.id", "gpt-4o-mini"), ("ai.usage.promptTokens", "300"), ("ai.telemetry.metadata.sessionId", "conv-1"), ("gen_ai.usage.cost", "9")]
      emit 4 "ai.generateText.doGenerate" [("ai.operationId", "ai.generateText.doGenerate"), ("ai.model.id", "gpt-4o-mini"), ("ai.model.provider", "openai.chat"), ("ai.usage.promptTokens", "300"), ("ai.usage.completionTokens", "20"), ("ai.response.text", "Done."), ("ai.response.finishReason", "length"), ("ai.prompt.messages", "[{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"Summarise\"}]}]")]
      emit 5 "ai.toolCall" [("ai.operationId", "ai.toolCall"), ("ai.toolCall.name", "search_logs"), ("ai.toolCall.id", "call-9"), ("ai.toolCall.args", "{\"q\":\"timeout\"}")]
      rows <- telemetryDbQuery @_ @(Text, AE.Value) tr [sql| SELECT name, attributes->'gen_ai' FROM otel_logs_and_spans WHERE project_id = ? ORDER BY name |] (Only pid)
      let genAI name = fromMaybe AE.Null $ lookup name rows
          path ks v = foldl' (\acc k -> acc >>= (^? key k)) (Just v) ks
      [genAI n ^? key "operation" . key "name" . _String | n <- ["openinference llm", "openllmetry chat", "ai.generateText", "ai.generateText.doGenerate", "ai.toolCall"]]
        `shouldBe` map Just ["chat", "chat", "invoke_agent", "chat", "execute_tool"]
      -- gpt-4o: 1000 in at $2.50/M + 100 out at $10/M; sonnet: 500 uncached at $3, 1500 cached at $0.30, 50 out at $15.
      [path ["usage", "cost"] (genAI n) ^? traverse . _Number | n <- ["openinference llm", "openllmetry chat", "ai.generateText"]] `shouldBe` [Just 0.0035, Just 0.002700, Nothing]
      path ["usage", "cost_source"] (genAI "ai.generateText.doGenerate") `shouldBe` Just "estimated"
      -- The canonical identity and usage land in the promoted columns, queryable without the attributes blob.
      telemetryDbQuery @_ @(Text, Maybe Text, Maybe Text, Maybe Int64, Maybe Double) tr [sql| SELECT name, attributes___gen_ai___operation___name, attributes___gen_ai___request___model, attributes___gen_ai___usage___input_tokens, attributes___gen_ai___usage___cost FROM otel_logs_and_spans WHERE project_id = ? AND name IN ('openinference llm', 'ai.toolCall') ORDER BY name |] (Only pid)
        `shouldReturn` [("ai.toolCall", Just "execute_tool", Nothing, Nothing, Nothing), ("openinference llm", Just "chat", Just "gpt-4o", Just 1000, Just 0.0035)]
      -- The LLM pages' text fields land in promoted columns: arguments as written, finish reasons as JSON.
      telemetryDbQuery @_ @(Text, Maybe Text, Maybe Text, Maybe Text) tr [sql| SELECT name, attributes___gen_ai___input___preview, attributes___gen_ai___tool___call___arguments, attributes___gen_ai___response___finish_reasons FROM otel_logs_and_spans WHERE project_id = ? AND name IN ('ai.toolCall', 'ai.generateText.doGenerate') ORDER BY name |] (Only pid)
        `shouldReturn` [("ai.generateText.doGenerate", Just "Summarise", Nothing, Just "[\"length\"]"), ("ai.toolCall", Nothing, Just "{\"q\":\"timeout\"}", Nothing)]
      path ["conversation", "id"] (genAI "openinference llm") `shouldBe` Just "conv-1"
      path ["conversation", "id"] (genAI "ai.generateText") `shouldBe` Just "conv-1"
      path ["provider", "name"] (genAI "ai.generateText.doGenerate") `shouldBe` Just "openai"
      genAI "openinference llm" ^.. key "input" . key "messages" . values . key "parts" . values . key "content" . _String `shouldBe` ["Why is checkout slow?"]
      genAI "openllmetry chat" ^.. key "output" . key "messages" . values . key "parts" . values . key "content" . _String `shouldBe` ["The pool is exhausted."]
      genAI "ai.generateText.doGenerate" ^.. key "input" . key "messages" . values . key "parts" . values . key "content" . _String `shouldBe` ["Summarise"]
      map (`path` genAI "ai.toolCall") [["tool", "name"], ["tool", "call", "id"]] `shouldBe` [Just "search_logs", Just "call-9"]
      -- Both conv-1 traces are one conversation; the lone OpenLLMetry call is only a call.
      let (from, to) = around' now
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody table))) <- call tr $ LLM.llmGetH pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      map (\c -> (c.key, c.llmCalls, c.toolCalls, c.title, map flag c.flags)) (toList table.rows) `shouldBe` [("conv-1", 2, 1, Just "Why is checkout slow?", [("Truncated", Just "A reply stopped at the output token limit.")])]
      -- "LLM calls" is the Explorer over the promoted gen_ai.operation.name column.
      let llmCalls aiOnly = def{Log.query = Just $ "attributes.gen_ai.operation.name " <> bool "== null" "!= null" aiOnly, Log.from = from, Log.to = to}
      forM_ ([(True, 5), (False, 0)] :: [(Bool, Int)]) \(aiOnly, n) -> call tr (Log.logExplorerDataH pid (llmCalls aiOnly)) >>= (`shouldBe` n) . V.length . (.logsData)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.TopicsBody topics))) <- call tr $ LLM.llmGetH pid Nothing (Just "topics") Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      map (\t -> (t.template, length t.conversations)) (toList topics.rows) `shouldBe` [("Why is checkout slow?", 1)]
      -- A plain-language signal: one judge call over the day's conversations, matches shown as pills and a facet.
      Right LLM.SignalCreated{} <- call tr $ LLM.llmSignalPostH pid (LLM.SignalForm Decisions.KindSignal "Slow checkout" "The user asks why checkout is slow.")
      traverse (call tr . LLM.llmSignalPostH pid) [LLM.SignalForm Decisions.KindSignal " slow CHECKOUT " "again", LLM.SignalForm Decisions.KindSignal "Tool error" "clashes with a built-in", LLM.SignalForm Decisions.KindSignal "  " "blank"]
        `shouldReturn` [Left (LLM.SignalNameTaken "slow CHECKOUT"), Left (LLM.SignalNameTaken "Tool error"), Left LLM.SignalIncomplete]
      -- signalJudge_spendIsBounded: re-runs coalesce into the one queued judge job, and a project's signals are capped.
      replicateM_ 2 $ call tr $ LLM.llmSignalRunPostH pid
      dbOne tr [sql| SELECT count(*)::int FROM background_jobs WHERE payload->>'tag' = 'EvaluateLLMSignals' AND payload->>'contents' = ? AND status = 'queued' |] (Only pid.toText) `shouldReturn` (1 :: Int)
      -- createEval_atOnceMakesOne: each saw the name free before any had saved it, so one name got several evals.
      created <- mapConcurrently (const $ call tr $ LLM.llmSignalPostH pid $ LLM.SignalForm Decisions.KindSignal "Same moment" "x") [1 .. 8 :: Int]
      created `shouldMatchList` (Right (LLM.SignalCreated pid) : replicate 7 (Left $ LLM.SignalNameTaken "Same moment"))
      dbOne tr [sql| SELECT count(*)::int FROM apis.llm_signals WHERE project_id = ? AND name = 'Same moment' |] (Only pid) `shouldReturn` (1 :: Int)
      dbExec tr [sql| DELETE FROM apis.llm_signals WHERE project_id = ? AND name = 'Same moment' |] (Only pid)
      dbExec tr [sql| INSERT INTO apis.llm_signals (project_id, name, description) SELECT ?, 'Filler ' || n, 'x' FROM generate_series(1, 19) n |] (Only pid)
      call tr (LLM.llmSignalPostH pid (LLM.SignalForm Decisions.KindSignal "One too many" "x")) `shouldReturn` Left LLM.SignalLimitReached
      dbExec tr [sql| DELETE FROM apis.llm_signals WHERE project_id = ? AND name LIKE 'Filler %' |] (Only pid)
      -- One decision request per conversation, one question per signal; a judged pair is not asked again.
      asked <- newIORef []
      let judge = deciding \d -> modifyIORef asked (d :) $> answeringAll 0.9 d
      -- A conversation is checked once, so not while it may still go on.
      runTestBg (addUTCTime 60 now) tr $ judge $ LLM.evaluateSignals pid
      readIORef asked >>= (`shouldBe` 0) . length
      replicateM_ 2 $ runTestBg (addUTCTime 1200 now) tr $ judge $ LLM.evaluateSignals pid
      readIORef asked >>= (`shouldSatisfy` \ds -> length ds == 1 && all (\d -> "Why is checkout slow?" `T.isInfixOf` show d.state && any (("The user asks why checkout is slow." `T.isInfixOf`) . (.instructions)) d.questions) ds)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody flagged))) <- call tr $ LLM.llmGetH pid Nothing Nothing Nothing Nothing (Just "Slow checkout") Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      (map (.key) (toList flagged.rows), renderT flagged) `shouldSatisfy` \(ks, html) -> ks == ["conv-1"] && "Judged 90% likely" `T.isInfixOf` html
      -- The list says which eval it is filtered by, and opens an alert on it: a query that finds the result just given.
      renderT flagged `shouldContainAll` ["The user asks why checkout is slow.", "Create alert", "alert_title=Slow%20checkout"]
      -- listHeader_keepsTimeRange: a header of its own replaced the listener that refetches on a new time range.
      renderT flagged `shouldContainAll` ["update-query"]
      V.length . (.logsData) <$> call tr (Log.logExplorerDataH pid def{Log.query = Evals.failedQuery (Evals.Model Decisions.KindSignal) "Slow checkout", Log.from = from, Log.to = Just $ toText $ iso8601Show $ addUTCTime 3600 now}) `shouldReturn` 1
      -- signalVerdict_countedOnce: sent as an event and stored as a verdict, it is one flag.
      [(e.score.name, e.giver) | c <- toList flagged.rows, e <- c.flags, e.score.name == "Slow checkout"] `shouldBe` [("Slow checkout", Evals.Model Decisions.KindSignal)]
      -- The verdict reaches the conversation page too.
      renderT <$> call tr (LLM.conversationGetH pid "conv-1" from to Nothing) >>= (`shouldContainAll` ["Slow checkout", "Judged 90% likely"])
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.EvalsBody evals))) <- call tr $ LLM.llmGetH pid Nothing (Just "signals") Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      renderT evals `shouldContainAll` ["update-query"]
      -- Plain-language signals list their verdicts; every built-in rule is listed beside them.
      sort [(e.name, e.flagged, length e.results, isJust e.described) | e <- toList evals.rows] `shouldBe` sort (("Slow checkout", 1, 1, True) : [(LLM.ruleLabel r, fromEnum (r == LLM.Truncated), 1, False) | r <- universe])
      -- Rows open the full span view in the drawer: a partial response is a lone hidden tab panel.
      T.isInfixOf "partial" (renderT table) `shouldBe` False
      -- A trace that only ran a workflow is a conversation, so its trace page links to it.
      emitIn "9c3d" 7 "pipeline" [("traceloop.span.kind", "workflow"), ("traceloop.entity.name", "pipeline")]
      [(wfTrace, wfTs)] <- telemetryDbQuery tr [sql| SELECT context___trace_id, timestamp FROM otel_logs_and_spans WHERE project_id = ? AND name = 'pipeline' |] (Only pid)
      renderT <$> call tr (TelemetryPage.traceH pid wfTrace (Just wfTs) Nothing Nothing Nothing Nothing) >>= (`shouldContainAll` ["View conversation"])
      -- The trace view prices each step and totals the model calls only: $0.0035 + $0.000057 for gpt-4o-mini.
      [(trId, ts)] <- telemetryDbQuery tr [sql| SELECT context___trace_id, timestamp FROM otel_logs_and_spans WHERE project_id = ? AND name = 'openinference llm' |] (Only pid)
      renderT <$> call tr (TelemetryPage.traceH pid trId (Just ts) Nothing Nothing Nothing Nothing) >>= (`shouldContainAll` ["1K → 100 tok · $0.0035", "LLM cost", "$0.0036", "View conversation", "/llm/conversations/conv-1"])

    it "judgeHistory_repeatedHistory_isToldOnce" \tr -> do
      pid <- createTestProject tr "Repeated history"
      apiKey <- createTestAPIKey tr pid "repeated-history"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let turn n input output = ingestSpanLinked tr apiKey "ab13" ("d" <> show n) Nothing "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", "conv-again"), ("gen_ai.input.messages", saidAll "user" input), ("gen_ai.output.messages", said "assistant" output)] (addUTCTime (fromIntegral (n :: Int)) now)
      turn 1 ["again"] "first"
      turn 2 ["again", "again"] "second"
      turn 3 ["again", "again", "other"] "third"
      Right LLM.SignalCreated{} <- call tr $ LLM.llmSignalPostH pid (LLM.SignalForm Decisions.KindSignal "Repeats" "The user repeats a request.")
      asked <- newIORef []
      runTestBg (addUTCTime 1200 now) tr $ deciding (\d -> modifyIORef asked (d :) $> answeringAll 0.9 d) $ LLM.evaluateSignals pid
      map (\d -> T.isInfixOf "user: again\nassistant: first\nuser: again\nassistant: second\nuser: other\nassistant: third\n" $ d.state ^. key "conversation" . _String) <$> readIORef asked `shouldReturn` [True]

    -- A reply carries a finish_reason its copy in the next call's history does not, so the page showed it twice.
    it "transcript_resentReply_isShownOnce" \tr -> do
      pid <- createTestProject tr "Resent reply"
      apiKey <- createTestAPIKey tr pid "resent-reply"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let messageWith extra role text = AE.object $ extra <> ["role" AE..= (role :: Text), "parts" AE..= ([AE.object ["type" AE..= ("text" :: Text), "content" AE..= (text :: Text)]] :: [AE.Value])]
          message = messageWith []
          replied text = AE.toJSON @[AE.Value] [messageWith ["finish_reason" AE..= ("stop" :: Text)] "assistant" text]
          turn n input output = ingestSpanLinked tr apiKey "ab14" ("e" <> show n) Nothing "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", "conv-resent-reply"), ("gen_ai.input.messages", jsonText $ AE.toJSON @[AE.Value] input), ("gen_ai.output.messages", jsonText $ replied output)] (addUTCTime (fromIntegral (n :: Int) - 60) now)
          jsonText = decodeUtf8 . AE.encode
          opening = message "user" "Any comets?"
          again = message "user" "Please check again"
      turn 1 [opening] "Halley is away"
      turn 2 [opening, message "assistant" "Halley is away", again] "Still away"
      turn 3 [opening, message "assistant" "Halley is away", again, message "assistant" "Still away", again] "Back in 2061"
      page <- renderT <$> call tr (LLM.conversationGetH pid "conv-resent-reply" Nothing Nothing (Just "24H"))
      -- The repeated request is in the transcript twice, and once in the test-case form.
      map (`T.count` page) ["Halley is away", "Still away", "Please check again</"] `shouldBe` [1, 1, 3]

    -- Every message was searched for among all the messages before it.
    it "judgeHistory_manyDistinctMessages_finishes" \_ -> do
      let at n = addUTCTime (fromIntegral n) frozenTime
          asked c = GenAIMessages.Call{id = show c, traceId = "t", timestamp = at c, duration = 1, failed = False, name = "chat", service = Nothing, operation = "chat", conversation = Nothing, agent = Nothing, model = Nothing, inputTokens = Nothing, outputTokens = Nothing, cost = Nothing, tool = Nothing, toolArgs = Nothing, preview = Nothing, finish = Nothing, user = Nothing, spanId = show c, parentId = Nothing, cacheRead = Nothing, attributes = Just $ AesonText $ one ("gen_ai", AE.object ["input" AE..= AE.object ["messages" AE..= [show @Text c <> "-" <> show m | m <- [1 .. 1000 :: Int]]]])}
          history = LLM.conversationHistory $ map asked [1 .. 150 :: Int]
      timeout 20_000_000 (evaluateWHNF $ length history) `shouldReturn` Just 150_000
      -- judge_seesWhatTheToolsReturned: results were cut at 200 characters, so no eval could tell a true reply from a false one.
      let carrying replies n = (asked n){GenAIMessages.attributes = Just $ AesonText $ one ("gen_ai", AE.object ["input" AE..= AE.object ["messages" AE..= AE.toJSON @[AE.Value] [AE.object ["role" AE..= ("tool" :: Text), "parts" AE..= AE.toJSON @[AE.Value] [AE.object ["type" AE..= ("tool_call_response" :: Text), "response" AE..= (T.replicate 5000 "x" <> "END" <> r)]]] | r <- replies]]])}
          returned count = LLM.conversationHistory [carrying (map show [1 .. count :: Int]) 1]
          whole = length . filter (T.isInfixOf "END" . snd)
      (whole $ returned 3, sum $ map (T.length . snd) $ returned 100) `shouldSatisfy` \(shown, crowded) -> shown == 3 && crowded < 25_000
      -- distinctResults_sameOpening_areBothShown: a price list in euros was hidden as a repeat of the one in dollars.
      whole (LLM.conversationHistory [carrying ["USD"] 1, carrying ["EUR"] 2]) `shouldBe` 2

    it "keeps each trace-less Claude Code session its own conversation, and leaves look-alike app logs alone" \tr -> do
      pid <- createTestProject tr "Claude Code"
      apiKey <- createTestAPIKey tr pid "claude-code"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      let event n session promptId attrs = ingestLogRecord tr apiKey ("INFO", PL.SEVERITY_NUMBER_INFO) ("claude_code." <> fromMaybe "" (lookup "event.name" attrs)) ([("session.id", session), ("prompt.id", promptId)] <> attrs) (addUTCTime n now)
      event 1 "sess-a" "p1" [("event.name", "user_prompt"), ("prompt", "Fix the failing build")]
      event 2 "sess-a" "p1" [("event.name", "api_request"), ("model", "claude-sonnet-4-5"), ("input_tokens", "10"), ("cache_read_tokens", "5000"), ("output_tokens", "20"), ("cost_usd", "0.0021")]
      event 3 "sess-b" "p2" [("event.name", "user_prompt"), ("prompt", "Write the tests")]
      event 4 "sess-b" "p2" [("event.name", "api_request"), ("model", "claude-sonnet-4-5"), ("input_tokens", "100"), ("output_tokens", "900"), ("cost_usd", "0.5")]
      ingestLogRecord tr apiKey ("ERROR", PL.SEVERITY_NUMBER_ERROR) "checkout failed" [("event.name", "api_error"), ("session.id", "sess-a")] (addUTCTime 5 now)
      let (from, to) = around' now
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody table))) <- call tr $ LLM.llmGetH pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      map (\c -> (c.key, c.title, c.llmCalls, c.tokens, c.cost)) (toList table.rows) `shouldBe` [("sess-b", Just "Write the tests", 1, 1000, Just 0.5), ("sess-a", Just "Fix the failing build", 1, 5030, Just 0.0021)]
      renderT <$> call tr (LLM.conversationGetH pid "sess-a" from to Nothing) >>= (`shouldContainAll` ["Fix the failing build", "$0.0021", "name=\"rating\""])
      -- The refreshing shell resends an unset picker as since=&from=&to=; that list read the app-wide
      -- five minutes ("0 of 0 conversations") while the page's charts read the day.
      event (-7200) "sess-c" "p3" [("event.name", "user_prompt"), ("prompt", "Two hours ago")]
      event (-7199) "sess-c" "p3" [("event.name", "api_request"), ("model", "claude-sonnet-4-5"), ("input_tokens", "1"), ("output_tokens", "1"), ("cost_usd", "0.01")]
      setTestTime tr.trTestClock (addUTCTime 60 now)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody refreshed))) <- call tr $ LLM.llmGetH pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing (Just "") (Just "") (Just "") (Just "1") Nothing
      sort (map (.key) (toList refreshed.rows)) `shouldBe` ["sess-a", "sess-b", "sess-c"]

    it "holds a loaded range for its next filter, tab and Back, until a refresh or a rating" \tr -> do
      pid <- createTestProject tr "LLM held range"
      apiKey <- createTestAPIKey tr pid "held"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let (from, to) = around' now
          chat trId conv = ingestSpanLinked tr apiKey trId ("d" <> trId) Nothing "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", conv)] now
          open target view signal deferred currentUrl = call tr $ LLM.llmGetH pid target view Nothing Nothing signal Nothing Nothing Nothing Nothing from to Nothing deferred currentUrl
          conversation = Just $ "https://monoscope.test/p/" <> pid.toText <> "/llm/conversations/conv-1"
          keys = \case
            DeferredBody (LLM.ConversationsBody t) -> Just $ sort $ map (.key) $ toList t.rows
            _ -> Nothing
          -- A filter or page click swaps the list, so it gets the list without the page around it.
          click signal = open (Just "div#llmContainer") Nothing signal Nothing conversation >>= \case
            LLM.LLMList body -> pure $ keys body
            LLM.LLMPage{} -> fail "a list swap was sent the whole page"
          visit deferred currentUrl = open Nothing Nothing Nothing deferred currentUrl >>= \case
            LLM.LLMPage _ (PageCtx _ body) -> pure $ keys body
            LLM.LLMList _ -> fail "a page visit was sent only the list"
          rate rating = call tr (Evals.conversationRatePostH pid Evals.RatingForm{conversation = Just "conv-1", trace = "", rating, comment = Nothing}) >>= (`shouldSatisfy` isRight)
      chat "e1" "conv-1"
      -- heldWindow_toolCallWithNul_isStillHeld: jsonb refuses a NUL, and a tool call's arguments can carry one.
      ingestSpanLinked tr apiKey "e3" "de3" Nothing "execute_tool sh" [("gen_ai.operation.name", "execute_tool"), ("gen_ai.tool.name", "sh"), ("gen_ai.conversation.id", "conv-3"), ("gen_ai.tool.call.arguments", "{\"command\":\"printf 'a\\u0000b'\"}")] now
      rate "bad"
      visit (Just "1") Nothing `shouldReturn` Just ["conv-1", "conv-3"]
      chat "e2" "conv-2"
      click Nothing `shouldReturn` Just ["conv-1", "conv-3"]
      -- The rating comes back out of what is held, on the filter and on another tab.
      click (Just "Rated bad") `shouldReturn` Just ["conv-1"]
      open Nothing (Just "evals") Nothing Nothing conversation >>= \case
        LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.EvalsBody t))) -> [r.flagged | r <- toList t.rows, r.name == "User rating"] `shouldBe` [1]
        _ -> fail "Evals did not open from what is held"
      visit Nothing conversation `shouldReturn` Just ["conv-1", "conv-3"]
      visit Nothing Nothing `shouldReturn` Nothing
      visit (Just "1") Nothing `shouldReturn` Just ["conv-1", "conv-2", "conv-3"]
      setTestTime tr.trTestClock (addUTCTime 1 now)
      rate "good"
      visit Nothing conversation `shouldReturn` Nothing

    it "lists a trace spread over hours as one conversation, on both read paths" \tr -> do
      pid <- createTestProject tr "LLM hours"
      apiKey <- createTestAPIKey tr pid "hours"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let emit n ago name attrs = ingestSpanLinked tr apiKey "8c4e" ("c" <> show n) Nothing name attrs (addUTCTime (negate ago) now)
          chat n ago = emit n ago "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", "conv-h"), ("gen_ai.usage.input_tokens", "10")]
          listed t = do
            LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody tbl))) <- call t $ LLM.llmGetH pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing (Just "24H") (Just "1") Nothing
            pure [(c.key, c.llmCalls, c.toolCalls, length c.units) | c <- toList tbl.rows]
      chat (1 :: Int) 7200 >> chat 2 60
      -- A tool span in the same trace that does not repeat the conversation id is still its row.
      emit 3 30 "execute_tool search" [("gen_ai.operation.name", "execute_tool"), ("gen_ai.tool.name", "search")]
      -- TimeFusion reads go through its llm_1h tier (whole hours) and raw edges.
      listed tr `shouldReturn` [("conv-h", 2, 1, 1)]

    it "prices Pi's durable sessions from pi-otel: one conversation per routine run, input counted with its cache" \tr -> do
      pid <- createTestProject tr "Pi"
      apiKey <- createTestAPIKey tr pid "pi"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      let piSpan n name attrs = ingestSpanLinked tr apiKey "5a1e" ("p" <> show n) Nothing name ([("gen_ai.system", "pi"), ("gen_ai.conversation.id", "routine-run")] <> attrs) (addUTCTime (fromIntegral n) now)
          chat n = piSpan n "chat claude-sonnet-4-5" [("gen_ai.operation.name", "chat"), ("gen_ai.provider.name", "anthropic"), ("gen_ai.request.model", "claude-sonnet-4-5"), ("gen_ai.usage.input_tokens", "10"), ("gen_ai.usage.output_tokens", "5"), ("gen_ai.usage.cache_read_input_tokens", "1000"), ("gen_ai.usage.cache_write_input_tokens", "50"), ("pi.cost.usd", "0.0123")]
      piSpan (0 :: Int) "invoke_agent pi" [("gen_ai.operation.name", "invoke_agent"), ("gen_ai.agent.name", "pi")]
      chat 1 >> piSpan 2 "execute_tool submit_review" [("gen_ai.operation.name", "execute_tool"), ("gen_ai.tool.name", "submit_review"), ("gen_ai.tool.call.arguments", "{\"summary\":\"Retry budget\\noutlasts the deploy\"}")] >> chat 3
      let (from, to) = around' now
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody table))) <- call tr $ LLM.llmGetH pid Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      map (\c -> (c.key, c.llmCalls, c.toolCalls, c.tokens, c.cost)) (toList table.rows) `shouldBe` [("routine-run", 2, 1, 2130, Just 0.0246)]
      -- Pi sends each turn's delta, so the prompt is rarely captured: the run is named by its first tool call, not "pi run".
      map LLM.displayTitle (toList table.rows) `shouldBe` ["submit_review: Retry budget outlasts the deploy"]
      telemetryDbQuery @_ @(Maybe Text, Maybe Int64) tr [sql| SELECT attributes->'gen_ai'->'provider'->>'name', attributes___gen_ai___usage___input_tokens FROM otel_logs_and_spans WHERE project_id = ? AND name LIKE 'chat %' |] (Only pid)
        `shouldReturn` [(Just "anthropic", Just 1060), (Just "anthropic", Just 1060)]

    it "judges finished conversations as passing or failing, and stops when the judge is deleted" \tr -> do
      pid <- createTestProject tr "LLM judges"
      other <- createTestProject tr "LLM judges, another project"
      apiKey <- createTestAPIKey tr pid "judges"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let (from, to) = around' now
          chat n conv ago messages = ingestSpanLinked tr apiKey ("f" <> n) ("e" <> n) Nothing "chat gpt-4o" ([("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", conv)] <> messages) (addUTCTime (negate ago) now)
          exchange q a = [("gen_ai.input.messages", said "user" q), ("gen_ai.output.messages", said "assistant" a)]
          view v = call tr $ LLM.llmGetH pid Nothing (Just v) Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
          judgeOf = \d -> pure $ answeringAll (if "GOOD" `T.isInfixOf` show d.state then 0.95 else if "UNCLEAR" `T.isInfixOf` show d.state then 0.5 else 0.05) d
          run = runTestBg now tr $ deciding judgeOf $ LLM.evaluateSignals pid
      chat "1" "conv-good" 1500 $ exchange "Refund order 12" "GOOD"
      -- judge_readsTheEndOfLongConversations: the transcript was cut to its start, which lost the outcome.
      chat "2" "conv-long" 1400 $ exchange (T.replicate 9000 "x") "GOOD"
      chat "3" "conv-bad" 1300 $ exchange "Refund order 13" "No."
      chat "4" "conv-unclear" 1200 $ exchange "Refund order 14" "UNCLEAR"
      chat "5" "conv-silent" 1100 []
      chat "6" "conv-running" 60 $ exchange "Refund order 15" "One moment"
      -- trySignal_predictsAndKeepsNothing: a draft answers as the saved eval would, about finished conversations only.
      let wanted = "The assistant gave the user what they asked for."
          resolved = LLM.SignalForm Decisions.KindJudge "Request resolved" wanted
          draft form = runTestBg now tr $ deciding judgeOf $ LLM.trySignal pid form
          answers = fmap (sort . map (\(c, answer) -> (c.key, show @Text $ fst <$> answer))) . (.tried)
          saying = sort . map (second $ show @Text @(Either Text Evals.Verdict))
      trial <- draft resolved
      answers trial `shouldBe` Right (saying [("conv-good", Right Evals.Passed), ("conv-long", Right Evals.Passed), ("conv-bad", Right Evals.Failed), ("conv-unclear", Right $ Evals.Labelled "unsure"), ("conv-silent", Left "No captured reply")])
      renderT trial `shouldContainAll` ["Would flag 1 of 5 recent conversations", "95% likely to flag", "Unsure", "No captured reply"]
      (`shouldBe` Right (saying [("conv-good", Right Evals.Failed), ("conv-long", Right Evals.Failed), ("conv-bad", Right Evals.Passed), ("conv-unclear", Right $ Evals.Labelled "unsure"), ("conv-silent", Right Evals.Passed)])) . answers =<< draft (LLM.SignalForm Decisions.KindSignal "Request resolved" wanted)
      answers <$> draft (LLM.SignalForm Decisions.KindJudge "Request resolved" " ") `shouldReturn` Left LLM.NothingToCheck
      answers <$> call tr (LLM.llmSignalTryH pid resolved) `shouldReturn` Left LLM.TrialsNotConfigured
      -- Metered apart from saved evals' runs, and stopped at the hour's limit: a paid plan has no other.
      dbOne tr [sql| SELECT count(*)::int FROM projects.ai_usage WHERE project_id = ? AND source = 'signal_trial' |] (Only pid) `shouldReturn` (9 :: Int)
      dbExec tr [sql| INSERT INTO projects.ai_usage (project_id, model, source, input_tokens, output_tokens, cost_microusd, created_at) SELECT ?, 'jev', 'signal_trial', 1, 0, 0, ? FROM generate_series(1, 78) |] (pid, now)
      -- trySignal_atOnceSharesTheLimit: each passed the check before any had recorded a call, so five together went past 100.
      atOnce <- mapConcurrently (const $ draft resolved) [1 .. 5 :: Int]
      -- trySignal_hourlyLimitIsNotTheAllowance: the rows it refused blamed the project's daily AI allowance, which had plenty left.
      ordNub [why | Right rows <- map (.tried) atOnce, (_, Left why) <- rows] `shouldMatchList` ["No captured reply", "Hourly limit on tries reached"]
      dbOne tr [sql| SELECT count(*)::int FROM projects.ai_usage WHERE project_id = ? AND source = 'signal_trial' |] (Only pid) >>= (`shouldSatisfy` \n -> n > (87 :: Int) && n <= 100)
      answers <$> draft resolved `shouldReturn` Left LLM.TrialsUsedUp
      dbOne tr [sql| SELECT count(*)::int FROM apis.llm_signals WHERE project_id = ? |] (Only pid) `shouldReturn` (0 :: Int)
      LLM.LLMPage _ (PageCtx _ (DeferredBody offered)) <- view "evals"
      renderT offered `shouldSatisfy` \html -> "Add Request resolved" `T.isInfixOf` html && not ("Add Answer is correct" `T.isInfixOf` html)
      Right created <- call tr $ LLM.llmSignalPostH pid $ LLM.SignalForm Decisions.KindJudge "Request resolved" "The assistant gave the user what they asked for."
      created `shouldBe` LLM.SignalCreated pid
      replicateM_ 2 run
      LLM.LLMPage _ (PageCtx _ (DeferredBody scoresBody)) <- view "evals"
      -- Judged once; the running and message-less conversations are not scored, and a coin flip is not a failure.
      sort (map (second (show @Text)) $ results scoresBody) `shouldBe` sort (map (second (show @Text)) [(Just "conv-good", Evals.Passed), (Just "conv-long", Evals.Passed), (Just "conv-bad", Evals.Failed), (Just "conv-unclear", Evals.Labelled "unsure")])
      renderT scoresBody `shouldContainAll` ["67%", "Request resolved", "Is not true", "New eval"]
      -- readyMade_isOneClick: a tested eval is added as it stands, and is not offered once the project has it.
      renderT scoresBody `shouldSatisfy` not . T.isInfixOf "Add Request resolved"
      -- evalForm_saysWhatRuns: it promised "every conversation" and results "in a minute", while a run skips live conversations and stops at 20.
      renderT scoresBody `shouldContainAll` ["quiet for 10 minutes, up to 20 per eval each hour", "Asks for a human", "Question left unanswered", "Redundant lookups", "Courteous", "data-placeholder=\"Every question the user asked had its answer.\""]
      -- runNow_outsideSummary: a button inside a summary is not a control of its own to assistive tech.
      (T.breakOn "</summary>" . snd . T.breakOn "<summary") (renderT scoresBody) `shouldSatisfy` \(summary, rest) -> not ("Run now" `T.isInfixOf` summary) && "Run now" `T.isInfixOf` renderT scoresBody && not (T.null rest)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody convs))) <- view "conversations"
      -- Only the failure is flagged: a passing verdict is not a matched signal.
      [(c.key, map flag c.flags) | c <- toList convs.rows, not (null c.flags)] `shouldBe` [("conv-bad", [("Request resolved failed", Just "5% likely to meet the requirement, judged by a decision model")])]
      -- unsure_isSaid: an unsettled check read the same as a pass, both on the list and on the conversation.
      [c.key | c <- toList convs.rows, not (null c.unsure)] `shouldBe` ["conv-unclear"]
      renderT convs `shouldContainAll` ["Request resolved · unsure"]
      forM_ ([("conv-unclear", False), ("conv-good", True)] :: [(Text, Bool)]) \(conv, clean) -> renderT <$> call tr (LLM.conversationGetH pid conv from to Nothing) >>= (`shouldSatisfy` (== clean) . T.isInfixOf "Nothing flagged")
      renderT <$> call tr (LLM.conversationGetH pid "conv-bad" from to Nothing) >>= (`shouldContainAll` ["Request resolved failed", "5% likely to meet the requirement"])
      -- evals_rowOpensWhatItFlagged: a flagged eval's row opens its conversations, whichever way it is worded.
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.EvalsBody evals))) <- view "signals"
      [(e.name, e.flagged) | e <- take 1 $ toList evals.rows] `shouldBe` [("Request resolved", 1)]
      [e.url | e <- take 1 $ toList evals.rows] `shouldSatisfy` all ("signal=Request%20resolved%20failed" `T.isInfixOf`)
      sort (map (.name) (toList evals.rows)) `shouldBe` sort ("Request resolved" : map LLM.ruleLabel universe)
      -- editEval_newWordingOnly: another project cannot reword it, and conversations already checked keep their results.
      [sidEdited] <- map (\(Only i) -> i) <$> dbQuery tr [sql| SELECT id FROM apis.llm_signals WHERE project_id = ? |] (Only pid)
      call tr (LLM.llmSignalEditH other sidEdited $ LLM.SignalEdit "x") `shouldReturn` Left LLM.SignalGone
      call tr (LLM.llmSignalEditH pid sidEdited $ LLM.SignalEdit " ") `shouldReturn` Left LLM.SignalIncomplete
      call tr (LLM.llmSignalEditH pid sidEdited $ LLM.SignalEdit " The refund was issued. ") `shouldReturn` Right (LLM.SignalReworded pid)
      run
      LLM.LLMPage _ (PageCtx _ (DeferredBody reworded)) <- view "evals"
      renderT reworded `shouldContainAll` ["The refund was issued.", "Edit Request resolved"]
      length (results reworded) `shouldBe` 4
      -- Another project cannot delete it; deleting stops the judging and keeps the scores given.
      [sid] <- map (\(Only i) -> i) <$> dbQuery tr [sql| SELECT id FROM apis.llm_signals WHERE project_id = ? |] (Only pid)
      call tr (LLM.llmSignalDeleteH other sid) `shouldReturn` Left LLM.SignalGone
      call tr (LLM.llmSignalDeleteH pid sid) `shouldReturn` Right (LLM.SignalDeleted pid)
      call tr (LLM.llmSignalDeleteH pid sid) `shouldReturn` Left LLM.SignalGone
      setTestTime tr.trTestClock (addUTCTime 1200 now)
      runTestBg (addUTCTime 1200 now) tr $ deciding judgeOf $ LLM.evaluateSignals pid
      LLM.LLMPage _ (PageCtx _ (DeferredBody after)) <- view "evals"
      length (results after) `shouldBe` 4

    it "judges survive a full span fetch, a delete mid-run, a re-created judge and an idle project" \tr -> do
      pid <- createTestProject tr "LLM judges, edge cases"
      apiKey <- createTestAPIKey tr pid "judges"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let (from, to) = around' now
          step conv op trId n ago messages = mkSpanRequest trId (T.justifyRight 16 '0' $ show @Text (n :: Int)) Nothing op [] Nothing [mkAttr k v | (k, v) <- [("gen_ai.operation.name", op), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", conv)] <> messages] (mkResource apiKey []) (addUTCTime (negate ago) now)
          newJudge = call tr (LLM.llmSignalPostH pid $ LLM.SignalForm Decisions.KindJudge "Request resolved" "The assistant gave the user what they asked for.") >>= (`shouldSatisfy` isRight)
          deleteJudge = dbExec tr [sql| DELETE FROM apis.llm_signals WHERE project_id = ? |] (Only pid)
          judgeAt at p before = runTestBg at tr $ deciding (\d -> answeringAll p d <$ before) $ LLM.evaluateSignals pid
          verdicts = do
            LLM.LLMPage _ (PageCtx _ (DeferredBody body)) <- call tr $ LLM.llmGetH pid Nothing (Just "evals") Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
            pure $ results body
      -- judge_fullFetchKeepsNewestConversation: the spans of an older, busy conversation filled the fetch.
      ingestSpanReq tr
        $ mergeSpanRequests
        $ [step "conv-busy" "execute_tool" "b1" n 1800 [] | n <- [1 .. 5000]]
        <> [step "conv-late" "chat" "b2" 9001 1300 [("gen_ai.input.messages", said "user" "Refund order 12"), ("gen_ai.output.messages", said "assistant" "Done")]]
      newJudge
      judgeAt now 0.05 pass
      verdicts `shouldReturn` [(Just "conv-late", Evals.Failed)]
      -- judge_scoreAfterThePastRange: a range that ended before the verdict was given still flags the conversation.
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody past))) <- call tr $ LLM.llmGetH pid Nothing (Just "conversations") Nothing Nothing Nothing Nothing Nothing Nothing Nothing from (Just $ toText $ iso8601Show $ addUTCTime (-600) now) Nothing (Just "1") Nothing
      [c.key | c <- toList past.rows, e <- c.flags, e.giver == Evals.Model Decisions.KindJudge] `shouldBe` ["conv-late"]
      -- judge_recreatedVerdictReplacesOld: rewording a judge is a delete and a create under the same name.
      deleteJudge >> newJudge
      judgeAt (addUTCTime 60 now) 0.95 pass
      verdicts `shouldReturn` [(Just "conv-late", Evals.Passed)]
      -- judge_deletedMidRun: the verdict of a judge that is gone must not fail the job.
      deleteJudge >> newJudge
      judgeAt (addUTCTime 120 now) 0.95 $ void deleteJudge
      -- judge_promptWithoutReplyIsNotScored: Claude Code logs the prompt and never the reply, which read as a failure.
      ingestSpanReq tr $ step "conv-prompt" "chat" "b3" 9002 1200 [("gen_ai.input.messages", said "user" "Fix the build")]
      ingestSpanReq tr $ step "conv-more" "chat" "b4" 9003 1100 [("gen_ai.input.messages", said "user" "Refund order 13"), ("gen_ai.output.messages", said "assistant" "Done")]
      newJudge
      -- judge_overlappingRunsAskOnce: a second run finishes while the first waits for its first answer.
      asked <- newIORef (0 :: Int)
      judgeAt (addUTCTime 180 now) 0.95 $ whenM ((== 1) <$> atomicModifyIORef' asked (\n -> (n + 1, n + 1))) $ judgeAt (addUTCTime 180 now) 0.95 $ modifyIORef' asked (+ 1)
      readIORef asked `shouldReturn` 3
      (sort . map fst <$> verdicts) `shouldReturn` [Just "conv-late", Just "conv-more"]
      -- judge_readsEveryTurn: an app that sends only each turn's messages had just its last turn judged. Whatever
      -- part of the history a call resends is read once, but a request or a reply made twice is read twice.
      let turn conv trId n ago input reply = step conv "chat" trId n ago [("gen_ai.input.messages", "[" <> T.intercalate "," (map (T.dropEnd 1 . T.drop 1 . uncurry said) input) <> "]"), ("gen_ai.output.messages", said "assistant" reply)]
          system = ("system", "You are ShopBot")
          first' = ("user", "Where is order 14?")
          again = ("user", "Please check")
          expected = ["system: You are ShopBot", "user: Where is order 14?", "assistant: Looking", "user: Please check", "assistant: Looking", "user: Please check", "assistant: It ships today"]
      forM_ (zip3 [0 ..] ["conv-new-only", "conv-resent", "conv-trimmed"] [([system, first'], [system, again], []), ([system, first'], [system, first', ("assistant", "Looking"), again], [system, first', ("assistant", "Looking"), again, ("assistant", "Looking"), again]), ([system, first'], [system, ("assistant", "Looking"), again], [again, ("assistant", "Looking"), again])])
        $ \(k, conv, (one', two, three)) ->
          ingestSpanReq tr $ mergeSpanRequests $ [turn conv ("c" <> show (k :: Int)) (9100 + 10 * k) 1000 one' "Looking", turn conv ("c" <> show k) (9101 + 10 * k) 990 two "Looking"] <> [turn conv ("c" <> show k) (9102 + 10 * k) 980 three "It ships today" | not (null three)]
      read' <- newIORef []
      runTestBg (addUTCTime 240 now) tr $ deciding (\d -> answeringAll 0.95 d <$ modifyIORef' read' ((d.state ^. key "conversation" . _String) :)) $ LLM.evaluateSignals pid
      let messageLines = filter (\l -> any (`T.isPrefixOf` l) ["system: ", "user: ", "assistant: "]) . lines
      readIORef read' >>= (`shouldMatchList` [take 5 expected, expected, expected]) . map messageLines
      -- judge_scoreIsDatedWhenGiven: dated at the conversation's end, it fell before every monitor's window.
      telemetryDbQuery tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND name = 'gen_ai.evaluation.result' AND timestamp < ? |] (pid, now) `shouldReturn` [Only (0 :: Int)]
      deleteJudge >> newJudge
      -- editEval_midRun: a run kept the wording it started with, and those conversations were never asked again.
      wordings <- newIORef []
      runTestBg (addUTCTime 240 now) tr
        $ deciding
          ( \d -> do
              modifyIORef' wordings (T.isInfixOf "It was refunded." (show d.questions) :)
              answeringAll 0.95 d <$ dbExec tr [sql| UPDATE apis.llm_signals SET description = 'It was refunded.' WHERE project_id = ? |] (Only pid)
          )
        $ LLM.evaluateSignals pid
      readIORef wordings >>= (`shouldBe` [True, True, True, True, False])
      deleteJudge
      -- judge_idleProjectStillJudged: a conversation that ended just before its project went idle is judged by the next hourly run.
      newJudge
      _ <- dbExec tr [sql| DELETE FROM background_jobs WHERE payload->>'tag' = 'EvaluateLLMSignals' |] ()
      runTestBg (addUTCTime 7200 now) tr $ BackgroundJobs.runHourlyJob (addUTCTime 7200 now) 0
      dbOne tr [sql| SELECT count(*)::int FROM background_jobs WHERE payload->>'tag' = 'EvaluateLLMSignals' AND payload->>'contents' = ? |] (Only pid.toText) `shouldReturn` (1 :: Int)

    -- trySignal_skipsWhatHasNoText: past3's ten newest runs recorded no messages, so a trial of ten judged two (2026-12-27).
    it "tries a draft eval on conversations with captured text before newer ones without" \tr -> do
      pid <- createTestProject tr "LLM trials"
      apiKey <- createTestAPIKey tr pid "trials"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let chat i messages = ingestSpanLinked tr apiKey ("a" <> show @Text (i :: Int)) ("b" <> show i) Nothing "chat gpt-4o" ([("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", "conv-" <> show i)] <> messages) (addUTCTime (-1000 - fromIntegral i) now)
      forM_ [10 .. 20] (`chat` [])
      chat 21 [("gen_ai.input.messages", said "user" "Refund order 12"), ("gen_ai.output.messages", said "assistant" "Done")]
      trial <- runTestBg now tr $ deciding (pure . answeringAll 0.95) $ LLM.trySignal pid $ LLM.SignalForm Decisions.KindJudge "Request resolved" "The assistant did what the user asked."
      fmap (map (\(c, answer) -> (c.key, show @Text $ fst <$> answer)) . take 1) trial.tried `shouldBe` Right [("conv-21", show @Text @(Either Text Evals.Verdict) $ Right Evals.Passed)]

    it "pages through conversations, and searches every page" \tr -> do
      pid <- createTestProject tr "LLM pages"
      apiKey <- createTestAPIKey tr pid "pages"
      now <- getCurrentTime
      let (from, to) = around' now
          page n size search = do
            LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody t))) <- call tr $ LLM.llmGetH pid Nothing Nothing Nothing Nothing Nothing Nothing n size search from to Nothing (Just "1") Nothing
            pure (map (.key) (toList t.rows), (\p -> (p.currentPage, p.totalCount)) <$> t.features.pagination)
      forM_ ([1 .. 5] :: [Int]) \i -> do
        let conv = "conv-" <> show i
        ingestSpanLinked tr apiKey ("d" <> show i) ("e" <> show i) Nothing "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", conv)] (addUTCTime (negate $ fromIntegral i) now)
      page Nothing (Just "2") Nothing `shouldReturn` (["conv-1", "conv-2"], Just (0, 5))
      page (Just "2") (Just "2") Nothing `shouldReturn` (["conv-5"], Just (2, 5))
      page (Just "99") (Just "2") Nothing `shouldReturn` (["conv-5"], Just (2, 5))
      page Nothing Nothing Nothing `shouldReturn` (map (("conv-" <>) . show) [1 .. 5 :: Int], Nothing)
      -- conv-4 is on the second page; a search finds it from the first.
      page (Just "1") (Just "2") (Just " CONV-4 ") `shouldReturn` (["conv-4"], Nothing)
      page Nothing (Just "2") (Just "no such thing") `shouldReturn` ([], Nothing)

    it "scores conversations from evaluation events and people, on the list, the step and the Scores tab" \tr -> do
      pid <- createTestProject tr "LLM scores"
      apiKey <- createTestAPIKey tr pid "scores"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let ago n = addUTCTime (negate n) now
          (from, to) = around' now
          chat trId spanId conv = ingestSpanLinked tr apiKey trId spanId Nothing "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", conv), ("gen_ai.usage.input_tokens", "10")] (ago 60)
          -- As pydantic-evals sends it: the event's name only in event_name, linked to the judged span by context.
          evaluate trByte spanBytes name attrs = ingestLogRecordWith ((PLF.eventName .~ "gen_ai.evaluation.result") . (PLF.traceId .~ (BS.replicate 15 0 <> one trByte)) . (PLF.spanId .~ spanBytes)) tr apiKey ("INFO", PL.SEVERITY_NUMBER_INFO) "evaluation" (("gen_ai.evaluation.name", name) : attrs) (ago 30)
          span1 = BS.replicate 7 0 <> one 0xb1
          page view signal = call tr $ LLM.llmGetH pid Nothing (Just view) Nothing Nothing signal Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
          opensWhole view fromPage =
            call tr (LLM.llmGetH pid Nothing (Just view) Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing Nothing $ Just $ "https://monoscope.test/p/" <> pid.toText <> fromPage) <&> \case
              LLM.LLMPage _ (PageCtx _ (DeferredBody _)) -> True
              LLM.LLMPage _ (PageCtx _ DeferredShell{}) -> False
              LLM.LLMList _ -> False
      -- Another LLM tab stays up until the next one is ready; from any other page the skeleton comes first.
      traverse (opensWhole "signals") ["/log_explorer?query=/llm", "/llm/experiments/e1", "/llm?view=topics", "/llm"] `shouldReturn` [False, False, True, True]
      chat "a1" "b1" "conv-good" >> chat "a2" "b2" "conv-bad"
      evaluate 0xa1 span1 "grounded" [("gen_ai.evaluation.score.label", "pass"), ("gen_ai.evaluation.score.value", "1")]
      evaluate 0xa1 span1 "relevance" [("gen_ai.evaluation.score.value", "0.87")]
      evaluate 0xa2 "" "grounded" [("gen_ai.evaluation.score.label", "fail"), ("gen_ai.evaluation.score.value", "0"), ("gen_ai.evaluation.explanation", "Cites a missing order")]
      evaluate 0xa2 "" "relevance" [("error.type", "timeout")]
      -- A score value is free text to its sender; one that is no number must not fail the query.
      evaluate 0xa1 "" "tone" [("gen_ai.evaluation.score.label", "warm"), ("gen_ai.evaluation.score.value", "high")]
      -- A batch evaluator stamps many trace-less scores with one time; each is its own score.
      forM_ ["conv-good", "conv-bad"] \conv -> ingestLogRecordWith (PLF.eventName .~ "gen_ai.evaluation.result") tr apiKey ("INFO", PL.SEVERITY_NUMBER_INFO) "evaluation" [("gen_ai.evaluation.name", "batch"), ("gen_ai.evaluation.score.label", "pass"), ("gen_ai.conversation.id", conv)] (ago 20)
      telemetryDbQuery @_ @(Only (Maybe Text)) tr [sql| SELECT DISTINCT name FROM otel_logs_and_spans WHERE project_id = ? AND kind = 'log' |] (Only pid) `shouldReturn` [Only (Just "gen_ai.evaluation.result")]
      -- logEventName_doesNotRekeyErrors: naming a log leaves its error group as it was.
      let errorLog = Telemetry.mkSystemLog pid "app.failure" Telemetry.SLError "checkout failed" mempty Nothing now
          hashOf l = map (\(e :: ErrorPatterns.ATError) -> e.hash) $ toList (Telemetry.getAllATErrors $ V.singleton l)
      hashOf errorLog `shouldBe` hashOf (errorLog :: Telemetry.OtelLogsAndSpans){Telemetry.name = Nothing}
      -- A failed score flags its conversation, and filters like any signal.
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody failing))) <- page "conversations" (Just "grounded failed")
      map (\c -> (c.key, map flag c.flags)) (toList failing.rows) `shouldBe` [("conv-bad", [("grounded failed", Just "Cites a missing order")])]
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.EvalsBody scores))) <- page "scores" Nothing
      sort [(s'.name, sort $ map (show @Text . (.score.verdict)) $ s'.results) | s' <- toList scores.rows, s'.giver == Evals.Evaluator] `shouldBe` [("batch", ["Passed", "Passed"]), ("grounded", ["Failed", "Passed"]), ("relevance", ["Errored", "Measured 0.87"]), ("tone", ["Labelled \"warm\""])]
      renderT scores `shouldContainAll` ["50%", "avg", "0.87"]
      -- evals_passingEvaluatorOpensItsResults: with nothing flagged, its row opened an empty list of conversations.
      [(r.name, "log_explorer" `T.isInfixOf` r.url) | r <- toList scores.rows, r.name `elem` ["batch", "grounded"]] `shouldMatchList` [("batch", True), ("grounded", False)]
      -- evals_flaggedCountsConversations: two failed traces of one conversation are one flagged conversation.
      chat "a3" "b3" "conv-two" >> chat "a4" "b4" "conv-two"
      forM_ ([(0xa3, "No source"), (0xa4, "Wrong source")] :: [(Word8, Text)]) \(t, why) -> evaluate t "" "citations" [("gen_ai.evaluation.score.label", "FAIL"), ("gen_ai.evaluation.explanation", why)]
      -- evalAlert_findsAnyCase: an evaluator may shout, and its alert must still hear it.
      V.length . (.logsData) <$> call tr (Log.logExplorerDataH pid def{Log.query = Evals.failedQuery Evals.Evaluator "citations", Log.from = from, Log.to = to}) `shouldReturn` 2
      -- evals_unsettledIsNotAPass: a coin flip is stored as no match, and read as a pass.
      _ <-
        dbExec
          tr
          [sql| WITH s AS (INSERT INTO apis.llm_signals (project_id, name, description) VALUES (?, 'User frustration', 'The user gives up.') RETURNING id)
        INSERT INTO apis.llm_signal_matches (signal_id, conversation_key, matched, reason) SELECT id, v.k, false, v.r FROM s, (VALUES ('conv-good', 'Judged 55% likely by a decision model'), ('conv-bad', 'Judged 4% likely by a decision model')) v(k, r) |]
          (Only pid)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.EvalsBody more))) <- page "evals" Nothing
      [(r.name, r.flagged, sort $ map (show @Text . (.score.verdict)) r.results) | r <- toList more.rows, r.name `elem` ["citations", "User frustration"]]
        `shouldMatchList` [("citations", 1, ["Failed", "Failed"]), ("User frustration", 0, ["Labelled \"unsure\"", "Passed"])]
      -- The step an evaluator judged shows its scores beside it.
      renderT <$> call tr (LLM.conversationGetH pid "conv-good" from to Nothing) >>= (`shouldContainAll` ["grounded · pass", "relevance · 0.87", "Good", "Bad"])
      -- Rating again replaces your earlier rating.
      forM_ (["good", "bad"] :: [Text]) \rating -> do
        setTestTime tr.trTestClock (addUTCTime (if rating == "good" then 1 else 2) now)
        call tr (Evals.conversationRatePostH pid (Evals.RatingForm rating (Just "Wrong refund amount") (T.replicate 30 "0" <> "a1") (Just "conv-good"))) >>= (`shouldSatisfy` isRight)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.EvalsBody rated))) <- page "evals" Nothing
      [(s'.flagged, map (.score.verdict) s'.results) | s' <- toList rated.rows, s'.name == "User rating"] `shouldBe` [(1, [Evals.Failed])]
      renderT <$> call tr (LLM.conversationGetH pid "conv-good" from to Nothing) >>= \html -> do
        html `shouldContainAll` ["Rated bad", "Wrong refund amount", "You"]
        html `shouldSatisfy` not . T.isInfixOf "Nothing flagged"
      -- A rating given while viewing a past window is still there on reload.
      setTestTime tr.trTestClock (addUTCTime 3 now)
      renderT <$> call tr (LLM.conversationGetH pid "conv-good" from (Just $ toText $ iso8601Show now) Nothing) >>= (`shouldContainAll` ["Rated bad"])
      call tr (Evals.conversationRatePostH pid (Evals.RatingForm "great" Nothing "a1" Nothing)) >>= (`shouldBe` Just Evals.RatingUnknown) . leftToMaybe

    it "compares an experiment with the previous run of its dataset, regressions first" \tr -> do
      pid <- createTestProject tr "LLM experiments"
      apiKey <- createTestAPIKey tr pid "experiments"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let run trId root dataset at passRate cases = do
            ingestSpanLinked tr apiKey trId root Nothing "evaluate {name}" [("gen_ai.operation.name", "experiment"), ("name", "run " <> trId), ("task_name", "answer"), ("dataset_name", dataset), ("n_cases", show @Text (length cases)), ("assertion_pass_rate", passRate)] at
            forM_ (zip [1 :: Int ..] cases) \(n, (name, output, assertions, scores)) ->
              ingestSpanLinked tr apiKey trId (root <> show n) (Just root) "case: {case_name}" [("case_name", name), ("inputs", "{\"q\":\"" <> name <> "\"}"), ("expected_output", "42"), ("output", output), ("assertions", assertions), ("scores", scores)] (addUTCTime (fromIntegral n / 1000) at)
          exact ok = "{\"exact\":{\"name\":\"exact\",\"value\":" <> ok <> ",\"reason\":\"because\"}}"
          recall v = "{\"recall\":{\"name\":\"recall\",\"value\":" <> v <> "}}"
          (from, to) = around' now
          open run' baseline = (\(Evals.ExperimentPage (PageCtx _ d)) -> d) <$> call tr (Evals.experimentGetH pid run' baseline from to Nothing)
          pad = T.justifyRight 16 '0'
      run "e1" "c1" "refunds" (addUTCTime (-120) now) "0.5" [("steady", "42", exact "true", recall "0.5"), ("breaks", "42", exact "true", recall "1"), ("fixed", "41", exact "false", recall "1")]
      run "e2" "c2" "refunds" (addUTCTime (-60) now) "0.67" [("steady", "42", exact "true", recall "0.9"), ("breaks", "7", exact "false", recall "1"), ("fixed", "42", exact "true", recall "1")]
      -- A crashed case has no scores, so the SDK's pass rate leaves it out; the run must still say so.
      ingestSpanReq tr $ mkSpanRequest "e2" "c2f" (Just "c2") "case: {case_name}" [] (Just $ defMessage & PTF.code .~ PT.Status'STATUS_CODE_ERROR & PTF.message .~ "context length exceeded") [mkAttr "case_name" "crashes", mkAttr "inputs" "x"] (mkResource apiKey []) (addUTCTime (-59) now)
      run "e3" "c3" "other" (addUTCTime (-90) now) "1" [("steady", "42", exact "true", recall "1")]
      -- conversations_leaveOutExperiments: an instrumented agent's calls join the run's trace, which read as one conversation asking every case.
      ingestSpanLinked tr apiKey "e0" "c0" Nothing "evaluate" [("gen_ai.operation.name", "experiment")] (addUTCTime (-5 * 3600) now)
      forM_ ([("e2", "asked-by-run", -58), ("e0", "asked-by-older-run", -56), ("t9", "asked-by-user", -57)] :: [(Text, Text, NominalDiffTime)]) \(trId, conv, at) ->
        ingestSpanLinked tr apiKey trId ("m" <> trId) (guard (trId == "e2") $> "c21") "chat" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", conv)] (addUTCTime at now)
      -- A day's runs are read at once; a longer window's are looked up by hour first.
      forM_ ([(from, to, Nothing), (Nothing, Nothing, Just "24H"), (Nothing, Nothing, Just "7D")] :: [(Maybe Text, Maybe Text, Maybe Text)]) \(start, end, since) -> do
        LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody asked))) <- call tr $ LLM.llmGetH pid Nothing (Just "conversations") Nothing Nothing Nothing Nothing Nothing Nothing Nothing start end since (Just "1") Nothing
        map (.key) (toList asked.rows) `shouldBe` ["asked-by-user"]
      renderT <$> call tr (LLM.conversationGetH pid "asked-by-run" from to Nothing) >>= (`shouldSatisfy` not . T.isInfixOf "No spans for this conversation")
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ExperimentsBody table))) <- call tr $ LLM.llmGetH pid Nothing (Just "experiments") Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      [(e.name, e.dataset, e.cases, e.passRate, e.crashed) | e <- toList table.rows] `shouldBe` [("run e2", Just "refunds", Just 3, Just 0.67, 1), ("run e3", Just "other", Just 1, Just 1, 0), ("run e1", Just "refunds", Just 3, Just 0.5, 0)]
      detail <- open (pad "c2") Nothing
      ((.name) . fst <$> detail.baseline, map (.name) detail.others) `shouldBe` (Just "run e1", ["run e1"])
      [(c.name, Evals.changeOf (find ((== c.name) . (.name)) $ maybe [] snd detail.baseline) c) | c <- detail.cases] `shouldBe` [("steady", Evals.Unchanged), ("breaks", Evals.Regressed), ("fixed", Evals.Improved), ("crashes", Evals.NotCompared)]
      let html = renderT detail
      html `shouldContainAll` ["run e2", "/llm/datasets/refunds", "Regressed", "Improved", "recall · 0.9", "was 0.5", "67%", "unchanged", "Crashed cases", "was 0", "context length exceeded"]
      -- The regression leads the table.
      T.length (fst $ T.breakOn ">breaks<" html) `shouldSatisfy` (< T.length (fst $ T.breakOn ">steady<" html))
      -- A dataset the code owns is listed from its runs, and opens.
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.DatasetsBody datasets))) <- call tr $ LLM.llmGetH pid Nothing (Just "datasets") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing (Just "1") Nothing
      [(d.name, isJust d.saved, d.ran, map (.name) d.runs) | d <- toList datasets.rows] `shouldBe` [("refunds", False, Just 2, ["run e2", "run e1"]), ("other", False, Just 1, ["run e3"])]
      renderT datasets `shouldContainAll` ["67%", "1 crashed"]
      -- datasetRow_crashesDoNotCompare: the rate leaves crashed cases out, so fixing a crash read as a drop.
      renderT datasets `shouldSatisfy` not . T.isInfixOf " pts"
      run "e8" "c8" "other" (addUTCTime (-54) now) "0.5" [("steady", "41", exact "false", recall "1")]
      renderT <$> call tr (LLMLibrary.datasetGetH pid "refunds") >>= (`shouldContainAll` ["No cases saved here", "run e1", "run e2", "Change"])
      -- datasetPage_showsWhatChanged: "did my change help?" took arithmetic between two rows.
      renderT <$> call tr (LLMLibrary.datasetGetH pid "other") >>= (`shouldContainAll` ["−50 pts"])
      renderT <$> call tr (LLMLibrary.datasetGetH pid "nobody") >>= (`shouldContainAll` ["no experiments in the last 30 days"])
      -- datasetRow_failedRun_saysError: a run that broke before any case showed only a dash. One naming a blank dataset is no dataset.
      forM_ ([("e6", "c6", "broken"), ("e7", "c7", "")] :: [(Text, Text, Text)]) \(trId, root, dataset) ->
        ingestSpanReq tr $ mkSpanRequest trId root Nothing "evaluate" [] (Just $ defMessage & PTF.code .~ PT.Status'STATUS_CODE_ERROR & PTF.message .~ "boom") [mkAttr "gen_ai.operation.name" "experiment", mkAttr "dataset_name" dataset] (mkResource apiKey []) (addUTCTime (-55) now)
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.DatasetsBody broken))) <- call tr $ LLM.llmGetH pid Nothing (Just "datasets") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing (Just "1") Nothing
      [(d.name, map (.failed) d.runs) | d <- toList broken.rows, d.name `notElem` ["refunds", "other"]] `shouldBe` [("broken", [True])]
      renderT broken `shouldContainAll` ["Error", "−50 pts"]
      -- A case saved from a conversation leads back to it from every run.
      call tr (LLMLibrary.datasetCasePostH pid $ LLMLibrary.CaseForm "refunds" "breaks" Nothing (Just "conv-9")) >>= (`shouldSatisfy` isRight)
      renderT <$> open (pad "c2") Nothing >>= (`shouldContainAll` ["Original conversation", "/llm/conversations/conv-9?from="])
      -- "Nothing" turns the comparison off; an unknown run says so instead of failing.
      isNothing . (.baseline) <$> open (pad "c2") (Just "none") `shouldReturn` True
      renderT <$> open "missing" Nothing >>= (`shouldContainAll` ["not in the selected time range"])
      -- Runs that name no dataset are only compared within one task, and a case count that is no number is absent.
      forM_ ([("e4", "c4", "summarise", -50), ("e5", "c5", "classify", -40)] :: [(Text, Text, Text, NominalDiffTime)]) \(trId, root, task, at) ->
        ingestSpanLinked tr apiKey trId root Nothing "evaluate" [("gen_ai.operation.name", "experiment"), ("task_name", task), ("n_cases", "unknown")] (addUTCTime at now)
      undatasetted <- open (pad "c5") Nothing
      ((.cases) <$> undatasetted.run, (.name) . fst <$> undatasetted.baseline) `shouldBe` (Just Nothing, Nothing)

    it "saves conversations as test cases and exports them to run" \tr -> do
      pid <- createTestProject tr "LLM datasets"
      other <- createTestProject tr "LLM datasets, another project"
      apiKey <- createTestAPIKey tr pid "datasets"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let (from, to) = around' now
          save dataset input expected = call tr $ LLMLibrary.datasetCasePostH pid $ LLMLibrary.CaseForm dataset input (Just expected) (Just "conv-1")
      ingestSpanLinked tr apiKey "d1" "e1" Nothing "chat gpt-4o" [("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.conversation.id", "conv-1"), ("gen_ai.input.messages", said "user" "Where is order 12?"), ("gen_ai.output.messages", said "assistant" "Order 12 was lost.")] now
      -- The conversation's own question and answer fill the form.
      renderT <$> call tr (LLM.conversationGetH pid "conv-1" from to Nothing) >>= (`shouldContainAll` ["Save as test case", "Where is order 12?", "Order 12 was lost.</textarea>"])
      forM_ ([("Where is order 12?", "wrong"), ("Where is order 12?", "It ships Monday."), ("Where  is order 12?", "It ships Monday.")] :: [(Text, Text)]) \(input, expected) ->
        save " refunds " input expected >>= (`shouldBe` Right ()) . void
      forM_ ([(("", "q"), LLMLibrary.NameInvalid), (("a/b", "q"), LLMLibrary.NameInvalid), (("..", "q"), LLMLibrary.NameInvalid), (("refunds", " "), LLMLibrary.TextInvalid)] :: [((Text, Text), LLMLibrary.LibraryRejection)]) \((dataset, input), rejection) ->
        save dataset input "" >>= (`shouldBe` Just rejection) . leftToMaybe
      -- Saving the same input again corrected its answer; inputs that start alike get names of their own.
      let source = Just $ one ("conversation", "conv-1")
          expectedCases = [ApiT.ExportCase "Where is order 12?" "Where is order 12?" (Just "It ships Monday.") source, ApiT.ExportCase "Where is order 12? (0fe372)" "Where  is order 12?" (Just "It ships Monday.") source]
      exported <- toBaseServantResponse tr $ Api.apiDatasetGet pid "refunds"
      exported `shouldBe` ApiT.DatasetExport "refunds" expectedCases
      call tr (LLMLibrary.datasetExportGetH pid "refunds") `shouldReturn` exported
      AE.toJSON exported ^.. key "cases" . values . key "expected_output" . _String `shouldBe` ["It ships Monday.", "It ships Monday."]
      toBaseServantResponse tr (Api.apiDatasetGet other "refunds") `shouldThrow` \(e :: SomeException) -> "404" `T.isInfixOf` show e
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.DatasetsBody listed))) <- call tr $ LLM.llmGetH pid Nothing (Just "datasets") Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      [(d.name, (.cases) <$> d.saved, d.ran) | d <- toList listed.rows] `shouldBe` [("refunds", Just 2, Just 0)]
      forM_ ["refunds", "another"] \dataset -> ingestSpanLinked tr apiKey ("d2" <> dataset) ("e2" <> dataset) Nothing "evaluate" [("gen_ai.operation.name", "experiment"), ("name", "run of " <> dataset), ("dataset_name", dataset)] now
      page@(LLMLibrary.DatasetPage (PageCtx _ detail)) <- call tr $ LLMLibrary.datasetGetH pid "refunds"
      map (.name) detail.runs `shouldBe` ["run of refunds"]
      renderT page `shouldContainAll` ["It ships Monday.", "Download JSON", "/api/v1/llm_datasets/refunds", "Test your agent", "monoscope llm-datasets run", "Python", "TypeScript", "Other language", "/v1/traces", "Full access API key", "language-python", "language-typescript", "language-plaintext"]
      -- runSnippet_exactMatch_failedRightAnswers: expected answers describe a right one, so equality failed nearly every case.
      renderT page `shouldSatisfy` not . T.isInfixOf "== case["
      -- saveCase_fullDataset_stillCorrectsAnAnswer: a full dataset refused every save, corrections included.
      runQueryEffect tr $ forM_ ([3 .. Library.maxCases] :: [Int64]) \n -> void $ Library.saveCase pid "refunds" ("filler " <> show n) Nothing Nothing
      save "refunds" "One too many" "" >>= (`shouldBe` Just LLMLibrary.DatasetFull) . leftToMaybe
      save "refunds" "Where is order 12?" "It ships Tuesday." >>= (`shouldSatisfy` isRight)
      -- typedCase_startsADataset: a case typed by hand needs no conversation, and opens the dataset it went to.
      call tr (LLMLibrary.datasetCasePostH pid $ LLMLibrary.CaseForm "by-hand" "Where is order 9?" Nothing (Just "")) `shouldReturn` Right (LLMLibrary.CaseAdded pid "by-hand")
      LLMLibrary.DatasetPage (PageCtx _ typed) <- call tr $ LLMLibrary.datasetGetH pid "by-hand"
      map (\c -> (c.input, c.conversation)) typed.cases `shouldBe` [("Where is order 9?", Nothing)]
      call tr (LLMLibrary.datasetDeleteH pid "by-hand") >>= (`shouldSatisfy` isRight)
      caseId <- maybe (fail "no case") (pure . (.id)) $ viaNonEmpty head detail.cases
      call tr (LLMLibrary.datasetCaseDeleteH other "refunds" caseId) >>= (`shouldBe` Just LLMLibrary.NotThere) . leftToMaybe
      call tr (LLMLibrary.datasetCaseDeleteH pid "refunds" caseId) >>= (`shouldSatisfy` isRight)
      -- deleteCase_keepsOtherNames: runs are compared by case name, so a twin must not inherit the deleted one's.
      map (.name) . take 1 . (.cases) <$> toBaseServantResponse tr (Api.apiDatasetGet pid "refunds") >>= (`shouldBe` ["Where is order 12? (0fe372)"])
      call tr (LLMLibrary.datasetDeleteH pid "refunds") >>= (`shouldSatisfy` isRight)
      -- datasetText_isBounded: an export reads every case at once, and only their number was limited.
      save "large" "Where is order 12?" "It ships Monday." >>= (`shouldSatisfy` isRight)
      dbExec tr [sql| INSERT INTO apis.llm_dataset_cases (dataset_id, input) SELECT id, n || repeat('x', 99000) FROM apis.llm_datasets, generate_series(1, 400) n WHERE project_id = ? AND name = 'large' |] (Only pid)
      save "large" "One too many" "" >>= (`shouldBe` Just LLMLibrary.DatasetFull) . leftToMaybe
      save "large" "Where is order 12?" (T.replicate 50_000 "x") >>= (`shouldBe` Just LLMLibrary.DatasetFull) . leftToMaybe
      save "large" "Where is order 12?" "It ships Friday." >>= (`shouldSatisfy` isRight)
      call tr (LLMLibrary.datasetDeleteH pid "large") >>= (`shouldSatisfy` isRight)
      toBaseServantResponse tr (Api.apiDatasetsList pid) >>= (`shouldBe` 0) . length

    it "judges an answer against the expected one, and says when it cannot" \tr -> do
      let refusal answer = snd <$> runAsBaseRecordingHTTP tr (catchError @ServerError (Api.apiAnswerJudge testPid (Wire.AnswerToJudge "Where is order 12?" answer "Gives a delivery date") $> 200) (\_ err -> pure err.errHTTPCode))
          judged p = snd <$> runAsBaseRecordingHTTP tr (deciding (pure . answeringAll p) $ Api.apiAnswerJudge testPid $ Wire.AnswerToJudge "Where is order 12?" "It ships Monday." "Gives a delivery date")
      traverse judged [0.95, 0.05, 0.5] `shouldReturn` [Wire.AnswerVerdict (Just True) 0.95, Wire.AnswerVerdict (Just False) 0.05, Wire.AnswerVerdict Nothing 0.5]
      refusal " " `shouldReturn` 400
      -- No decision model is configured in tests: an outage must not read as a failed answer.
      refusal "It ships Monday." `shouldReturn` 503

    it "versions prompts, serves the live one and counts each version's calls" \tr -> do
      pid <- createTestProject tr "LLM prompts"
      apiKey <- createTestAPIKey tr pid "prompts"
      now <- Telemetry.roundUTCToMicros <$> getCurrentTime
      setTestTime tr.trTestClock now
      let (from, to) = around' now
          save template note = call tr $ LLMLibrary.promptPostH pid $ LLMLibrary.PromptForm "support" template note
          live v = call tr $ LLMLibrary.promptLivePostH pid "support" $ LLMLibrary.LiveForm v
          fetch v = (\p -> (p.version, p.live, p.template, p.variables)) <$> toBaseServantResponse tr (Api.apiPromptGet pid "support" v)
          prompted n attrs = ingestSpanLinked tr apiKey "f1" ("c" <> show @Text (n :: Int)) Nothing "chat gpt-4o" ([("gen_ai.operation.name", "chat"), ("gen_ai.request.model", "gpt-4o"), ("gen_ai.usage.cost", "0.5")] <> attrs) now
      save "Help customers of {{company}}." Nothing >>= (`shouldSatisfy` isRight)
      save "Help {{ company }}, briefly." (Just "Shorter") >>= (`shouldSatisfy` isRight)
      -- A new version waits until someone makes it live.
      fetch Nothing `shouldReturn` (1, True, "Help customers of {{company}}.", ["company"])
      fetch (Just 2) `shouldReturn` (2, False, "Help {{ company }}, briefly.", ["company"])
      live 3 >>= (`shouldBe` Just LLMLibrary.NotThere) . leftToMaybe
      live 2 >>= (`shouldSatisfy` isRight)
      fetch Nothing `shouldReturn` (2, True, "Help {{ company }}, briefly.", ["company"])
      prompted 1 [("gen_ai.prompt.name", "support"), ("gen_ai.prompt.version", "1")]
      prompted 2 [("gen_ai.prompt.name", "support"), ("gen_ai.prompt.version", "2")]
      -- promptUse_langfuseGeneration_isCounted: Langfuse's SDK names the prompt, and the operation, its own way.
      ingestSpanLinked tr apiKey "f1" "c3" Nothing "answer" [("langfuse.observation.type", "generation"), ("langfuse.observation.model.name", "gpt-4o"), ("gen_ai.usage.cost", "0.5"), ("langfuse.observation.prompt.name", "support"), ("langfuse.observation.prompt.version", "2")] now
      prompted 4 [("gen_ai.prompt.name", "another"), ("gen_ai.prompt.version", "2")]
      -- promptUse_unpricedLogCall_v1: "v1" is version 1, and a call logged without a duration or cost still counts.
      ingestLogRecord tr apiKey ("INFO", PL.SEVERITY_NUMBER_INFO) "chat" [("gen_ai.operation.name", "chat"), ("gen_ai.prompt.name", "support"), ("gen_ai.prompt.version", "v1")] now
      ingestLogRecord tr apiKey ("INFO", PL.SEVERITY_NUMBER_INFO) "chat" [("gen_ai.operation.name", "chat"), ("gen_ai.prompt.name", "support"), ("gen_ai.prompt.version", "3")] now
      page@(LLMLibrary.PromptPage (PageCtx _ detail)) <- call tr $ LLMLibrary.promptGetH pid "support" from to Nothing
      fmap (\u -> (u.calls, u.cost, isJust u.latency)) detail.uses `shouldBe` fromList [("1", (2, Just 0.5, True)), ("2", (2, Just 0.5, True)), ("3", (1, Nothing, False))]
      -- The code to copy fills a variable written with spaces.
      renderT page `shouldContainAll` ["Shorter", "Live", "Make live", "$0.5", "gen_ai.prompt.version", "{{ company }}&quot;, company)"]
      call tr (LLMLibrary.promptDeleteH pid "support") >>= (`shouldSatisfy` isRight)
      toBaseServantResponse tr (Api.apiPromptsList pid) >>= (`shouldBe` 0) . length
      -- Created again, it continues the numbering, so the deleted versions' calls are not counted as its own.
      live 1 >>= (`shouldBe` Just LLMLibrary.NotThere) . leftToMaybe
      save "Start over." Nothing >>= (`shouldSatisfy` isRight)
      fetch Nothing `shouldReturn` (3, True, "Start over.", [])

    it "bills the assistant from the provider's reported usage, not an estimate" \tr -> do
      let provider = interpose @ELLM.LLM \_ -> \case
            ELLM.CallAgenticChat{} -> pure $ Right $ ELLM.Reply (Chat.Message Chat.Assistant "The pool is exhausted." Chat.defaultMessageData) (Just $ GenAI.Usage 1200 340 800 0)
            ELLM.CallLLM{} -> pure $ Left "Unexpected non-agent call"
            ELLM.EmbedDocuments{} -> pure $ Left "Unexpected embedding call"
            ELLM.Decide{} -> pure $ Left "Unexpected decision call"
      runTestBg frozenTime tr (provider $ AI.runAgenticChatWithHistory (AI.defaultAgenticConfig testPid) "Why is checkout slow?" "model" "key") >>= (`shouldSatisfy` isRight)
      dbQuery @_ @(Int64, Int64) tr [sql| SELECT input_tokens, output_tokens FROM projects.ai_usage WHERE project_id = ? |] (Only testPid) `shouldReturn` [(1200, 340)]

    it "observes Monoscope's own assistant: an agent run, its model calls in order, and its tools" \tr -> do
      telemetryProject <- createTestProject tr "self-telemetry"
      apiKey <- createTestAPIKey tr telemetryProject "self-telemetry"
      answer <- withOwnTelemetry tr apiKey \traced ->
        runTestBg frozenTime traced $ Bot.processAIQuery Nothing AI.ServiceAccess testPid "plot error trend over time" Nothing tr.trATCtx.config.openaiModel tr.trATCtx.config.openaiApiKey
      answer `shouldSatisfy` isRight
      spans <- telemetryDbQuery @_ @(Text, AE.Value) tr [sql| SELECT name, attributes->'gen_ai' FROM otel_logs_and_spans WHERE project_id = ? AND attributes->'gen_ai' IS NOT NULL ORDER BY start_time |] (Only telemetryProject)
      let ops = map (\(_, g) -> g ^? key "operation" . key "name" . _String) spans
          chats = [g | (_, g) <- spans, g ^? key "operation" . key "name" . _String == Just "chat"]
      take 1 ops `shouldBe` [Just "invoke_agent"]
      length chats `shouldSatisfy` (>= 2)
      Just "execute_tool" `shouldSatisfy` (`elem` ops)
      [n | (n, g) <- spans, g ^? key "agent" . key "name" . _String == Just "monoscope"] `shouldBe` ["invoke_agent monoscope"]
      -- Each call carries the conversation so far, opening with the system prompt.
      chats ^.. traverse . key "input" . key "messages" . values . key "role" . _String `shouldSatisfy` (\roles -> take 1 roles == ["system"] && "user" `elem` roles)
      chats ^.. traverse . key "output" . key "messages" . values . key "role" . _String `shouldSatisfy` all (== "assistant")
      -- The same run, read back through the pages a user would open.
      -- Through TimeFusion reads, which CI points at a real TimeFusion.
      (from, to) <- around' <$> getCurrentTime
      LLM.LLMPage _ (PageCtx _ (DeferredBody (LLM.ConversationsBody table))) <- call tr $ LLM.llmGetH telemetryProject Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing from to Nothing (Just "1") Nothing
      run <- maybe (fail "the assistant run is not listed as a conversation") pure $ viaNonEmpty head $ toList table.rows
      (run.agents, run.title, run.llmCalls >= 2, run.toolCalls >= 1) `shouldBe` (["monoscope"], Just "plot error trend over time", True, True)
      detail <- call tr $ LLM.conversationGetH telemetryProject run.key from to Nothing
      renderT detail `shouldContainAll` ["plot error trend over time", "System instructions", "Ask AI about this conversation", "Transcript", "Timeline", "Cost by model", "Tools", "Open trace", "showTrace="]
      [(chatId, chatTs)] <- telemetryDbQuery tr [sql| SELECT id::text, timestamp FROM otel_logs_and_spans WHERE project_id = ? AND attributes->'gen_ai'->'operation'->>'name' = 'chat' ORDER BY start_time LIMIT 1 |] (Only telemetryProject)
      chatUuid <- maybe (fail "span id is not a uuid") pure $ UUID.fromText chatId
      drawer <- call tr $ LogItem.expandAPIlogItemH telemetryProject chatUuid chatTs Nothing Nothing Nothing False
      renderT drawer `shouldContainAll` ["tab-genai", "Conversation", "plot error trend over time"]


-- | An explicit window around the ingested spans, which carry real timestamps.
-- | One message as instrumentations record it.
-- | One message per text.
saidAll :: Text -> [Text] -> Text
saidAll role texts = "[" <> T.intercalate "," (map (T.dropEnd 1 . T.drop 1 . said role) texts) <> "]"


said :: Text -> Text -> Text
said role text = "[{\"role\":\"" <> role <> "\",\"parts\":[{\"type\":\"text\",\"content\":\"" <> text <> "\"}]}]"


flag :: Evals.Evaluation -> (Text, Maybe Text)
flag e = (Evals.flagLabel e.giver e.score.name, e.score.reason)


results :: LLM.LLMBody -> [(Maybe Text, Evals.Verdict)]
results = \case LLM.EvalsBody t -> [(e.conversation, e.score.verdict) | r <- toList t.rows, e <- r.results, e.score.name `notElem` map LLM.ruleLabel universe]; _ -> []


around' :: UTCTime -> (Maybe Text, Maybe Text)
around' t = (Just $ toText $ iso8601Show $ addUTCTime (-3600) t, Just $ toText $ iso8601Show $ addUTCTime 3600 t)
