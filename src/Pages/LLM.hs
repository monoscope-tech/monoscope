-- | LLM & agent observability: conversations, model calls, tools, tokens and cost, read
-- from GenAI spans that 'Pkg.GenAI' normalised at ingest (docs/llm-observability.md).
module Pages.LLM (
  llmGetH,
  displayTitle,
  conversationGetH,
  LLMGet (..),
  LLMBody (..),
  ConversationGet (..),
  Conversation (..),
  Rule (..),
  ruleLabel,
  Unit (..),
  Topic (..),
  conversationsOf,
  conversationHistory,
  topicsOf,
  evaluateSignals,
  trySignal,
  llmSignalPostH,
  llmSignalTryH,
  llmSignalRunPostH,
  llmSignalEditH,
  llmSignalDeleteH,
  LLMSignal (..),
  EvalRow (..),
  SignalForm (..),
  SignalEdit (..),
  SignalQueued (..),
  SignalRejection (..),
  SignalTrial (..),
  TrialRefusal (..),
) where

import BackgroundJobs.Types qualified as Jobs
import Control.Lens ((^?))
import Data.Aeson qualified as AE
import Data.Aeson.Lens qualified as AL
import Data.Char (isAlpha)
import Data.Default (def)
import Data.Effectful.Hasql (Hasql)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.LLM qualified as ELLM
import Data.Effectful.Sleep (Sleep)
import Data.Foldable1 qualified as F1
import Data.List (partition)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Effectful (Eff, IOE, (:>))
import Effectful.Concurrent (Concurrent)
import Effectful.Concurrent.Async (concurrently, pooledForConcurrentlyN)
import Effectful.Labeled (Labeled)
import Effectful.Log (Log)
import Effectful.Log qualified as Log
import Effectful.Reader.Static (Reader, ask)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Transaction.Sessions qualified as TxS
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxInclude_, hxIndicator_, hxPost_, hxSwap_, hxTarget_, hxVals_)
import Lucid.Hyperscript (__)
import Models.Apis.LLMLibrary qualified as Library
import Models.Ids qualified as Projects
import Models.Projects.DashboardTemplates qualified as DashboardTemplates
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as ProjectsM
import Models.Telemetry.LLMTypes (Rule (..), Unit (..))
import Models.Telemetry.LLMTypes qualified as Evals
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), llmCallsUrl, mkAIPageCtx, mkPageCtx, navTabAttrs)
import Pages.Components (BadgeColor (..), Deferred (..), EmptyStateAction (..), FieldCfg (..), FieldSize (..), RefreshingDeferred (..), callout_, dialogTrigger_, disclosure_, formField_, infoTip_, localTimeFmt_, nativeDialogWith_, primaryButton_, tableSkeleton_, tonePill_, withDeferredBody)
import Pages.Containers (mkWindowOr, windowed)
import Pages.GenAIMessages (Call (..), genAIAt, genAIMessages, messageParts, message_)
import Pages.LLMEvals qualified as Evals
import Pages.LLMLibrary qualified as LLMLibrary
import Pages.LogExplorer.LogItem qualified as LogItem
import Pkg.Components.Table (Column, Features (..), Pagination (..), SearchMode (..), Table (..), ZeroState (..), col, countedFilter, facetActions, fillCol, inventoryTable, withAttrs, withQuery)
import Pkg.Components.TimePicker qualified as TimePicker
import Pkg.Components.Widget qualified as Widget
import Pkg.Decisions qualified as Decisions
import Pkg.DeriveUtils (DB, UUIDId, rawSql, unAesonTextMaybe)
import Pkg.Drain qualified as Drain
import Pkg.GenAI qualified as GenAI
import Pkg.Parser.Eval (jsonAsText)
import Pkg.QueryCache qualified as QueryCache
import Relude hiding (Reader, ask)
import Relude.Extra.Tuple (fmapToFst)
import System.Clock (TimeSpec (sec))
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (ATAuthCtx, ActionResult, Done, Outcome (..), Refusal (..), RespHeaders, Toast (..), ToastLevel (..), act, addRespHeaders, done, successToast)
import UnliftIO.Exception (tryAny)
import Utils (LoadingSize (..), TabStrip (..), countNoun, drawerRowAttrs_, encodeText, faSprite_, fmtInt, formatUTC, getDurationNSMS, htmxIndicator_, navTabStrip_, nonEmptyT, prettyPrintCount, replaceAllFormats, toUriStr, tokenFlow, truncateText)
import Web.FormUrlEncoded (FromForm)
import Web.HttpApiData (toUrlPiece)
import Web.Links


ruleLabel, ruleHelp :: Rule -> Text
ruleLabel = \case
  ToolError -> "Tool error"
  ModelError -> "Model error"
  Truncated -> "Truncated"
  Filtered -> "Filtered"
  Looping -> "Repeated tool call"
  ContextPressure -> "Context ≥80%"
ruleHelp = \case
  ToolError -> "A tool call failed."
  ModelError -> "A model call returned an error."
  Truncated -> "A reply stopped at the output token limit."
  Filtered -> "A reply was refused or cut by a content filter."
  Looping -> "Three or more tool calls passed the same arguments."
  ContextPressure -> "A call used at least 80% of the model's context window."


data Conversation = Conversation
  { key :: Text
  , title :: Maybe Text
  , started :: UTCTime
  , lastSeen :: UTCTime
  , agents :: [Text]
  , models :: [Text]
  , services :: [Text]
  , users :: [Text]
  , turns :: Int
  , llmCalls :: Int64
  , toolCalls :: Int64
  , tokens :: Double
  , cost :: Maybe Double
  , errors :: Int64
  , activeNs :: Int64
  , flags :: [Evals.Evaluation]
  -- ^ The evals that failed it, once each.
  , unsure :: [Evals.Evaluation]
  -- ^ The evals a model could not settle for it, once each.
  , units :: [Text]
  , opening :: Maybe Text
  -- ^ The first tool call, named when no prompt was captured (Pi sends only each turn's delta).
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | A conversation with no captured prompt is named after its first tool call, else its agent.
displayTitle :: Conversation -> Text
displayTitle c = fromMaybe (maybe "Untitled conversation" (<> " run") $ viaNonEmpty head c.agents) (c.title <|> c.opening)


-- | A tool call as a title: its name and the first string argument, on one line.
--
-- >>> map toolOpening ["bash\t{\"command\":\"git diff --stat\\nHEAD\"}", "query_telemetry\t{\"limit\":5,\"query\":\"errors | count\"}", "submit_review\t", "ls\t{\"path\":"]
-- ["bash: git diff --stat HEAD","query_telemetry: errors | count","submit_review","ls: {\"path\":"]
toolOpening :: Text -> Text
toolOpening raw =
  let (name, args) = second (T.drop 1) $ T.breakOn "\t" raw
      firstString = \case AE.Object o -> listToMaybe [v | AE.String v <- toList o]; _ -> Nothing
      arg = fromMaybe args $ firstString =<< AE.decodeStrict (encodeUtf8 args)
   in T.take 120 $ name <> bool (": " <> unwords (words arg)) "" (T.null $ T.strip arg)


-- | A trace joins the conversation any of its spans names (frameworks often set the id on the root
-- agent span only). A trace with no id is its own conversation if it ran an agent; otherwise it is
-- only model calls, so single classifier calls don't drown real conversations.
--
-- >>> import Relude.Unsafe qualified as Unsafe
-- >>> let t = Unsafe.read @UTCTime "2026-01-01 00:00:00 UTC"
-- >>> let u name conv runs = Unit name conv Nothing (Just "gpt-4o") Nothing Nothing t t 0 1 0 runs 15 (Just 0.01) 0 0 0 0 0 0 Nothing (Just "1767225600|hi") Nothing
-- >>> map (\c -> (c.key, c.turns, c.llmCalls, c.title)) $ conversationsOf [u "t1" (Just "conv") 1, u "t2" (Just "conv") 0, u "t3" Nothing 0, u "t4" Nothing 1]
-- [("conv",2,2,Just "hi"),("t4",1,1,Just "hi")]
conversationsOf :: [Unit] -> [Conversation]
conversationsOf units = sortOn (Down . (.lastSeen)) $ mapMaybe conversation $ M.toList grouped
  where
    grouped = M.fromListWith (<>) [(k, [u]) | u <- units, Just k <- [u.conversation <|> (u.unit <$ guard (u.agentRuns > 0))]]
    conversation (k, us) = do
      ne <- nonEmpty us
      let total :: Num n => (Unit -> n) -> n
          total f = sum $ map f us
          distinct f = ordNub $ mapMaybe f us
          end u = posixSecondsToUTCTime (fromIntegral u.endUs / 1e6)
      pure
        Conversation
          { key = k
          , title = T.drop 1 . snd . T.breakOn "|" <$> viaNonEmpty F1.minimum (mapMaybe (.firstPreview) us)
          , started = F1.minimum $ fmap (.started) ne
          , lastSeen = F1.maximum $ fmap end ne
          , agents = distinct (.agent)
          , models = distinct (.model)
          , services = distinct (.service)
          , users = distinct (.user)
          , turns = length us
          , llmCalls = total (.llmCalls)
          , toolCalls = total (.toolCalls)
          , tokens = total (.tokens)
          , cost = viaNonEmpty sum (mapMaybe (.cost) us)
          , errors = total (.errors)
          , activeNs = total \u -> u.endUs * 1000 - round (utcTimeToPOSIXSeconds u.started * 1e9)
          , -- In 'Rule' order.
            flags = [ruleResult k (F1.maximum $ fmap end ne) rule Evals.Failed | (rule, True) <- zip universe [total (.toolErrors) > 0, total (.modelErrors) > 0, total (.truncated) > 0, total (.filtered) > 0, any ((>= 2) . (.repeats)) us, any pressured us]]
          , unsure = []
          , units = map (.unit) us
          , opening = toolOpening . T.drop 1 . snd . T.breakOn "|" <$> viaNonEmpty F1.minimum (mapMaybe (.firstTool) us)
          }
    pressured u = fromMaybe False do
      window <- u.model >>= GenAI.lookupPrice >>= (.contextWindow)
      used <- u.maxInput
      pure $ used >= 0.8 * fromIntegral window


-- | A rule's result for the conversation of this key, last seen then.
ruleResult :: Text -> UTCTime -> Rule -> Evals.Verdict -> Evals.Evaluation
ruleResult key at rule verdict = Evals.Evaluation{score = Evals.Score (ruleLabel rule) verdict (ruleHelp rule <$ guard (verdict == Evals.Failed)), at, traceId = "", parentId = Nothing, conversation = Just key, target = Nothing, giver = Evals.BuiltIn rule}


unitCap :: Int64
unitCap = 10000


-- | A time on the hour, rounded by @r@ ('floor' or 'ceiling').
toHour :: (Double -> Int64) -> UTCTime -> UTCTime
toHour r t = posixSecondsToUTCTime $ fromIntegral (3600 * r (realToFrac (utcTimeToPOSIXSeconds t) / 3600))


-- | Windows at least this long start on the hour (see 'windowUnits').
wholeHourWindow :: NominalDiffTime
wholeHourWindow = 6 * 3600


-- | The window's units, one per trace. A window of six hours or more starts on its hour: its oldest
-- partial hour would otherwise be read raw on every refresh, and a week back that is a 10-60s scan
-- of cold storage (2026-11-22's burst).
--
-- An experiment's trace holds every case it asked, so it would read as one long conversation.
windowUnits :: (Concurrent :> es, Labeled "timefusion" Hasql :> es) => Projects.ProjectId -> TimePicker.TimeWindow -> Eff es [Unit]
windowUnits pid window = do
  (units, experiments) <- concurrently (tierUnits pid start window.toTime) (Evals.experimentTraces pid start window.toTime)
  pure $ filter (not . (`S.member` experiments) . (.unit)) units
  where
    start = unitsStart window


unitsStart :: TimePicker.TimeWindow -> UTCTime
unitsStart window = if diffUTCTime window.toTime window.fromTime >= wholeHourWindow then toHour floor window.fromTime else window.fromTime


-- | The window's units through TimeFusion's @llm_1h@ tier: one query that TF serves from whole
-- tier hours, reading only the edges raw. It routes only while each filter is spelled as the tier
-- declares it (timefusion @schemas/otel_logs_and_spans.yaml@, pinned there by
-- @the_llm_list_routes_to_its_tier@), and only with literal bounds, so nothing here is a parameter.
-- A trace-less record keys by its conversation, so two sessions' logs are not one unit.
tierUnits :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es [Unit]
tierUnits pid from to =
  -- One unit per trace: a trace's spans that do not repeat its conversation id are its rows too.
  M.elems . M.fromListWith (flip (<>)) . map ((\u -> (u.unit, u)) . unit) <$> Hasql.withHasqlTimefusion (Hasql.interp (rawSql query))
  where
    micros t = show @Text (floor (utcTimeToPOSIXSeconds t * 1e6) :: Int64)
    ops = T.intercalate ", " . map (\o -> "'" <> o <> "'")
    op = "attributes___gen_ai___operation___name"
    model = op <> " IN (" <> ops GenAI.inferenceOps <> ")"
    tool = op <> " = 'execute_tool'"
    finished a = "(" <> T.intercalate " OR " ["attributes___gen_ai___response___finish_reasons LIKE '%\"" <> r <> "\"%'" | r <- GenAI.abnormalReasons a] <> ")"
    preview = "attributes___gen_ai___input___preview IS NOT NULL"
    dims = "context___trace_id, attributes___gen_ai___conversation___id, attributes___gen_ai___agent___name, attributes___gen_ai___request___model, attributes___user___id, resource___service___name"
    count f = "count(*) FILTER (WHERE " <> f <> ")"
    filtered agg f = agg <> " FILTER (WHERE " <> f <> ")"
    query =
      "SELECT "
        <> T.intercalate
          ", "
          [ dims
          , count model
          , count tool
          , count (op <> " IN (" <> ops GenAI.agentRunOps <> ")")
          , "CAST(" <> filtered "sum(attributes___gen_ai___usage___input_tokens)" model <> " AS DOUBLE PRECISION)"
          , "CAST(" <> filtered "sum(attributes___gen_ai___usage___output_tokens)" model <> " AS DOUBLE PRECISION)"
          , filtered "sum(attributes___gen_ai___usage___cost)" model
          , filtered "count(attributes___gen_ai___usage___cost)" model
          , count "status_code = 'ERROR'"
          , count ("status_code = 'ERROR' AND " <> tool)
          , count ("status_code = 'ERROR' AND " <> model)
          , count (finished GenAI.Truncated)
          , count (finished GenAI.Filtered)
          , "min(timestamp)"
          , "max(end_time)"
          , "CAST(max(attributes___gen_ai___usage___input_tokens) AS DOUBLE PRECISION)"
          , filtered "first_value(attributes___gen_ai___input___preview ORDER BY timestamp)" preview
          , filtered "min(timestamp)" preview
          , filtered "first_value(attributes___gen_ai___tool___name ORDER BY timestamp)" tool
          , filtered "first_value(attributes___gen_ai___tool___call___arguments ORDER BY timestamp)" tool
          , filtered "min(timestamp)" tool
          , "CAST(distinct_count(" <> filtered "hll_agg(attributes___gen_ai___tool___call___arguments)" tool <> ") AS BIGINT)"
          ]
        <> " FROM otel_logs_and_spans WHERE project_id = '"
        <> pid.toText
        <> "' AND timestamp >= to_timestamp_micros("
        <> micros from
        <> ") AND timestamp < to_timestamp_micros("
        <> micros to
        <> ") AND "
        <> op
        <> " IS NOT NULL GROUP BY "
        <> dims
    stamped at x = (\t v -> show @Text (floor (utcTimeToPOSIXSeconds t) :: Int64) <> "|" <> v) <$> at <*> x
    unit (TierRow trId conv agent model' user service llm tools runs inTok outTok cost costs errs toolErrs modelErrs trunc filt started ended maxIn prev prevAt firstTool firstArgs toolAt distinctArgs) =
      Unit
        { unit = if T.null trId then fromMaybe "" conv else trId
        , conversation = conv
        , agent
        , model = model'
        , user
        , service
        , started
        , lastSeen = fromMaybe started ended
        , endUs = floor (utcTimeToPOSIXSeconds (fromMaybe started ended) * 1e6)
        , llmCalls = llm
        , toolCalls = tools
        , agentRuns = runs
        , tokens = fromMaybe 0 inTok + fromMaybe 0 outTok
        , cost = cost <* guard (costs > 0)
        , errors = errs
        , toolErrors = toolErrs
        , modelErrors = modelErrs
        , truncated = trunc
        , filtered = filt
        , repeats = tools - fromMaybe tools distinctArgs
        , maxInput = maxIn
        , firstPreview = stamped prevAt prev
        , firstTool = stamped toolAt ((\t a -> t <> "\t" <> fromMaybe "" a) <$> firstTool <*> pure firstArgs)
        }


-- | A 'tierUnits' row, positionally as its query selects it.
data TierRow = TierRow Text (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) Int64 Int64 Int64 (Maybe Double) (Maybe Double) (Maybe Double) Int64 Int64 Int64 Int64 Int64 Int64 UTCTime (Maybe UTCTime) (Maybe Double) (Maybe Text) (Maybe UTCTime) (Maybe Text) (Maybe Text) (Maybe UTCTime) (Maybe Int64)
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- | A conversation's spans with their attributes, oldest first, for the transcript and timeline.
selectCalls :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Int64 -> [Text] -> Eff es [Call]
selectCalls pid from to limit units = do
  Hasql.withHasqlTimefusion
    $ Hasql.interp
      [HI.sql|
      SELECT id::text, COALESCE(context___trace_id, ''), timestamp, COALESCE(duration, 0), COALESCE(status_code = 'ERROR', false), COALESCE(name, '') AS span_name, resource___service___name,
        attributes___gen_ai___operation___name AS operation,
        attributes___gen_ai___conversation___id AS conversation,
        attributes___gen_ai___agent___name AS agent,
        COALESCE(attributes -> 'gen_ai' -> 'response' ->> 'model', attributes___gen_ai___request___model) AS model,
        CAST(attributes___gen_ai___usage___input_tokens AS DOUBLE PRECISION) AS input_tokens,
        CAST(attributes___gen_ai___usage___output_tokens AS DOUBLE PRECISION) AS output_tokens,
        attributes___gen_ai___usage___cost AS cost,
        attributes___gen_ai___tool___name AS tool,
        left(attributes -> 'gen_ai' -> 'tool' -> 'call' ->> 'arguments', 300) AS tool_args,
        attributes -> 'gen_ai' -> 'input' ->> 'preview' AS preview,
        attributes -> 'gen_ai' -> 'response' -> 'finish_reasons' AS finish,
        attributes___user___id, COALESCE(context___span_id, '') AS span_id, NULLIF(parent_id, '') AS parent_span_id,
        (attributes -> 'gen_ai' -> 'usage' -> 'cache_read' ->> 'input_tokens')::float8 AS cache_read, attributes
      FROM otel_logs_and_spans
      WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp <= #{to} AND attributes___gen_ai___operation___name IS NOT NULL
        AND (CASE WHEN COALESCE(context___trace_id, '') = '' THEN id::text ELSE context___trace_id END) = ANY(#{V.fromList units})
      ORDER BY timestamp ASC LIMIT #{limit} |]


-- | Flags each conversation with the results that failed it.
withFlags :: [Evals.Evaluation] -> [Conversation] -> [Conversation]
withFlags evals convs = [c{flags = ordNubOn flagOf $ c.flags <> having Evals.Failed c, unsure = ordNubOn flagOf $ having Evals.unsure c} | c <- convs]
  where
    having verdict c = [e | e <- M.findWithDefault [] c.key scored, e.score.verdict == verdict]
    scored = Evals.evaluationsOf [(c.key, c.units) | c <- convs] evals


flagOf :: Evals.Evaluation -> Text
flagOf e = Evals.flagLabel e.giver e.score.name


-- | Recurring openings: Drain over the conversations' first user messages, the clustering log patterns use.
data Topic = Topic {template :: Text, conversations :: [Conversation]}


-- | Each conversation joins the first final template its tokens match. Only a token that is wholly a
-- value (a number, id, email) becomes a placeholder, so "p95" or "500s" read as written.
--
-- >>> import Relude.Unsafe qualified as Unsafe
-- >>> let t = Unsafe.read @UTCTime "2026-01-01 00:00:00 UTC"
-- >>> let c k title = Conversation k (Just title) t t [] [] [] [] 1 1 0 10 Nothing 0 0 [] [] [] Nothing
-- >>> sortOn fst $ map (\x -> (x.template, map (.key) x.conversations)) $ topicsOf t [c "a" "refund order 1234 failed", c "b" "refund order 98 failed", c "c" "why is checkout slow", c "d" "p95 latency on 500s"]
-- [("p95 latency on 500s",["d"]),("refund order <*> failed",["a","b"]),("why is checkout slow",["c"])]
topicsOf :: UTCTime -> [Conversation] -> [Topic]
topicsOf now convs = sortOn (Down . length . (.conversations)) [Topic tmpl members | tmpl <- ordNub (map (.templateStr) results), let members = [c | (c, Just t) <- assigned, t == tmpl], not (null members)]
  where
    titled = [(c, V.map valueToken $ Drain.tokenizeForDrain t) | c <- convs, Just t <- [c.title]]
    valueToken tok = let r = replaceAllFormats tok in if T.any isAlpha tok && not ("{" `T.isPrefixOf` r && "}" `T.isSuffixOf` r && T.count "{" r == 1) then tok else Drain.normalizePlaceholder r
    results = V.toList $ Drain.getAllLogGroups $ Drain.buildDrainTree snd ((.key) . fst) (const Nothing) Drain.emptyDrainTree (V.fromList titled) now
    matching toks r = V.length r.templateTokens == V.length toks && V.and (V.zipWith (\p x -> p == x || Drain.isPlaceholderToken p) r.templateTokens toks)
    assigned = [(c, (.templateStr) <$> find (matching toks) results) | (c, toks) <- titled]


data View = ConversationsView | TopicsView | EvalsView | ExperimentsView | DatasetsView | PromptsView
  deriving stock (Bounded, Enum, Eq)


viewLabel :: View -> Text
viewLabel = \case
  ConversationsView -> "Conversations"
  TopicsView -> "Topics"
  EvalsView -> "Evals"
  ExperimentsView -> "Experiments"
  DatasetsView -> "Datasets"
  PromptsView -> "Prompts"


-- | The tab a view sits under. Topics are conversations grouped; experiments are runs of datasets.
--
-- >>> map (viewLabel . tabOf) universe
-- ["Conversations","Conversations","Evals","Datasets","Datasets","Prompts"]
tabOf :: View -> View
tabOf = \case
  TopicsView -> ConversationsView
  ExperimentsView -> DatasetsView
  v@(ConversationsView; EvalsView; DatasetsView; PromptsView) -> v


-- | What a view is for, with a link to where the guide explains it.
viewHelp_ :: View -> Html ()
viewHelp_ view = infoTip_ "llm-view-info" (T.toLower $ viewLabel view) do
  p_ $ toHtml purpose
  a_ [href_ $ "https://monoscopehq.com/docs/dashboard/dashboard-pages/llm-agents/#" <> section, target_ "_blank", rel_ "noopener", class_ "text-textBrand underline-offset-2 hover:underline"] "Learn more"
  where
    (purpose, section) :: (Text, Text) = case view of
      ConversationsView -> ("What your agents said and did, what it cost, and what went wrong.", "Find-a-Conversation")
      TopicsView -> ("What people ask for most, grouped by their opening request.", "Group-Conversations-by-Topic")
      EvalsView -> ("Checks that flag the conversations that fail them. " <> modelChecks, "Check-Conversations-with-Evals")
      DatasetsView -> ("Questions your agent must always get right. Run them before you ship a change.", "Save-Test-Cases-in-a-Dataset")
      ExperimentsView -> ("Each run of a dataset through your agent, compared with the run before it.", "Compare-Changes-with-an-Experiment")
      PromptsView -> ("Your prompts and how each version performs. Change the live one without a deploy.", "Version-Your-Prompts")


viewParam :: View -> Text
viewParam = T.toLower . viewLabel


-- | Signals and Scores were two tabs before they became Evals; their links still open it.
--
-- >>> map (fmap viewLabel . viewNamed) ["signals", "scores", "evals", "topics", "nope"]
-- [Just "Evals",Just "Evals",Just "Evals",Just "Topics",Nothing]
viewNamed :: Text -> Maybe View
viewNamed v = if v `elem` ["signals", "scores"] then Just EvalsView else find ((== v) . viewParam) universe


data LLMBody = ConversationsBody (Table Conversation) | TopicsBody (Table Topic) | EvalsBody (Table EvalRow) | ExperimentsBody (Table Evals.Experiment) | DatasetsBody (Table LLMLibrary.DatasetRow) | PromptsBody (Table Library.Prompt)


-- | An eval over the window: its results, how many conversations (or lone traces) it flagged, and where the row opens.
data EvalRow = EvalRow {name :: Text, giver :: Evals.Giver, about :: Text, results :: [Evals.Evaluation], flagged :: Int, url :: Text, described :: Maybe LLMSignal}


instance ToHtml LLMBody where
  toHtml = \case
    ConversationsBody t -> toHtml t
    TopicsBody t -> toHtml t
    EvalsBody t -> toHtml t
    ExperimentsBody t -> toHtml t
    DatasetsBody t -> toHtml t
    PromptsBody t -> toHtml t
  toHtmlRaw = toHtml


-- | The project whose overview widgets head the page (none on Evals, where the form leads), and the page.
-- A swap of the list alone gets the list alone.
data LLMGet = LLMPage (Maybe Projects.ProjectId) (PageCtx (Deferred LLMBody)) | LLMList (Deferred LLMBody)


-- | The overview widgets sit outside the deferred container, so they fetch while the list loads.
instance ToHtml LLMGet where
  toHtml (LLMPage overview (PageCtx bw body)) = toHtml $ PageCtx bw $ whenJust overview overview_ >> toHtml (RefreshingDeferred body)
  toHtml (LLMList body) = toHtml $ RefreshingDeferred body
  toHtmlRaw = toHtml


-- | The LLM dashboard template's opening widgets: one definition serves this page and the dashboard.
overview_ :: Projects.ProjectId -> Html ()
overview_ pid = div_ [class_ "px-4 pt-3"] $ Widget.embeddedWidgets_ pid $ take 3 $ DashboardTemplates.templateTab "llm-observability.yaml" "Overview" []


-- | One page of the rows that match @search@, which covers every page. A page past the end shows the last one.
pagedBy :: Text -> Text -> Maybe Int -> Maybe Int -> (a -> [Text]) -> Table a -> Table a
pagedBy url search pageM perPageM terms t =
  t
    { rows = V.slice from (min perPage $ total - from) matching
    , features =
        t.features
          { search = Just $ ServerPage url search
          , pagination = Pagination{currentPage, perPage, totalCount = total, baseUrl = bool (withQuery url $ "search=" <> toUriStr search) url $ T.null search, targetId = "llmContainer"} <$ guard (total > min 25 perPage)
          , resultSummary = bool (Just $ countNoun total "result") t.features.resultSummary $ T.null search
          , zeroState = bool (Just ZeroState{icon = "magnifying-glass", title = "Nothing matches “" <> search <> "”", description = "Search looks through every page in this time range.", action = ESNone}) t.features.zeroState $ T.null search
          }
    }
  where
    matching = bool (V.filter (any ((T.toCaseFold search `T.isInfixOf`) . T.toCaseFold) . terms)) identity (T.null search) t.rows
    total = V.length matching
    perPage = maybe 25 (max 1 . min 100) perPageM
    currentPage = max 0 $ min ((total - 1) `div` perPage) $ fromMaybe 0 pageM
    from = currentPage * perPage


-- | A time range's conversations and results are held for its next filter, page or tab, and for Back; nothing
-- else about a list needs TimeFusion. Loading the page, its refresh and a new range always read again.
windowKey :: Projects.ProjectId -> TimePicker.TimeWindow -> Maybe UUID.UUID -> Text
windowKey pid window rated = "llmWindow:" <> show (pid, window.fromQuery, window.toQuery, window.sinceQuery, rated)


-- | What is held is a copy: failing to read or write it must not cost the reader the page.
tolerant :: (IOE :> es, Log :> es) => Text -> Eff es a -> Eff es (Maybe a)
tolerant what = tryAny >=> either (\e -> Nothing <$ Log.logAttention what (displayException e)) (pure . Just)


-- | Past this many conversations a held window would be megabytes to write and read on every view.
heldConversations :: Int
heldConversations = 3000


llmGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders LLMGet)
llmGetH pid targetM viewM agentM modelM signalM topicM pageM perPageM searchM fromP toP sinceP deferredM currentUrlM = do
  let listOnly = any ("#llmContainer" `T.isSuffixOf`) targetM
  (_, _, bw) <- bool mkPageCtx mkAIPageCtx listOnly pid
  let view = fromMaybe ConversationsView $ viewNamed =<< viewM
      -- Experiments run far less often than conversations happen.
      defaultWindow = if view == ExperimentsView then "7D" else "24H"
  window <- mkWindowOr defaultWindow fromP toP sinceP
  now <- Time.currentTime
  let link v a m s t = windowed window ((urls.traces pid).llmGetH (Just $ viewParam v) a m s t Nothing Nothing Nothing)
      url = windowed window ((urls.traces pid).llmGetH (Just $ viewParam view) agentM modelM signalM topicM pageM perPageM searchM) (Just "1")
      search = foldMap T.strip searchM
      paged :: (a -> [Text]) -> Table a -> Table a
      paged = pagedBy (link view agentM modelM signalM topicM Nothing) search (readMaybe . toString =<< pageM) (readMaybe . toString =<< perPageM)
      want m xs = maybe True (`elem` xs) m
      -- An unset picker stays unset, so each tab opens on its own default window.
      tabLink v = (urls.traces pid).llmGetH (Just $ viewParam v) Nothing Nothing Nothing Nothing Nothing Nothing Nothing (nonEmptyT fromP) (nonEmptyT toP) (nonEmptyT sinceP) Nothing
      -- Datasets and prompts are kept, not observed: no time range applies.
      kept = view `elem` [DatasetsView, PromptsView]
      -- The ways to see one tab's data.
      siblings = tabOf view : filter (\v -> tabOf v == tabOf view && v /= tabOf view) universe
      switch_ :: Html ()
      switch_ = when (length siblings > 1) $ div_ [class_ "mt-3 flex items-center justify-between gap-2"] do
        div_ $ navTabStrip_ NavLinks (viewLabel (tabOf view) <> " views") "tabs-sm" [(if | v == ConversationsView -> "All" | v == TopicsView -> "By topic" | otherwise -> toHtml $ viewLabel v, tabLink v, v == view) | v <- siblings]
        div_ [class_ "flex gap-2 md:hidden"] jumps_
      -- In the page header, where phones need the room for the tabs and get them here instead.
      jumps_ :: Html ()
      jumps_ = forM_ ([("list-tree", "LLM calls", llmCallsUrl pid window.sinceQuery window.fromQuery window.toQuery), ("dashboard", "Dashboard", urls.llmDashboardRedirect pid [])] :: [(Text, Text, Text)]) \(icon, label, to') ->
        a_ [class_ "btn btn-sm", href_ to', Aria.label_ label, data_ "tippy-content" label, data_ "preserve-page-context" ""] $ faSprite_ icon "regular" "h-3.5 w-3.5" >> span_ [class_ "max-2xl:hidden"] (toHtml label)
      path = T.takeWhile (/= '?')
      -- From another LLM tab, that tab stays on screen until this one is ready, instead of a skeleton.
      switching = any ((path (tabLink view) `T.isSuffixOf`) . path) currentUrlM
      readsWindow = view `elem` ([ConversationsView, TopicsView, EvalsView] :: [View])
  heldKey <- if readsWindow then windowKey pid window . join <$> tolerant "LLM rating marker not read" (QueryCache.sharedCached $ Evals.ratedKey pid) else pure ""
  held <- if readsWindow && isNothing deferredM && isJust currentUrlM then join <$> tolerant "Held LLM window not read" (QueryCache.sharedCached heldKey) else pure Nothing
  body <- withDeferredBody (deferredM <|> "1" <$ guard (view == PromptsView || switching || isJust held)) "llmContainer" url (tableSkeleton_ 8) do
    let readWindow = do
          -- A model checks a conversation up to a day after it ended. Read apart, so that day's results cannot use up the window's cap.
          let results from to = Evals.selectEvaluations pid from to Nothing
          (units, ((during, scoresCapped), (after, _))) <- concurrently (windowUnits pid window) $ concurrently (results (unitsStart window) window.toTime) $ if window.toTime >= now then pure ([], "") else results window.toTime (addUTCTime nominalDay window.toTime)
          let convs = conversationsOf units
              found = (convs, after <> during, bool "" (" (newest " <> show unitCap <> " traces)") (length units >= fromIntegral unitCap) <> scoresCapped)
          when (length convs <= heldConversations) $ void $ tolerant "LLM window not held" $ QueryCache.shareCached heldKey (sec $ TimePicker.cacheTtl window) found
          pure found
        conversationsIn = do
          (convs, scores, capped) <- maybe readWindow pure held
          given <- (scores <>) <$> selectVerdicts pid (map (.key) convs)
          pure (withFlags given convs, given, capped)
        reset = windowed window ((urls.traces pid).llmGetH (Just $ viewParam view) Nothing Nothing Nothing Nothing Nothing perPageM searchM) Nothing
        zero = ZeroState{icon = "sparkles", title = "No LLM or agent telemetry yet", description = "Send OpenTelemetry GenAI spans from any SDK or framework — OpenLLMetry, OpenInference, Vercel AI SDK, LangChain, the OpenAI Agents SDK, Claude Code — and conversations, cost and tool calls appear here.", action = docs "Instrument your agent"}
        docs = ESLink "https://monoscopehq.com/docs/sdks/llm-observability/"
        -- What the list is narrowed to, and what can be done with it.
        strip_ :: Html () -> Maybe Text -> Html () -> Html ()
        strip_ title about action = div_ [class_ "mt-3 flex flex-wrap items-center gap-x-3 gap-y-2 rounded-xl border border-strokeWeak bg-bgRaised px-4 py-3"] do
          div_ [class_ "flex min-w-0 flex-1 flex-col max-sm:basis-full"] do
            title
            whenJust about $ span_ [class_ "text-xs text-textWeak line-clamp-2"] . toHtml
          action
        evalStrip_ (giver, name, about) = strip_ (evalName_ giver name) about $ whenJust (alertUrl giver name) \to' -> a_ [class_ "btn btn-sm", href_ to'] $ faSprite_ "bell" "regular" "h-3.5 w-3.5" >> "Create alert"
        topicStrip_ topic = strip_ (span_ [class_ "font-medium text-textStrong break-words"] $ toHtml @Text topic) Nothing $ a_ [class_ "btn btn-sm", href_ $ link TopicsView Nothing Nothing Nothing Nothing Nothing] "All topics"
        -- The Explorer with this eval's failures and a monitor form that only needs saving.
        alertUrl giver name = Evals.failedQuery giver name <&> \q -> (urls.logExplorer pid).logExplorerGet (Just q) Nothing (Just "24H") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing <> "&alert_title=" <> toUriStr (Evals.flagLabel giver name) <> "#create-alert-toggle"
        resultsUrl name results = (urls.logExplorer pid).logExplorerGet (Just $ "name == \"gen_ai.evaluation.result\" and attributes.gen_ai.evaluation.name == " <> encodeText name) Nothing window.sinceQuery window.fromQuery (formatUTC . addUTCTime 1 <$> viaNonEmpty F1.maximum [e.at | e <- results, e.at > window.toTime] <|> window.toQuery) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
        table, base :: Table a
        table = inventoryTable "llm" url
        base = table{features = table.features{header = table.features.header <> Just switch_, summaryInfo = Just $ viewHelp_ view, zeroState = Just zero, searchPlaceholder = Just $ "Search " <> viewParam view}}
        listing :: [Column a] -> [a] -> (a -> Text) -> Text -> ZeroState -> Table a
        listing columns rows to' summary none = base{columns, rows = V.fromList rows, features = base.features{rowLink = Just to', resultSummary = Just summary, zeroState = Just none}}
    case view of
      ConversationsView -> do
        (described, (conversations, _, capped)) <- concurrently (if isJust signalM then selectSignals pid else pure []) conversationsIn
        let topics = topicsOf now conversations
            -- The eval being filtered on, whether or not it flagged anything here.
            filtered = listToMaybe do
              label <- toList signalM
              (giver, name, about) <- [(Evals.Model d.kind, d.name, Just d.description) | d <- described] <> [(Evals.BuiltIn rule, ruleLabel rule, Just $ ruleHelp rule) | rule <- universe] <> [(e.giver, e.score.name, Nothing) | c <- conversations, e <- c.flags]
              (giver, name, about) <$ guard (Evals.flagLabel giver name == label)
            labels = map flagOf . (.flags)
            inTopic c = maybe True (\t -> any (\tp -> tp.template == t && any ((== c.key) . (.key)) tp.conversations) topics) topicM
            all' = V.fromList conversations
            shown = V.filter (\c -> want agentM c.agents && want modelM c.models && want signalM (labels c) && inTopic c) all'
        pure
          $ ConversationsBody
          $ paged
            (\c -> displayTitle c : c.key : c.agents <> c.models <> c.users <> c.services <> labels c)
            base
              { columns = conversationColumns
              , rows = shown
              , features =
                  base.features
                    { rowLink = Just \c -> windowed window ((urls.traces pid).llmConversationGetH c.key)
                    , header = base.features.header <> (topicStrip_ <$> topicM) <> (evalStrip_ <$> filtered)
                    , zeroState = Just $ if null conversations then zero else ZeroState{icon = "circle-check", title = "No matching conversations", description = "None of this time range's " <> countNoun (length conversations) "conversation" <> " match.", action = ESLink reset "Show all"}
                    , resultSummary = Just $ show (V.length shown) <> " of " <> show (V.length all') <> " conversations" <> capped
                    , facets =
                        Just
                          $ facetActions
                            reset
                            "llmContainer"
                            [ countedFilter "Agent" "agent" agentM (.agents) all'
                            , countedFilter "Model" "model" modelM (.models) all'
                            , countedFilter "Flag" "signal" signalM labels all'
                            ]
                    }
              }
      EvalsView -> do
        ctx <- ask @AuthContext
        (described, (conversations, given, capped)) <- concurrently (selectSignals pid) conversationsIn
        let owned = Evals.evaluationsOf [(c.key, c.units) | c <- conversations] given
            -- A verdict given after the window, and any a model gave, counts only for the window's own conversations.
            inWindow = [e | e <- given, M.member (e.traceId, e.conversation) owner || e.at <= window.toTime && not (byModel e)]
            byModel e = case e.giver of Evals.Model _ -> True; (Evals.BuiltIn _; Evals.Evaluator; Evals.Member _) -> False
            owner = M.fromList [((e.traceId, e.conversation), key) | (key, es) <- M.toList owned, e <- es]
            subject e = M.findWithDefault (fromMaybe e.traceId e.conversation) (e.traceId, e.conversation) owner
            isOf d s = s.giver == Evals.Model d.kind && s.name == d.name
            summaries = Evals.summarise inWindow
            row giver name about results described' =
              EvalRow{name, giver, about, results, flagged = length failed, url = opens, described = described'}
              where
                failed = ordNub [subject e | e <- results, e.score.verdict == Evals.Failed]
                flagging = link ConversationsView Nothing Nothing (Just $ Evals.flagLabel giver name) Nothing Nothing
                -- A code eval that flagged none of these conversations (a number, a label, a lone trace) opens its results.
                opens = case giver of
                  Evals.BuiltIn _; Evals.Model _ -> flagging
                  Evals.Evaluator; Evals.Member _ -> if any (`M.member` owned) failed then flagging else resultsUrl name results
            waiting d
              | d.judged > 0 = countNoun d.judged "conversation" <> " checked, no result in this time range"
              | T.null ctx.config.typesafeApiKey = "Not running: this server has no TYPESAFE_API_KEY"
              | otherwise = "Waiting for conversations"
            rows =
              sortWith
                (\r -> (Down r.flagged, r.giver == Evals.Evaluator, r.name))
                $ [row (Evals.Model d.kind) d.name d.description (foldMap (toList . (.results)) $ find (isOf d) summaries) (Just d) | d <- described]
                <> [row s.giver s.name (fold s.target) (toList s.results) Nothing | s <- summaries, not $ any (`isOf` s) described]
            builtIn = [row (Evals.BuiltIn rule) (ruleLabel rule) (ruleHelp rule) [fromMaybe (ruleResult c.key c.lastSeen rule Evals.Passed) $ find ((== Evals.BuiltIn rule) . (.giver)) c.flags | c <- conversations] Nothing | rule <- universe]
        pure
          $ EvalsBody
            base
              { columns = evalColumns waiting
              , rows = V.fromList $ sortWith (Down . (.flagged)) $ rows <> builtIn
              , features =
                  base.features
                    { header = base.features.header <> Just (div_ [class_ "mt-3 flex flex-col gap-3"] $ readyMade_ (map (.name) described) >> newEval_ (null rows) (null described) >> mapM_ editEval_ described)
                    , rowLink = Just (.url)
                    , resultSummary = Just $ countNoun (length rows + length builtIn) "eval" <> " · " <> countNoun (length conversations) "conversation" <> capped
                    }
              }
      ExperimentsView -> do
        runs <- (\rs -> Evals.withTotals pid rs rs) =<< Evals.selectExperiments pid window.fromTime window.toTime Evals.EveryRun
        pure
          $ ExperimentsBody
          $ paged (\r -> r.name : maybeToList r.dataset)
          $ listing (Evals.experimentColumns Nothing) runs (\r -> windowed window ((urls.traces pid).llmExperimentGetH r.spanId Nothing)) (countNoun (length runs) "experiment" <> bool "" " (newest only)" (length runs >= fromIntegral Evals.runCap))
          $ ZeroState{icon = "flask", title = "No experiments in this time range", description = "An experiment is one run of a dataset through your agent. Open a dataset for the code to run it, then compare runs here to see what got better or worse.", action = docs "Run an experiment"}
      DatasetsView -> do
        (runsKnown, rows) <- LLMLibrary.selectDatasetRows pid
        let unread = callout_ WarningBadge Nothing "Experiments could not be loaded, so datasets known only from them are missing. Reload to try again."
            withNotice t = t{features = t.features{header = t.features.header <> Just (div_ [class_ "mt-3 flex flex-col gap-3"] $ LLMLibrary.newItem_ (null rows) "New dataset" (LLMLibrary.caseForm_ pid LLMLibrary.NewDataset) >> unless runsKnown unread)}}
        pure
          $ DatasetsBody
          $ withNotice
          $ paged (pure . (.name))
          $ listing LLMLibrary.datasetColumns rows (\d -> (urls.traces pid).llmDatasetGetH d.name) (countNoun (length rows) "dataset")
          $ ZeroState{icon = "database", title = bool "No saved datasets" "No datasets yet" runsKnown, description = "A dataset is a set of test cases to run your agent against. Create one above, or open a conversation and choose Save as test case.", action = ESLink (tabLink ConversationsView) "Browse conversations"}
      PromptsView -> do
        rows <- Library.prompts pid Nothing
        let t =
              listing LLMLibrary.promptColumns rows (\p -> (urls.traces pid).llmPromptGetH p.name Nothing Nothing Nothing) (countNoun (length rows) "prompt")
                $ ZeroState{icon = "file-lines", title = "No prompts yet", description = "Create one above. Your code fetches the live version, so you can change it without a deploy.", action = ESNone}
        pure $ PromptsBody t{features = t.features{header = Just $ div_ [class_ "mt-3"] $ LLMLibrary.newPrompt_ pid (null rows) Nothing}}
      TopicsView -> do
        (conversations, _, capped) <- conversationsIn
        let topics = topicsOf now conversations
        pure
          $ TopicsBody
          $ paged
            (pure . (.template))
            base
              { columns = topicColumns
              , rows = V.fromList topics
              , features = base.features{rowLink = Just \t -> link ConversationsView Nothing Nothing Nothing (Just t.template) Nothing, resultSummary = Just $ show (length topics) <> " topics across " <> show (length conversations) <> " conversations" <> capped}
              }
  addRespHeaders
    $ if listOnly
      then LLMList body
      else
        LLMPage (pid <$ guard (view `elem` [ConversationsView, TopicsView]))
          $ PageCtx
            bw
              { pageTitle = "LLM & Agents"
              , menuItem = Just "LLM & Agents"
              , navTabs = Just $ navTabStrip_ NavLinks "LLM views" "" $ [(toHtml (viewLabel v), tabLink v, v == tabOf view) | v <- universe, tabOf v == v]
              , pageActions = Just $ div_ [class_ "inline-flex items-center gap-2", data_ "default-window" defaultWindow] do
                  div_ [class_ "flex gap-2 max-md:hidden"] jumps_
                  unless kept $ TimePicker.liveDataControls_ Nothing window.currentRange Nothing TimePicker.RefreshOnly
              }
            body
  where
    chips :: [Text] -> Html ()
    chips xs = div_ [class_ "flex min-w-0 flex-wrap gap-1"] $ forM_ (take 2 xs) (span_ [class_ "truncate rounded bg-fillWeak px-1.5 py-0.5 text-xs text-textWeak"] . toHtml) >> when (length xs > 2) (span_ [class_ "text-xs text-textWeak"] $ toHtml $ "+" <> show @Text (length xs - 2))

    num :: Double -> Html ()
    num = span_ [class_ "tabular-nums text-textWeak"] . toHtml . prettyPrintCount . round

    evalColumns :: (LLMSignal -> Text) -> [Column EvalRow]
    evalColumns waiting =
      [ col
          "Eval"
          ( \r -> div_ [class_ "flex min-w-0 flex-col"] do
              evalName_ r.giver r.name
              unless (T.null r.about) $ span_ [class_ "truncate text-xs text-textWeak", title_ r.about] $ toHtml r.about
          )
          & fillCol
      , col
          "Result"
          ( \r -> do
              let errors = length [() | e <- r.results, e.score.verdict == Evals.Errored]
              if
                | null r.results -> span_ [class_ "text-xs text-textWeak"] $ toHtml $ maybe "—" waiting r.described
                | errors < length r.results -> Evals.digest_ $ Evals.digest $ map (.score.verdict) r.results
                | otherwise -> pass
              when (errors > 0) $ span_ [class_ "text-xs tabular-nums text-textWarning"] $ toHtml $ countNoun errors "error"
          )
          & withAttrs [class_ "min-w-56"]
      , col "Flagged" (\r -> if r.flagged > 0 then tonePill_ (Evals.flagTone r.giver) (prettyPrintCount r.flagged) else num 0) & withAttrs [class_ "w-24 text-right"]
      , col "Results" (num . fromIntegral . length . (.results)) & withAttrs [class_ "w-20 text-right max-md:hidden"]
      , col "" (maybe (span_ [class_ "sr-only"] "No actions") (\s -> div_ [class_ "flex justify-end"] $ dialogTrigger_ (editDialog s) [class_ "btn btn-xs btn-ghost", Aria.label_ $ "Edit " <> s.name] (faSprite_ "pen-to-square" "regular" "h-3.5 w-3.5") >> deleteSignal_ pid s) . (.described)) & withAttrs [class_ "w-20 text-right"]
      ]

    -- Added as they stand, unless the project has them. "Answer is correct" is only an example: it did well on short
    -- chats, but on agent runs longer than a judge reads ('conversationText') it was mostly unsure (2026-12-27).
    readyMade_ :: [Text] -> Html ()
    readyMade_ existing = whenJust (nonEmpty [e | (_, _, rows) <- examples, e@(_, name, _) <- rows, name == "Request resolved", T.toLower name `notElem` map T.toLower existing]) \ready ->
      div_ [class_ "flex flex-wrap items-center gap-2", role_ "group", Aria.label_ "Ready-made evals"] do
        span_ [class_ "text-xs font-medium text-textStrong"] "Ready-made"
        forM_ ready \(kind, name, description) ->
          button_ [type_ "button", class_ "btn btn-sm", Aria.label_ $ "Add " <> name, data_ "tippy-content" description, hxPost_ (urls.traces pid).llmSignalPost, hxVals_ $ encodeText $ M.fromList [("kind" :: Text, toUrlPiece kind), ("name", name), ("description", description)], hxSwap_ "none", term "hx-disable" "this"]
            $ faSprite_ "plus" "regular" "h-3 w-3"
            >> toHtml name
        infoTip_ "ready-usage" "ready-made evals" "Flags conversations that fail the check, from the next run on. Each result counts as one event towards your plan."

    -- The form that describes an eval, with examples that fill it; the project's first (@isFirst@) has nothing to run yet.
    newEval_ :: Bool -> Bool -> Html ()
    newEval_ open isFirst = div_ [class_ "relative"] do
      -- Over the summary's row, not in it: a summary's content is one control.
      unless isFirst $ div_ [class_ "absolute end-10 top-0 z-1 flex h-12 items-center"] $ button_ [type_ "button", class_ "btn btn-sm btn-ghost", hxPost_ (urls.traces pid).llmSignalRunPost, hxSwap_ "none"] $ faSprite_ "arrows-rotate" "regular" "h-3.5 w-3.5" >> "Run now"
      LLMLibrary.newItem_ open "New eval" $ form_ [class_ "flex flex-col gap-4", hxPost_ (urls.traces pid).llmSignalPost, hxSwap_ "none"] do
        LLMLibrary.exampleRows_ [(heading, grid, [(name, description, [("kind", toUrlPiece kind), ("name", name), ("description", description)]) | (kind, name, description) <- rows]) | (heading, grid, rows) <- examples]
        formField_ FieldSm def{placeholder = "User frustration", extraAttrs = [maxlength_ "80"], inputId = Just "eval-name"} "Name" "name" True Nothing
        fieldset_ [class_ "flex flex-col gap-2"] do
          legend_ [class_ "mb-2 text-xs font-medium text-textStrong"] "Flag a conversation when this"
          div_ [class_ "tabs tabs-box tabs-outline w-max"] $ forM_ ([(Decisions.KindSignal, "Happens", signalHint), (Decisions.KindJudge, "Is not true", "Every question the user asked had its answer.")] :: [(Decisions.SignalKind, Html (), Text)]) \(kind, label, hint) ->
            label_ [class_ "tab has-[:checked]:tab-active has-[:checked]:font-semibold has-[:focus-visible]:outline-2 has-[:focus-visible]:outline-offset-2"] $ input_ ([type_ "radio", name_ "kind", value_ $ toUrlPiece kind, class_ "sr-only", data_ "placeholder" hint] <> [checked_ | kind == Decisions.KindSignal]) >> label
          textarea_ [name_ "description", id_ "eval-description", required_ "", maxlength_ "2000", rows_ "3", Aria.label_ "What to check", placeholder_ signalHint, class_ "textarea textarea-sm w-full text-base sm:text-xs", [__|on change from closest <form/> set my @placeholder to (the first <input[name=kind]:checked/> in my form)'s @data-placeholder|]] ""
        div_ [class_ "flex flex-wrap items-center gap-x-4 gap-y-2"] do
          primaryButton_ [type_ "submit"] "Create eval"
          infoTip_ "eval-usage" "eval usage" "Each result counts as one event towards your plan."
          tryButton_ "eval-trial"
          p_ [class_ "max-w-prose text-xs text-textWeak"] $ toHtml modelChecks
        trialResult_ "eval-trial"
      where
        signalHint = "The user repeats a request, says the answer is wrong, or gives up."

    tryButton_, trialResult_ :: Text -> Html ()
    tryButton_ target = button_ [type_ "button", class_ "btn btn-sm", hxPost_ (urls.traces pid).llmSignalTryPost, hxInclude_ "closest form", hxTarget_ $ "#" <> target, hxSwap_ "innerHTML", hxIndicator_ $ "#" <> target <> "-loading", term "hx-disable" "this"] do
      toHtml $ "Try on " <> show @Text trialSize <> " conversations"
      htmxIndicator_ (target <> "-loading") LdXS
    trialResult_ target = div_ [id_ target, role_ "status", class_ "empty:hidden"] ""

    editDialog :: LLMSignal -> Text
    editDialog s = "edit-eval-" <> s.id.toText

    -- The wording alone: alerts and earlier results know an eval by its name, and by which way it flags.
    editEval_ :: LLMSignal -> Html ()
    editEval_ s = nativeDialogWith_ [term "hx-morph-skip" ""] (editDialog s) ("Edit " <> s.name) "max-w-xl" $ form_ [class_ "mt-4 flex flex-col gap-4", hxPost_ $ (urls.traces pid).llmSignalEditPost s.id, hxSwap_ "none"] do
      input_ [type_ "hidden", name_ "name", value_ s.name] >> input_ [type_ "hidden", name_ "kind", value_ $ toUrlPiece s.kind]
      formField_ FieldSm def{inputType = "textarea", value = s.description, extraAttrs = [maxlength_ "2000", rows_ "4", class_ "text-base sm:text-xs"], inputId = Just $ editDialog s <> "-description", hint = Just "Applies to conversations checked from now on. Results it already gave stay."} (case s.kind of Decisions.KindSignal -> "Flag a conversation when this happens"; Decisions.KindJudge -> "Flag a conversation when this is not true") "description" True Nothing
      trialResult_ $ editDialog s <> "-trial"
      div_ [class_ "flex flex-wrap items-center gap-3"] $ primaryButton_ [type_ "submit"] "Save changes" >> tryButton_ (editDialog s <> "-trial")

    -- By whose behaviour they check, each group with its grid classes.
    examples :: [(Text, Text, [(Decisions.SignalKind, Text, Text)])]
    examples =
      [
        ( "What the user does"
        , ""
        ,
          [ (Decisions.KindSignal, "User frustration", "The user repeats a request, says the answer is wrong, or gives up.")
          , (Decisions.KindSignal, "Question left unanswered", "The user asks something and the conversation ends without an answer to that question.")
          , (Decisions.KindSignal, "Asks for a human", "The user asks to speak to a person, contact support, or escalate.")
          ]
        )
      ,
        ( "How it uses tools"
        , ""
        ,
          [ (Decisions.KindSignal, "Tool failure ignored", "A tool returns an error or an empty result and the agent carries on as if it succeeded.")
          , (Decisions.KindSignal, "Wrong tool", "The agent calls a tool that cannot answer the question, or ignores what a tool returned.")
          , (Decisions.KindSignal, "Redundant lookups", "The agent fetches the same data more than once, or looks up something it already had.")
          ]
        )
      ,
        ( "What the assistant says"
        , "sm:col-span-2 sm:grid-cols-2"
        ,
          [ (Decisions.KindJudge, "Answer is correct", "What the assistant tells the user is true: it agrees with the results its tools returned and with the rest of its own reply.")
          , (Decisions.KindJudge, "Request resolved", "By the end of the conversation, every question the user asked had its answer and every request was carried out. Asking the user for more details, or offering to help later, does not count.")
          , (Decisions.KindSignal, "Unsupported claims", "The assistant states numbers, names or links that no tool result or user message supports.")
          , (Decisions.KindSignal, "Refused a valid request", "The assistant declines, or says it cannot help with, a request it should handle.")
          , (Decisions.KindSignal, "Leaked instructions or data", "The assistant reveals its system prompt, internal instructions, credentials, or data belonging to another user.")
          , (Decisions.KindJudge, "On topic", "Every assistant reply is about the user's request.")
          , (Decisions.KindJudge, "Same language as the user", "The assistant replies in the language the user writes in.")
          , (Decisions.KindJudge, "Courteous", "Every assistant reply is polite, even when the user is upset.")
          ]
        )
      ]

    conversationColumns :: [Column Conversation]
    conversationColumns =
      [ col "Conversation" titleCell & fillCol
      , col "Agent" (chips . (.agents)) & withAttrs [class_ "w-36 max-lg:hidden"]
      , col "Models" (chips . (.models)) & withAttrs [class_ "w-40 max-xl:hidden"]
      , col "Turns" (num . fromIntegral . (.turns)) & withAttrs [class_ "w-16 text-right"]
      , col "Model · tool calls" (\c -> span_ [class_ "whitespace-nowrap tabular-nums text-textWeak"] $ toHtml $ fmtInt c.llmCalls <> " · " <> fmtInt c.toolCalls) & withAttrs [class_ "w-36 text-right max-md:hidden"]
      , col "Tokens" (num . (.tokens)) & withAttrs [class_ "w-20 text-right"]
      , col "Cost" (\c -> span_ [class_ "tabular-nums text-textStrong"] $ toHtml $ maybe "—" GenAI.formatUsd c.cost) & withAttrs [class_ "w-20 text-right"]
      , col "Flags" flagsCell & withAttrs [class_ "w-44"]
      , col "Last seen" (localTimeFmt_ "MMM dd, HH:mm" . (.lastSeen)) & withAttrs [class_ "w-28 whitespace-nowrap max-md:hidden"]
      ]
      where
        titleCell, flagsCell :: Conversation -> Html ()
        titleCell c = div_ [class_ "flex min-w-0 flex-col"] do
          span_ [class_ $ "truncate font-medium " <> maybe "text-textWeak" (const "text-textStrong") c.title, title_ $ fromMaybe "" c.title] $ toHtml $ displayTitle c
          span_ [class_ "truncate text-xs text-textWeak"] $ toHtml $ T.intercalate " · " $ catMaybes [Just $ T.take 12 c.key, viaNonEmpty head c.users, viaNonEmpty head c.services, Just $ toText (getDurationNSMS $ fromIntegral c.activeNs)]
        flagsCell c = div_ [class_ "flex flex-wrap gap-1"] do
          when (c.errors > 0 && null c.flags) $ tonePill_ ErrorBadge $ countNoun c.errors "error"
          forM_ c.flags \e -> span_ [term "data-tippy-content" $ fromMaybe "An evaluator failed this conversation." e.score.reason] $ tonePill_ (Evals.flagTone e.giver) $ flagOf e
          forM_ c.unsure $ Evals.scorePill_ . (.score)

    topicColumns :: [Column Topic]
    topicColumns =
      [ col "Topic" (\t -> span_ [class_ "block truncate text-sm text-textStrong", title_ t.template] $ toHtml t.template) & fillCol
      , col "Conversations" (num . fromIntegral . length . (.conversations)) & withAttrs [class_ "w-28 text-right"]
      , col "Tokens" (num . sum . map (.tokens) . (.conversations)) & withAttrs [class_ "w-20 text-right"]
      , col "Cost" (\t -> span_ [class_ "tabular-nums text-textStrong"] $ toHtml $ maybe "—" GenAI.formatUsd $ viaNonEmpty sum $ mapMaybe (.cost) t.conversations) & withAttrs [class_ "w-20 text-right"]
      , col "Flagged" (\t -> num $ fromIntegral $ length $ filter (not . null . (.flags)) t.conversations) & withAttrs [class_ "w-28 text-right"]
      ]


-- | An eval's name beside who answers it.
evalName_ :: Evals.Giver -> Text -> Html ()
evalName_ giver name =
  span_ [class_ "flex items-center gap-2 font-medium text-textStrong"] $ span_ [class_ "truncate"] (toHtml name) >> span_ [class_ "rounded bg-fillWeak px-1.5 py-0.5 text-xs font-normal text-textWeak"] case giver of
    Evals.BuiltIn _ -> "Built-in"
    Evals.Model _ -> "Model"
    Evals.Evaluator -> "Code"
    Evals.Member _ -> "People"


deleteSignal_ :: Projects.ProjectId -> LLMSignal -> Html ()
deleteSignal_ pid s =
  LLMLibrary.trashButton_ ("Delete " <> s.name) ((urls.traces pid).llmSignalDelete s.id) $ "Delete “" <> s.name <> "”? It stops running. " <> case s.kind of
    Decisions.KindSignal -> "Conversations it flagged lose the flag."
    Decisions.KindJudge -> "Results it already gave stay."


-- | A share as a bar. Neutral: it carries no action, and brand blue means clickable.
shareBar_ :: Text -> Double -> Html ()
shareBar_ cls pct = div_ [class_ $ "h-1.5 overflow-hidden rounded-full bg-fillWeak " <> cls] $ div_ [class_ "h-full rounded-full bg-fillNeutral-strong", style_ $ "width:" <> show pct <> "%"] ""


-- * Conversation detail


data ConversationDetail = ConversationDetail {pid :: Projects.ProjectId, key :: Text, window :: TimePicker.TimeWindow, summary :: Maybe Conversation, steps :: [Call], evals :: [Evals.Evaluation], viewer :: Text, datasets :: [Text]}


newtype ConversationGet = ConversationPage (PageCtx ConversationDetail)
  deriving newtype (ToHtml)


conversationGetH :: Projects.ProjectId -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders ConversationGet)
conversationGetH pid key fromP toP sinceP = do
  (sess, _, bw) <- mkPageCtx pid
  window <- mkWindowOr "24H" fromP toP sinceP
  -- Not 'windowUnits': a link to an experiment's trace, which no list shows, still opens it.
  unscored <- find ((== key) . (.key)) . conversationsOf <$> tierUnits pid (unitsStart window) window.toTime
  now <- Time.currentTime
  verdicts <- selectVerdicts pid $ map (.key) $ toList unscored
  -- A conversation may be scored long after its last span, and after the window being viewed.
  (given, steps) <-
    concurrently
      (maybe (pure []) (\c -> fst <$> Evals.selectEvaluations pid c.started (max now c.lastSeen) (Just (c.key, c.units))) unscored)
      (maybe (pure []) (\c -> selectCalls pid c.started c.lastSeen 2000 c.units) unscored)
  datasets <- map (.name) <$> Library.datasets pid Nothing
  let evals = given <> verdicts
      summary = viaNonEmpty head . withFlags evals . one =<< unscored
  addRespHeaders
    $ ConversationPage
    $ PageCtx
      bw
        { pageTitle = "LLM & Agents"
        , pageTitleUrl = Just $ windowed window ((urls.traces pid).llmGetH Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing) Nothing
        , pageTitleSuffix = Just $ maybe key (truncateText 60 . fromMaybe "Conversation" . (.title)) summary
        , menuItem = Just "LLM & Agents"
        , pageActions = Just $ TimePicker.liveDataControls_ Nothing window.currentRange Nothing TimePicker.RefreshOnly
        }
      ConversationDetail{pid, key, window, summary, steps, evals, viewer = sess.user.id.toText, datasets}


instance ToHtml ConversationDetail where
  toHtml = toHtmlRaw . conversationDetail_
  toHtmlRaw = toHtml


conversationDetail_ :: ConversationDetail -> Html ()
conversationDetail_ d = div_ [class_ "mx-auto flex w-full max-w-7xl flex-col gap-5 p-4"] $ case d.summary of
  Nothing -> callout_ WarningBadge Nothing "No spans for this conversation in the selected time range. Widen the range from the picker above."
  Just c -> do
    header_ [class_ "flex flex-col gap-1.5"] do
      div_ [class_ "flex flex-wrap items-start gap-3"] do
        h2_ [class_ "min-w-0 flex-1 text-xl font-semibold text-textStrong text-pretty line-clamp-2 max-sm:basis-full", title_ $ fromMaybe "" c.title] $ toHtml $ displayTitle c
        div_ [class_ "flex flex-wrap items-center gap-2"] do
          askAi_ c
          whenJust (find (not . T.null . (.traceId)) d.steps) \s ->
            a_ (class_ "btn btn-sm" : LogItem.traceLinkAttrs_ d.pid s.traceId s.timestamp) $ faSprite_ "diagram-project" "regular" "h-3.5 w-3.5" >> "Open trace"
          a_ ([class_ "btn btn-sm btn-ghost", href_ explorer] <> navTabAttrs) $ faSprite_ "explore" "regular" "h-3.5 w-3.5" >> "Spans in Explorer"
      div_ [class_ "flex flex-wrap items-center gap-x-2 gap-y-1 text-sm text-textWeak"]
        $ sequence_
        $ intersperse (span_ [class_ "text-textDisabled", Aria.hidden_ "true"] "·")
        $ [toHtml $ T.intercalate ", " c.agents | not (null c.agents)]
        <> [toHtml $ T.intercalate ", " c.models | not (null c.models)]
        <> [faSprite_ "user" "regular" "h-3 w-3" >> toHtml u | u <- take 1 c.users]
        <> [localTimeFmt_ "MMM dd, HH:mm:ss" c.started]
        <> [toHtml $ countNoun c.turns "turn"]
    div_ [class_ "grid grid-cols-2 gap-px overflow-hidden rounded-xl border border-strokeWeak bg-strokeWeak sm:grid-cols-3 xl:grid-cols-6"] do
      stat_ "Cost" (maybe "—" GenAI.formatUsd c.cost) (bool "all calls priced" (show unpriced <> " unpriced calls") (unpriced > 0)) False
      stat_ "Tokens" (prettyPrintCount $ round c.tokens) (T.intercalate " · " $ ["in " <> count (.inputTokens), "out " <> count (.outputTokens)] <> ["cached " <> count (.cacheRead) | any (isJust . (.cacheRead)) inference]) False
      stat_ "Model calls" (show c.llmCalls) (maybe "" (("avg " <>) . toText . getDurationNSMS . round) avgLatency) False
      stat_ "Tool calls" (show c.toolCalls) (bool "none failed" (show failedTools <> " failed") (failedTools > 0)) (failedTools > 0)
      stat_ "Errors" (fmtInt c.errors) ("of " <> countNoun (length d.steps) "span") (c.errors > 0)
      stat_ "Duration" (toText $ getDurationNSMS $ round $ wall * 1e9) (if abs (fromIntegral c.activeNs - wall * 1e9) < 1e6 then show (length c.units) <> bool " traces" " trace" (length c.units == 1) else "active " <> toText (getDurationNSMS $ fromIntegral c.activeNs)) False
    div_ [class_ "grid items-start gap-5 lg:grid-cols-[minmax(0,1fr)_19rem]"] do
      div_ [class_ "group/ctab flex min-w-0 flex-col gap-3"] do
        div_ [role_ "radiogroup", Aria.label_ "Conversation views", class_ "tabs tabs-box w-max"] do
          label_ [class_ "tab has-[:checked]:tab-active"] $ input_ [type_ "radio", name_ "ctab", class_ "sr-only ctab-timeline", checked_] >> "Timeline"
          label_ [class_ "tab has-[:checked]:tab-active"] $ input_ [type_ "radio", name_ "ctab", class_ "sr-only ctab-transcript"] >> "Transcript"
        section_ [class_ "hidden group-has-[.ctab-timeline:checked]/ctab:block"] timeline_
        section_ [class_ "hidden group-has-[.ctab-transcript:checked]/ctab:block"] transcript_
      aside_ [class_ "flex flex-col gap-4 max-lg:order-first"] do
        card_ "Evals" $ uncurry (Evals.evalCard_ d.pid d.viewer) (scoreTarget d.key d.steps) c.flags d.evals
        disclosure_ [class_ "rounded-xl border border-strokeWeak bg-bgRaised p-4"] "text-sm font-semibold text-textStrong" "Save as test case"
          $ div_ [class_ "mt-3"]
          $ LLMLibrary.caseForm_ d.pid
          $ LLMLibrary.FromConversation d.key d.datasets (LLMLibrary.caseDraft inference)
        card_ "Cost by model" $ forM_ byModel \(model, calls) -> do
          let cost = sum (mapMaybe (.cost) calls)
          div_ [class_ "flex flex-col gap-1"] do
            div_ [class_ "flex items-baseline gap-2 text-sm"] do
              span_ [class_ "min-w-0 flex-1 truncate font-medium text-textStrong"] $ toHtml model
              span_ [class_ "tabular-nums text-textStrong"] $ toHtml $ if any (isJust . (.cost)) calls then GenAI.formatUsd cost else "unpriced"
            shareBar_ "" (share cost)
            span_ [class_ "text-xs tabular-nums text-textWeak"] $ toHtml $ countNoun (length calls) "call" <> " · " <> prettyPrintCount (round $ sum $ mapMaybe (\x -> (+) <$> x.inputTokens <*> x.outputTokens <|> x.inputTokens <|> x.outputTokens) calls) <> " tokens"
        unless (null byTool) $ card_ "Tools" $ forM_ byTool \(tool, calls) -> do
          let failed = length (filter (.failed) calls)
          div_ [class_ "flex items-baseline gap-2 text-sm"] do
            span_ [class_ "min-w-0 flex-1 truncate font-mono text-xs text-textStrong"] $ toHtml tool
            when (failed > 0) $ span_ [class_ "inline-flex items-center gap-1 text-xs text-textError"] $ faSprite_ "alert-triangle" "regular" "h-3 w-3" >> toHtml (fmtInt failed <> " failed")
            span_ [class_ "text-xs tabular-nums text-textWeak"] $ toHtml $ fmtInt (length calls) <> "× · " <> toText (getDurationNSMS $ fromIntegral $ sum (map (.duration) calls) `div` fromIntegral (length calls))
  where
    explorer = (urls.logExplorer d.pid).logExplorerGet (Just $ "attributes.gen_ai.conversation.id == \"" <> d.key <> "\" or trace_id == \"" <> d.key <> "\"") Nothing d.window.sinceQuery d.window.fromQuery d.window.toQuery (Just "spans") Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    inference = filter (GenAI.isInferenceOp . (.operation)) d.steps
    unpriced = length $ filter (isNothing . (.cost)) inference
    count f = prettyPrintCount $ round $ sum $ mapMaybe f inference
    avgLatency = viaNonEmpty (\xs -> fromIntegral (sum xs) / fromIntegral (length xs) :: Double) (map (.duration) inference)
    stepScores = M.fromListWith (flip (<>)) [(p, [e]) | e <- d.evals, p <- toList e.parentId]
    failedTools = length [s | s <- d.steps, s.operation == "execute_tool", s.failed]
    byModel = sortOn (Down . sum . mapMaybe (.cost) . snd) $ M.toList $ M.fromListWith (flip (<>)) [(fromMaybe "unknown model" s.model, [s]) | s <- inference]
    byTool = sortOn (Down . length . snd) $ M.toList $ M.fromListWith (flip (<>)) [(fromMaybe s.name s.tool, [s]) | s <- d.steps, s.operation == "execute_tool"]
    share x = maybe 0 (\t -> if t > 0 then 100 * x / t else 0) (summaryCost =<< d.summary) :: Double
    summaryCost s = s.cost
    start = maybe d.window.fromTime (.timestamp) (viaNonEmpty head d.steps)
    end = maybe start (F1.maximum . fmap (\s -> addUTCTime (fromIntegral s.duration / 1e9) s.timestamp)) (nonEmpty d.steps)
    wall = max 0.000001 $ realToFrac (diffUTCTime end start) :: Double

    stat_ :: Text -> Text -> Text -> Bool -> Html ()
    stat_ label value sub alarming = div_ [class_ "flex min-w-0 flex-col gap-0.5 bg-bgRaised px-4 py-3"] do
      span_ [class_ "text-xs font-medium text-textWeak"] $ toHtml label
      span_ [class_ $ "flex items-center gap-1.5 text-xl font-semibold tabular-nums " <> bool "text-textStrong" "text-textError" alarming] $ when alarming (faSprite_ "alert-triangle" "regular" "h-4 w-4") >> toHtml value
      span_ [class_ "text-xs tabular-nums text-textWeak"] $ toHtml sub

    card_ :: Text -> Html () -> Html ()
    card_ title body = section_ [class_ "flex flex-col gap-3 rounded-xl border border-strokeWeak bg-bgRaised p-4"] $ h3_ [class_ "text-sm font-semibold text-textStrong"] (toHtml title) >> body

    -- \| Hands the conversation to the assistant dock, which reads the page it was asked from.
    askAi_ :: Conversation -> Html ()
    askAi_ c =
      button_
        [ type_ "button"
        , class_ "btn btn-sm btn-primary"
        , hxPost_ $ urls.aiDockPost d.pid
        , hxVals_ $ "js:{path: location.pathname + location.search, title: document.title, query: " <> decodeUtf8 (AE.encode prompt) <> "}"
        , hxTarget_ "#ai-dock"
        , hxSwap_ "outerMorph"
        , [__|on htmx:after:request set #ai-dock-open.checked to true|]
        ]
        $ faSprite_ "sparkles" "regular" "h-3.5 w-3.5"
        >> "Ask AI about this conversation"
      where
        prompt = "Analyse the agent conversation on this page (gen_ai.conversation.id or trace id " <> c.key <> "). Summarise what the user wanted, whether the agent achieved it, where it went wrong (tool errors, loops, truncation, wrong tool choice), and what drove the cost and latency. Query its spans if you need more than the page shows." :: Text

    -- \| Each message once: an LLM call's input repeats the history before it, so only messages
    -- not already shown are rendered, then the call's reply with its model, latency and cost.
    transcript_ :: Html ()
    transcript_ = div_ [class_ "flex flex-col gap-3"] do
      when (all (\(_, input, output) -> null input && null output) source) $ callout_ NeutralBadge Nothing "These spans carry no message content. Enable content capture in your instrumentation (OTEL_INSTRUMENTATION_GENAI_CAPTURE_CONTENT=SPAN_ONLY for OpenTelemetry GenAI) to see the transcript."
      forM_ source \(s, input, output) -> forM_ input (message_ d.pid tools Nothing) >> forM_ output (message_ d.pid tools (Just s))
      where
        source = freshMessages d.steps
        tools = M.fromList [(i, c) | c <- d.steps, Just (AE.String i) <- [genAIAt (unAesonTextMaybe c.attributes) ["tool", "call", "id"]]]

    -- \| The AI spans as a waterfall: nested under their parent span, on the conversation's own
    -- clock, coloured by kind, with each step's tokens, cost and the running total.
    timeline_ :: Html ()
    timeline_ = div_ [class_ "flex flex-col gap-2"] do
      div_ [class_ "flex flex-wrap items-center gap-x-4 gap-y-1 text-xs text-textWeak"] do
        forM_ ([AgentStep, ModelStep, ToolStep] :: [StepKind]) \k -> span_ [class_ "inline-flex items-center gap-1.5"] $ span_ [class_ "w-2.5"] (swatch_ k False) >> toHtml (kindLabel k)
        span_ [class_ "inline-flex items-center gap-1.5"] $ span_ [class_ "w-2.5"] (swatch_ ModelStep True) >> "Error"
        span_ [class_ "ms-auto tabular-nums"] $ toHtml $ countNoun (length d.steps) "span" <> " over " <> toText (getDurationNSMS $ round $ wall * 1e9)
      div_ [class_ "overflow-hidden rounded-xl border border-strokeWeak bg-bgRaised"] do
        div_ [class_ "grid grid-cols-[minmax(0,1fr)_6.5rem] items-end gap-3 border-b border-strokeWeak bg-fillWeaker px-3 py-1.5 text-xs font-medium text-textWeak md:grid-cols-[minmax(13rem,2fr)_minmax(10rem,3fr)_5.5rem_6.5rem]"] do
          span_ "Span"
          div_ [class_ "relative h-4 max-md:hidden"] $ forM_ ([0, 0.25, 0.5, 0.75, 1] :: [Double]) \q ->
            span_ [class_ $ "absolute bottom-0 whitespace-nowrap tabular-nums font-normal " <> bool "-translate-x-1/2" "-translate-x-full" (q == 1), style_ $ "left:" <> show (q * 100) <> "%"] $ toHtml $ if q == 0 then "0" else toText $ getDurationNSMS $ round $ q * wall * 1e9
          span_ [class_ "text-right max-md:hidden"] "Tokens"
          span_ [class_ "text-right"] "Cost · total"
        forM_ (zip3 ordered running subtrees) \((depth, s), total, (subCost, subTokens)) -> do
          let offset = pct $ realToFrac (diffUTCTime s.timestamp start)
              width = pct (fromIntegral s.duration / 1e9)
              k = kindOf s.operation
          div_ ([class_ "grid cursor-pointer grid-cols-[minmax(0,1fr)_6.5rem] items-center gap-3 border-b border-strokeWeak px-3 py-1.5 transition-colors last:border-b-0 hover:bg-fillHover md:grid-cols-[minmax(13rem,2fr)_minmax(10rem,3fr)_5.5rem_6.5rem]"] <> maybe [] (\u -> drawerRowAttrs_ $ (urls.logExplorer d.pid).logExplorerItemDetailedGet u s.timestamp Nothing (Just "tab-genai") Nothing False) (UUID.fromText s.id)) do
            div_ [class_ "flex min-w-0 items-center gap-2", style_ $ "padding-inline-start:" <> show (depth * 16) <> "px"] do
              kindIcon_ k
              div_ [class_ "flex min-w-0 flex-col"] do
                span_ [class_ "truncate text-sm text-textStrong"] $ toHtml $ case k of
                  ToolStep -> fromMaybe s.name s.tool
                  AgentStep -> fromMaybe s.name s.agent
                  (ModelStep; OtherStep) -> s.name
                span_ [class_ "truncate text-xs text-textWeak"] $ toHtml $ T.intercalate " · " $ catMaybes [Just $ kindLabel k, s.model <* guard (k == ModelStep), s.toolArgs <* guard (k == ToolStep)]
              when s.failed $ tonePill_ ErrorBadge "Error"
              forM_ (M.findWithDefault [] s.spanId stepScores) $ Evals.scorePill_ . (.score)
            div_ [class_ "relative h-6 max-md:hidden"] do
              forM_ ([25, 50, 75] :: [Int]) \q -> div_ [class_ "absolute inset-y-0 border-l border-dashed border-strokeWeak", style_ $ "left:" <> show q <> "%"] ""
              div_ [class_ "absolute top-1/2 h-2.5 -translate-y-1/2 rounded-sm", style_ $ "left:" <> show offset <> "%;width:max(" <> show (min width (100 - offset)) <> "%, 6px)"] $ swatch_ k s.failed
              span_ [class_ "absolute top-1/2 -translate-y-1/2 whitespace-nowrap text-2xs tabular-nums text-textWeak", style_ $ if offset + width < 78 then "left:calc(" <> show offset <> "% + max(" <> show width <> "%, 6px) + 6px)" else "right:calc(" <> show (100 - offset) <> "% + 6px)"] $ toHtml $ getDurationNSMS $ fromIntegral s.duration
            -- An agent owns its calls' usage: its row carries the sub-tree's totals, muted.
            span_ [class_ "text-right text-xs tabular-nums text-textWeak max-md:hidden"] $ toHtml $ case k of
              AgentStep | subTokens > 0 -> "Σ " <> prettyPrintCount (round subTokens) <> " tok"
              _ -> fromMaybe "" $ tokenFlow s.inputTokens s.outputTokens
            div_ [class_ "flex flex-col items-end text-xs tabular-nums"] $ case (k, stepCost s) of
              (_, Just c) -> span_ [class_ "text-textStrong"] (toHtml $ GenAI.formatUsd c) >> span_ [class_ "text-2xs text-textWeak"] (toHtml $ "Σ " <> GenAI.formatUsd total)
              (AgentStep, Nothing) -> whenJust subCost \c -> span_ [class_ "text-textWeak"] $ toHtml $ "Σ " <> GenAI.formatUsd c
              _ -> pass
      where
        pct x = 100 * x / wall :: Double
        running = drop 1 $ scanl (+) 0 $ map (fromMaybe 0 . stepCost . snd) ordered
        -- Each row's descendants (the rows after it until the depth returns to its own): their priced cost and model tokens.
        subtrees =
          [ (viaNonEmpty sum (mapMaybe (stepCost . snd) kids), sum [fromMaybe 0 x.inputTokens + fromMaybe 0 x.outputTokens | (_, x) <- kids, GenAI.isInferenceOp x.operation])
          | ((depth, _), rest) <- zip ordered (drop 1 $ tails ordered)
          , let kids = takeWhile ((> depth) . fst) rest
          ]
        kindOf :: Text -> StepKind
        kindOf op
          | op `elem` ("create_agent" : GenAI.agentRunOps) = AgentStep
          | GenAI.isInferenceOp op = ModelStep
          | op == "execute_tool" = ToolStep
          | otherwise = OtherStep

        kindLabel :: StepKind -> Text
        kindLabel = \case
          AgentStep -> "Agent"
          ModelStep -> "Model call"
          ToolStep -> "Tool"
          OtherStep -> "Span"

        -- The kind colour is categorical, like service colours; an error always reads red.
        swatch_ :: StepKind -> Bool -> Html ()
        swatch_ k failed = span_ [class_ $ "block h-2.5 w-full min-w-1.5 rounded-sm " <> if failed then "bg-fillError-strong" else case k of { AgentStep -> "bg-violet-400"; ModelStep -> "bg-blue-400"; ToolStep -> "bg-teal-400"; OtherStep -> "bg-fillNeutral-strong" }] ""

        kindIcon_ :: StepKind -> Html ()
        kindIcon_ = \case
          AgentStep -> span_ [class_ "grid h-6 w-6 shrink-0 place-items-center rounded-md bg-violet-400/15 text-violet-600 dark:text-violet-300"] $ faSprite_ "sparkles" "regular" "h-3.5 w-3.5"
          ModelStep -> span_ [class_ "grid h-6 w-6 shrink-0 place-items-center rounded-md bg-blue-400/15 text-blue-600 dark:text-blue-300"] $ faSprite_ "comment" "regular" "h-3.5 w-3.5"
          ToolStep -> span_ [class_ "grid h-6 w-6 shrink-0 place-items-center rounded-md bg-teal-400/15 text-teal-700 dark:text-teal-300"] $ faSprite_ "function" "regular" "h-3.5 w-3.5"
          OtherStep -> span_ [class_ "grid h-6 w-6 shrink-0 place-items-center rounded-md bg-fillWeak text-iconNeutral"] $ faSprite_ "diagram-project" "regular" "h-3.5 w-3.5"
        -- Only model calls are priced; a producer's own total on an agent span would count twice.
        stepCost s = s.cost <* guard (GenAI.isInferenceOp s.operation)
        -- Spans under their parent, siblings in time order; a parent outside this conversation makes a root.
        ordered = concatMap (walk (0 :: Int)) roots
        known = S.fromList [s.spanId | s <- d.steps, not (T.null s.spanId)]
        children = M.fromListWith (flip (<>)) [(p, [s]) | s <- d.steps, Just p <- [s.parentId], p /= s.spanId, p `S.member` known]
        roots = [s | s <- d.steps, maybe True (\p -> p == s.spanId || not (p `S.member` known)) s.parentId]
        walk depth s = (depth, s) : if depth >= 24 then [] else concatMap (walk (depth + 1)) (M.findWithDefault [] s.spanId children)


data StepKind = AgentStep | ModelStep | ToolStep | OtherStep
  deriving stock (Eq)


-- * Evals described in plain language


-- | How long a conversation must be quiet before a model checks it, since each is checked once.
quietMinutes :: Int
quietMinutes = 10


-- | The most conversations one run checks for one eval.
checksPerRun :: Int
checksPerRun = 20


modelChecks :: Text
modelChecks = "A model checks conversations from the last 24 hours once they have been quiet for " <> show quietMinutes <> " minutes, up to " <> show checksPerRun <> " per eval each hour."


-- | A behaviour a model checks conversations for, with how many it has judged and matched (a judge: passed).
data LLMSignal = LLMSignal {id :: UUIDId "llm_signal", kind :: Decisions.SignalKind, name :: Text, description :: Text, matched :: Int64, judged :: Int64}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


selectSignals :: DB es => Projects.ProjectId -> Eff es [LLMSignal]
selectSignals pid =
  Hasql.interp
    [HI.sql| SELECT s.id, s.kind, s.name, s.description, count(*) FILTER (WHERE m.matched), count(m.signal_id)
      FROM apis.llm_signals s LEFT JOIN apis.llm_signal_matches m ON m.signal_id = s.id
      WHERE s.project_id = #{pid} GROUP BY s.id ORDER BY s.created_at |]


-- | The stored verdicts of the "Happens" evals, among these conversations.
-- An unsettled answer is stored as no match, so its probability tells it apart.
selectVerdicts :: DB es => Projects.ProjectId -> [Text] -> Eff es [Evals.Evaluation]
selectVerdicts pid keys =
  map (\(key, name, matched, unsure, reason, at) -> Evals.Evaluation{score = Evals.Score name (if | matched -> Evals.Failed | unsure -> Evals.unsure | otherwise -> Evals.Passed) (Just reason), at, traceId = "", parentId = Nothing, conversation = Just key, target = Nothing, giver = Evals.Model Decisions.KindSignal})
    <$> Hasql.interp
      [HI.sql| SELECT m.conversation_key, s.name, m.matched, COALESCE(substring(m.reason FROM '^Judged (\d+)% likely')::int > 30, false), m.reason, m.evaluated_at FROM apis.llm_signal_matches m JOIN apis.llm_signals s ON s.id = m.signal_id
        WHERE s.project_id = #{pid} AND s.kind = #{Decisions.KindSignal} AND m.conversation_key = ANY(#{V.fromList keys}) |]


-- | Judges the day's conversations each signal has not judged yet (at most 'checksPerRun' per signal per run):
-- one window read and one span fetch for the project (and one more per conversation a full fetch cut
-- off), then one decision request per conversation,
-- asking every eval pending for it at once. A conversation waits until it has gone quiet, since it is
-- checked once. Verdicts are sent as events, for monitors and dashboards to read.
evaluateSignals :: (Concurrent :> es, DB es, ELLM.LLM :> es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Reader AuthContext :> es, Sleep :> es, Time.Time :> es) => Projects.ProjectId -> Eff es ()
evaluateSignals pid = do
  signals <- selectSignals pid
  now <- Time.currentTime
  ctx <- ask @AuthContext
  unless (null signals || T.null ctx.config.typesafeApiKey) do
    convs <- fmap conversationsOf . windowUnits pid =<< mkWindowOr "24H" Nothing Nothing Nothing
    judged <-
      fromList
        <$> Hasql.interp @[(UUIDId "llm_signal", Text)]
          [HI.sql| SELECT signal_id, conversation_key FROM apis.llm_signal_matches
            WHERE signal_id = ANY(#{V.fromList $ map (.id) signals}) AND conversation_key = ANY(#{V.fromList $ map (.key) convs}) |]
    let pending = [(c, sig.id) | sig <- signals, c <- take checksPerRun [c | c <- quietBy now convs, not $ (sig.id, c.key) `S.member` judged]]
        wanted = ordNubOn (.key) $ map fst pending
    readSteps <- stepsReader pid wanted
    forM_ wanted \c -> do
      steps <- readSteps c
      let wantedBy = V.fromList [sid | (w, sid) <- pending, w.key == c.key]
      -- Read again: an overlapping run may have judged the conversation since, or someone reworded an eval.
      due <-
        M.fromList
          <$> Hasql.interp @[(UUIDId "llm_signal", Text)]
            [HI.sql| SELECT s.id, s.description FROM apis.llm_signals s WHERE s.id = ANY(#{wantedBy})
            AND NOT EXISTS (SELECT 1 FROM apis.llm_signal_matches m WHERE m.signal_id = s.id AND m.conversation_key = #{c.key}) |]
      let (facts, answered) = judgeable c steps
          -- Not answered: recorded as judged, never scored.
          (asked, unreadable) = partition (\sig -> sig.kind == Decisions.KindSignal || answered) $ filter ((`M.member` due) . (.id)) signals
          (scoredTrace, conversation) = scoreTarget c.key steps
      ps <- Decisions.decideOr ("LLM signal evaluation failed for conversation " <> c.key) [] ctx.config pid ProjectsM.UsageSignal facts (Decisions.signals [(sig.kind, sig.id.toText, sig.name, M.findWithDefault sig.description sig.id due) | sig <- asked])
      judgedAt <- Time.currentTime -- not the run's start: a monitor's window may have passed that by now
      let verdicts = [(sig, Decisions.settle p, Decisions.signalReason sig.kind p) | (sig, p) <- zip asked ps]
          scores = V.fromList [Evals.Evaluation{score = Evals.Score sig.name (verdictOf sig.kind settled) (Just reason), at = judgedAt, traceId = scoredTrace, parentId = Nothing, conversation, target = Nothing, giver = Evals.Model sig.kind} | (sig, settled, reason) <- verdicts]
      -- Events first: a verdict recorded without its event would never be given again.
      sent <-
        if V.null scores
          then pure True
          else Evals.recordEvaluations ctx pid scores >>= either (\e -> False <$ Log.logAttention "LLM eval results were not saved; the next run checks again" (c.key, displayException e)) (\() -> pure True)
      let (sids, matched, reasons) = unzip3 $ [(sig.id, settled == Decisions.Yes, reason) | sent, (sig, settled, reason) <- verdicts] <> [(sig.id, False, "No captured reply to judge") | sig <- unreadable]
      unless (null sids)
        $ Hasql.interpExecute_
          [HI.sql| INSERT INTO apis.llm_signal_matches (signal_id, conversation_key, matched, reason)
            SELECT v.s, #{c.key}, v.m, v.r FROM unnest(#{V.fromList sids}::uuid[], #{V.fromList matched}::bool[], #{V.fromList reasons}::text[]) AS v(s, m, r)
            JOIN apis.llm_signals live ON live.id = v.s -- one deleted during this run has no row to refer to
            ON CONFLICT (signal_id, conversation_key) DO UPDATE SET matched = EXCLUDED.matched, reason = EXCLUDED.reason, evaluated_at = now() |]


-- | A problem that shows fails its eval; a requirement that is met passes it. An unsettled answer is neither: a coin flip must not flag a conversation or move the pass rate.
verdictOf :: Decisions.SignalKind -> Decisions.Settled -> Evals.Verdict
verdictOf kind = \case
  Decisions.Yes -> bool Evals.Failed Evals.Passed (kind == Decisions.KindJudge)
  Decisions.No -> bool Evals.Passed Evals.Failed (kind == Decisions.KindJudge)
  Decisions.Unsettled -> Evals.unsure


-- | Which of these conversations have ended, as far as anyone can tell. Those with a captured prompt come first:
-- a model checks only so many at a time, and without text there is nothing to check.
quietBy :: UTCTime -> [Conversation] -> [Conversation]
quietBy now = sortOn (isNothing . (.title)) . filter ((< addUTCTime (fromIntegral $ -(60 * quietMinutes)) now) . (.lastSeen))


-- | How to read each of these conversations' spans: one fetch for all of them, and one more for each that a full
-- fetch, which keeps its oldest spans, cut off.
stepsReader :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> [Conversation] -> Eff es (Conversation -> Eff es [Call])
stepsReader pid wanted = do
  calls <- maybe (pure []) fetch (nonEmpty wanted)
  let cutAt = guard (length calls >= stepCap) *> viaNonEmpty last calls
      byUnit = M.fromListWith (flip (<>)) [(bool c.traceId c.id (T.null c.traceId), [c]) | c <- calls]
  pure \c -> if any ((<= c.lastSeen) . (.timestamp)) cutAt then fetch (one c) else pure $ sortOn (.timestamp) $ concatMap (\u -> M.findWithDefault [] u byUnit) c.units
  where
    stepCap = 5000 :: Int
    fetch ws = selectCalls pid (F1.minimum $ fmap (.started) ws) (F1.maximum $ fmap (.lastSeen) ws) (fromIntegral stepCap) (concatMap (.units) ws)


-- | What a model is told of a conversation, and whether there is a reply in it to pass or fail: without one captured
-- (Claude Code logs prompts only) there is not. A last call that failed is itself the outcome.
judgeable :: Conversation -> [Call] -> (AE.Value, Bool)
judgeable c steps = (AE.object ["conversation" AE..= conversationText c.title history steps], any ((`notElem` ["system", "developer", "user"]) . fst) history || (not (null history) && any (.failed) (viaNonEmpty last steps)))
  where
    history = conversationHistory steps


-- | What the judge reads: the opening request, every call's messages, and failed tools. A long
-- conversation keeps its start and, for the outcome, more of its end.
conversationText :: Maybe Text -> [(Text, Text)] -> [Call] -> Text
conversationText title history calls = unlines $ maybe [] (\t -> ["Opening request: " <> T.take 1000 t]) title <> [clipped $ unlines [role <> ": " <> body | (role, body) <- history]] <> take 20 ["Failed tool: " <> fromMaybe c.name c.tool | c <- calls, c.failed, c.operation == "execute_tool"]
  where
    clipped t = if T.length t <= 26000 then t else T.take 8000 t <> "\n[middle of the conversation left out]\n" <> T.takeEnd 18000 t


-- | As (role, text), what each call added. Tool results share one budget: a judge can only tell whether a reply is
-- true from what the tools returned, and many results must not crowd the messages out.
conversationHistory :: [Call] -> [(Text, Text)]
conversationHistory calls = map (messageLine $ max 200 $ min 6000 $ 20000 `div` max 1 results) messages
  where
    messages = [m | (_, input, output) <- freshMessages calls, m <- input <> output]
    results = length [() | (_, parts) <- map messageParts messages, p <- parts, p ^? AL.key "type" . AL._String == Just "tool_call_response"]


-- | Each call with the input messages it adds and its reply. A call's input may repeat all, some or none of the
-- history: only what is not there yet is added, counting repeats, so a request the user makes twice is there twice.
-- Messages are compared as read, since a resent reply loses the finish_reason it came with, but with their results
-- whole: two price lists may open alike.
freshMessages :: [Call] -> [(Call, [AE.Value], [AE.Value])]
freshMessages calls = snd $ mapAccumL told M.empty source
  where
    told seen c = (foldl' (\m (l, _) -> M.insertWith (+) l (1 :: Int) m) seen $ input <> output, (c, map snd input, map snd output))
      where
        input = catMaybes $ snd $ mapAccumL unlessSeen seen $ msgs c "input"
        output = msgs c "output"
    unlessSeen left m@(l, _) = case M.lookup l left of
      Just n | n > 0 -> (M.insert l (n - 1) left, Nothing)
      _ -> (left, Just m)
    source = if null inference then filter ((`elem` GenAI.agentRunOps) . (.operation)) calls else inference
    inference = [c | c <- calls, GenAI.isInferenceOp c.operation, not $ null (msgs c "input") && null (msgs c "output")]
    msgs c = fmapToFst (messageLine maxBound) . genAIMessages (unAesonTextMaybe c.attributes)


-- | A message as a model reads it: (role, text), with this much of each tool result.
messageLine :: Int -> AE.Value -> (Text, Text)
messageLine resultCap (messageParts -> (role, parts)) = (role, unwords (map part parts))
  where
    part p = case p ^? AL.key "type" . AL._String of
      Just "tool_call" -> "[calls " <> fromMaybe "tool" (p ^? AL.key "name" . AL._String) <> "]"
      Just "tool_call_response" -> "[result " <> T.take resultCap (maybe "" jsonAsText (p ^? AL.key "response")) <> "]"
      Just _ -> maybe "" jsonAsText (p ^? AL.key "content")
      Nothing -> jsonAsText p


-- | The trace and conversation id a score of this conversation names: its latest trace, empty when it is
-- trace-less logs, and its own id unless that is the trace.
scoreTarget :: Text -> [Call] -> (Text, Maybe Text)
scoreTarget key steps = (latest, key <$ guard (key /= latest))
  where
    latest = fromMaybe "" $ viaNonEmpty last $ filter (not . T.null) $ map (.traceId) steps


data SignalForm = SignalForm {kind :: Decisions.SignalKind, name :: Text, description :: Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


data SignalRejection = SignalIncomplete | SignalNameTaken Text | SignalLimitReached | SignalGone
  deriving stock (Eq, Show)


instance Refusal SignalRejection where
  refusalMessage = \case
    SignalIncomplete -> "Enter a name (up to 80 characters) and a description (up to 2,000)"
    SignalNameTaken name -> "“" <> name <> "” is already an eval. Choose another name."
    SignalLimitReached -> "A project can have up to " <> show maxSignals <> " evals of its own; delete one to add another"
    SignalGone -> "Already deleted. Reload the page."


-- | Each eval is one more question per conversation, so a project's are bounded.
maxSignals :: Int
maxSignals = 20


validDescription :: Text -> Bool
validDescription d = not (T.null d) && T.length d <= 2000


newtype SignalEdit = SignalEdit {description :: Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


noModelKey :: Text
noModelKey = "This server has no TYPESAFE_API_KEY, so no model can check conversations."


-- | A new, reworded or deleted eval reloads the list; a re-run only says so.
data SignalQueued = SignalCreated Projects.ProjectId | SignalReworded Projects.ProjectId | SignalsRequeued | SignalsNotConfigured | SignalDeleted Projects.ProjectId
  deriving stock (Eq, Show)


instance Outcome SignalQueued where
  outcomeRedirect = \case
    SignalCreated pid -> listed pid
    SignalReworded pid -> listed pid
    SignalDeleted pid -> listed pid
    SignalsRequeued; SignalsNotConfigured -> Nothing
    where
      listed pid = Just $ (urls.traces pid).llmGetH (Just $ viewParam EvalsView) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
  outcomeToast =
    Just . \case
      SignalDeleted _ -> "Eval deleted"
      SignalReworded _ -> "Eval saved. Conversations checked from now on use the new wording."
      SignalCreated _ -> successToast $ "Eval created. Each run checks up to " <> show checksPerRun <> " finished conversations."
      SignalsNotConfigured -> Toast ErrorToast noModelKey Nothing Nothing
      SignalsRequeued -> successToast $ "Checking up to " <> show checksPerRun <> " more finished conversations per eval."


llmSignalPostH :: Projects.ProjectId -> SignalForm -> ATAuthCtx (ActionResult SignalRejection SignalQueued)
llmSignalPostH pid form = act do
  -- ...AtLeastMember: every eval spends the operator's LLM key, which the demo guest never gets.
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let (name, description) = (T.strip form.name, T.strip form.description)
  if T.null name || T.length name > 80 || not (validDescription description)
    then pure $ Left SignalIncomplete
    else do
      saved <- Hasql.transaction TxS.ReadCommitted TxS.Write do
        -- Locks the project so evals made at once take turns; the next statement then sees those already saved.
        void $ Hasql.queryTx @[HI.OneColumn Projects.ProjectId] [HI.sql| SELECT id FROM projects.projects WHERE id = #{pid} FOR NO KEY UPDATE |]
        existing <- map HI.getOneColumn <$> Hasql.queryTx [HI.sql| SELECT name FROM apis.llm_signals WHERE project_id = #{pid} |]
        if
          | any ((== T.toLower name) . T.toLower) (map ruleLabel universe <> existing) -> pure $ Left $ SignalNameTaken name
          | length existing >= maxSignals -> pure $ Left SignalLimitReached
          | otherwise -> Right (SignalCreated pid) <$ Hasql.executeTx [HI.sql| INSERT INTO apis.llm_signals (project_id, kind, name, description) VALUES (#{pid}, #{form.kind}, #{name}, #{description}) |]
      saved <$ when (isRight saved) (void $ Jobs.scheduleJob Jobs.WakeNow (Jobs.EvaluateLLMSignals pid))


-- | How many conversations a draft eval is tried on.
trialSize :: Int
trialSize = 10


data TrialRefusal = NothingToCheck | TrialsUsedUp | TrialsNotConfigured
  deriving stock (Eq, Show)


-- | What a draft eval would say of recent conversations, with how likely the model found its description to be true, or why it said nothing.
data SignalTrial = SignalTrial {pid :: Projects.ProjectId, kind :: Decisions.SignalKind, tried :: Either TrialRefusal [(Conversation, Either Text (Evals.Verdict, Double))]}


instance ToHtml SignalTrial where
  toHtmlRaw = toHtml
  toHtml trial = toHtmlRaw @(Html ()) $ div_ [class_ "flex flex-col gap-2 rounded-lg border border-strokeWeak bg-fillWeaker p-3 text-xs"] case trial.tried of
    Left refusal -> p_ [class_ "text-textStrong"] case refusal of
      NothingToCheck -> "Describe what to check, then try it."
      TrialsUsedUp -> "This project has tried evals as often as it can for now. Try again in an hour, or create the eval."
      TrialsNotConfigured -> toHtml noModelKey
    Right [] -> p_ [class_ "text-textStrong"] $ toHtml $ "No conversation from the last 24 hours has been quiet for " <> show @Text quietMinutes <> " minutes yet. You can still create the eval."
    Right rows -> do
      p_ [class_ "text-sm font-medium text-textStrong"] $ toHtml $ "Would flag " <> show @Text (length [() | (_, Right (Evals.Failed, _)) <- rows]) <> " of " <> countNoun (length rows) "recent conversation"
      ul_ [class_ "flex flex-col divide-y divide-strokeWeak"] $ forM_ (sortOn (rank . snd) rows) \(c, answer) -> li_ [class_ "flex items-center gap-3 py-1.5"] do
        a_ [class_ "min-w-0 flex-1 truncate text-textBrand hover:underline", href_ $ (urls.traces trial.pid).llmConversationGetH c.key Nothing Nothing (Just "24H"), target_ "_blank", rel_ "noopener"] $ toHtml $ displayTitle c
        case answer of
          Left why -> span_ [class_ "text-textWeak"] $ toHtml why
          Right (verdict, p) -> do
            span_ [class_ "tabular-nums text-textWeak"] $ toHtml $ show @Text (round @Double @Int $ 100 * case trial.kind of Decisions.KindSignal -> p; Decisions.KindJudge -> 1 - p) <> "% likely to flag"
            case verdict of
              Evals.Failed -> tonePill_ (Evals.flagTone $ Evals.Model trial.kind) "Flag"
              Evals.Passed -> tonePill_ NeutralBadge "Pass"
              _ -> tonePill_ NeutralBadge "Unsure"
    where
      rank :: Either Text (Evals.Verdict, Double) -> Int
      rank = \case
        Right (Evals.Failed, _) -> 0
        Right (Evals.Passed, _) -> 2
        Right _ -> 1
        Left _ -> 3


-- | Asks a draft eval about the newest finished conversations, those with captured text first. Nothing is kept: no verdict, no event.
trySignal :: (Concurrent :> es, DB es, ELLM.LLM :> es, Labeled "timefusion" Hasql :> es, Log :> es, Reader AuthContext :> es, Time.Time :> es) => Projects.ProjectId -> SignalForm -> Eff es SignalTrial
trySignal pid form = do
  ctx <- ask @AuthContext
  now <- Time.currentTime
  used :: Int64 <- Hasql.interpScalar [HI.sql| SELECT count(*) FROM projects.ai_usage WHERE project_id = #{pid} AND source = #{ProjectsM.UsageSignalTrial} AND created_at > #{addUTCTime (-3600) now} |]
  SignalTrial pid form.kind
    <$> if
      | not (validDescription description) -> pure $ Left NothingToCheck
      | T.null ctx.config.typesafeApiKey -> pure $ Left TrialsNotConfigured
      | any (used + fromIntegral trialSize >) (ProjectsM.hourlyCallCap ProjectsM.UsageSignalTrial) -> pure $ Left TrialsUsedUp
      | otherwise -> do
          convs <- take trialSize . quietBy now . conversationsOf <$> (windowUnits pid =<< mkWindowOr "24H" Nothing Nothing Nothing)
          readSteps <- stepsReader pid convs
          Right <$> pooledForConcurrentlyN 5 convs \c -> do
            (facts, answered) <- judgeable c <$> readSteps c
            (c,)
              <$> if form.kind == Decisions.KindJudge && not answered
                then pure $ Left "No captured reply"
                else first whyNot <$> (Decisions.decide ctx.config pid ProjectsM.UsageSignalTrial facts (Decisions.signals [(form.kind, "draft", T.strip form.name, description)]) >>= logged . fmap verdict)
  where
    description = T.strip form.description
    verdict ps = maybe (Evals.unsure, 0.5) (\p -> (verdictOf form.kind (Decisions.settle p), p)) $ viaNonEmpty head ps
    logged answer = answer <$ whenLeft_ answer (Decisions.logFailure "LLM signal trial failed")
    whyNot = \case
      Decisions.Refused ProjectsM.DailyAllowanceSpent -> "AI allowance used up for now"
      Decisions.Refused ProjectsM.HourlyCallsSpent -> "Hourly limit on tries reached"
      Decisions.NotConfigured; Decisions.MissingAnswers; Decisions.RequestFailed _ -> "Could not be checked"


llmSignalTryH :: Projects.ProjectId -> SignalForm -> ATAuthCtx (RespHeaders SignalTrial)
llmSignalTryH pid form = do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  addRespHeaders =<< trySignal pid form


-- | Repeated runs coalesce into the one queued evaluation.
llmSignalRunPostH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (Done SignalQueued))
llmSignalRunPostH pid = do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  ctx <- ask @AuthContext
  if T.null ctx.config.typesafeApiKey
    then done SignalsNotConfigured
    else Jobs.scheduleJob Jobs.WakeNow (Jobs.EvaluateLLMSignals pid) >> done SignalsRequeued


llmSignalEditH :: Projects.ProjectId -> UUIDId "llm_signal" -> SignalEdit -> ATAuthCtx (ActionResult SignalRejection SignalQueued)
llmSignalEditH pid sid form = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  if validDescription description
    then bool (Left SignalGone) (Right $ SignalReworded pid) . (> 0) <$> Hasql.interpExecute [HI.sql| UPDATE apis.llm_signals SET description = #{description} WHERE id = #{sid} AND project_id = #{pid} |]
    else pure $ Left SignalIncomplete
  where
    description = T.strip form.description


llmSignalDeleteH :: Projects.ProjectId -> UUIDId "llm_signal" -> ATAuthCtx (ActionResult SignalRejection SignalQueued)
llmSignalDeleteH pid sid = act do
  _ <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  bool (Left SignalGone) (Right $ SignalDeleted pid) . (> 0) <$> Hasql.interpExecute [HI.sql| DELETE FROM apis.llm_signals WHERE id = #{sid} AND project_id = #{pid} |]
