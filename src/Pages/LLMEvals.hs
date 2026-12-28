-- | Scores and experiments: how good LLM output is, read from the telemetry evaluators already send.
-- A score is one @gen_ai.evaluation.result@ event (OpenTelemetry GenAI conventions), whoever gave it: an
-- online evaluator, a judge or a person on the conversation page. An experiment is one @experiment@ span
-- with a child span per case, the shape evaluation SDKs export. See docs/llm-observability.md.
module Pages.LLMEvals (
  Verdict (..),
  Score (..),
  Evaluation (..),
  Giver (..),
  Results (..),
  Experiment (..),
  Case (..),
  Change (..),
  flagLabel,
  flagTone,
  selectEvaluations,
  evaluationsOf,
  failedQuery,
  summarise,
  Digest (..),
  digest,
  digest_,
  scorePill_,
  dash_,
  number_,
  evalCard_,
  selectExperiments,
  Runs (..),
  countRuns,
  runBadge_,
  originUrl,
  withTotals,
  runCap,
  experimentTraces,
  unsure,
  experimentColumns,
  passChanges,
  change_,
  changeOf,
  experimentGetH,
  ExperimentGet (..),
  ExperimentDetail (..),
  recordEvaluations,
  resultsKey,
  conversationRatePostH,
  RatingForm (..),
  Rated (..),
  RatingRejection (..),
) where

import Data.Aeson qualified as AE
import Data.Default (def)
import Data.Effectful.Hasql (Hasql)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Sleep (Sleep)
import Data.Foldable1 qualified as F1
import Data.List (partition)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Effectful (Eff, IOE, (:>))
import Effectful.Concurrent.Async (concurrently)
import Effectful.Labeled (Labeled)
import Effectful.Log (Log)
import Effectful.Reader.Static (ask)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxPost_, hxSwap_, hxTarget_)
import Lucid.Hyperscript (__)
import Models.Apis.LLMLibrary qualified as Library
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.LLMTypes (Evaluation (..), Giver (..), Rule (..), Score (..), Verdict (..))
import Models.Telemetry.Telemetry qualified as Telemetry
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), mkPageCtx)
import Pages.Components (BadgeColor (..), callout_, localTimeFmt_, tonePill_)
import Pages.Containers (mkWindowOr, pctText, windowed)
import Pages.LogExplorer.LogItem qualified as LogItem
import Pkg.Components.Table (Column, Config (..), Features (..), Table (..), col, fillCol, withAttrs)
import Pkg.Components.TimePicker qualified as TimePicker
import Pkg.Decisions (SignalKind (..))
import Pkg.DeriveUtils (AesonText, DB, rawSql, unAesonTextMaybe)
import Pkg.GenAI qualified as GenAI
import Pkg.Parser.Eval (jsonAsText)
import Pkg.QueryCache qualified as QueryCache
import Relude hiding (ask)
import Relude.Extra.Bifunctor (bimapF)
import Relude.Extra.Foldable1 (average1)
import Relude.Extra.Tuple (traverseToSnd)
import System.Config (AuthContext (..))
import System.Types (ATAuthCtx, ActionResult, Outcome (..), Refusal (..), RespHeaders, act, addRespHeaders)
import Utils (countNoun, drawerRowAttrs_, encodeText, faSprite_, fmtDate, formatUTC, getDurationNSMS, jsonToMap, nestedJsonFromDotNotation, nonEmptyT, prettyPrintCount, showFFloat', truncateText)
import Web.FormUrlEncoded (FromForm)
import Web.HttpApiData (toUrlPiece)
import Web.Links


-- * Scores


-- | The verdict an event's error, label and value add up to. Labels are free text, so only the
-- common pass and fail words settle one; a number without such a label is a measurement.
--
-- >>> [verdictOf Nothing l v | (l, v) <- [(Just "pass", Just 1), (Just "Incorrect", Just 0), (Nothing, Just 0.87), (Just "refund", Nothing), (Just "relevant", Just 4), (Nothing, Nothing)]]
-- [Passed,Failed,Measured 0.87,Labelled "refund",Measured 4.0,Errored]
-- >>> verdictOf (Just "timeout") (Just "pass") Nothing
-- Errored
verdictOf :: Maybe Text -> Maybe Text -> Maybe Double -> Verdict
verdictOf err label value
  | isJust err = Errored
  | word `elem` map Just ["pass", "passed", "true", "correct"] = Passed
  | word `elem` map Just failWords = Failed
  | otherwise = fromMaybe Errored $ (Measured <$> value) <|> (Labelled <$> nonEmptyT label)
  where
    word = T.toLower . T.strip <$> label


failWords :: [Text]
failWords = ["fail", "failed", "false", "incorrect"]


-- | The Explorer query that finds what an eval flagged, for the ones a query over single events can find.
failedQuery :: Giver -> Text -> Maybe Text
failedQuery giver name = case giver of
  BuiltIn ToolError -> Just "attributes.gen_ai.operation.name == \"execute_tool\" and status_code == \"ERROR\""
  BuiltIn ModelError -> Just $ "attributes.gen_ai.operation.name in (" <> T.intercalate ", " (map encodeText GenAI.inferenceOps) <> ") and status_code == \"ERROR\""
  BuiltIn (Truncated; Filtered; Looping; ContextPressure) -> Nothing
  Model _; Member _ -> result "== \"fail\"" -- the word 'evaluationEvent' writes
  Evaluator -> result $ "matches /^ *(" <> T.intercalate "|" failWords <> ") *$/" -- in any case, as 'verdictOf' reads it
  where
    result label = Just $ "name == " <> encodeText eventName <> " and attributes.gen_ai.evaluation.name == " <> encodeText name <> " and attributes.gen_ai.evaluation.score.label " <> label


eventName, humanSource, judgeSource :: Text
eventName = "gen_ai.evaluation.result"
humanSource = "human"
judgeSource = "monoscope"


-- | A person's rating or a judge's verdict as the event an evaluator would send, so one query reads both.
evaluationEvent :: Projects.ProjectId -> Evaluation -> Telemetry.OtelLogsAndSpans
evaluationEvent pid e = event{Telemetry.summary = Telemetry.generateSummary event}
  where
    event = base{Telemetry.context = (\c -> c{Telemetry.trace_id = Just e.traceId}) <$> base.context}
    base = Telemetry.mkSystemLog pid eventName Telemetry.SLInfo ("evaluation: " <> e.score.name <> " " <> verdictText e.score.verdict) attrs Nothing e.at
    attrs = fold $ jsonToMap $ nestedJsonFromDotNotation $ catMaybes fields
    fields =
      [ Just ("gen_ai.evaluation.name", AE.String e.score.name)
      , ("gen_ai.evaluation.score.label",) . AE.String <$> label
      , ("gen_ai.evaluation.score.value",) . AE.toJSON <$> value
      , ("gen_ai.evaluation.explanation",) . AE.String <$> e.score.reason
      , ("gen_ai.evaluation.evaluator.source",) . AE.String <$> source
      , ("monoscope.eval.kind",) . AE.String <$> kind
      , ("gen_ai.conversation.id",) . AE.String <$> e.conversation
      , ("user.id",) . AE.String <$> member
      ]
    (source, member, kind) = case e.giver of
      (Evaluator; BuiltIn _) -> (Nothing, Nothing, Nothing)
      Model k -> (Just judgeSource, Nothing, Just $ toUrlPiece k)
      Member uid -> (Just humanSource, Just uid, Nothing)
    (label, value) = case e.score.verdict of
      Passed -> (Just "pass", Just 1)
      Failed -> (Just "fail", Just 0)
      Measured v -> (Nothing, Just v)
      Labelled l -> (Just l, Nothing)
      Errored -> (Nothing, Nothing :: Maybe Double)


-- | Holds the time results were last recorded, so a held window ('Pages.LLM.windowKey') is never older than them.
resultsKey :: Projects.ProjectId -> Text
resultsKey pid = "llmResults:" <> pid.toText


recordEvaluations :: (DB es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es) => AuthContext -> Projects.ProjectId -> V.Vector Evaluation -> Eff es (Either Telemetry.WriteFailure ())
recordEvaluations ctx pid evals = do
  recorded <- Telemetry.bulkInsertOtelLogsAndSpansTF ctx.timefusionWrite $ Telemetry.mintOtelLogIds $ evaluationEvent pid <$> evals
  -- Outlives every held window ('TimePicker.cacheTtl' is at most 300 seconds).
  whenRight_ recorded \_ -> void $ QueryCache.tolerant "New LLM results not marked" $ QueryCache.shareCached (resultsKey pid) 600 =<< Time.currentTime
  pure recorded


evaluationCap, runCap, caseCap :: Int64
evaluationCap = 5000
runCap = 200
caseCap = 1000


-- | A number as its sender wrote it. Parsed here, not cast in SQL: one value that is no number would fail the whole query.
numberIn :: Maybe Text -> Maybe Double
numberIn = (GenAI.num . AE.String =<<)


-- | The window's scores, newest first, and a note when the cap cut them; @scope@ narrows them to one
-- conversation (its id and traces). A person who rates again, or a judge that judges
-- again (deleted and re-created under its name), replaces what it gave the conversation before.
-- "Happens" evals are left out: their stored verdicts are complete, and would use up the cap.
selectEvaluations :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Maybe (Text, [Text]) -> Eff es ([Evaluation], Text)
selectEvaluations pid from to scope =
  ( \rows ->
      ( ordNubOn scoreKey $ map evaluation rows
      , bool "" (" (newest " <> show evaluationCap <> " scores)") (length rows >= fromIntegral evaluationCap)
      )
  )
    <$> Hasql.withHasqlTimefusion
      ( Hasql.interp
          $ [HI.sql| SELECT timestamp, COALESCE(context___trace_id, ''), NULLIF(parent_id, ''), attributes___gen_ai___conversation___id,
              attributes -> 'gen_ai' -> 'evaluation' ->> 'name', attributes -> 'gen_ai' -> 'evaluation' ->> 'target',
              attributes -> 'gen_ai' -> 'evaluation' -> 'score' ->> 'label', attributes -> 'gen_ai' -> 'evaluation' -> 'score' ->> 'value',
              attributes -> 'gen_ai' -> 'evaluation' ->> 'explanation', attributes -> 'error' ->> 'type',
              attributes -> 'gen_ai' -> 'evaluation' -> 'evaluator' ->> 'source', attributes___user___id
            FROM otel_logs_and_spans
            WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp <= #{to} AND name = #{eventName}
              AND COALESCE(attributes -> 'monoscope' -> 'eval' ->> 'kind', '') <> #{toUrlPiece KindSignal} |]
          <> foldMap (\(key, traces) -> [HI.sql| AND (attributes___gen_ai___conversation___id = #{key} OR context___trace_id = ANY(#{V.fromList traces})) |]) scope
          <> [HI.sql| ORDER BY timestamp DESC LIMIT #{evaluationCap} |]
      )
  where
    scoreKey (e :: Evaluation) =
      ( e.score.name
      , e.giver
      , case e.giver of
          (Evaluator; BuiltIn _) -> Left (e.at, e.traceId, e.parentId, e.conversation, e.target)
          (Model _; Member _) -> Right (e.conversation <|> Just e.traceId)
      )
    evaluation (EvaluationRow at trId parentId conversation name target label value reason err source user) =
      Evaluation{score = Score (fromMaybe "score" name) (verdictOf err label $ numberIn value) (nonEmptyT reason), at, traceId = trId, parentId, conversation = nonEmptyT conversation, target, giver = if source == Just judgeSource then Model KindJudge else maybe Evaluator Member (user <* guard (source == Just humanSource))}


-- | A 'selectEvaluations' row, positionally as its query selects it.
data EvaluationRow = EvaluationRow UTCTime Text (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text)
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- | Which conversation each score belongs to: the one it names, else the one its trace is part of.
evaluationsOf :: [(Text, [Text])] -> [Evaluation] -> Map Text [Evaluation]
evaluationsOf conversations evals = M.fromListWith (<>) [(key, [e]) | e <- reverse evals, Just key <- [mfilter (`M.member` byKey) e.conversation <|> M.lookup e.traceId byTrace]]
  where
    byKey = M.fromList conversations
    byTrace = M.fromList [(t, key) | (key, traces) <- conversations, t <- traces]


-- | One eval's results for one target, newest first; every member's ratings are one eval.
data Results = Results {name :: Text, target :: Maybe Text, giver :: Giver, results :: NonEmpty Evaluation}


summarise :: [Evaluation] -> [Results]
summarise evals = [Results{..} | ((giver, name, target), results) <- M.toList $ M.fromListWith (<>) [((anyone e.giver, e.score.name, e.target), one e) | e <- reverse evals]]
  where
    anyone = \case Member _ -> Member ""; g -> g


-- | A set of verdicts at a glance: a pass rate, else an average, else its most common labels.
data Digest = PassRate Double | Average Double | Labels [(Text, Int)] | NoResult
  deriving stock (Eq, Show)


-- | >>> map digest [[Passed, Passed, Failed, Passed], [Measured 0.5, Measured 1, Errored], [Labelled "a", Labelled "b", Labelled "a"], [Errored]]
-- [PassRate 0.75,Average 0.75,Labels [("a",2),("b",1)],NoResult]
digest :: [Verdict] -> Digest
digest vs
  | Just xs <- nonEmpty [bool 0 1 (v == Passed) | v <- vs, v `elem` [Passed, Failed]] = PassRate $ average1 xs
  | Just xs <- nonEmpty [x | Measured x <- vs] = Average $ average1 xs
  | ls@(_ : _) <- [(l, 1) | Labelled l <- vs] = Labels $ sortWith (Down . snd) $ M.toList $ M.fromListWith (+) ls
  | otherwise = NoResult


-- | Two decimals at most, without trailing zeros.
--
-- >>> map formatScore [0.8666, 4, 0.5, 12.3456, -0.001]
-- ["0.87","4","0.5","12.35","0"]
formatScore :: Double -> Text
formatScore x = if trimmed == "-0" then "0" else trimmed
  where
    trimmed = T.dropWhileEnd (== '.') $ T.dropWhileEnd (== '0') $ showFFloat' 2 x


verdictText :: Verdict -> Text
verdictText = \case
  Passed -> "pass"
  Failed -> "fail"
  Measured x -> formatScore x
  Labelled l -> truncateText 40 l
  Errored -> "error"


-- | A failed result as its conversation's flag. An eval that names a problem is the flag; one that names a requirement failed it.
flagLabel :: Giver -> Text -> Text
flagLabel giver name = case giver of
  (BuiltIn _; Model KindSignal) -> name
  (Model KindJudge; Evaluator) -> name <> " failed"
  Member _ -> "Rated bad"


flagTone :: Giver -> BadgeColor
flagTone = \case
  BuiltIn (ToolError; ModelError) -> ErrorBadge
  BuiltIn (Truncated; Filtered; Looping; ContextPressure) -> WarningBadge
  Model KindSignal -> WarningBadge
  Model KindJudge; Evaluator; Member _ -> ErrorBadge


-- | A score as name and result; the reason is a hover away. People rate good or bad, not pass or fail.
scorePill_ :: Score -> Html ()
scorePill_ s = span_ (class_ "inline-flex min-w-0" : [term "data-tippy-content" r | r <- toList s.reason]) $ tonePill_ tone label
  where
    label
      | s.name == humanScore, s.verdict `elem` [Passed, Failed] = if s.verdict == Passed then "Rated good" else "Rated bad"
      | otherwise = truncateText 40 s.name <> " · " <> verdictText s.verdict
    tone = case s.verdict of
      Passed -> SuccessBadge
      Failed -> ErrorBadge
      Errored -> WarningBadge
      Measured _; Labelled _ -> NeutralBadge


digest_ :: Digest -> Html ()
digest_ = \case
  PassRate r -> div_ [class_ "flex items-center gap-2"] do
    div_ [class_ "h-1.5 flex-1 overflow-hidden rounded-full bg-fillWeak max-sm:hidden"] $ div_ [class_ "h-full rounded-full bg-fillNeutral-strong", style_ $ "width:" <> pctText r] ""
    span_ [class_ "w-[4.5rem] whitespace-nowrap text-right text-textWeak"] $ strong_ [class_ "font-medium tabular-nums text-textStrong"] (toHtml $ pctText r) >> " pass"
  Average x -> span_ [class_ "text-textWeak"] $ "avg " >> strong_ [class_ "font-medium tabular-nums text-textStrong"] (toHtml $ formatScore x)
  Labels ls -> div_ [class_ "flex flex-wrap gap-1"] do
    forM_ (take 3 ls) \(l, n) -> span_ [class_ "rounded bg-fillWeak px-1.5 py-0.5 text-xs text-textWeak"] $ toHtml (truncateText 24 l) >> " " >> span_ [class_ "tabular-nums text-textStrong"] (show n)
    when (length ls > 3) $ span_ [class_ "text-xs text-textWeak"] $ toHtml $ "+" <> show @Text (length ls - 3)
  NoResult -> dash_


dash_ :: Html ()
dash_ = span_ [class_ "text-textWeak"] "—"


number_ :: Text -> Html ()
number_ = span_ [class_ "tabular-nums text-textWeak"] . toHtml


-- * Rating a conversation


data RatingForm = RatingForm {rating :: Text, comment :: Maybe Text, trace :: Text, conversation :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


newtype Rated = Rated Score
  deriving stock (Show)


instance Outcome Rated where
  outcomeBody (Rated s) = ownRating_ (Just s)
  outcomeToast _ = Just "Rating saved"


data RatingRejection = RatingUnknown | RatingCommentTooLong | RatingNotSaved
  deriving stock (Eq, Show)


instance Refusal RatingRejection where
  refusalMessage = \case
    RatingUnknown -> "Choose Good or Bad"
    RatingCommentTooLong -> "Keep the comment under 2,000 characters"
    RatingNotSaved -> "Your rating was not saved. Try again."


humanScore :: Text
humanScore = "User rating"


conversationRatePostH :: Projects.ProjectId -> RatingForm -> ATAuthCtx (ActionResult RatingRejection Rated)
conversationRatePostH pid form = act do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  ctx <- ask @AuthContext
  now <- Time.currentTime
  let reason = nonEmptyT $ T.strip <$> form.comment
  if
    | maybe False ((> 2000) . T.length) reason -> pure $ Left RatingCommentTooLong
    | Just verdict <- M.lookup form.rating $ M.fromList [("good", Passed), ("bad", Failed)] -> do
        let score = Score humanScore verdict reason
        bimapF (const RatingNotSaved) (const $ Rated score)
          $ recordEvaluations ctx pid
          $ V.singleton Evaluation{score, at = now, traceId = form.trace, parentId = Nothing, conversation = nonEmptyT form.conversation, target = Nothing, giver = Member sess.user.id.toText}
    | otherwise -> pure $ Left RatingUnknown


-- | What a model gives when its answer settles neither way.
unsure :: Verdict
unsure = Labelled "unsure"


ownRating_ :: Maybe Score -> Html ()
ownRating_ scoreM = div_ [id_ "own-rating", role_ "status", class_ "empty:hidden"] $ whenJust scoreM (scoreRow_ "You")


scoreRow_ :: Text -> Score -> Html ()
scoreRow_ by s = div_ [class_ "flex flex-col gap-1"] do
  div_ [class_ "flex flex-wrap items-center justify-between gap-2"] $ scorePill_ s{reason = Nothing} >> span_ [class_ "text-xs text-textWeak"] (toHtml by)
  whenJust s.reason why_


why_ :: Text -> Html ()
why_ = p_ [class_ "text-xs text-textWeak whitespace-pre-wrap break-words line-clamp-6"] . toHtml


-- | Every eval's result for a conversation, what flagged it first and why, and the form that adds your rating.
-- Of the built-in evals only the @flags@ are given: a rule that found nothing goes without saying.
evalCard_ :: Projects.ProjectId -> Text -> Text -> Maybe Text -> [Evaluation] -> [Evaluation] -> Html ()
evalCard_ pid viewer trId conversation flags evals = do
  let (mine, others) = partition ((== Member viewer) . (.giver)) evals
      builtIn e = case e.giver of BuiltIn _ -> True; (Model _; Evaluator; Member _) -> False
      failure s = find ((== Failed) . (.score.verdict)) s.results
      (flagged, unflagged) = partition (isJust . failure) $ summarise $ filter builtIn flags <> others
      -- A long conversation is checked every turn: one line per evaluator.
      (repeated, single) = partition ((> 1) . length . (.results)) unflagged
      tally s = div_ [class_ "w-32 text-right text-xs"] $ digest_ $ digest $ map (.score.verdict) $ toList s.results
      times s = span_ [class_ "font-normal text-textWeak"] $ toHtml $ " × " <> show @Text (length s.results)
  when (null flags && all ((/= unsure) . (.score.verdict)) evals) $ p_ [class_ "text-xs text-textWeak"] "Nothing flagged"
  forM_ flagged \s -> div_ [class_ "flex flex-col gap-1"] do
    div_ [class_ "flex flex-wrap items-center justify-between gap-2 text-xs"] do
      span_ [class_ "min-w-0"] $ tonePill_ (flagTone s.giver) (flagLabel s.giver s.name) >> when (length s.results > 1) (times s)
      if length s.results > 1 then tally s else whenJust s.target $ span_ [class_ "text-textWeak"] . toHtml
    whenJust (failure s >>= (.score.reason)) why_
  forM_ repeated \s -> div_ [class_ "flex flex-wrap items-center justify-between gap-2"] $ span_ [class_ "min-w-0 truncate text-xs font-medium text-textStrong"] (toHtml s.name >> times s) >> tally s
  unless (null single) $ div_ [class_ "flex flex-wrap gap-1.5"] $ forM_ single $ scorePill_ . (.score) . head . (.results)
  ownRating_ $ (.score) <$> viaNonEmpty head mine
  form_ [class_ "flex flex-col gap-2", hxPost_ (urls.traces pid).llmConversationRatePost, hxTarget_ "#own-rating", hxSwap_ "outerHTML"] do
    input_ [type_ "hidden", name_ "trace", value_ trId]
    whenJust conversation \c -> input_ [type_ "hidden", name_ "conversation", value_ c]
    -- Enter would press the form's first button, Good.
    input_ [[__|on keydown[key is 'Enter'] halt|], type_ "text", name_ "comment", maxlength_ "2000", Aria.label_ "Why (optional)", placeholder_ "Why? (optional)", class_ "input input-sm w-full text-base sm:text-xs"]
    div_ [class_ "grid grid-cols-2 gap-2"] $ forM_ ([("good", "circle-check", "Good"), ("bad", "circle-xmark", "Bad")] :: [(Text, Text, Html ())]) \(v, icon, label) ->
      button_ [type_ "submit", name_ "rating", value_ v, class_ "btn btn-sm"] $ faSprite_ icon "regular" "h-3.5 w-3.5" >> label


-- * Experiments


-- | One run of a task over a dataset.
data Experiment = Experiment
  { spanId :: Text
  , traceId :: Text
  , started :: UTCTime
  , duration :: Int64
  , failed :: Bool
  , name :: Text
  , task :: Maybe Text
  , dataset :: Maybe Text
  , cases :: Maybe Double
  , passRate :: Maybe Double
  , cost :: Maybe Double
  -- ^ Its trace's model calls, evaluators' included. Nothing when runs share a trace, as the cost can't be split.
  , crashed :: Int64
  -- ^ Cases whose task raised. SDKs leave them out of the pass rate.
  }
  deriving stock (Show)


-- | @LastTwo@ of each dataset, so one that runs all day cannot push the others past the cap.
data Runs = EveryRun | RunsOf Text | LastTwo


-- | The window's runs, newest first and without their totals.
selectExperiments :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Runs -> Eff es [Experiment]
selectExperiments pid from to which =
  Hasql.withHasqlTimefusion
    $ map (\(spanId, trId, started, duration, failed, name, task, dataset, cases, rate) -> Experiment{traceId = trId, dataset = nonEmptyT dataset, cases = numberIn cases, passRate = numberIn rate, cost = Nothing, crashed = 0, ..})
    <$> Hasql.interp
      [HI.sql| SELECT span_id, trace_id, started, duration, failed, run_name, task, dataset, cases, pass_rate
        FROM (SELECT COALESCE(context___span_id, '') span_id, COALESCE(context___trace_id, '') trace_id, timestamp started, COALESCE(duration, 0) duration,
            COALESCE(status_code = 'ERROR', false) failed, COALESCE(attributes ->> 'name', name, 'experiment') run_name, attributes ->> 'task_name' task,
            attributes ->> 'dataset_name' dataset, attributes ->> 'n_cases' cases, attributes ->> 'assertion_pass_rate' pass_rate ^{rank}
          FROM otel_logs_and_spans
          WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp <= #{to} AND attributes___gen_ai___operation___name = 'experiment' ^{narrowed}) r
        ^{newest} ORDER BY started DESC LIMIT #{cap} |]
  where
    (narrowed, rank, newest, cap) = case which of
      EveryRun -> (mempty, mempty, mempty, runCap)
      RunsOf d -> ([HI.sql| AND attributes ->> 'dataset_name' = #{d} |], mempty, mempty, runCap)
      LastTwo -> ([HI.sql| AND attributes ->> 'dataset_name' <> '' |], [HI.sql| , row_number() OVER (PARTITION BY attributes ->> 'dataset_name' ORDER BY timestamp DESC) nth |], [HI.sql| WHERE nth <= 2 |], 10 * runCap)


-- | The traces of the window's experiments, and of those a day before it that may still be running in it.
-- Few projects run any, and finding that out raw is a scan of cold storage (58s for 30 days), so
-- TimeFusion's @gen_ai_1m@ tier names the hours that hold one, and only those are read raw. Whole hours
-- and literal bounds keep the first query on the tier, so both are built as text from a UUID and numbers.
-- A day's window holds little cold storage: asked for its traces at once, it takes a third of the two queries' time.
experimentTraces :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es (Set Text)
experimentTraces pid from to = Hasql.withHasqlTimefusion do
  ranges <-
    if last' - first' <= 49 * 3600
      then pure [(first', last')]
      else spans . map hour <$> Hasql.interp (rawSql $ "SELECT time_bucket('1 hour', timestamp) AS h " <> experiments first' last' <> " GROUP BY h")
  if null ranges
    then pure mempty
    else fromList <$> Hasql.interp (rawSql $ T.intercalate " UNION " ["SELECT DISTINCT context___trace_id " <> experiments start end <> " AND context___trace_id <> ''" | (start, end) <- ranges])
  where
    (first', last') = (hour from - 86400, hour to + 3600)
    hour t = 3600 * floor (utcTimeToPOSIXSeconds t / 3600) :: Int64
    -- A range per day, so there are few to plan and no day without an experiment is read.
    spans hs = M.elems $ M.fromListWith (\(a, b) (c, d) -> (min a c, max b d)) [(h `div` 86400, (h, h + 3600)) | h <- hs]
    experiments start end = "FROM otel_logs_and_spans WHERE project_id = '" <> pid.toText <> "' AND timestamp >= to_timestamp_micros(" <> show (start * 1000000) <> ") AND timestamp < to_timestamp_micros(" <> show (end * 1000000) <> ") AND attributes___gen_ai___operation___name = 'experiment'"


-- | How often each dataset ran in the window.
countRuns :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es (Map Text Int64)
countRuns pid from to =
  Hasql.withHasqlTimefusion
    $ M.fromList
    <$> Hasql.interp
      [HI.sql| SELECT attributes ->> 'dataset_name', count(*)::bigint FROM otel_logs_and_spans
        WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp <= #{to} AND attributes___gen_ai___operation___name = 'experiment'
          AND attributes ->> 'dataset_name' <> ''
        GROUP BY 1 |]


-- | Adds cost and crashes to @wanted@; @runs@, all of the window's, tells which of them share a trace.
withTotals :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> [Experiment] -> [Experiment] -> Eff es [Experiment]
withTotals pid runs wanted = Hasql.withHasqlTimefusion do
  totals <- case nonEmpty wanted of
    Nothing -> pure []
    Just rs ->
      Hasql.interp @[(Text, Text, Maybe Double, Int64)]
        [HI.sql| SELECT context___trace_id, COALESCE(CASE WHEN status_code = 'ERROR' AND attributes ->> 'case_name' IS NOT NULL THEN parent_id END, ''),
            sum(CASE WHEN attributes___gen_ai___operation___name = ANY(#{V.fromList GenAI.inferenceOps}) THEN attributes___gen_ai___usage___cost END),
            sum(CASE WHEN status_code = 'ERROR' AND attributes ->> 'case_name' IS NOT NULL THEN 1 ELSE 0 END)::bigint
          FROM otel_logs_and_spans
          WHERE project_id = #{pid.toText} AND timestamp >= #{F1.minimum $ fmap (.started) rs} AND timestamp <= #{F1.maximum $ fmap runEnd rs}
            AND context___trace_id = ANY(#{V.fromList $ ordNub $ map (.traceId) wanted})
          GROUP BY 1, 2 |]
  let costs = M.fromListWith (+) [(trId, c) | (trId, _, Just c, _) <- totals]
      crashes = M.fromListWith (+) [((trId, parent), n) | (trId, parent, _, n) <- totals]
      runsIn = M.fromListWith (+) [(r.traceId, 1 :: Int) | r <- runs]
  pure [r{cost = guard (M.lookup r.traceId runsIn == Just 1) *> M.lookup r.traceId costs, crashed = M.findWithDefault 0 (r.traceId, r.spanId) crashes} | r <- wanted]


data Case = Case
  { id :: Text
  , at :: UTCTime
  , name :: Text
  , input :: Text
  , expected :: Maybe Text
  , output :: Maybe Text
  , duration :: Int64
  , failed :: Maybe Text
  -- ^ Why the task itself raised.
  , scores :: [Score]
  }
  deriving stock (Show)


selectCases :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> Experiment -> Eff es [Case]
selectCases pid run =
  mapMaybe caseOf
    <$> Hasql.withHasqlTimefusion
      ( Hasql.interp
          [HI.sql| SELECT id::text, timestamp, COALESCE(duration, 0), COALESCE(status_code = 'ERROR', false), status_message, attributes
            FROM otel_logs_and_spans
            WHERE project_id = #{pid.toText} AND timestamp >= #{run.started} AND timestamp <= #{runEnd run} AND context___trace_id = #{run.traceId} AND parent_id = #{run.spanId}
            AND attributes ->> 'case_name' IS NOT NULL
            ORDER BY timestamp LIMIT #{caseCap} |]
      )


runEnd :: Experiment -> UTCTime
runEnd run = addUTCTime (fromIntegral run.duration / 1e9 + 1) run.started


-- | A child span is a case when it names one; the report evaluators beside them do not.
caseOf :: (Text, UTCTime, Int64, Bool, Maybe Text, Maybe (AesonText (Map Text AE.Value))) -> Maybe Case
caseOf (rowId, at, spanTime, errored, message, unAesonTextMaybe -> attrs) = do
  name <- jsonAsText <$> field "case_name"
  pure
    Case
      { id = rowId
      , at
      , name
      , input = maybe "" jsonAsText $ field "inputs"
      , expected = shown "expected_output"
      , output = shown "output"
      , duration = maybe spanTime (round . (* 1e9)) $ field "task_duration" >>= GenAI.num
      , failed = fromMaybe "The task raised an error" (nonEmptyT message) <$ guard errored
      , scores = foldMap (caseScores . fromMaybe AE.Null . field) ["assertions", "scores", "labels"]
      }
  where
    field k = M.lookup k =<< attrs
    shown k = nonEmptyT $ jsonAsText <$> field k


-- | A case's results by evaluator name. SDKs send the map as an object or as its JSON text.
--
-- >>> caseScores "{\"exact\":{\"value\":false,\"reason\":\"off by one\"},\"tone\":{\"value\":\"polite\"},\"recall\":{\"value\":0.5,\"reason\":null}}"
-- [Score {name = "exact", verdict = Failed, reason = Just "off by one"},Score {name = "recall", verdict = Measured 0.5, reason = Nothing},Score {name = "tone", verdict = Labelled "polite", reason = Nothing}]
-- >>> caseScores AE.Null
-- []
caseScores :: AE.Value -> [Score]
caseScores v = [Score name verdict (nonEmptyT $ jsonAsText <$> M.lookup "reason" result) | (name, jsonToMap -> Just result) <- M.toAscList $ fold $ jsonToMap =<< GenAI.json v, Just verdict <- [M.lookup "value" result >>= verdictIn]]
  where
    verdictIn = \case
      AE.Bool b -> Just $ bool Failed Passed b
      AE.String l -> Just $ Labelled l
      n@(AE.Number _) -> Measured <$> GenAI.num n
      _ -> Nothing


-- | How a case moved against the same case in the baseline. Only pass and fail settle it: whether a
-- higher number is better depends on the evaluator, so a measurement shows its difference instead.
-- A failure the baseline never had a result for, such as a new evaluator's, is not compared.
data Change = Regressed | StillFailing | Improved | Unchanged | NotCompared
  deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | >>> import Data.Time (UTCTime (UTCTime), fromGregorian)
-- >>> let c v err = Case "" (UTCTime (fromGregorian 2026 1 1) 0) "a" "" Nothing Nothing 0 err [Score "exact" v Nothing]
-- >>> map (uncurry changeOf) [(Just $ c Passed Nothing, c Failed Nothing), (Just $ c Failed Nothing, c Passed Nothing), (Just $ c Failed Nothing, c Failed Nothing), (Just $ c Passed Nothing, c Passed (Just "boom")), (Nothing, c Passed Nothing)]
-- [Regressed,Improved,StillFailing,Regressed,NotCompared]
-- >>> let scored scores = Case "" (UTCTime (fromGregorian 2026 1 1) 0) "a" "" Nothing Nothing 0 Nothing [Score n v Nothing | (n, v) <- scores]
-- >>> changeOf (Just $ scored [("exact", Passed)]) (scored [("exact", Passed), ("new", Failed)])
-- NotCompared
changeOf :: Maybe Case -> Case -> Change
changeOf baseline c = case baseline of
  Nothing -> NotCompared
  Just b
    | any (`elem` passes b) (failures c) -> Regressed
    | any (`elem` passes c) (failures b) -> Improved
    | null (failures c) -> Unchanged
    | any (`elem` failures b) (failures c) -> StillFailing
    | otherwise -> NotCompared


-- | What failed, and what passed, in a case: an evaluator by name, or the task itself.
failures, passes :: Case -> [Maybe Text]
failures c = [Nothing | isJust c.failed] <> [Just s.name | s <- c.scores, s.verdict == Failed]
passes c = [Nothing | isNothing c.failed] <> [Just s.name | s <- c.scores, s.verdict == Passed]


data ExperimentDetail = ExperimentDetail {pid :: Projects.ProjectId, window :: TimePicker.TimeWindow, run :: Maybe Experiment, cases :: [Case], baseline :: Maybe (Experiment, [Case]), others :: [Experiment], origins :: Map Text Text}
-- ^ @origins@: a link to the conversation each saved case came from, by the case's name.


-- | The conversation a case was saved from. Cases outlive any recent window, so it opens on the month before the save.
originUrl :: Projects.ProjectId -> Library.DatasetCase -> Maybe Text
originUrl pid c = c.conversation <&> \k -> (urls.traces pid).llmConversationGetH k (Just $ formatUTC $ addUTCTime (negate $ 30 * nominalDay) c.savedAt) (Just $ formatUTC $ addUTCTime nominalDay c.savedAt) Nothing


newtype ExperimentGet = ExperimentPage (PageCtx ExperimentDetail)
  deriving newtype (ToHtml)


-- | One run, against the previous run of its dataset (of its task, when it names none) unless @baseline@ names another (or "none").
experimentGetH :: Projects.ProjectId -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders ExperimentGet)
experimentGetH pid key baselineP fromP toP sinceP = do
  (_, _, bw) <- mkPageCtx pid
  window <- mkWindowOr "30D" fromP toP sinceP
  runs <- selectExperiments pid window.fromTime window.toTime EveryRun
  let found = find ((== key) . (.spanId)) runs
      others = [r | r <- runs, Just x <- [found], r.dataset == x.dataset, isJust x.dataset || r.task == x.task, r.spanId /= x.spanId]
      chosen = case nonEmptyT baselineP of
        Just k -> find ((== k) . (.spanId)) others
        Nothing -> found >>= \x -> find ((< x.started) . (.started)) others
      originsOf name = Library.datasetByName pid name >>= maybe (pure []) (Library.datasetCases (Just 0) . (.id)) <&> \cs -> M.fromList [(c.name, url) | c <- cs, Just url <- [originUrl pid c]]
  ((origins, (run, cases)), baseline) <-
    concurrently
      (concurrently (maybe (pure mempty) originsOf $ found >>= (.dataset)) $ concurrently (listToMaybe <$> withTotals pid runs (toList found)) $ maybe (pure []) (selectCases pid) found)
      (traverse (traverseToSnd (selectCases pid)) chosen)
  addRespHeaders
    $ ExperimentPage
    $ PageCtx
      bw
        { pageTitle = "LLM & Agents"
        , pageTitleUrl = Just $ windowed window ((urls.traces pid).llmGetH (Just "experiments") Nothing Nothing Nothing Nothing Nothing Nothing Nothing) Nothing
        , pageTitleSuffix = Just $ maybe "Experiment" (truncateText 60 . (.name)) run
        , menuItem = Just "LLM & Agents"
        }
      ExperimentDetail{pid, window, run, cases, baseline, others, origins}


instance ToHtml ExperimentDetail where
  toHtml = toHtmlRaw . experimentDetail_
  toHtmlRaw = toHtml


experimentDetail_ :: ExperimentDetail -> Html ()
experimentDetail_ d = div_ [class_ "mx-auto flex w-full max-w-7xl flex-col gap-5 p-4"] $ case d.run of
  Nothing -> callout_ WarningBadge Nothing "This experiment is not in the selected time range."
  Just run -> do
    header_ [class_ "flex flex-wrap items-end justify-between gap-3"] do
      div_ [class_ "flex min-w-0 flex-col gap-1"] do
        h2_ [class_ "text-xl font-semibold text-textStrong break-words"] $ toHtml run.name
        p_ [class_ "text-sm text-textWeak"] do
          whenJust run.dataset \name -> "Run of " >> a_ [class_ "text-textBrand hover:underline", href_ $ (urls.traces d.pid).llmDatasetGetH name] (toHtml name) >> " · "
          toHtml $ T.intercalate " · " $ catMaybes [Just $ bool "" "first " (length d.cases >= fromIntegral caseCap) <> countNoun (length d.cases) "case", Just $ toText $ getDurationNSMS $ fromIntegral run.duration, GenAI.formatUsd <$> run.cost]
      div_ [class_ "flex flex-wrap items-end gap-2"] do
        unless (null d.others) $ form_ [class_ "flex items-center gap-2", method_ "get"] do
          forM_ (TimePicker.rangePairs $ TimePicker.TimePicker d.window.sinceQuery d.window.fromQuery d.window.toQuery) \(k, v) -> input_ [type_ "hidden", name_ k, value_ v]
          label_ [Lucid.for_ "baseline", class_ "whitespace-nowrap text-sm text-textWeak"] "Compare with"
          select_ [id_ "baseline", name_ "baseline", class_ "select select-sm max-w-64 text-base sm:text-xs", [__|on change call my.form.requestSubmit()|]] do
            option_ [value_ "none"] "Nothing"
            forM_ d.others \r -> option_ (value_ r.spanId : [selected_ "" | Just r.spanId == ((.spanId) . fst <$> d.baseline)]) $ toHtml $ truncateText 40 r.name <> " · " <> fmtDate "%Y-%m-%d %H:%M UTC" r.started
        a_ (class_ "btn btn-sm" : LogItem.traceLinkAttrs_ d.pid run.traceId run.started) $ faSprite_ "diagram-project" "regular" "h-3.5 w-3.5" >> "Open trace"
    div_ [class_ "flex flex-wrap items-start gap-x-8 gap-y-3 rounded-xl border border-strokeWeak bg-bgRaised p-4"] do
      let was now = foldMap \b -> if b == now then "unchanged" else "was " <> b
          crashes = show @Text . length . filter (isJust . (.failed))
      forM_ evaluators \(name, now, before) -> result_ name (resultText now) $ was (resultText now) $ resultText <$> before
      -- Crashed cases have no scores, so without this a run that crashes more can look better.
      when (any (isJust . (.failed)) $ d.cases <> maybe [] snd d.baseline) $ result_ "Crashed cases" (crashes d.cases) $ was (crashes d.cases) $ crashes . snd <$> d.baseline
      when (null evaluators) $ p_ [class_ "text-sm text-textWeak"] "No evaluator scored this run."
    when (isJust d.baseline)
      $ p_ [class_ "flex flex-wrap items-center gap-2 text-sm text-textWeak", role_ "status"]
      $ if all ((`notElem` moved) . fst) compared
        then "No case changed between passing and failing."
        else forM_ moved \c -> let n = length $ filter ((== c) . fst) compared in when (n > 0) $ changePill_ c >> toHtml (countNoun n "case")
    toHtml
      Table
        { columns = caseColumns
        , rows = V.fromList compared
        , features =
            def
              { rowAttrs = Just \(_, (c, _)) -> class_ "align-top" : maybe [] (\u -> drawerRowAttrs_ ((urls.logExplorer d.pid).logExplorerItemDetailedGet u c.at Nothing Nothing Nothing False)) (UUID.fromText c.id)
              }
        , config = def{renderAsTable = True}
        }
  where
    moved = [Regressed, Improved]
    baselineCases = M.fromList [(c.name, c) | c <- maybe [] snd d.baseline]
    compared = sortWith fst [(changeOf before c, (c, before)) | c <- d.cases, let before = M.lookup c.name baselineCases]
    byEvaluator cs = M.fromListWith (<>) [(s.name, [s.verdict]) | c <- reverse cs, s <- reverse c.scores]
    baselineVerdicts = byEvaluator $ maybe [] snd d.baseline
    evaluators = [(name, digest vs, digest <$> M.lookup name baselineVerdicts) | (name, vs) <- M.toList $ byEvaluator d.cases]
    resultText = \case
      PassRate r -> pctText r
      Average x -> formatScore x
      Labels ls -> maybe "—" (\(l, n) -> truncateText 24 l <> " " <> pctText (fromIntegral n / fromIntegral (sum $ map snd ls))) $ viaNonEmpty head ls
      NoResult -> "—"

    result_ :: Text -> Text -> Text -> Html ()
    result_ label value sub = div_ [class_ "flex min-w-24 flex-col gap-0.5"] do
      span_ [class_ "text-xs font-medium text-textWeak"] $ toHtml label
      span_ [class_ "text-xl font-semibold tabular-nums text-textStrong"] $ toHtml value
      span_ [class_ "text-xs tabular-nums text-textWeak"] $ toHtml sub

    caseColumns :: [Column (Change, (Case, Maybe Case))]
    caseColumns =
      [ col "Case" (\(change, (c, _)) -> div_ [class_ "flex min-w-0 flex-col gap-1"] $ span_ [class_ "font-medium text-textStrong break-words"] (toHtml c.name) >> changePill_ change >> whenJust (M.lookup c.name d.origins) \url -> a_ [class_ "w-fit py-1 text-xs text-textBrand hover:underline", href_ url, term "hx-on:click" "event.stopPropagation()"] "Original conversation") & withAttrs [class_ "w-48"]
      ]
        -- A case saved here is named after its input, so the column would only repeat the names.
        <> [col "Input" (\(_, (c, _)) -> text_ c.input) & withAttrs [class_ "min-w-48"] | any (\c -> c.input /= c.name) d.cases]
        <> [ col "Output" (\(_, (c, _)) -> maybe (maybe dash_ text_ c.output) (span_ [class_ "text-textError"] . toHtml . truncateText 200) c.failed) & withAttrs [class_ "min-w-48"]
           , col "Expected" (\(_, (c, _)) -> maybe dash_ text_ c.expected) & withAttrs [class_ "min-w-48 max-lg:hidden"]
           , col "Scores" (\(_, (c, before)) -> div_ [class_ "flex flex-wrap gap-1"] $ forM_ c.scores \s -> scorePill_ s >> whenJust (movedFrom s =<< before) (span_ [class_ "text-xs tabular-nums text-textWeak"] . toHtml)) & withAttrs [class_ "min-w-48"]
           , col "Time" (\(_, (c, _)) -> span_ [class_ "tabular-nums text-textWeak"] $ toHtml $ getDurationNSMS $ fromIntegral c.duration) & withAttrs [class_ "w-20 text-right max-md:hidden"]
           ]
    text_ = span_ [class_ "line-clamp-3 whitespace-pre-wrap break-words text-xs text-textStrong"] . toHtml . truncateText 600
    movedFrom s before = find ((== s.name) . (.name)) before.scores >>= \old -> ("was " <> verdictText old.verdict) <$ guard (old.verdict /= s.verdict)


changePill_ :: Change -> Html ()
changePill_ = \case
  Regressed -> tonePill_ ErrorBadge "Regressed"
  Improved -> tonePill_ SuccessBadge "Improved"
  StillFailing -> tonePill_ NeutralBadge "Still failing"
  Unchanged; NotCompared -> pass


-- | Why a run's pass rate is not the whole story.
runBadge_ :: Experiment -> Html ()
runBadge_ r
  | r.crashed > 0 = tonePill_ ErrorBadge $ show r.crashed <> " crashed"
  | otherwise = when r.failed $ tonePill_ ErrorBadge "Error"


-- | With each run's dataset or, on a dataset's own page, how it changed from the run before.
experimentColumns :: Maybe (Experiment -> Maybe Int) -> [Column Experiment]
experimentColumns change =
  [ col
      "Experiment"
      ( \r -> div_ [class_ "flex min-w-0 flex-col"] do
          span_ [class_ "flex items-center gap-2 font-medium text-textStrong"] $ span_ [class_ "truncate"] (toHtml r.name) >> runBadge_ r
          whenJust (mfilter (/= r.name) r.task) $ span_ [class_ "truncate text-xs text-textWeak"] . toHtml
      )
      & fillCol
  ]
    <> [col "Dataset" (maybe dash_ (span_ [class_ "block truncate text-textWeak"] . toHtml) . (.dataset)) & withAttrs [class_ "w-48 whitespace-nowrap max-md:hidden"] | isNothing change]
    <> [col "Passed" (maybe dash_ (digest_ . PassRate) . (.passRate)) & withAttrs [class_ "sm:min-w-44"]]
    <> [col "Change" (change_ . ofRun) & withAttrs [class_ "w-24 whitespace-nowrap text-right"] | ofRun <- toList change]
    <> [ col "Cases" (maybe dash_ (number_ . prettyPrintCount . round) . (.cases)) & withAttrs [class_ "w-16 text-right"]
       , col "Cost" (maybe dash_ (number_ . GenAI.formatUsd) . (.cost)) & withAttrs [class_ "w-20 text-right max-md:hidden"]
       , col "Time" (number_ . toText . getDurationNSMS . fromIntegral . (.duration)) & withAttrs [class_ "w-20 whitespace-nowrap text-right max-md:hidden"]
       , col "Started" (localTimeFmt_ "MMM dd, HH:mm" . (.started)) & withAttrs [class_ "w-32 whitespace-nowrap max-md:hidden"]
       ]


-- | How far each run's pass rate moved from the run after it in the list, in points. SDKs leave crashed cases out
-- of the rate, so a run with any does not compare.
--
-- >>> import Data.Time (UTCTime (UTCTime), fromGregorian)
-- >>> let run r c = Experiment{spanId = "", traceId = "", started = UTCTime (fromGregorian 2026 1 1) 0, duration = 0, failed = False, name = "", task = Nothing, dataset = Nothing, cases = Nothing, passRate = r, cost = Nothing, crashed = c}
-- >>> passChanges [run (Just 0.83) 0, run (Just 0.17) 0, run (Just 0.5) 1, run (Just 0.5) 0]
-- [Just 66,Nothing,Nothing,Nothing]
passChanges :: [Experiment] -> [Maybe Int]
passChanges runs = zipWith moved runs (map Just (drop 1 runs) <> [Nothing])
  where
    moved :: Experiment -> Maybe Experiment -> Maybe Int
    moved now beforeM = do
      before <- beforeM
      guard $ all (\(r :: Experiment) -> r.crashed == 0 && not r.failed) [now, before]
      (\a b -> round $ 100 * (a - b)) <$> now.passRate <*> before.passRate


change_ :: Maybe Int -> Html ()
change_ = maybe dash_ \n ->
  if
    | n > 0 -> span_ [class_ "text-xs tabular-nums text-textSuccess"] $ toHtml $ "+" <> show @Text n <> " pts"
    | n < 0 -> span_ [class_ "text-xs tabular-nums text-textError"] $ toHtml $ "−" <> show @Text (abs n) <> " pts"
    | otherwise -> span_ [class_ "text-xs text-textWeak"] "No change"
