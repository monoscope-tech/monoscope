-- | The report agent as an HTTP endpoint for `monoscope llm-datasets run`: each case's input is a made-up
-- project's telemetry, the answer what its team would be sent. The prompt, tools, model, stores and
-- clock are real, so two runs of a case differ.
module Pkg.ReportExperiment (serve) where

import Control.Lens ((.~))
import Data.Aeson qualified as AE
import Data.Map.Strict qualified as Map
import Data.ProtoLens (defMessage)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 (nextRandom)
import Models.Apis.Issues qualified as Issues
import Network.HTTP.Types (hContentType, status200, status400, status500)
import Network.Wai (responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp qualified as Warp
import OpenTelemetry.Trace (getGlobalTracerProvider)
import Pkg.AI qualified as AI
import Pkg.TestUtils
import Proto.Opentelemetry.Proto.Logs.V1.Logs qualified as PL
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Proto.Opentelemetry.Proto.Trace.V1.Trace_Fields qualified as PTF
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (runBackground)
import Web.Routes (mcpProjectTools)


newtype Case = Case {input :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | One kind of event and how often it happened in the report's period and in the one before: a request when it
-- has a path, else a log.
data Happening = Happening
  { body :: Maybe Text
  , level :: Maybe Text
  , path :: Maybe Text
  , status :: Maybe Int
  , attributes :: Maybe (Map Text Text)
  , previous :: Int
  , current :: Int
  }
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | Answers this machine only: each case spends the model key.
serve :: Warp.Port -> IO ()
serve port = withTestResources \tr -> Warp.runSettings (Warp.setPort port $ Warp.setHost "127.0.0.1" Warp.defaultSettings) \request respond -> do
  sent <- strictRequestBody request
  let reply status = respond . responseLBS status [(hContentType, "application/json")]
  case AE.eitherDecode @Case sent >>= AE.eitherDecodeStrictText . (.input) of
    Left e -> reply status400 $ AE.encode e
    Right happenings -> answer tr happenings >>= either (reply status500 . AE.encode) (\text -> reply status200 $ AE.encode $ AE.object ["output" AE..= text])


answer :: TestResources -> [Happening] -> IO (Either Text Text)
answer tr happenings = do
  now <- getCurrentTime
  pid <- createTestProject tr "Shop"
  apiKey <- createTestAPIKey tr pid "report-experiment"
  for_ happenings \h -> for_ ([(h.previous, 14), (h.current, 7)] :: [(Int, NominalDiffTime)]) \(count, daysBack) ->
    ingestHappening tr apiKey h [addUTCTime (86400 * (7 * (fromIntegral i + 0.5) / fromIntegral count - daysBack)) now | i <- [0 .. count - 1]]
  tp <- getGlobalTracerProvider
  let window = Issues.reportWindow 7 now
      env = tr.trATCtx.config
      config = AI.reportConfig window (AI.defaultAgenticConfig pid){AI.projectTools = Just mcpProjectTools, AI.sourceConfig = Just env, AI.timezone = Just "UTC"}
  runBackground tr.trLogger tr.trATCtx tp (AI.runAgenticChatWithHistory config (Issues.weeklyReportTemplate.prompt <> "\n\nRun this report now.") env.openaiModel env.openaiApiKey) <&> fmap \result ->
    case fst <$> AI.reportRunAnswer pid window result of
      Nothing -> "Not a report: " <> result.response
      Just digest | null digest.highlights -> "Nothing is sent this week."
      Just digest -> AI.digestMarkdown digest []


ingestHappening :: TestResources -> Text -> Happening -> [UTCTime] -> IO ()
ingestHappening tr apiKey h times = case h.path of
  Just path -> do
    let failed = any (>= 500) h.status
        attrs = ("http.request.method", "GET") : ("url.path", path) : ("http.route", path) : [("http.response.status_code", show s) | Just s <- [h.status]] <> extra
    requests <- forM times \at -> do
      hex <- T.filter (/= '-') . UUID.toText <$> nextRandom
      pure $ mkSpanRequest hex (T.take 16 hex) Nothing ("GET " <> path) [] (guard failed $> (defMessage & (PTF.code .~ PT.Status'STATUS_CODE_ERROR))) (map (uncurry mkAttr) attrs) (mkResource apiKey []) at
    unless (null requests) $ ingestSpanReq tr $ mergeSpanRequests requests
  Nothing -> for_ times $ ingestLogRecord tr apiKey (severity $ fromMaybe "INFO" h.level) (fold h.body) extra
  where
    extra = foldMap Map.toList h.attributes
    severity = \case
      "ERROR" -> ("ERROR", PL.SEVERITY_NUMBER_ERROR)
      "WARN" -> ("WARN", PL.SEVERITY_NUMBER_WARN)
      level -> (level, PL.SEVERITY_NUMBER_INFO)
