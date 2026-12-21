module Start (
  startApp,
)
where

import Configuration.Dotenv qualified as Dotenv
import Control.Exception.Safe qualified as Safe
import Data.Effectful.CodeReview.Types (mkRevision, revisionText)
import Data.Text qualified as T
import OpenTelemetry.Metric (initializeGlobalMeterProvider, shutdownMeterProvider)
import OpenTelemetry.Trace (Tracer, TracerOptions (..), getGlobalTracerProvider, initializeGlobalTracerProvider, makeTracer, shutdownTracerProvider)
import Relude
import System.Environment (setEnv)
import System.Server qualified as Server


-- >>> buildAttributes "dev" "service.name=api"
-- "service.name=api"
-- >>> let rev = T.replicate 40 "a"
-- >>> buildAttributes rev "" == "service.version=" <> rev <> ",vcs.ref.head.revision=" <> rev
-- True
-- >>> buildAttributes rev "service.version=v2,vcs.ref.head.revision=from-ci"
-- "service.version=v2,vcs.ref.head.revision=from-ci"
buildAttributes :: Text -> Text -> Text
buildAttributes commit attrs = case mkRevision commit of
  Left _ -> attrs
  Right sha ->
    let keys = map (T.strip . T.takeWhile (/= '=')) $ T.splitOn "," attrs
     in T.intercalate "," $ filter (not . T.null) $ attrs : [k <> "=" <> revisionText sha | k <- ["service.version", "vcs.ref.head.revision"], k `notElem` keys]


startApp :: IO ()
startApp = do
  _ <- Safe.try (Dotenv.loadFile Dotenv.defaultConfig) :: IO (Either SomeException ())
  whenJustM (lookupEnv "GIT_HASH") \commit -> do
    let name = "OTEL_RESOURCE_ATTRIBUTES"
    attrs <- maybe "" toText <$> lookupEnv name
    let tagged = buildAttributes (toText commit) attrs
    when (tagged /= attrs) $ setEnv name $ toString tagged
  withTracer \_tracer ->
    withMeter $ getGlobalTracerProvider >>= Server.runMonoscope
  where
    withTracer :: ((TracerOptions -> Tracer) -> IO c) -> IO c
    withTracer f =
      Safe.bracket
        initializeGlobalTracerProvider
        (\tp -> void $ shutdownTracerProvider tp Nothing)
        (\tracerProvider -> f $ makeTracer tracerProvider "monoscope-server")

    -- Metric instruments live in 'Pkg.Metrics' and pull from the global
    -- meter provider lazily; init here so the global is set before the
    -- first 'histogramRecord'. Reads OTEL_METRICS_EXPORTER / interval env
    -- vars (defaults: otlp, 60s).
    withMeter :: IO c -> IO c
    withMeter action =
      Safe.bracket
        initializeGlobalMeterProvider
        (\mp -> void $ shutdownMeterProvider mp Nothing)
        (const action)
