-- | Drives the real CLI binary's code path in-process. Lives in the test suite
-- rather than "Pkg.TestUtils" because it straddles both packages: the CLI is
-- 'monoscope-cli' (which must never link libpq) while the fake transport routes
-- into lib:monoscope's servant handlers.
module CLI.Harness (runCLILifecycle, runCLILifecycleLive, runCLILifecyclePicking, runCLILifecycleRecording, withCliBin) where

import CLI.Core (runIngestion)
import CLI.Main qualified as CLIMain
import CLI.UI (Picker, runPicker, runPickerWith)
import Data.Effectful.AgentWorkspace qualified as Workspace
import Data.Effectful.Wreq (HTTP, runHTTPRecordWith, runHTTPWreq)
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Data.Version (makeVersion)
import Effectful (Eff, IOE, runEff)
import Effectful.Environment (runEnvironment)
import Effectful.FileSystem (runFileSystem)
import Options.Applicative qualified as OA
import Pkg.TestUtils
import System.Directory (doesFileExist)
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO.Silently qualified as Silently
import System.Process (readProcess)
import UnliftIO.Exception (bracket_, try)


-- | Drive the real CLI top-down: the actual optparse parser, the actual command
-- pipeline, with the HTTP effect routed to handlers via 'runHTTPtoServant'.
-- Returns captured stdout plus the exit code (a command's @exitFailure@ surfaces
-- as @ExitFailure 1@; anything else as 'ExitSuccess'). Pass @--json@ in args for
-- deterministic output regardless of TTY state.
runCLILifecycle :: TestResources -> [String] -> IO (ExitCode, Text)
runCLILifecycle tr = runCLILifecycleWith (runEff . runHTTPtoServant tr) runPicker


runCLILifecycleLive :: [String] -> IO (ExitCode, Text)
runCLILifecycleLive = runCLILifecycleWith (runEff . runHTTPWreq) runPicker


-- | The requests a command sends, each answered with @reply@.
runCLILifecycleRecording :: Text -> [String] -> IO ([(Text, LByteString)], (ExitCode, Text))
runCLILifecycleRecording reply args = do
  sent <- newIORef []
  result <- runCLILifecycleWith (runEff . runHTTPRecordWith (const reply) sent) runPicker args
  (,result) . reverse <$> readIORef sent


runCLILifecyclePicking :: TestResources -> (Text -> [(Text, Text)] -> IO (Maybe Text)) -> [String] -> IO (ExitCode, Text)
runCLILifecyclePicking tr choose =
  runCLILifecycleWith
    (runEff . runHTTPtoServant tr)
    (runPickerWith (pure True) (\title items -> liftIO $ choose title items))


runCLILifecycleWith :: (Eff '[HTTP, IOE] () -> IO ()) -> (Eff '[Picker, HTTP, IOE] () -> Eff '[HTTP, IOE] ()) -> [String] -> IO (ExitCode, Text)
runCLILifecycleWith interpretHTTP interpretPicker args = do
  -- MONOSCOPE_TEST_API_KEY lets a test inject a real project key (needed by
  -- ingestion paths that authenticate the key, e.g. send-event → OTLP).
  key <- fromMaybe "test-key" <$> lookupEnv "MONOSCOPE_TEST_API_KEY"
  bracket_
    (setEnv "MONOSCOPE_API_KEY" key >> setEnv "MONOSCOPE_PROJECT" (UUID.toString UUID.nil))
    (unsetEnv "MONOSCOPE_API_KEY" >> unsetEnv "MONOSCOPE_PROJECT")
    do
      (global, cmd) <- case OA.execParserPure OA.defaultPrefs (CLIMain.parserInfo testVersion) args of
        OA.Success r -> pure r
        OA.Failure f -> error $ "CLI parse failure: " <> toText (fst (OA.renderFailure f "monoscope"))
        OA.CompletionInvoked _ -> error "CLI completion invoked in test"
      (out, res) <-
        Silently.capture
          $ try @IO @ExitCode
          $ interpretHTTP
          $ interpretPicker
          $ runEnvironment
          $ runFileSystem
          $ runIngestion
          $ Workspace.runWorkspaceReal
          $ CLIMain.run testVersion global cmd
      pure (fromLeft ExitSuccess res, toText out)
  where
    testVersion = makeVersion [0, 0, 0]


-- | Run @body@ with the built CLI binary (@MONOSCOPE_BIN@, else where cabal puts it),
-- pending when it is absent: the repl-driven @make live-test-dev@ loop never builds it,
-- and CI does.
withCliBin :: (FilePath -> IO ()) -> IO ()
withCliBin body = do
  bin <- lookupEnv "MONOSCOPE_BIN" >>= maybe (toString . T.strip . toText <$> readProcess "scripts/cli-bin.sh" [] "") pure
  ifM (doesFileExist bin) (body bin) (pendingWith $ "CLI binary not built at " <> bin <> " — run `make cli-build` to enable.")
