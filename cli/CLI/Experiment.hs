-- | @llm-datasets run@: asks an agent every question of a dataset, over HTTP or as a command, and records the
-- answers as an experiment. The agent needs no SDK, so it works for any language.
module CLI.Experiment (ExperimentOpts (..), Agent (..), Check (..), Verdict (..), Outcome (..), runExperiment, answerIn, passRate) where

import Relude

import CLI.Commands (MeInfo (..), withCliTracer)
import CLI.Config (CLIConfig (..))
import CLI.Core (Ingestion, OutputMode, apiGetJson, apiPostJson, dieWith, renderAPIError, renderWith, urlEncode)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Effectful.Wreq (HTTP)
import Data.HashMap.Strict qualified as HM
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Deriving.Aeson.Stock qualified as DAES
import Effectful
import Effectful.Environment (Environment)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Network.HTTP.Client qualified as HC
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import OpenTelemetry.Attributes qualified as OA
import OpenTelemetry.Context qualified as Context
import OpenTelemetry.Trace (SpanStatus (..), defaultSpanArguments)
import OpenTelemetry.Trace qualified as Trace
import OpenTelemetry.Trace.Core (getSpanContext)
import OpenTelemetry.Trace.Id (Base (Base16), spanIdBaseEncodedText, traceIdBaseEncodedText)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (hClose, hPutStrLn)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Process (CreateProcess (..), StdStream (CreatePipe), getPid, proc, shell, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import UnliftIO (concurrently, onException)
import Web.Wire (AnswerToJudge (..), AnswerVerdict (..))


data Agent = Endpoint Text | Program FilePath [String]
  deriving stock (Eq, Show)


-- | Who says whether an answer is right: nobody, a model, or a shell command of the caller's.
data Check = Unchecked | ByModel | ByCommand Text
  deriving stock (Eq, Show)


data ExperimentOpts = ExperimentOpts
  { dataset :: Text
  , name :: Text
  , agent :: Agent
  , check :: Check
  , failUnder :: Maybe Double
  , timeoutSeconds :: Int
  }
  deriving stock (Eq, Show)


data Dataset = Dataset {name :: Text, cases :: [Case]}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAES.Snake Dataset


data Case = Case {name :: Text, inputs :: Text, expectedOutput :: Maybe Text}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAES.Snake Case


data Verdict = Passed | Failed | Unsure
  deriving stock (Eq, Show)


-- | How a case ended. 'NotChecked' has an answer that nothing judged, and why when that was not the caller's choice.
data Outcome = Crashed Text | NotChecked (Maybe Text) | Checked Verdict (Maybe Text)
  deriving stock (Eq, Show)


-- | The share of judged answers that passed. An unsure one did not pass: leaving it out would let a check that is
-- mostly unsure report a high rate. Crashed cases are left out, as evaluation SDKs do, and counted apart.
--
-- >>> map passRate [[Checked Passed Nothing, Checked Unsure Nothing, Crashed "down", NotChecked Nothing], [Crashed "down"]]
-- [Just 0.5,Nothing]
passRate :: [Outcome] -> Maybe Double
passRate outcomes = case [v == Passed | Checked v _ <- outcomes] of
  [] -> Nothing
  judged -> Just $ fromIntegral (length $ filter Relude.id judged) / fromIntegral (length judged)


-- | An endpoint's answer: its JSON @output@, a JSON string, or else the body as it is.
--
-- >>> map answerIn ["{\"output\":\"It ships Monday.\"}", "\"Hi\"", "Hi\n", "{\"reply\":\"Hi\"}"]
-- ["It ships Monday.","Hi","Hi","{\"reply\":\"Hi\"}"]
answerIn :: LByteString -> Text
answerIn body = case AE.decode body of
  Just (AE.Object o) | Just (AE.String t) <- KM.lookup "output" o -> t
  Just (AE.String t) -> t
  _ -> T.strip $ decodeUtf8 body


runExperiment :: (Environment :> es, HTTP :> es, IOE :> es, Ingestion :> es) => CLIConfig -> ExperimentOpts -> OutputMode -> Eff es ()
runExperiment cfg opts mode = do
  when (isJust opts.failUnder && opts.check == Unchecked) $ dieWith "--fail-under needs --judge or --check, which say whether an answer is right"
  dataset <- apiGetJson @_ @Dataset cfg ("/api/v1/llm_datasets/" <> urlEncode opts.dataset) [] >>= either (dieWith . renderAPIError) pure
  when (null dataset.cases) $ dieWith $ "Dataset " <> opts.dataset <> " has no cases"
  me <- rightToMaybe <$> apiGetJson @_ @MeInfo cfg "/api/v1/me" []
  -- Questions and answers are UTF-8 whatever the locale of a CI machine.
  liftIO $ setLocaleEncoding utf8
  manager <- liftIO $ HC.newManager tlsManagerSettings
  unsent <- newIORef (0 :: Int)
  (runId, outcomes) <- withRunInIO \inIO -> inIO $ withCliTracer cfg "llm-experiments" [] \tracer send -> do
    let begin parent spanName attrs = Trace.createSpan tracer parent spanName defaultSpanArguments{Trace.attributes = HM.fromList attrs}
        say = hPutStrLn stderr . toString
        -- When nothing has arrived yet the key or endpoint is wrong, so stop before asking the agent more. Later,
        -- one lost result must not cost the rest: a run is found by its own span, which goes last.
        deliver isFirst sp =
          try @ExitCode (send sp) >>= \case
            Left e | isFirst -> throwIO e
            Left _ -> modifyIORef' unsent (+ 1)
            Right () -> pass
    run <-
      begin
        Context.empty
        "experiment"
        [ ("gen_ai.operation.name", "experiment")
        , ("name", OA.toAttribute opts.name)
        , ("dataset_name", OA.toAttribute dataset.name)
        , ("n_cases", OA.toAttribute $ length dataset.cases)
        ]
    outcomes <- forM (zip (True : repeat False) dataset.cases) \(isFirst, c) -> do
      sp <- begin (Context.insertSpan run Context.empty) "case" [("case_name", OA.toAttribute c.name), ("inputs", OA.toAttribute c.inputs), ("expected_output", OA.toAttribute $ fromMaybe "" c.expectedOutput)]
      ctx <- getSpanContext sp
      let traceparent = "00-" <> traceIdBaseEncodedText Base16 ctx.traceId <> "-" <> spanIdBaseEncodedText Base16 ctx.spanId <> "-01"
          judge answer = case (opts.check, c.expectedOutput) of
            (Unchecked, _) -> pure $ NotChecked Nothing
            (ByModel, _) | T.null (T.strip answer) -> pure $ Checked Failed $ Just "the answer is empty"
            (ByModel, Nothing) -> pure $ NotChecked $ Just "it has no expected answer"
            (ByModel, Just expected) ->
              inIO (apiPostJson @_ @AnswerToJudge @AnswerVerdict cfg "/api/v1/llm_datasets/judge" [] $ AnswerToJudge c.inputs answer expected) <&> \case
                Left e -> NotChecked $ Just $ renderAPIError e
                Right v -> Checked (maybe Unsure (bool Failed Passed) v.passed) $ Just $ show (round @Double @Int $ 100 * v.likelihood) <> "% likely to be right, judged by a decision model"
            (ByCommand command, expected) -> checkWith command $ AE.object ["input" AE..= c.inputs, "output" AE..= answer, "expected_output" AE..= expected]
      asked <- askAgent manager opts traceparent c.inputs
      outcome <- case asked of
        Left e -> Crashed e <$ Trace.setStatus sp (Error e)
        Right answer -> do
          Trace.addAttribute sp "output" answer
          outcome <- judge answer
          case outcome of
            Checked v reason -> Trace.addAttribute sp "assertions" $ decodeUtf8 @Text $ AE.encode $ AE.object ["right answer" AE..= AE.object ["value" AE..= case v of Passed -> AE.Bool True; Failed -> AE.Bool False; Unsure -> AE.String "unsure", "reason" AE..= reason]]
            Crashed _; NotChecked _ -> pass
          pure outcome
      deliver isFirst sp
      say $ line c outcome
      pure outcome
    whenJust (passRate outcomes) $ Trace.addAttribute run "assertion_pass_rate"
    deliver False run
    (,outcomes) . spanIdBaseEncodedText Base16 . (.spanId) <$> getSpanContext run
  let count p = length $ filter p outcomes
      crashed = count \case Crashed _ -> True; NotChecked _; Checked _ _ -> False
      unjudged = count \case NotChecked _ -> True; Crashed _; Checked _ _ -> False
      passed = count \case Checked Passed _ -> True; Checked _ _; Crashed _; NotChecked _ -> False
      rate = passRate outcomes
      url = me <&> \m -> T.dropWhileEnd (== '/') m.hostUrl <> "/p/" <> m.projectId <> "/llm/experiments/" <> runId
      percent = maybe "" (\r -> " (" <> show (round @Double @Int $ 100 * r) <> "%)") rate
      tally = T.intercalate ", " $ [show passed <> " of " <> show (length outcomes) <> " passed" <> percent | isJust rate] <> [show n <> " " <> what | (n, what) <- [(crashed, "crashed"), (unjudged, "not checked")], n > 0]
  renderWith mode (AE.object ["cases" AE..= length outcomes, "passed" AE..= passed, "crashed" AE..= crashed, "not_checked" AE..= unjudged, "pass_rate" AE..= rate, "url" AE..= url]) do
    putTextLn tally
    traverse_ putTextLn url
    when (opts.check == Unchecked) $ putTextLn "Answers were recorded but not checked. Add --judge, or --check COMMAND."
  lost <- readIORef unsent
  when (lost > 0) $ dieWith $ show lost <> " results could not be sent, so the experiment is incomplete"
  -- A case that crashed or was never judged is no evidence of a pass. Counts, since 100 * 0.58 is less than 58.
  whenJust opts.failUnder \least ->
    when (crashed + unjudged > 0 || 100 * fromIntegral passed < least * fromIntegral (length outcomes)) $ liftIO exitFailure
  where
    line c = \case
      Crashed e -> "crashed  " <> title c <> ": " <> clip e
      NotChecked why -> "answered " <> title c <> foldMap (": not checked, " <>) why
      Checked Passed _ -> "passed   " <> title c
      Checked Failed why -> "failed   " <> title c <> foldMap ((": " <>) . clip) why
      Checked Unsure why -> "unsure   " <> title c <> foldMap ((": " <>) . clip) why
    title c = T.take 70 c.name


clip :: Text -> Text
clip = T.take 300 . unwords . words


-- | The agent's answer, or why there is none. @traceparent@ lets its own spans join the case's, so its model calls
-- and their cost are shown with it.
askAgent :: HC.Manager -> ExperimentOpts -> Text -> Text -> IO (Either Text Text)
askAgent manager opts traceparent question = within opts.timeoutSeconds case opts.agent of
  Endpoint url ->
    try @HC.HttpException (HC.parseRequest (toString url) >>= \r -> HC.httpLbs (request r) manager) <&> \case
      -- Not the URL as typed, which can hold a password or key.
      Left (HC.HttpExceptionRequest r why) -> Left $ "Could not reach " <> decodeUtf8 (HC.host r <> HC.path r) <> ": " <> T.take 200 (show why)
      Left (HC.InvalidUrlException _ why) -> Left $ "Invalid --url: " <> toText why
      Right res | statusCode (HC.responseStatus res) `div` 100 /= 2 -> Left $ "HTTP " <> show (statusCode $ HC.responseStatus res) <> ": " <> clip (decodeUtf8 $ HC.responseBody res)
      Right res -> Right $ answerIn $ HC.responseBody res
  Program command args -> do
    inherited <- getEnvironment
    ran (proc command args){env = Just $ ("TRACEPARENT", toString traceparent) : filter ((/= "TRACEPARENT") . fst) inherited} question <&> \case
      Left e -> Left e
      Right (ExitSuccess, out, _) -> Right $ T.strip out
      Right (ExitFailure n, _, err) -> Left $ "Exited with " <> show n <> ": " <> clip err
  where
    request r = r{HC.method = "POST", HC.requestBody = HC.RequestBodyLBS $ AE.encode $ AE.object ["input" AE..= question], HC.requestHeaders = [("Content-Type", "application/json"), ("traceparent", encodeUtf8 traceparent)] <> HC.requestHeaders r, HC.responseTimeout = HC.responseTimeoutNone}


-- | Exit 0 passes and 1 fails; what it prints is the reason. Any other exit is the check's own fault, not the answer's.
checkWith :: Text -> AE.Value -> IO Outcome
checkWith command facts =
  within 120 (ran (shell $ toString command) $ decodeUtf8 $ AE.encode facts) <&> \case
    Left e -> NotChecked $ Just e
    Right (ExitSuccess, out, _) -> Checked Passed $ reason out
    Right (ExitFailure 1, out, _) -> Checked Failed $ reason out
    Right (ExitFailure n, _, err) -> NotChecked $ Just $ "the check exited with " <> show n <> ": " <> clip err
  where
    reason out = clip out <$ guard (not $ T.null $ T.strip out)


-- | In a process group of its own, so that a timeout also stops what the command started.
ran :: CreateProcess -> Text -> IO (Either Text (ExitCode, Text, Text))
ran process input =
  first (toText . displayException @IOException) <$> try do
    withCreateProcess process{std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = True} \inM outM errM handle -> do
      let contents = maybe (pure "") TIO.hGetContents
          -- A command may exit, or answer, without reading the question.
          feed = whenJust inM \h -> void $ try @IOException $ TIO.hPutStr h input >> hClose h
          stop = whenJustM (getPid handle) \pid -> forM_ [sigTERM, sigKILL] \s -> try @IOException (signalProcessGroup s pid) >> threadDelay 300_000
      (((), out), err) <- (feed `concurrently` contents outM) `concurrently` contents errM `onException` stop
      (,out,err) <$> waitForProcess handle


within :: Int -> IO (Either Text a) -> IO (Either Text a)
within seconds act = fromMaybe (Left $ "No answer within " <> show seconds <> " s") <$> timeout (seconds * 1_000_000) act
