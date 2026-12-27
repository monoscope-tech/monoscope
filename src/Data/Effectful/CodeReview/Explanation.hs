module Data.Effectful.CodeReview.Explanation (renderExplanation, readExplanationMedia, proofScript, proofCast, redactSecrets, redactCast, proofFailure, Window (..), clipCast, proofAdvice, setupReach, contrastSides, contrastPair, renderProof, BrowserMedia (..), browserMedia, renderVideo) where

import Codec.Compression.Zlib.Internal qualified as Zlib
import Codec.Picture (Image (..), PixelRGBA8 (..), convertRGBA8, decodePng, encodePng, generateImage, pixelAt)
import Conduit (runConduit, (.|))
import Control.Lens (transform, (%~))
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Lens (_String)
import Data.Base64.Types (extractBase64)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isControl, isDigit)
import Data.Conduit.Combinators qualified as CC
import Data.Effectful.AgentWorkspace (measuredSpeedup)
import Data.Effectful.CodeReview.Artifacts (ArtifactStore (..), readPrivateArtifact, sha256, verifyArtifacts)
import Data.Effectful.CodeReview.Policy (browserCallback, missingBrowserHelper)
import Data.Effectful.CodeReview.Types hiding (sha256)
import Data.FileEmbed (embedFile)
import Data.List (lookup)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Scientific (toRealFloat)
import Data.Set qualified as S
import Data.Text qualified as T
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import Relude
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, getFileSize, removePathForcibly, renameDirectory)
import System.Environment (getEnvironment)
import System.FileLock (SharedExclusive (..), withFileLock)
import System.FilePath ((</>))
import System.IO.Error (userError)
import System.IO.Temp (withSystemTempDirectory, withTempDirectory)
import System.Posix.Files qualified as Posix
import System.Posix.IO qualified as Posix
import System.Posix.Unistd (fileSynchronise)
import System.Process.Typed (ExitCode (..), createPipe, getStderr, getStdout, nullStream, proc, readProcessStderr, readProcessStdout, readProcessStdout_, setEnv, setStderr, setStdin, setStdout, setWorkingDir, waitExitCode, withProcessTerm)
import UnliftIO.Async (concurrently)
import UnliftIO.Exception (bracket, throwIO, tryAny)
import UnliftIO.Timeout qualified as Timeout
import "base64" Data.ByteString.Base64 qualified as Base64


newtype Assertion = Assertion {failureMessage :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data Stream = Stream {codec_name :: Text, width :: Word16, height :: Word16}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


newtype Format = Format {duration :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data Probe = Probe {streams :: [Stream], format :: Format}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data Scene = Scene {name :: Text, title :: Text, heading :: Text, detail :: Text, note :: Text, accent :: Text}


renderExplanation :: ArtifactStore -> ArtifactRequest -> IO (Either Text Explanation)
renderExplanation store request = withinBudget $ do
  void $ either (const invalid) pure =<< verifyArtifacts store request
  root <- canonicalizePath store.usageDir
  let result = request.result
      checks = root </> "fixes" </> toString result.runId.toText </> "checks"
      captured = checks </> "candidates" </> toString result.candidateId.toText
  assertion <- decode @Assertion =<< readPrivateArtifact (checks </> toString result.checkId.toText) "report.json" 65536
  let benchmark = measuredSpeedup request.baseline.runtime request.candidate.runtime
      cause = result.rootCause
      change = result.summary
      before = assertion.failureMessage
      bounded limit value = not (T.null $ T.strip value) && T.length value <= limit && not (T.any (\c -> isControl c && c /= '\n' && c /= '\t') value)
  ensure $ bounded 240 cause && bounded 180 change && bounded 360 before
  let renderer = sha256 $ $(embedFile "src/Data/Effectful/CodeReview/Explanation.hs") <> $(embedFile "src/Data/Effectful/CodeReview/Artifacts.hs") <> $(embedFile "src/Data/Effectful/CodeReview/Types.hs")
      source = sha256 $ toStrict $ AE.encode $ AE.object ["version" AE..= (1 :: Int), "rendererSha256" AE..= renderer, "result" AE..= result, "executions" AE..= (request.baseline.id, request.candidate.id, request.baseline.imageBuildId), "presentation" AE..= (cause, change, before)]
      parent = captured </> "explanations"
      directory = parent </> toString source
  createDirectoryIfMissing True parent
  canonicalizePath parent >>= ensure . (== parent)
  Posix.setFileMode parent 0o700
  withFileLock (parent </> ".native-render.lock") Exclusive \_ -> do
    let matches (manifest :: Explanation) = (manifest.source, manifest.rendererSha256, manifest.projectId, manifest.runId, manifest.issueId, manifest.candidateId, manifest.head, manifest.checkId, manifest.regressionSha256, manifest.version, manifest.durationMs, manifest.width, manifest.height) == (source, renderer, result.projectId, result.runId, result.issueId, result.candidateId, result.head, result.checkId, result.regressionSha256, 1, 36000, 1280, 720)
    cached <- tryAny do
      manifest <- decode @Explanation =<< readPrivateArtifact directory "manifest.json" 65536
      ensure $ matches manifest && validExplanation result manifest && manifest.benchmark == benchmark
      sizes <- forM (Map.toList manifest.files) \(name, digest) -> do
        bytes <- readPrivateArtifact directory (toString name) (32 * 1048576)
        ensure $ sha256 bytes == digest
        pure (name, fromIntegral $ BS.length bytes :: Word64)
      ensure $ sum (map snd sizes) == manifest.mediaBytes && lookup "explanation.mp4" sizes == Just manifest.videoBytes
      pure manifest
    case cached of
      Right manifest -> pure manifest
      Left _ -> withTempDirectory parent ".native-render-" \temporary -> do
        started <- getMonotonicTimeNSec
        environment <- filter ((== "PATH") . fst) <$> getEnvironment
        let command program args = withProcessTerm (setStdin nullStream $ setStdout createPipe $ setStderr createPipe $ setEnv (environment <> [("LC_ALL", "C")]) $ setWorkingDir temporary $ proc program args) \process -> do
              let capture handle = do
                    bytes <- runConduit $ CC.sourceHandle handle .| CC.takeE (1048576 + 1) .| CC.sinkLazy
                    ensure $ BS.length (toStrict bytes) <= 1048576
                    pure $ decodeUtf8 @Text bytes
              output <- concurrently (capture $ getStdout process) (capture $ getStderr process)
              waitExitCode process >>= ensure . (== ExitSuccess)
              pure output
            write :: FilePath -> Text -> IO ()
            write name value = writeFileBS (temporary </> name) $ encodeUtf8 value
            wrap width = T.intercalate "\n" . concatMap splitLine . T.splitOn "\n"
              where
                splitLine text
                  | T.length text <= width = [text]
                  | otherwise =
                      let (prefix, suffix) = T.splitAt width text
                          (wholeWords, lastWord) = T.breakOnEnd " " prefix
                          (part, rest) = if T.null wholeWords then (prefix, suffix) else (T.dropEnd 1 wholeWords, lastWord <> suffix)
                       in part : splitLine rest
            quoted = decodeUtf8 . AE.encode @Text
            graph body = "digraph G { graph [bgcolor=\"#0f172a\", pad=\"0.65\", nodesep=\"0.5\", ranksep=\"0.5\"]; node [fontname=\"Helvetica\", fontsize=26, fontcolor=\"#f8fafc\", color=\"#334155\", style=\"rounded,filled\", fillcolor=\"#172338\", margin=\"0.3,0.22\", shape=box]; edge [color=\"#94a3b8\", arrowsize=0.9]; " <> body <> " }"
            short = T.take 10 . revisionText
            scenes =
              [ Scene "before" "01  /  REPRODUCE" "The regression fails on base" before ("Recorded assertion · exit " <> maybe "unknown" show request.baseline.exitCode <> " · " <> short result.base) "#fb7185"
              , Scene "cause" "02  /  ROOT CAUSE" "Why the behavior failed" cause "Agent explanation · inference from the investigated code" "#a5b4fc"
              , Scene "change" "03  /  THE FIX" "The candidate keeps the regression" change "Same test · same image · fresh verifier VMs" "#a5b4fc"
              , Scene "after" "04  /  VERIFY" "The unchanged test passes on candidate" "Verified exit code: 0." ("Recorded exit status · exit 0 · " <> short result.head <> "\nCounterfactual: the same test still fails on base") "#34d399"
              ]
        write "diagram.dot" $ graph $ "rankdir=LR; base [label=" <> quoted ("Base fails\n" <> short result.base) <> ", color=\"#fb7185\"]; cause [label=" <> quoted ("Inferred cause\n" <> wrap 30 cause) <> "]; change [label=" <> quoted ("Change\n" <> wrap 30 change) <> "]; fixed [label=" <> quoted ("Same test passes\n" <> short result.head) <> ", color=\"#34d399\"]; base -> cause -> change -> fixed;"
        void $ command "dot" ["-Tsvg", "diagram.dot", "-o", "diagram.svg"]
        for_ scenes \scene ->
          if scene.name == "cause"
            then void $ command "dot" ["-Tpng", "diagram.dot", "-o", "cause.png"]
            else do
              write (toString scene.name <> ".dot") $ graph $ "a [label=" <> quoted scene.title <> ", shape=plain, fontsize=20, fontcolor=" <> quoted scene.accent <> "]; b [label=" <> quoted scene.heading <> ", shape=plain, fontsize=32]; c [label=" <> quoted (wrap 60 scene.detail) <> ", fontname=" <> quoted (if scene.name == "before" || scene.name == "after" then "Courier" else "Helvetica") <> ", color=" <> quoted scene.accent <> "]; d [label=" <> quoted scene.note <> ", shape=plain, fontsize=18, fontcolor=\"#cbd5e1\"]; e [label=" <> quoted ("Monoscope · retained verification evidence · " <> T.take 8 result.checkId.toText) <> ", shape=plain, fontsize=14, fontcolor=\"#94a3b8\"]; a -> b -> c -> d -> e [style=invis];"
              void $ command "dot" ["-Tpng", toString scene.name <> ".dot", "-o", toString scene.name <> ".png"]
        let stamp :: Int -> Text
            stamp seconds = "00:00:" <> T.justifyRight 2 '0' (show seconds) <> ".000"
            escaped = T.replace ">" "&gt;" . T.replace "<" "&lt;" . T.replace "&" "&amp;" . T.intercalate "\n" . filter (not . T.null . T.strip) . lines
        write "captions.vtt" $ "WEBVTT\n\n" <> T.intercalate "\n" [stamp (index * 9) <> " --> " <> stamp ((index + 1) * 9) <> "\n" <> scene.heading <> "\n" <> escaped scene.detail <> "\n" | (index, scene) <- zip [0 ..] scenes]
        let inputs = concatMap (\scene -> ["-loop", "1", "-t", "9", "-i", toString scene.name <> ".png"]) scenes
            filters = T.intercalate ";" ["[" <> show index <> ":v]scale=1280:720:force_original_aspect_ratio=decrease,pad=1280:720:(ow-iw)/2:(oh-ih)/2:color=0x0f172a,setsar=1,fps=24[v" <> show index <> "]" | index <- [0 .. 3 :: Int]] <> ";[v0][v1][v2][v3]concat=n=4:v=1:a=0[out]"
        void $ command "ffmpeg" $ ["-hide_banner", "-loglevel", "error"] <> inputs <> ["-filter_complex", toString filters, "-map", "[out]", "-an", "-c:v", "libx264", "-preset", "veryfast", "-crf", "24", "-pix_fmt", "yuv420p", "-movflags", "+faststart", "-t", "36", "explanation.mp4"]
        probe <- decode @Probe . encodeUtf8 . fst =<< command "ffprobe" ["-v", "error", "-show_streams", "-show_format", "-of", "json", "explanation.mp4"]
        ensure $ case probe.streams of [stream] -> (stream.codec_name, stream.width, stream.height) == ("h264", 1280, 720) && readMaybe @Double (toString probe.format.duration) == Just 36; _ -> False
        ffmpeg <- maybe invalid pure . viaNonEmpty Relude.head . lines . fst =<< command "ffmpeg" ["-version"]
        graphviz <- T.strip . snd <$> command "dot" ["-V"]
        files <- forM mediaFiles \name -> do
          bytes <- readPrivateArtifact temporary (toString name) (32 * 1048576)
          pure (name, (sha256 bytes, fromIntegral $ BS.length bytes :: Word64))
        elapsed <- subtract started <$> getMonotonicTimeNSec
        videoBytes <- maybe invalid (pure . snd) $ lookup "explanation.mp4" files
        let manifest = Explanation{version = 1, source, benchmark, rendererSha256 = renderer, projectId = result.projectId, runId = result.runId, issueId = result.issueId, candidateId = result.candidateId, head = result.head, checkId = result.checkId, regressionSha256 = result.regressionSha256, durationMs = 36000, width = 1280, height = 720, renderMs = max 1 $ (elapsed + 999999) `div` 1000000, mediaBytes = sum $ map (snd . snd) files, videoBytes, resourceCostStatus = Unpriced, tools = Map.fromList [("ffmpeg", ffmpeg), ("graphviz", graphviz)], files = Map.fromList $ map (second fst) files}
        writeFileLBS (temporary </> "manifest.json") $ AE.encode manifest
        for_ ("manifest.json" : map toString mediaFiles) $ sync . (temporary </>)
        sync temporary
        removePathForcibly directory
        renameDirectory temporary directory
        sync parent
        pure manifest


-- | The frozen check behind a proof: @proof.sh@ with the command and optional setup as base64
-- arguments. The base64 alphabet has no shell metacharacters, so double-quoted literals are safe.
--
-- >>> map (`T.isInfixOf` proofScript Nothing "echo hi") ["set -- \"ZWNobyBoaQ==\" \"\"", "echo hi", "::monoscope-%s::%s", "::monoscope-%s-end::", "emit cast", proofFailure]
-- [True,False,True,True,True,True]
-- >>> "set -- \"ZWNobyBoaQ==\" \"c2VlZA==\"" `T.isInfixOf` proofScript (Just "seed") "echo hi"
-- True
proofScript :: Maybe Text -> Text -> Text
proofScript setup command = "set -- " <> unwords (map (show @Text . extractBase64 . Base64.encodeBase64 . encodeUtf8) [command, fold setup]) <> "\n" <> decodeUtf8 $(embedFile "src/Data/Effectful/CodeReview/proof.sh")


proofFailure :: Text
proofFailure = "monoscope-proof-failed"


-- | A cast's size limit; @proof.sh@ prints nothing larger, and the host does not trust that.
castLimit :: Int
castLimit = 524288


-- | The recorded cast in a proof check's log, and the terminal output it shows.
--
-- >>> let cast = "{\"version\": 2, \"width\": 80, \"height\": 24}\n[0.1, \"o\", \"hello\\r\\n\"]\n"
-- >>> let logged encoded = "noise\n::monoscope-cast::\n" <> encoded <> "\n::monoscope-cast-end::\n"
-- >>> fmap snd $ proofCast $ logged $ extractBase64 $ Base64.encodeBase64' cast
-- Right "hello\r\n"
-- >>> proofCast "asciinema: no tty"
-- Left "The proof produced no recording. Log tail: asciinema: no tty"
-- >>> proofCast $ logged $ extractBase64 $ Base64.encodeBase64' "not a cast"
-- Left "The proof recording is not an asciinema cast"
-- >>> either ("not valid base64" `T.isInfixOf`) (const False) $ proofCast $ logged "%%%"
-- True
-- >>> proofCast $ logged $ BS.replicate 800000 65
-- Left "The proof recording exceeds its size limit"
--
-- The guest can forge the cast, and its terminal size sizes every frame clipCast and agg draw, so
-- it may not exceed the 110x32 terminal proof.sh records.
--
-- >>> proofCast $ logged $ extractBase64 $ Base64.encodeBase64' "{\"version\": 2, \"width\": 1000000000, \"height\": 24}\n"
-- Left "The proof recording's terminal exceeds 110x32"
-- >>> fmap snd $ proofCast $ logged $ extractBase64 $ Base64.encodeBase64' "{\"version\": 2, \"width\": 110, \"height\": 32}\n"
-- Right ""
proofCast :: ByteString -> Either Text (ByteString, Text)
proofCast logBytes = do
  encoded <- maybeToRight ("The proof produced no recording. Log tail: " <> decodeUtf8 (BS.takeEnd 4000 logBytes)) $ find (not . BS.null) $ map snd $ logSections "cast" logBytes
  when (BS.length encoded > castLimit * 4 `div` 3 + 4) $ Left "The proof recording exceeds its size limit"
  cast <- first ("The proof recording is not valid base64: " <>) $ Base64.decodeBase64Untyped encoded
  case BS8.lines cast of
    header : _
      | Just (meta :: AE.Object) <- AE.decodeStrict header -> do
          let within bound key = case KM.lookup key meta of
                Just (AE.Number n) -> n > 0 && n <= bound
                _ -> False
          unless (within 110 "width" && within 32 "height") $ Left "The proof recording's terminal exceeds 110x32"
          Right (cast, castOutput cast)
    _ -> Left "The proof recording is not an asciinema cast"


castOutput :: ByteString -> Text
castOutput cast = T.concat [output | Just (AE.Array (toList -> [_, AE.String "o", AE.String output])) <- map AE.decodeStrict $ BS8.lines cast]


redactSecrets :: [Text] -> Text -> Text
redactSecrets secrets text = foldl' (\shown secret -> T.replace secret "[redacted]" shown) text secrets


-- | A recording without @secrets@. One printed across several writes still shows on screen, so its recording is refused.
redactCast :: [Text] -> ByteString -> Either Text ByteString
redactCast [] cast = Right cast
redactCast secrets cast
  | any (`T.isInfixOf` castOutput redacted) secrets = Left "The recording shows a repository test credential, so it was not kept. Prove the behaviour without printing the credential."
  | otherwise = Right redacted
  where
    redact = redactSecrets secrets
    redacted = BS8.unlines $ map row $ BS8.lines cast
    row line = case AE.decodeStrict @AE.Value line of
      Nothing -> encodeUtf8 $ redact $ decodeUtf8 line
      Just event -> let shown = transform (_String %~ redact) event in if shown == event then line else toStrict $ AE.encode shown


-- | Where a proof's clip sits in the whole recording, in seconds.
data Window = Window {start :: Double, end :: Double, total :: Double}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | The section of a recording the comment plays, at most eight seconds: from just before the
-- first output containing @highlight@, or the end of the recording when that never prints.
-- Earlier output replays at once, so the clip opens on the full screen. A row under the terminal
-- is a timeline of the whole recording: the clip's section is blue, and a dot marks the moment.
--
-- >>> let cast = "{\"version\":2,\"width\":40,\"height\":2}\n[0.5,\"o\",\"boot\\r\\n\"]\n[12,\"o\",\"== ke\"]\n[12.5,\"o\",\"y\\r\\n\"]\n[30,\"o\",\"done\"]"
-- >>> snd <$> clipCast (Just "key") cast
-- Right (Window {start = 11.0, end = 19.0, total = 30.0})
-- >>> snd <$> clipCast Nothing cast
-- Right (Window {start = 22.0, end = 30.0, total = 30.0})
-- >>> map (fmap (\(t, _ :: Text, _ :: Text) -> t) . AE.decodeStrict @(Double, Text, Text)) . drop 1 . BS8.lines . fst <$> clipCast (Just "key") cast
-- Right [Just 0.0,Just 0.0,Just 0.0,Just 1.0,Just 1.5,Just 8.0]
-- >>> let plain escape = "{\"version\":2,\"width\":40,\"height\":30}\n[0.5,\"o\",\"" <> escape <> "ok\\r\\n\"]"
-- >>> ("\"height\":4" `BS.isInfixOf`) . fst <$> clipCast Nothing (plain "\\u001b[1m")
-- Right True
-- >>> ("\"height\":31" `BS.isInfixOf`) . fst <$> clipCast Nothing (plain "\\u001b[2J")
-- Right True
-- >>> clipCast Nothing "not a cast"
-- Left "The proof recording is not an asciinema cast"
clipCast :: Maybe Text -> ByteString -> Either Text (ByteString, Window)
clipCast highlight cast = case BS8.lines cast of
  header : rest
    | Just meta <- AE.decodeStrict @AE.Object header
    , Just (AE.Number (toRealFloat @Double -> columns)) <- KM.lookup "width" meta
    , Just (AE.Number (toRealFloat @Double -> rows)) <- KM.lookup "height" meta -> do
        let outputs = [(t, text) | Just (AE.Array (toList -> [AE.Number (toRealFloat -> t), AE.String "o", AE.String text])) <- map AE.decodeStrict rest]
            total = maybe 0 (fst . last) (nonEmpty outputs)
            printed = T.concat (map snd outputs)
            -- The time of the output that holds the highlight's first character.
            moment = do
              needle <- mfilter (not . T.null) highlight
              let at = T.length $ fst $ T.breakOn needle printed
              guard (at < T.length printed)
              fst <$> find ((> at) . snd) (zip (map fst outputs) (scanl1 (+) (map (T.length . snd) outputs)))
            window
              | total <= 8 = Window 0 total total
              | Just m <- moment = let from = max 0 (min (m - 1) (total - 8)) in Window from (from + 8) total
              | otherwise = Window (total - 8) total total
            width = floor columns :: Int
            -- Plain output only fills the rows it printed, so the clip drops the empty terminal
            -- below it; anything else keeps its full screen.
            row = 1 + if plainOutput printed then min (floor rows) (max 3 (length (lines printed) + 1)) else floor rows :: Int
            timeline now =
              let cells = max 10 (width - 2 - T.length (clock now) - T.length (clock total))
                  cell at = min (cells - 1) $ floor (at / max 1e-9 total * fromIntegral cells)
                  paint i
                    | i == cell now = ("\ESC[97m", "●")
                    | i >= cell window.start && i <= cell window.end = ("\ESC[38;2;59;130;246m", "━")
                    | otherwise = ("\ESC[38;2;100;116;139m", "─")
                  track = foldMap (\run@((color, _) :| _) -> color <> foldMap snd run) $ NE.groupWith fst $ map paint [0 .. cells - 1]
               in "\ESC7\ESC[" <> show row <> ";1H\ESC[2K\ESC[0m" <> clock now <> " " <> track <> "\ESC[0m " <> clock total <> "\ESC8"
            event at text = decodeUtf8 @Text (AE.encode (at, "o" :: Text, text))
            events =
              [event (0 :: Double) ("\ESC[1;" <> show (row - 1) <> "r")]
                <> [event 0 text | (t, text) <- outputs, t < window.start]
                <> [event 0 (timeline window.start)]
                <> [event (t - window.start) (text <> timeline t) | (t, text) <- outputs, t >= window.start, t <= window.end]
                <> [event (window.end - window.start) (timeline window.end)]
        Right (encodeUtf8 $ unlines $ decodeUtf8 (AE.encode $ KM.insert "height" (AE.toJSON row) meta) : events, window)
  _ -> Left "The proof recording is not an asciinema cast"


-- | What a recorded side should redo before it is cited: a still under 240 CSS pixels wide (at
-- device pixel ratio 2) shows a word, not where it sits, and a terminal card is read like a
-- reviewer's screenshot, so it must show the commands that ran.
--
-- >>> let png width = "\137PNG\r\n\SUB\n\0\0\0\rIHDR" <> BS.pack [0, 0, fromIntegral (width `div` 256), fromIntegral width] <> "\0\0\0\64"
-- >>> proofAdvice [("Chart toggle", png 208), ("Query toolbar", png 2392)] Nothing ""
-- ["Screenshot \"Chart toggle\" is too tight to place the change; retake it framing the row, card or panel around it, with the same locator on both sides."]
-- >>> length $ proofAdvice [] (Just "card") "Check GET /ping\r\nresponse=pong ok\r\n"
-- 1
-- >>> proofAdvice [] (Just "card") "\ESC[36m$ curl -si /ping\ESC[0m\r\npong ok\r\n"
-- []
-- >>> proofAdvice [] Nothing "TimeoutError: locator.waitFor: Timeout 5000ms exceeded.\r\n    15 × locator resolved to hidden <h1>Choose a template</h1>"
-- ["The locator matched a hidden element, which sits in a closed dialog, menu, tab or drawer: click the control that opens it first, then wait for it; retrying the same locator fails the same way."]
-- >>> length $ proofAdvice [] Nothing "locator.click: Error: strict mode violation: getByText('Annual review') resolved to 2 elements"
-- 1
-- >>> length $ proofAdvice [] Nothing "Error: [Cabal-7132]\r\nAmbiguous target 'talstack:tests'. It could be:"
-- 1
-- >>> length $ proofAdvice [] Nothing "Test suite tests: RUNNING...\r\ntests: unexpected argument `a'"
-- 1
-- >>> any ("waitIdle is not defined" `T.isInfixOf`) $ proofAdvice [] Nothing ("FAIL waitIdle is not defined\r\n" <> T.replicate 4000 "x")
-- True
-- >>> proofAdvice [] Nothing "console errors (1):\n  waitIdle is not defined"
-- []
-- >>> map (length . proofAdvice [] Nothing) ["Top-level await is currently not supported with the CommonJS output format", "Error: Cannot find module 'x'\\nRequire stack: /tmp/proof/check.ts", "Cannot find package 'x' imported from /tmp/check.mts", "Cannot find module 'x'"]
-- [1,1,1,0]
proofAdvice :: [(Text, ByteString)] -> Maybe ByteString -> Text -> [Text]
proofAdvice shots card output =
  ["Screenshot \"" <> label <> "\" is too tight to place the change; retake it framing the row, card or panel around it, with the same locator on both sides." | (label, png) <- shots, maybe False ((< 480) . fst) (pngSize png)]
    <> ["The terminal card shows no command; show each step with run 'cmd' (curl, psql, the script) so the card prints the command beside its output." | null shots, isJust card, not (any (T.isPrefixOf "$ " . stripSgr) (lines output))]
    <> [name <> " is not defined. Bind the helpers you use in the default export: `export default " <> browserCallback <> "`." | name <- take 1 $ mapMaybe missingBrowserHelper (lines output)]
    <> ["The locator matched a hidden element, which sits in a closed dialog, menu, tab or drawer: click the control that opens it first, then wait for it; retrying the same locator fails the same way." | "resolved to hidden" `T.isInfixOf` output]
    <> ["The locator matched several elements (a hidden modal often repeats the text): use the scoped locator Playwright printed for the one you mean, such as locator('#form').getByText(...)." | "strict mode violation" `T.isInfixOf` output]
    <> ["No tests ran. Check the filter. For a test added or changed in this PR, pass testPath to record_proof and rebuild the test target in setup on both revisions." | isJust (testRunError [(Passed, output)])]
    <> ["Use an .mts or .mjs fixture for top-level await, or call an async function from CommonJS." | "Top-level await is currently not supported" `T.isInfixOf` output]
    <> ["Node fixtures in /tmp use the checkout's dependencies. For a nested package, put the fixture in /tmp/proof and link its node_modules there during setup. Import repository files by absolute path." | "/tmp/" `T.isInfixOf` output, any (`T.isInfixOf` output) ["Cannot find module", "Cannot find package"]]
    <> ["Cabal found several targets by that name; name the component, such as cabal test pkg:test:tests." | "Ambiguous target" `T.isInfixOf` output]
    <> ["The test runner got the match text as separate words; pass it as one argument with --test-option=--match --test-option='the full text'." | "unexpected argument" `T.isInfixOf` output, "Test suite" `T.isInfixOf` output]


-- | Base and head stills paired by name. An identical pair shows no change, so the agent is told to reframe
-- it; a changed pair of one size gets the changed region boxed on both sides, so the eye lands on it.
contrastSides :: [ProofMedia] -> ([ProofMedia], [Text])
contrastSides sides =
  let shotsOf wanted = fold [media.shots | media <- sides, media.side == wanted]
      pairs = [(name, contrastPair before after) | (name, before) <- shotsOf Base, Just after <- [lookup name (shotsOf Head)]]
      restyle ProofMedia{..} = ProofMedia{shots = [(name, maybe png (if side == Base then fst else snd) (join $ lookup name pairs)) | (name, png) <- shots], ..}
      missing = [side | side <- [Base, Head], null (shotsOf side), not (null (shotsOf $ bool Base Head (side == Base)))]
   in ( map restyle sides
      , ["Screenshot \"" <> name <> "\" is identical on base and head, so it shows no change; frame the part of the page the change affects, or leave it out." | (name, Nothing) <- pairs]
          <> ["The " <> T.toLower (show side) <> " side took no screenshot, so the author sees no page to compare; take each screenshot before asserting." | side <- missing]
      )


-- | Nothing when two stills are pixel-identical; otherwise both, with each cluster of changes boxed when the
-- change is local: a relaid page (more than three clusters, or a quarter of the still) is left unmarked, since
-- boxing everything points at nothing.
--
-- >>> let png c = toStrict $ encodePng $ generateImage (\x y -> if (x, y) == (30, 30) then c else PixelRGBA8 255 255 255 255) 60 60
-- >>> contrastPair (png $ PixelRGBA8 255 255 255 255) (png $ PixelRGBA8 255 255 255 255)
-- Nothing
-- >>> fmap (\(a, b) -> (a /= png (PixelRGBA8 255 255 255 255), b /= png (PixelRGBA8 0 0 0 255))) $ contrastPair (png $ PixelRGBA8 255 255 255 255) (png $ PixelRGBA8 0 0 0 255)
-- Just (True,True)
contrastPair :: ByteString -> ByteString -> Maybe (ByteString, ByteString)
contrastPair before after = case (convertRGBA8 <$> decodePng before, convertRGBA8 <$> decodePng after) of
  (Right a, Right b)
    | (imageWidth a, imageHeight a) /= (imageWidth b, imageHeight b) -> Just (before, after)
    | otherwise -> case changedRegions a b of
        [] -> Nothing
        boxes | length boxes > 3 || sum [(x1 - x0) * (y1 - y0) | (x0, y0, x1, y1) <- boxes] * 4 > imageWidth a * imageHeight a -> Just (before, after)
        boxes -> Just (framed boxes a, framed boxes b)
  _ -> guard (before /= after) $> (before, after)
  where
    framed boxes image =
      let edge x y = flip any boxes \(x0, y0, x1, y1) ->
            let (l, t, r, bottom) = (max 0 (x0 - 8), max 0 (y0 - 8), min (imageWidth image - 1) (x1 + 8), min (imageHeight image - 1) (y1 + 8))
             in x >= l && x <= r && y >= t && y <= bottom && (x < l + 4 || x > r - 4 || y < t + 4 || y > bottom - 4)
       in toStrict $ encodePng $ generateImage (\x y -> if edge x y then PixelRGBA8 245 158 11 255 else pixelAt image x y) (imageWidth image) (imageHeight image)


-- | Where two stills differ beyond antialiasing noise, as one box per cluster of changed 24-pixel cells
-- (cells up to two apart join, so a changed line of text is one box).
--
-- >>> let dot (at :: [(Int, Int)]) = generateImage (\x y -> if (x, y) `elem` at then PixelRGBA8 0 0 0 255 else PixelRGBA8 255 255 255 255) 200 200
-- >>> changedRegions (dot []) (dot [(5, 5), (30, 10), (190, 190)])
-- [(0,0,47,23),(168,168,191,191)]
changedRegions :: Image PixelRGBA8 -> Image PixelRGBA8 -> [(Int, Int, Int, Int)]
changedRegions a b = clusters $ S.fromList [(cx, cy) | cy <- [0 .. (h - 1) `div` 24], cx <- [0 .. (w - 1) `div` 24], changed cx cy]
  where
    (w, h) = (imageWidth a, imageHeight a)
    changed cx cy = or [differs (pixelAt a x y) (pixelAt b x y) | y <- [cy * 24 .. min (h - 1) (cy * 24 + 23)], x <- [cx * 24 .. min (w - 1) (cx * 24 + 23)]]
    differs (PixelRGBA8 r g bl al) (PixelRGBA8 r' g' bl' al') = any (> 24) $ zipWith (\u v -> abs (fromIntegral @Word8 @Int u - fromIntegral v)) [r, g, bl, al] [r', g', bl', al']
    clusters cells = case S.minView cells of
      Nothing -> []
      Just (seed, rest) -> let (cluster, remaining) = spread [seed] rest [] in box seed cluster : clusters remaining
    spread [] rest found = (found, rest)
    spread ((cx, cy) : queue) rest found =
      let near = [cell | dx <- [-2 .. 2], dy <- [-2 .. 2], let cell = (cx + dx, cy + dy), cell `S.member` rest]
       in spread (near <> queue) (foldr S.delete rest near) (near <> found)
    box (sx, sy) cells =
      let (x0, y0, x1, y1) = foldl' (\(l, t, r, b') (x, y) -> (min l x, min t y, max r x, max b' y)) (sx, sy, sx, sy) cells
       in (24 * x0, 24 * y0, min (w - 1) (24 * x1 + 23), min (h - 1) (24 * y1 + 23))


-- | The setup outcome proof.sh reports on its marker line; a failed setup's log tail is what came before it, and so
-- is that of one whose app answered 5xx (Talstack #808), which only ran.
--
-- >>> setupReach "building\nmonoscope-setup-reached: 0 12\nmonoscope-proof-failed: setup exited nonzero\n"
-- Just (SetupReach {stage = SetupFailed, seconds = 12, roles = [], failure = Just "building"})
-- >>> (.failure) =<< setupReach "monoscope-setup-app: http://127.0.0.1:3000 answered HTTP 500\nKeyError: SECRET\nmonoscope-setup-reached: 1 9\n"
-- Just "monoscope-setup-app: http://127.0.0.1:3000 answered HTTP 500\nKeyError: SECRET"
-- >>> setupReach "monoscope-setup-reached: 3 41 admin,member\n::monoscope-cast::\n"
-- Just (SetupReach {stage = SessionsReady, seconds = 41, roles = ["admin","member"], failure = Nothing})
-- >>> setupReach "monoscope-setup-reached: 9 1\n"
-- Nothing
--
-- Code the setup starts can write to proof.sh's stdout too, so proof.sh's own line, the last, counts.
--
-- >>> (.stage) <$> setupReach "monoscope-setup-reached: 4 1 admin\nmonoscope-setup-reached: 1 0\n"
-- Just SetupRan
setupReach :: Text -> Maybe SetupReach
setupReach output = case T.breakOnEnd marker output of
  ("", _) -> Nothing
  (through, rest) -> case words $ T.takeWhile (/= '\n') rest of
    level : took : more
      | Just stage <- find ((== readMaybe (toString level)) . Just . fromEnum) [minBound .. maxBound]
      , Just seconds <- readMaybe (toString took) ->
          Just SetupReach{stage, seconds, roles = foldMap (filter (not . T.null) . T.splitOn ",") (listToMaybe more), failure = guard (stage == SetupFailed || "monoscope-setup-app: " `T.isInfixOf` through) $> T.strip (T.takeEnd 4000 $ T.dropEnd (T.length marker) through)}
    _ -> Nothing
  where
    marker = "monoscope-setup-reached: "


-- | Whether terminal output only prints and colours text, never moving the cursor.
plainOutput :: Text -> Bool
plainOutput = not . T.any (== '\ESC') . stripSgr


-- | Everything a plain recording printed as one frame, as tall as the rows it fills (wrapped lines
-- included, at most 60), for a card read at a glance like a reviewer's terminal screenshot.
-- Output that moves the cursor (a TUI, a progress bar) has no such frame.
--
-- >>> let cast body = "{\"version\":2,\"width\":10,\"height\":24}\n" <> body
-- >>> cardCast $ cast "[0.5,\"o\",\"$ ls\\r\\n\"]\n[3,\"o\",\"\\u001b[32m0123456789abc\\u001b[0m\\r\\n\"]"
-- Just "{\"height\":4,\"version\":2,\"width\":10}\n[0,\"o\",\"\\u001b[?25l$ ls\\r\\n\\u001b[32m0123456789abc\\u001b[0m\\r\\n\"]\n[0.5,\"o\",\"\"]\n"
-- >>> cardCast $ cast "[0.5,\"o\",\"\\u001b[2J\"]"
-- Nothing
-- >>> cardCast "not a cast"
-- Nothing
cardCast :: ByteString -> Maybe ByteString
cardCast cast = case BS8.lines cast of
  header : rest
    | Just meta <- AE.decodeStrict @AE.Object header
    , Just (AE.Number (toRealFloat @Double -> columns)) <- KM.lookup "width" meta -> do
        let printed = T.concat [text | Just (AE.Array (toList -> [_, AE.String "o", AE.String text])) <- map AE.decodeStrict rest]
            visible = T.length . stripSgr
            rows = sum [max 1 (ceiling (fromIntegral (visible line) / max 1 columns)) | line <- lines (T.replace "\r" "" printed)] :: Int
        guard $ plainOutput printed && not (T.null (T.strip printed))
        pure $ encodeUtf8 $ unlines [decodeUtf8 $ AE.encode $ KM.insert "height" (AE.toJSON (min 60 rows + 1)) meta, decodeUtf8 $ AE.encode (0 :: Int, "o" :: Text, "\ESC[?25l" <> printed), decodeUtf8 $ AE.encode (0.5 :: Double, "o" :: Text, "" :: Text)]
  _ -> Nothing


-- | The part of a browser recording its preview plays: six seconds from the last chapter, where a
-- proof's deciding step starts, but at least four, so a last step near the end starts earlier.
-- Without chapters, the last six seconds.
--
-- >>> previewWindow 37.4 [(0, "Open the menu"), (34.3, "Open the closed survey")]
-- Window {start = 33.4, end = 37.4, total = 37.4}
-- >>> previewWindow 107.4 [(0, "Submit"), (95.2, "Approve")]
-- Window {start = 95.2, end = 101.2, total = 107.4}
-- >>> previewWindow 20 []
-- Window {start = 14.0, end = 20.0, total = 20.0}
-- >>> previewWindow 3 [(1, "Open"), (5, "Past the end")]
-- Window {start = 0.0, end = 3.0, total = 3.0}
previewWindow :: Double -> [(Double, Text)] -> Window
previewWindow total chapters =
  let from = maybe (total - 6) fst $ viaNonEmpty last $ filter ((< total) . fst) chapters
      end = min total (max 0 from + 6)
   in Window (max 0 (min from (end - 4))) end total


-- | The clip ('clipCast') as an animated preview (GitHub inlines GIFs), the whole recording as a
-- video, and, for plain output, a still card of everything printed ('cardCast'). The tools read
-- guest-recorded bytes, so they run unprivileged with bounded time, input duration and output size.
renderProof :: ByteString -> ByteString -> IO (Either Text (ByteString, ByteString, Maybe ByteString))
renderProof clip cast = renderMedia cast \directory run -> do
  writeFileBS (directory </> "clip.cast") clip
  for_ [("proof.input", "full.gif"), ("clip.cast", "proof.gif")] \(input, output) -> run "agg" ["--idle-time-limit", "2", "--fps-cap", "12", "--font-size", "16", "--theme", "github-dark", input, output]
  run "ffmpeg" (quiet <> ["-t", "120", "-i", "full.gif", "-movflags", "+faststart", "-pix_fmt", "yuv420p", "-vf", "scale=trunc(iw/2)*2:trunc(ih/2)*2", "-c:v", "libx264", "-crf", "26", "-fs", show mediaLimit, "proof.mp4"])
  -- Twice the comment's font size, shown at half its width, like a screenshot at device pixel ratio 2.
  for_ (cardCast cast) \card -> do
    writeFileBS (directory </> "card.cast") card
    run "agg" ["--font-size", "28", "--theme", "github-dark", "card.cast", "card.gif"]
    run "ffmpeg" (quiet <> ["-i", "card.gif", "-update", "1", "card.png"])


-- | The demuxer for a guest's recording, pinned from its magic bytes. Left to ffmpeg's probe,
-- bytes the reviewed code wrote could select a playlist demuxer (HLS, concat) that opens
-- other files on this host.
--
-- >>> map videoDemuxer ["\x1A\x45\xDF\xA3webm", "\0\0\0\x18" <> "ftypisom", "#EXTM3U\n#EXT-X-TARGETDURATION:1"]
-- [Just "matroska",Just "mov",Nothing]
videoDemuxer :: ByteString -> Maybe String
videoDemuxer bytes
  | "\x1A\x45\xDF\xA3" `BS.isPrefixOf` bytes = Just "matroska"
  | "ftyp" `BS.isPrefixOf` BS.drop 4 bytes = Just "mov"
  | otherwise = Nothing


-- | A browser recording's full video, each chapter captioned as it plays, and a preview that plays
-- inline at full comment width, both inside a drawn browser window showing the page's title and
-- URL. The preview is the deciding few seconds ('previewWindow') as an animated WebP (a GIF of a
-- scrolling UI runs to several megabytes), at the sharpest setting that fits under GitHub's image
-- proxy limit. Like a player, it shows the time in the whole video, its track with the preview's
-- part in blue, filling as it plays, and the full length to watch.
renderVideo :: Maybe (Text, Text) -> [(Double, Text)] -> ByteString -> IO (Either Text (ByteString, ByteString, Maybe ByteString))
renderVideo page chapters video = renderMedia video \directory run -> do
  demuxer <- maybe (throwIO $ userError "proof video is neither WebM nor MP4") pure (videoDemuxer video)
  -- Guest bytes declare their frame size, and a decoder (ffprobe's too) allocates each frame at it before any
  -- scaling, so every decode is capped like the stills and a larger stream is refused before rendering.
  let decoding = ["-max_pixels", show maxPixels, "-threads", "2", "-f", demuxer]
  (_, frame) <- readProcessStdout (proc "ffprobe" (["-v", "quiet"] <> decoding <> ["-select_streams", "v:0", "-show_entries", "stream=width,height", "-of", "csv=p=0", directory </> "proof.input"]))
  case map (readMaybe @Int . toString) (T.splitOn "," $ T.strip $ decodeUtf8 frame) of
    [Just w, Just h] | w > 0, h > 0, w * h <= maxPixels -> pass
    _ -> throwIO $ userError "proof video frames exceed 16 megapixels or could not be read"
  -- Text goes to drawtext as UTF-8 files the worker's locale need not encode; expansion=none keeps a URL's % literal.
  for_ ([("proof.title", maybe "" fst page), ("proof.url", maybe "" snd page), ("proof.nav", "←    →    ↻"), ("proof.dot", "●")] <> [("caption." <> show n, label) | (n, (_, label)) <- zip [0 :: Int ..] chapters]) \(name, text) -> writeFileBS (directory </> name) (encodeUtf8 text)
  let text = ("drawtext=fontfile=/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf:expansion=none:" <>)
      captions = [text $ "textfile=caption." <> show n <> ":fontcolor=white:fontsize=24:box=1:boxcolor=0x3A3A3A@0.92:boxborderw=12:x=(w-tw)/2:y=h-118:enable='between(t," <> fixed at <> "," <> fixed next <> ")'" | (n, (at, _), next) <- zip3 [0 :: Int ..] chapters (map fst (drop 1 chapters) <> [1e6])]
      window =
        intercalate
          ","
          [ "drawbox=x=24:y=24:w=1280:h=38:color=0x1F2023:t=fill"
          , "drawbox=x=24:y=62:w=1280:h=40:color=0x35363A:t=fill"
          , text "textfile=proof.dot:fontcolor=0xFF5F57:fontsize=14:x=42:y=36"
          , text "textfile=proof.dot:fontcolor=0xFEBC2E:fontsize=14:x=62:y=36"
          , text "textfile=proof.dot:fontcolor=0x28C840:fontsize=14:x=82:y=36"
          , "drawbox=x=112:y=30:w=260:h=32:color=0x35363A:t=fill"
          , text "textfile=proof.title:fontcolor=white@0.9:fontsize=13:x=128:y=40"
          , text "textfile=proof.nav:fontcolor=white@0.55:fontsize=16:x=42:y=73"
          , "drawbox=x=134:y=68:w=1156:h=28:color=0x202124:t=fill"
          , text "textfile=proof.url:fontcolor=white@0.85:fontsize=14:x=150:y=75"
          ]
      framed = "[0:v]scale=1280:800:force_original_aspect_ratio=decrease,pad=1280:800:(ow-iw)/2:(oh-ih)/2[page];[1:v]" <> window <> "[frame];[frame][page]overlay=24:102:shortest=1" <> foldMap ("," <>) captions
  run "ffmpeg" (quiet <> ["-t", "120"] <> decoding <> ["-i", "proof.input", "-f", "lavfi", "-i", "color=c=0xDCE1EA:s=1328x926", "-filter_complex", framed, "-an", "-movflags", "+faststart", "-pix_fmt", "yuv420p", "-c:v", "libx264", "-crf", "24", "-fs", show mediaLimit, "proof.mp4"])
  probed <- readProcessStdout_ (proc "ffprobe" ["-v", "error", "-show_entries", "format=duration", "-of", "csv=p=0", directory </> "proof.mp4"])
  let total = max 1 $ fromMaybe 30 $ readMaybe @Double $ toString $ T.strip $ decodeUtf8 probed
      shown = previewWindow total chapters
  -- The left clock counts the whole video's time as the preview plays (drawtext expands it per frame).
  writeFileBS (directory </> "proof.clock") $ encodeUtf8 $ "%{eif:floor((t+" <> fixed shown.start <> ")/60):d}:%{eif:mod(floor(t+" <> fixed shown.start <> ")\\,60):d:2}"
  for_ [("proof.end", clock (fromIntegral (round total :: Int))), ("proof.label", "▶  Watch full video")] \(name, label) -> writeFileBS (directory </> name) (encodeUtf8 label)
  let preview (fps, width, quality) = do
        -- A player bar: the whole video's track with the preview's part bracketed in blue; a bright
        -- blue bar slides across a dim one to fill that part as the preview plays.
        let track = fromIntegral (width - 420) :: Double
            span' = max 2 (round (track * (shown.end - shown.start) / total)) :: Int
            from = 72 + round (track * shown.start / total) :: Int
            timeline =
              intercalate
                ","
                [ "drawbox=x=0:y=ih-46:w=iw:h=46:color=0x0B0B0B@0.82:t=fill"
                , "drawtext=fontfile=/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf:textfile=proof.clock:fontcolor=white:fontsize=18:x=16:y=h-33"
                , "drawbox=x=72:y=ih-27:w=iw-420:h=8:color=black:t=fill"
                , "drawbox=x=" <> show (from - 3) <> ":y=ih-33:w=3:h=20:color=0x3B82F6:t=fill"
                , "drawbox=x=" <> show (from + span') <> ":y=ih-33:w=3:h=20:color=0x3B82F6:t=fill"
                , text "textfile=proof.end:fontcolor=white:fontsize=18:x=w-334:y=h-33"
                , text "textfile=proof.label:fontcolor=0x111111:fontsize=17:box=1:boxcolor=white:boxborderw=8:x=w-tw-18:y=h-32"
                ]
            bar colour = ["-f", "lavfi", "-i", "color=c=" <> colour <> ":s=" <> show span' <> "x8:r=" <> show fps]
            duration = fixed (shown.end - shown.start)
        run "ffmpeg" (quiet <> ["-ss", fixed shown.start, "-t", duration, "-i", "proof.mp4"] <> bar "0x1E3A8A" <> bar "0x3B82F6" <> ["-filter_complex", "[0:v]fps=" <> show fps <> ",scale=" <> show width <> ":-2:flags=lanczos," <> timeline <> "[v];[1:v][2:v]overlay=x=-W+W*t/" <> duration <> ":shortest=1[fill];[v][fill]overlay=x=" <> show from <> ":y=H-27:shortest=1", "-c:v", "libwebp_anim", "-quality", show quality, "-loop", "0", "-f", "webp", "proof.gif"])
        (<= 4718592) <$> getFileSize (directory </> "proof.gif")
  unlessM (anyM preview ([(15, 1200, 70), (10, 1200, 60), (8, 960, 50)] :: [(Int, Int, Int)])) $ throwIO $ userError "the preview exceeds GitHub's image size limit"


-- | Runs @steps@ in a private directory holding @input@ as @proof.input@, then returns the
-- @proof.gif@ and @proof.mp4@ they made, and @card.png@ when they made one.
renderMedia :: ByteString -> (FilePath -> (String -> [String] -> IO ()) -> IO ()) -> IO (Either Text (ByteString, ByteString, Maybe ByteString))
renderMedia input steps = do
  outcome <- tryAny $ Timeout.timeout (120 * 1000000) $ withSystemTempDirectory "monoscope-proof" \directory -> do
    environment <- filter ((== "PATH") . fst) <$> getEnvironment
    writeFileBS (directory </> "proof.input") input
    -- The stderr tail goes in the failure: "ffmpeg exited with ExitFailure 1" alone left three failed proofs undiagnosable.
    steps directory \program args ->
      readProcessStderr (setStdin nullStream $ setStdout nullStream $ setEnv environment $ setWorkingDir directory $ proc "nice" (["-n", "19", program] <> args)) >>= \(code, err) ->
        unless (code == ExitSuccess) $ throwIO $ userError $ program <> " exited with " <> show code <> ": " <> toString (T.takeEnd 600 $ T.strip $ decodeUtf8 err)
    let artifact name = readPrivateArtifact directory name mediaLimit
    (,,) <$> artifact "proof.gif" <*> artifact "proof.mp4" <*> (doesFileExist (directory </> "card.png") >>= bool (pure Nothing) (Just <$> artifact "card.png"))
  pure $ case outcome of
    Right (Just media) -> Right media
    Right Nothing -> Left "Rendering the proof recording timed out"
    Left failure -> Left $ "The proof recording could not be rendered: " <> toText (displayException failure)


-- | Whole seconds as @m:ss@.
clock :: Double -> Text
clock seconds = let whole = floor seconds :: Int in show (whole `div` 60) <> ":" <> T.justifyRight 2 '0' (show (whole `mod` 60))


-- Fixed-point, as ffmpeg's time and expression parsers need ('show' writes 0.05 as 5.0e-2).
fixed :: IsString s => Double -> s
fixed x = fromString $ showFFloat (Just 3) x ""


quiet :: [String]
quiet = ["-hide_banner", "-loglevel", "error", "-nostdin", "-y"]


mediaLimit :: Int
mediaLimit = 8 * 1048576


-- | The most pixels a guest's still or video frame may declare before the host decodes it.
maxPixels :: Int
maxPixels = 16777216


-- | What a UI proof wrote to @$PROOF_MEDIA@: its browser recording, PNG screenshots in the order
-- taken, chapters (seconds and label) that link into the video, and the page's title and URL for
-- the browser frame drawn around it.
data BrowserMedia = BrowserMedia {video :: Maybe ByteString, shots :: [(Text, ByteString)], chapters :: [(Double, Text)], page :: Maybe (Text, Text)}
  deriving stock (Eq, Show)


-- |
-- >>> let section name param bytes = "\n::monoscope-" <> name <> "::" <> param <> "\n" <> extractBase64 (Base64.encodeBase64' bytes) <> "\n::monoscope-" <> name <> "-end::\n"
-- >>> let png = toStrict $ encodePng $ generateImage (\_ _ -> PixelRGBA8 0 0 0 255) 2 2
-- >>> let logged = "noise" <> section "shot" "Menu open" png <> section "shot" "Not an image" "GIF89a" <> section "shot" "No header" "\137PNG1" <> section "video" "webm" "webm-bytes" <> section "chapters" "" "0\tOpen the menu\n7.5\tEnd the survey\nbad\tline\n" <> section "page" "" "Explorer\t127.0.0.1:8080/p/x\n"
-- >>> let media = browserMedia logged
-- >>> (media.video, map fst media.shots, media.chapters, media.page)
-- (Just "webm-bytes",["Menu open"],[(0.0,"Open the menu"),(7.5,"End the survey")],Just ("Explorer","127.0.0.1:8080/p/x"))
-- >>> browserMedia "a terminal proof's log"
-- BrowserMedia {video = Nothing, shots = [], chapters = [], page = Nothing}
browserMedia :: ByteString -> BrowserMedia
browserMedia logBytes =
  BrowserMedia
    { video = snd <$> listToMaybe (sections "video")
    , shots = take 4 [(T.strip label, png) | (label, png) <- sections "shot", decodable png]
    , -- Chapters only point into a video.
      chapters = take 12 [(at, T.take 80 label) | (_, tsv) <- take 1 (sections "chapters" <* sections "video"), line <- lines (decodeUtf8 tsv), let (at', label') = T.breakOn "\t" line, Just at <- [readMaybe @Double (toString at')], at >= 0, let label = T.strip (T.drop 1 label'), not (T.null label)]
    , page = listToMaybe [bimap (T.take 34 . T.strip) (T.take 140 . T.strip . T.drop 1) (T.breakOn "\t" line) | (_, tsv) <- sections "page", line <- take 1 (lines (decodeUtf8 tsv))]
    }
  where
    sections name = [(param, decoded) | (param, encoded) <- logSections name logBytes, Right decoded <- [Base64.decodeBase64Untyped encoded]]
    -- Guest PNGs are decoded in the server's shared heap, and JuicyPixels allocates the declared width x height
    -- and inflates all image data before checking either, so both are bounded first, the data lazily.
    decodable png =
      BS.length png <= 2097152 && case pngSize png of
        Just (w, h) | w <= 32768, h <= 32768, w * h <= maxPixels -> Zlib.foldDecompressStreamWithInput (\chunk k n -> let m = n + BS.length chunk in m <= h * (8 * w + 16) && k m) (\_ _ -> True) (\_ _ -> False) (Zlib.decompressST Zlib.zlibFormat Zlib.defaultDecompressParams) (toLazy $ BS.concat $ imageData $ BS.drop 8 png) 0
        _ -> False
    imageData chunks
      | BS.length chunks < 8 = []
      | otherwise = let n = word32 0 chunks in [BS.take n (BS.drop 8 chunks) | BS.take 4 (BS.drop 4 chunks) == "IDAT"] <> imageData (BS.drop (n + 12) chunks)


-- | A PNG's IHDR width and height.
pngSize :: ByteString -> Maybe (Int, Int)
pngSize png = guard (BS.take 8 png == "\137PNG\r\n\SUB\n" && BS.take 4 (BS.drop 12 png) == "IHDR" && BS.length png >= 24) $> (word32 16 png, word32 20 png)


word32 :: Int -> ByteString -> Int
word32 at = foldl' (\n b -> n * 256 + fromIntegral b) 0 . BS.unpack . BS.take 4 . BS.drop at


-- | The sections @proof.sh@ prints as @::monoscope-NAME::PARAM@, a base64 payload line and
-- @::monoscope-NAME-end::@, in order and still encoded.
logSections :: ByteString -> ByteString -> [(Text, ByteString)]
logSections name = go
  where
    begin = "::monoscope-" <> name <> "::"
    end = "::monoscope-" <> name <> "-end::"
    go bytes = case BS.breakSubstring begin bytes of
      (_, rest)
        | BS.null rest -> []
        | otherwise ->
            let (param, body) = BS8.break (== '\n') (BS.drop (BS.length begin) rest)
                (encoded, remaining) = BS.breakSubstring end (BS.drop 1 body)
             in (decodeUtf8 param, BS8.strip encoded) : go remaining


readExplanationMedia :: FilePath -> Explanation -> Text -> IO (Either Text ByteString)
readExplanationMedia usageDir explanation asset = withinBudget do
  ensure $ asset `elem` mediaFiles && T.length explanation.source == 64 && T.all (\c -> isDigit c || c >= 'a' && c <= 'f') explanation.source
  root <- canonicalizePath usageDir
  let directory = root </> "fixes" </> toString explanation.runId.toText </> "checks" </> "candidates" </> toString explanation.candidateId.toText </> "explanations" </> toString explanation.source
  retained <- decode @Explanation =<< readPrivateArtifact directory "manifest.json" 65536
  ensure $ retained == explanation
  bytes <- readPrivateArtifact directory (toString asset) (32 * 1048576)
  ensure $ Map.lookup asset explanation.files == Just (sha256 bytes)
  pure bytes


mediaFiles :: [Text]
mediaFiles = ["explanation.mp4", "diagram.svg", "captions.vtt", "before.png", "cause.png", "change.png", "after.png"]


withinBudget :: IO a -> IO (Either Text a)
withinBudget action = do
  outcome <- tryAny $ Timeout.timeout (180 * 1000000) action
  pure $ case outcome of Right (Just result) -> Right result; _ -> Left "Verified explanation media could not be prepared"


decode :: AE.FromJSON a => ByteString -> IO a
decode = either (const invalid) pure . AE.eitherDecodeStrict


ensure :: Bool -> IO ()
ensure condition = unless condition invalid


invalid :: IO a
invalid = throwIO $ userError "Invalid retained explanation"


sync :: FilePath -> IO ()
sync path = bracket (Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags{Posix.nofollow = True, Posix.cloexec = True}) Posix.closeFd fileSynchronise
