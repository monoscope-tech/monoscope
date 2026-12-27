module Data.Effectful.AgentArtifacts (AgentArtifacts (..), Asset (..), ArtifactFailure (..), FixedIssue (..), fixBranchPrefix, fixBranch, fixMarkerPrefix, fixMarker, ownsBody, appendedBody, publicationTitle, severityLabel, plain, clean, RetainedFix, retainedFix, MediaBytes, verifiedBytes, PublicationArchive, archiveBytes, configuredBucket, assetFile, assetMime, retainFixMedia, readFixMedia, packageFixMedia, benchmarkSummary, publicationDescription, runAgentArtifactsReal, runAgentArtifactsTest) where

import Conduit (runConduit, (.|))
import Data.Aeson qualified as AE
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isHexDigit, isLower, toLower)
import Data.Conduit.Combinators qualified as CC
import Data.Effectful.AgentWorkspace (Medians (..))
import Data.Effectful.CodeReview qualified as Agent
import Data.Effectful.CodeReview.Explanation qualified as Media
import Data.Effectful.CodeReview.Types (revisionText)
import Data.List.Extra (lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import Network.Minio qualified as Minio
import Network.URI (URI (..), URIAuth (..), parseURI)
import Numeric (showFFloat)
import Pkg.DeriveUtils (WrappedEnumSC (..))
import Pkg.Git (Visibility (..))
import Pkg.Minio qualified as Storage
import Relude
import System.Config (AuthContext (..), EnvConfig (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (nullStream, proc, readProcessStdout_, setStderr, setStdin)
import Text.Slugify (slugify)
import UnliftIO.Exception (tryAny)
import UnliftIO.Timeout qualified as Timeout
import Utils (countNoun, fmtDate)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData (..))
import "cryptonite" Crypto.Hash (Digest, SHA256, hashlazy)


data Asset = Video | Diagram | Captions | Before | Cause | Change | After
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.ToJSON, FromHttpApiData, ToHttpApiData) via WrappedEnumSC 'Nothing "" Asset


-- | The issue a fix closes, as its pull request summarises it.
data FixedIssue = FixedIssue {title :: Text, severity :: Text, service :: Maybe Text, affected :: Int, firstSeen :: UTCTime}


data ArtifactFailure = StorageUnavailable | ArtifactUnavailable | InvalidArtifact | PublicationUnavailable
  deriving stock (Eq, Show)


newtype RetainedFix = RetainedFix Agent.ExplainedFix


retainedFix :: RetainedFix -> Agent.ExplainedFix
retainedFix (RetainedFix explained) = explained


newtype MediaBytes = MediaBytes LBS.ByteString


verifiedBytes :: MediaBytes -> LBS.ByteString
verifiedBytes (MediaBytes bytes) = bytes


newtype PublicationArchive = PublicationArchive LBS.ByteString


archiveBytes :: PublicationArchive -> LBS.ByteString
archiveBytes (PublicationArchive bytes) = bytes


configuredBucket :: EnvConfig -> Either ArtifactFailure Text
configuredBucket config = case config.impactReviewArtifactBucket of
  Just bucket | not (T.null $ T.strip bucket) && not (T.null $ T.strip config.s3Endpoint) -> Right bucket
  _ -> Left StorageUnavailable


assetFile :: Asset -> Text
assetMime :: Asset -> ByteString
assetMime = \case Video -> "video/mp4"; Diagram -> "image/svg+xml"; Captions -> "text/vtt; charset=utf-8"; (Before; Cause; Change; After) -> "image/png"
assetFile = \case Video -> "explanation.mp4"; Diagram -> "diagram.svg"; Captions -> "captions.vtt"; Before -> "before.png"; Cause -> "cause.png"; Change -> "change.png"; After -> "after.png"


data AgentArtifacts :: Effect where
  RetainFixMedia :: Agent.ExplainedFix -> AgentArtifacts m (Either ArtifactFailure RetainedFix)
  ReadFixMedia :: Agent.Explanation -> Asset -> AgentArtifacts m (Either ArtifactFailure MediaBytes)
  PackageFixMedia :: FixedIssue -> Agent.FixResult -> Agent.Explanation -> Text -> AgentArtifacts m (Either ArtifactFailure PublicationArchive)


type instance DispatchOf AgentArtifacts = 'Dynamic


makeEffect ''AgentArtifacts


runAgentArtifactsReal :: IOE :> es => AuthContext -> Eff (AgentArtifacts ': es) a -> Eff es a
runAgentArtifactsReal ctx = interpret_ \case
  RetainFixMedia explained -> liftIO $ perform \bucket connection -> do
    let explanation = Agent.fixExplanation explained
    sizes <- forM [minBound .. maxBound] \asset -> do
      key <- hoistEither $ objectKey explanation asset
      bytes <- ExceptT $ load explanation asset
      void $ storage connection $ Minio.putObject bucket key (CC.sourceLazy $ verifiedBytes bytes) (Just $ LBS.length $ verifiedBytes bytes) Minio.defaultPutObjectOptions
      pure $ LBS.length $ verifiedBytes bytes
    unless (fromIntegral (sum sizes) == explanation.mediaBytes) $ hoistEither $ Left InvalidArtifact
    pure $ RetainedFix explained
  ReadFixMedia explanation asset -> liftIO $ perform \bucket connection -> readObject bucket connection explanation asset
  PackageFixMedia issue result explanation origin -> liftIO $ perform \bucket connection -> do
    files <- hoistEither $ publicationFiles issue result explanation origin
    ExceptT $ withSystemTempDirectory "monoscope-publication" \directory -> runExceptT do
      liftIO $ for_ files \(name, bytes) -> writeFileLBS (directory </> name) bytes
      sizes <- forM [minBound .. maxBound] \asset -> do
        bytes <- verifiedBytes <$> readObject bucket connection explanation asset
        liftIO $ writeFileLBS (directory </> toString (assetFile asset)) bytes
        pure $ LBS.length bytes
      unless (fromIntegral (sum sizes) == explanation.mediaBytes) $ hoistEither $ Left InvalidArtifact
      outcome <- liftIO $ tryAny $ readProcessStdout_ $ setStdin nullStream $ setStderr nullStream $ proc "tar" $ ["-cf", "-", "-C", directory, "--"] <> map fst files <> map (toString . assetFile) [minBound .. maxBound]
      either (const $ hoistEither $ Left PublicationUnavailable) (pure . PublicationArchive) outcome
  where
    readObject bucket connection explanation asset = do
      key <- hoistEither $ objectKey explanation asset
      bytes <- storage connection do
        response <- Minio.getObject bucket key Minio.defaultGetObjectOptions
        runConduit $ Minio.gorObjectStream response .| CC.takeE (32 * 1024 * 1024 + 1) .| CC.sinkLazy
      hoistEither $ checkedBytes explanation asset bytes
    perform :: (Minio.Bucket -> Minio.ConnectInfo -> ExceptT ArtifactFailure IO a) -> IO (Either ArtifactFailure a)
    perform action = do
      result <- tryAny $ Timeout.timeout (120 * 1000000) $ runExceptT do
        bucket <- hoistEither $ configuredBucket ctx.config
        let credentials = Minio.CredentialValue (fromString $ toString ctx.config.s3AccessKey) (fromString $ toString ctx.config.s3SecretKey) Nothing
            connection = Minio.setCreds credentials $ Minio.setRegion ctx.config.s3Region $ fromString $ toString ctx.config.s3Endpoint
        action bucket connection
      pure $ case result of Right (Just value) -> value; _ -> Left StorageUnavailable
    storage :: Minio.ConnectInfo -> Minio.Minio a -> ExceptT ArtifactFailure IO a
    storage connection action = ExceptT $ first (const StorageUnavailable) <$> Storage.runMinio ctx.httpManager connection action
    load explanation asset = case ctx.config.impactReviewUsageDir of
      Nothing -> pure $ Left ArtifactUnavailable
      Just directory -> do
        bytes <- Media.readExplanationMedia directory explanation (assetFile asset)
        pure $ first (const ArtifactUnavailable) bytes >>= checkedBytes explanation asset . toLazy

    publicationFiles :: FixedIssue -> Agent.FixResult -> Agent.Explanation -> Text -> Either ArtifactFailure [(FilePath, LBS.ByteString)]
    publicationFiles issue result explanation origin = do
      -- The package cannot know who will read the pull request its description goes on.
      description <- publicationDescription Public issue result explanation origin
      pure
        [ ("description.md", encodeUtf8 description)
        , ("evidence.json", AE.encode $ AE.object ["result" AE..= result, "explanation" AE..= explanation])
        , ("PUBLISHING.md", "This private package is prepared for review; it has not been published.\n\nOnly the retained regression comparison is verified here. Repository review and required checks still apply.\n\nWith the verified candidate already on the PR branch, use:\n\n    gh pr edit PR_NUMBER --repo OWNER/REPO --body-file description.md\n\nThe media stay in this package and the authenticated player.\n")
        ]


-- >>> benchmarkSummary (Medians 60200000 10500000)
-- "Median sandbox time fell from 60.20 ms to 10.50 ms across 15 timed runs per revision with identical output."
benchmarkSummary :: Medians -> Text
benchmarkSummary result =
  "Median sandbox time " <> (if result.headMedianNs < result.baseMedianNs then "fell" else "rose") <> " from " <> ms result.baseMedianNs <> " to " <> ms result.headMedianNs <> " across 15 timed runs per revision with identical output."
  where
    ms ns = toText (showFFloat (Just 2) (fromIntegral ns / 1e6 :: Double) "") <> " ms"


-- | A fix's pull request body. Anyone can read a public repository's, and the issue, cause and summary all come
-- from production, so there it only links to the issue.
publicationDescription :: Visibility -> FixedIssue -> Agent.FixResult -> Agent.Explanation -> Text -> Either ArtifactFailure Text
publicationDescription visibility issue result explanation origin = do
  unless ((result.projectId, result.runId, result.issueId, result.candidateId, result.head, result.checkId, result.regressionSha256) == (explanation.projectId, explanation.runId, explanation.issueId, explanation.candidateId, explanation.head, explanation.checkId, explanation.regressionSha256)) $ Left InvalidArtifact
  case parseURI $ toString origin of
    Just uri | uri.uriScheme `elem` ["http:", "https:"], Just authority <- uri.uriAuthority, null authority.uriUserInfo, not (null authority.uriRegName), null uri.uriQuery, null uri.uriFragment -> pass
    _ -> Left PublicationUnavailable
  let project = T.dropWhileEnd (== '/') origin <> "/p/" <> result.projectId.toText
      -- Bare short SHAs, so GitHub links them to their commits.
      short = T.take 7 . revisionText
      issueUrl = "(<" <> project <> "/issues/" <> result.issueId.toText <> ">)"
  pure $ unlines case visibility of
    Public -> ["Fixes an [issue in Monoscope]" <> issueUrl <> ", which holds its cause and verification.", "", fixMarker result explanation]
    (Private; Internal) ->
      [ "### Fixes [" <> plain issue.title <> "]" <> issueUrl
      , T.intercalate " · " $ ["**" <> plain issue.severity <> "**"] <> ["`" <> clean service <> "`" | Just service <- [issue.service]] <> [countNoun issue.affected "affected request" | issue.affected > 0] <> ["first seen " <> fmtDate "%b %-e, %Y" issue.firstSeen]
      , ""
      , "**Likely cause:** " <> plain result.rootCause
      , ""
      , "**Fix:** " <> plain result.summary
      , ""
      , "| | Base " <> short result.base <> " | This PR " <> short result.head <> " |"
      , "| :-- | :-- | :-- |"
      , "| Regression test | ❌ Fails | ✅ Passes |"
      , ""
      , foldMap ((<> "\n\n") . benchmarkSummary) explanation.benchmark <> "**Proof:** Monoscope's proof and impact review of this pull request posts below, recording the behaviour on the base branch and on this one. [Verification evidence and walkthrough](<" <> project <> "/issue-fixes/" <> result.runId.toText <> ">)"
      , ""
      , fixMarker result explanation
      ]


-- | A conventional-commit title scoped to the issue's service; on a public repository it names neither. The subject's first word is lowercased unless it
-- is a name, such as an acronym or a camel-cased identifier.
--
-- >>> map (\v -> publicationTitle v (Just "Talstack API") "Handle WorkOS email_not_available as non-fatal.") [Private, Public]
-- ["fix(talstack-api): handle WorkOS email_not_available as non-fatal","fix: resolve an issue found by Monoscope"]
-- >>> map (publicationTitle Private Nothing) ["WorkOS errors no longer fail invites", "  "]
-- ["fix: WorkOS errors no longer fail invites","fix: "]
publicationTitle :: Visibility -> Maybe Text -> Text -> Text
publicationTitle Public _ _ = "fix: resolve an issue found by Monoscope"
publicationTitle (Private; Internal) service summary = "fix" <> foldMap (\s -> "(" <> s <> ")") scope <> ": " <> T.take 72 subject
  where
    scope = guarded (not . T.null) . slugify =<< service
    trimmed = T.dropWhileEnd (== '.') $ unwords $ words summary
    subject = case T.uncons trimmed of
      Just (c, rest) | T.all isLower (T.takeWhile (/= ' ') rest) -> T.cons (toLower c) rest
      _ -> trimmed


-- | The label that carries an issue's severity onto its fix's pull request.
severityLabel :: FixedIssue -> Text
severityLabel issue = "severity: " <> T.toLower issue.severity


-- | The branch a fix candidate's pull request is opened from. A pull request from one is reviewed even as a draft.
fixBranch :: Agent.FixResult -> Text
fixBranch result = fixBranchPrefix <> result.projectId.toText <> "/" <> result.runId.toText <> "/" <> result.candidateId.toText


fixBranchPrefix :: Text
fixBranchPrefix = "monoscope/fix/"


-- | Identifies the pull request Monoscope opened for this fix candidate.
fixMarker :: Agent.FixResult -> Agent.Explanation -> Text
fixMarker result explanation = fixMarkerPrefix <> "project=" <> result.projectId.toText <> " run=" <> result.runId.toText <> " candidate=" <> result.candidateId.toText <> " source=" <> explanation.source <> " -->"


fixMarkerPrefix :: Text
fixMarkerPrefix = "<!-- monoscope-fix "


-- | A pull request body Monoscope wrote: its own text first, unchanged. Other tools on the repository
-- (review bots, CI footers) append below it, which a whole-body comparison refused (talstack #740, 2026-11-27).
--
-- >>> map (ownsBody "fix\n\nmedia") ["fix\n\nmedia", "fix\r\n\r\nmedia\n\n<!-- bot footer -->", "fix\n\nmediaX", "fix\n\nedited", ""]
-- [True,True,False,False,False]
ownsBody :: Text -> Text -> Bool
ownsBody expected actual = maybe False (\rest -> T.null rest || "\n" `T.isPrefixOf` rest) $ T.stripPrefix (normalized expected) (normalized actual)
  where
    normalized = T.strip . T.replace "\r\n" "\n"


-- | What other tools appended below Monoscope's part of a fix PR body: after its fix marker and any media
-- blocks an older format added.
--
-- >>> let old = "fix\n<!-- monoscope-fix run=r -->\n\n<!-- monoscope-fix-media:video:a -->\nhttps://v\n\n<!-- monoscope-fix-media:diagram:b -->\n![Reproduction](https://d)"
-- >>> map appendedBody [old <> "\n\n---\nShow it working", "fix\n<!-- monoscope-fix run=r -->\n\n<!-- bot footer -->", old, "no marker"]
-- ["---\nShow it working","<!-- bot footer -->","",""]
appendedBody :: Text -> Text
appendedBody body = T.strip $ unlines $ skipMedia $ fromMaybe [] $ viaNonEmpty last [drop (i + 1) rows | (i, row) <- zip [0 :: Int ..] rows, fixMarkerPrefix `T.isPrefixOf` row]
  where
    rows = lines $ T.replace "\r\n" "\n" body
    blank = T.null . T.strip
    skipMedia remaining = case dropWhile blank remaining of
      marker : rest | "<!-- monoscope-fix-media:" `T.isPrefixOf` marker -> skipMedia $ drop 1 $ dropWhile blank rest
      rest -> rest


-- | Model-authored text, escaped for Markdown and defanged so it cannot link, mention or embed.
plain, clean :: Text -> Text
plain = T.concatMap (\c -> (if c `elem` ("\\*_|#!" :: String) then "\\" else "") <> one c) . clean
clean = T.replace "://" ":／／" . T.map (\c -> fromMaybe c $ lookup c ([('[', '［'), (']', '］'), ('@', '＠'), ('<', '‹'), ('>', '›'), ('`', '\''), ('\n', ' '), ('\r', ' ')] :: [(Char, Char)]))


runAgentArtifactsTest :: (Agent.Explanation -> Either ArtifactFailure ()) -> (Agent.Explanation -> Asset -> Either ArtifactFailure LBS.ByteString) -> Eff (AgentArtifacts ': es) a -> Eff es a
runAgentArtifactsTest retain read = interpret_ \case
  RetainFixMedia explained -> pure $ RetainedFix explained <$ retain (Agent.fixExplanation explained)
  ReadFixMedia explanation asset -> pure $ read explanation asset >>= checkedBytes explanation asset
  PackageFixMedia{} -> pure $ Left PublicationUnavailable


checkedBytes :: Agent.Explanation -> Asset -> LBS.ByteString -> Either ArtifactFailure MediaBytes
checkedBytes explanation asset bytes = do
  unless (not (LBS.null bytes) && LBS.length bytes <= 32 * 1024 * 1024 && Map.lookup (assetFile asset) explanation.files == Just (show (hashlazy bytes :: Digest SHA256)) && (asset /= Video || fromIntegral (LBS.length bytes) == explanation.videoBytes)) $ Left InvalidArtifact
  pure $ MediaBytes bytes


objectKey :: Agent.Explanation -> Asset -> Either ArtifactFailure Text
objectKey explanation asset = do
  digest <- maybeToRight InvalidArtifact $ Map.lookup (assetFile asset) explanation.files
  unless (all (\value -> T.length value == 64 && T.all isHexDigit value) ([explanation.source, digest] :: [Text])) $ Left InvalidArtifact
  pure $ T.intercalate "/" ["agent-explanations", "v1", explanation.projectId.toText, explanation.runId.toText, explanation.candidateId.toText, explanation.source, digest, assetFile asset]
