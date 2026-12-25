{-# LANGUAGE OrPatterns #-}

-- | The source behind one stack frame.
--
-- Its own module rather than a function in "Pages.LogExplorer.LogItem", because the model it
-- needs ("Models.Projects.CodeContext") reaches GitHub through @Models.Projects.GitSync@,
-- which reaches @Pkg.Components.Widget@, which imports @LogItem@ — a cycle. The renderer in
-- "Pages.Components" only ever builds the URL, so nothing on the rendering side has to know
-- this module exists.
module Pages.CodeContext (wikiGetH, memoryGetH, memoryPostH, MemoryForm (..), WikiGet (..), repositoryAnalyzePostH, repositoryResumePostH, repositoryFolderPostH, repositoryConflictPostH, repositoryDetachPostH, FolderForm (..), ConflictForm (..), repositoryTokenGetH, repositoryTokenPostH, RepositoryTokenGet (..), RepositoryTokenForm (..), codeContextH, FrameSource (..), repositoriesGetH, RepositoriesGet (..), serviceRepositoriesGetH, repositoryGetH, repositoryDeleteH, RepositoryRemoval (..), repositorySourceGetH, RepositorySourceGet, repositorySourcePostH, repositorySourceDeleteH, repositoryReviewsPostH, ReviewChange (..), repositorySourceEnabledPostH, SourceContextForm (..), repositoryConnectGetH, repositoryConnectPostH, RepositoryConnectGet (..), RepositoryConnectForm (..), RepositoryGet (..), ReviewReadiness (..), RepositoryTab (..), codeMappingsEditorGetH, installationGapsGetH, InstallationGaps (..), codeMappingsPostH, codeMappingsDeleteH, CodeMappingForm (..), MappingsPanel, MappingRejection (..), impactReviewSettingsPostH, impactReviewRetryH, impactReviewRatingH, ReviewRating (..), issueFixesGetH, issueFixGetH, issueFixEvidenceH, issueFixMediaH, issueFixPackageH, rangedMedia) where

import BackgroundJobs (enqueueAIRoutine)
import BackgroundJobs.Types qualified as Jobs
import Commonmark qualified as Markdown
import Commonmark.Extensions (HasWikilinks (..), TitlePosition (..), gfmExtensions, wikilinksSpec)
import Data.Aeson qualified as AE
import Data.Aeson.Types qualified as AET
import Data.Algorithm.Diff qualified as Diff
import Data.ByteString.Lazy qualified as LBS
import Data.Cache qualified as Cache
import Data.Default (def)
import Data.Effectful.AgentArtifacts qualified as Artifacts
import Data.Effectful.CodeReview qualified as Agent
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID qualified as UUIDEff
import Data.Effectful.Wreq qualified as W
import Data.Foldable1 qualified as F1
import Data.List (lookup, partition)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Pool (withResource)
import Data.Scientific (FPFormat (Fixed), formatScientific)
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Data.Yaml qualified as Yaml
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Effectful (Eff, IOE, (:>))
import Effectful.Error.Static (Error, throwError)
import Effectful.Exception (trySync)
import Effectful.Reader.Static qualified
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Lucid hiding (for_)
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxConfirm_, hxDelete_, hxGet_, hxInclude_, hxIndicator_, hxPost_, hxPushUrl_, hxSelect_, hxSwap_, hxTarget_, hxTrigger_)
import Lucid.Hyperscript (__)
import Models.Apis.Issues qualified as Issues
import Models.Projects.Activation qualified as Activation
import Models.Projects.AgentUsage qualified as Usage
import Models.Projects.CodeContext qualified as CodeContext
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.ImpactReviews qualified as ImpactReviews
import Models.Projects.IssueFixes qualified as IssueFixes
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.ProjectMemory qualified as Memory
import Models.Projects.Projects qualified as Projects
import Models.Projects.RepositorySync qualified as RepositorySync
import Network.HTTP.Types qualified as H
import Network.HTTP.Types.Header qualified as Header
import Network.Wai qualified as Wai
import Numeric (showFFloat)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), bodyWrapper, mkPageCtx, stepUrl)
import Pages.Components (BadgeColor (..), EmptyStateAction (..), EmptyStateCfg (..), FieldCfg (..), FieldSize (..), PanelCfg (..), PanelStyle (..), callout_, colorChip_, dialogTrigger_, disclosure_, emptyState_, externalLink_, filterInputAttr_, formCheckbox_, formField_, formSelectFieldWith_, formSelectField_, infoTip_, installationSettingsLink_, localTimeFmt_, morphPostAttrs_, morphTarget_, nativeDialog_, options_, panel_, searchInput_, submitBtn_)
import Pkg.Components.Table qualified as Table
import Pkg.DeriveUtils (UUIDId (..))
import Pkg.Git qualified as Git
import Pkg.ImpactReview qualified as ImpactReview
import Relude
import Servant (Header, Headers, ServerError (errHeaders), addHeader, err403, err404, err503, getResponse)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Logging qualified as Log
import System.Types (ATAuthCtx, ActionResult, DB, Done, Outcome (..), Refusal (..), Rendered (..), RespHeaders, Toast (..), ToastLevel (..), act, addErrorToast, addRespHeaders, addSuccessToast, done, redirectCS)
import Text.Slugify (slugify)
import Utils (LoadingSize (..), TabStrip (..), countNoun, faSprite_, htmxIndicator_, navTabStrip_, nonEmptyT, renderMarkdown, sanitizeMarkdownHtml, textOnlyHtml)
import Web.ApiTypes (readOnlyMessage)
import Web.FormUrlEncoded (FromForm)
import Web.HttpApiData (toUrlPiece)
import Web.Links (CookieProtectedRoutes (..), IssuesRoutes' (..), RepositoryTab (..), urls)


issueFixForViewer :: (DB es, Error ServerError :> es) => Projects.ProjectId -> IssueFixes.FixId -> Projects.Session -> Eff es (Agent.FixResult, Agent.Explanation)
issueFixForViewer pid fid session = do
  let missing = err404{errHeaders = [(Header.hCacheControl, "private, no-store")]}
  when (Projects.isDemoGuest session.user) $ throwError missing
  maybe (throwError missing) pure =<< IssueFixes.mediaFor pid fid session.user.id


issueFixGetH :: Projects.ProjectId -> IssueFixes.FixId -> ATAuthCtx (Headers '[Header "Cache-Control" Text] (Html ()))
issueFixGetH pid fid = do
  session <- Projects.getSession
  (result, explanation) <- issueFixForViewer pid fid session
  (_, _, bw) <- mkPageCtx pid
  totals <- Usage.usageTotals Usage.Fixes pid
  publication <- listToMaybe <$> IssueFixes.publications pid session.user.id [fid]
  void $ issueFixForViewer pid fid session
  pure $ addHeader @"Cache-Control" ("private, no-store" :: Text) $ bodyWrapper bw{pageTitle = "Issue fix"} $ div_ [class_ "h-full overflow-y-auto"] $ section_ [class_ "mx-auto max-w-5xl space-y-6 px-4 py-6 sm:px-8"] do
    a_ [href_ (urls.repositoriesGet pid (Just Fixes) Nothing), class_ "text-sm text-textBrand hover:underline"] "All issue fixes"
    issueFixEvidence_ pid fid publication result explanation
    section_ [class_ "space-y-2 text-sm text-textWeak"] do
      h2_ [class_ "font-medium text-textStrong"] "Recorded usage"
      for_ (find ((== Just fid) . (.runId)) totals) \total -> do
        p_ $ toHtml $ usageText total.usage
        p_ $ toHtml $ resourceText total.resources


issueFixEvidenceH :: Projects.ProjectId -> IssueFixes.FixId -> ATAuthCtx (Html ())
issueFixEvidenceH pid fid = do
  session <- Projects.getSession
  when (Projects.isDemoGuest session.user) $ throwError err404
  media <- IssueFixes.mediaFor pid fid session.user.id
  publication <- listToMaybe <$> IssueFixes.publications pid session.user.id [fid]
  pure $ maybe (p_ [role_ "status", class_ "text-sm text-textWeak"] "No explanation is available for this fix.") (uncurry $ issueFixEvidence_ pid fid publication) media


publicationStatus_ :: Maybe IssueFixes.Published -> Html ()
publicationStatus_ published = p_ [class_ "flex flex-wrap items-baseline gap-x-2 gap-y-1 text-sm text-textWeak"] $ case published of
  Nothing -> "No confirmed pull request"
  Just pr -> do
    let slug = pr.owner <> "/" <> pr.repo
    a_ [class_ "text-textBrand hover:underline", href_ ("https://github.com/" <> slug <> "/pull/" <> show pr.number)] $ toHtml $ slug <> " #" <> show pr.number
    for_ pr.changedHead \actual -> span_ $ toHtml $ "Head changed to " <> T.take 10 actual <> " after verification"
    case pr.outcome of
      Nothing -> "Published"
      Just IssueFixes.DraftPR -> "Draft"
      Just IssueFixes.ReadyPR -> "Open for review"
      Just IssueFixes.ClosedPR -> "Closed without merging"
      Just (IssueFixes.MergedPR sha deployment) -> do
        span_ $ toHtml $ "Merged as " <> T.take 10 (IssueFixes.revisionText sha)
        case deployment of
          IssueFixes.AwaitingDeployment -> "Awaiting production evidence"
          IssueFixes.DeploymentUnavailable -> "Deployment status unavailable"
          IssueFixes.AwaitingSignal gap -> toHtml $ "Deployment unconfirmed. " <> signal gap
          IssueFixes.Deployed revision at recovery -> do
            for_ pr.firstDeployedAt \firstAt -> when (firstAt < at) $ span_ do
              "First seen in production "
              localTimeFmt_ "MMM d, HH:mm" firstAt
            span_ do
              "Production "
              toHtml $ T.take 10 (IssueFixes.revisionText revision) <> " · "
              localTimeFmt_ "MMM d, HH:mm" at
            span_ $ toHtml @Text $ case recovery of
              IssueFixes.SampleUnavailable -> "Production telemetry unavailable"
              IssueFixes.Unversioned n hits -> show n <> " traces for affected operations and " <> show hits <> " matching events without a revision"
              IssueFixes.NoSample -> "No comparable traffic observed"
              IssueFixes.Insufficient gap -> signal gap
              IssueFixes.UnconfirmedResponses total n -> show n <> " of " <> show total <> " outbound traces included a request without a confirmed success"
              IssueFixes.Watching 1 -> "Monitoring one trace for affected operations"
              IssueFixes.Watching n -> "Monitoring " <> show n <> " traces for affected operations"
              IssueFixes.Quiet n -> "No recurrence across " <> show n <> " traces for affected operations"
              IssueFixes.Recurred 1 -> "One matching event after deployment"
              IssueFixes.Recurred n -> show n <> " matching events after deployment"
              IssueFixes.Measured before after ->
                let number n = toText $ showFFloat (Just 2) n ""
                    sample w =
                      number w.p95Ms
                        <> " ms, "
                        <> number w.callsPerTrace
                        <> " spans per trace across "
                        <> show w.traces
                        <> " traces"
                        <> foldMap (\n -> " (" <> show n <> " matched the original signal)") w.affectedTraces
                    change = number $ 100 * (after.p95Ms / before.p95Ms - 1)
                 in "Production p95 total span time per trace changed by " <> change <> "% · Base " <> sample before <> " · Deployed " <> sample after
    for_ pr.firstQuiet \(IssueFixes.QuietWindow observedAt revision traces) -> case pr.outcome of
      Just (IssueFixes.MergedPR _ (IssueFixes.Deployed current _ IssueFixes.Quiet{})) | current == revision -> pass
      _ -> span_ do
        toHtml $ "Earlier check found no recurrence across " <> show traces <> " traces on " <> T.take 10 (IssueFixes.revisionText revision) <> " · "
        localTimeFmt_ "MMM d, HH:mm" observedAt
    for_ pr.checkedAt \at -> span_ [class_ "text-xs tabular-nums"] do
      if pr.checkFailed then "Refresh failed " else "Checked "
      localTimeFmt_ "MMM d, HH:mm" at
  where
    signal IssueFixes.NoProductionActivity = "No events labelled as production for this service in the latest sample. Check deployment.environment.name."
    signal IssueFixes.NoGitRevision = "Production traffic lacks a usable revision. Send the full Git SHA in service.version or vcs.ref.head.revision."


issueFixEvidence_ :: Projects.ProjectId -> IssueFixes.FixId -> Maybe IssueFixes.Published -> Agent.FixResult -> Agent.Explanation -> Html ()
issueFixEvidence_ pid fid publication result explanation =
  let media = urls.issueFixMedia pid fid
   in section_ [Aria.label_ "Verified fix evidence", class_ "space-y-6"] do
        header_ [class_ "space-y-2"] do
          h2_ [class_ "text-xl font-semibold text-textStrong break-words"] $ toHtml result.summary
          publicationStatus_ publication
          for_ explanation.benchmark $ p_ [class_ "text-sm"] . toHtml . Artifacts.benchmarkSummary
          p_ [class_ "text-sm text-textWeak"] do
            toHtml @Text "Verified candidate "
            code_ $ toHtml $ T.take 12 $ IssueFixes.revisionText result.head
          p_ [class_ "text-sm text-textWeak"] $ toHtml @Text $ "Inferred cause: " <> result.rootCause
        video_ [term "controls" "", term "preload" "metadata", term "playsinline" "", term "aria-label" "Bug reproduction and verified fix", term "poster" (media Artifacts.Before), width_ (show explanation.width), height_ (show explanation.height), class_ "aspect-video h-auto w-full rounded-lg border border-strokeWeak"] do
          source_ [src_ (media Artifacts.Video), type_ "video/mp4"]
          track_ [src_ (media Artifacts.Captions), term "kind" "captions", term "srclang" "en", label_ "English captions", term "default" ""]
          p_ $ a_ [href_ (media Artifacts.Video), term "download" "explanation.mp4"] "Download the explanation video"
        p_ [class_ "text-sm text-textWeak"] "The video uses retained verification evidence. The cause is an agent inference."
        figure_ [class_ "space-y-2"] do
          img_ [src_ (media Artifacts.Diagram), alt_ "Diagram of the reproduced failure, inferred cause, change, and passing regression", class_ "w-full rounded-lg border border-strokeWeak"]
          figcaption_ [class_ "text-sm text-textWeak"] $ a_ [href_ (media Artifacts.Captions), class_ "text-textBrand hover:underline"] "Read the video captions"
        section_ [class_ "space-y-2"] do
          h3_ [class_ "text-base font-semibold text-textStrong"] "Pull request package"
          p_ [class_ "text-sm text-textWeak"] "A short description, video, diagram, captions, and verification metadata."
          a_ [href_ (urls.issueFixPackage pid fid), term "download" "publication.tar", class_ "btn btn-sm btn-outline"] "Download PR package"


issueFixPackageH :: Projects.ProjectId -> IssueFixes.FixId -> Wai.Request -> (Wai.Response -> IO Wai.ResponseReceived) -> ATAuthCtx Wai.ResponseReceived
issueFixPackageH pid fid request send = do
  session <- Projects.getSession
  (result, explanation) <- issueFixForViewer pid fid session
  let headers = [(Header.hCacheControl, "private, no-store"), (Header.hVary, "Cookie, Authorization"), ("X-Content-Type-Options", "nosniff")]
  if Wai.requestMethod request `notElem` [H.methodGet, H.methodHead]
    then liftIO $ send $ Wai.responseLBS H.status405 ((Header.hAllow, "GET, HEAD") : headers) ""
    else do
      origin <- (.config.hostUrl) <$> Effectful.Reader.Static.ask @AuthContext
      issue <- maybe (throwError err404{errHeaders = [(Header.hCacheControl, "private, no-store")]}) pure =<< IssueFixes.fixedIssue pid result.issueId
      archive <- either (const $ throwError err503{errHeaders = [(Header.hCacheControl, "private, no-store")]}) (pure . Artifacts.archiveBytes) =<< Artifacts.packageFixMedia issue result explanation origin
      void $ issueFixForViewer pid fid session
      liftIO $ send $ Wai.responseLBS H.status200 (headers <> [(Header.hContentType, "application/x-tar"), (Header.hContentDisposition, "attachment; filename=publication.tar"), (Header.hContentLength, encodeUtf8 $ show $ LBS.length archive)]) $ if Wai.requestMethod request == H.methodHead then "" else archive


issueFixMediaH :: Projects.ProjectId -> IssueFixes.FixId -> Artifacts.Asset -> Wai.Request -> (Wai.Response -> IO Wai.ResponseReceived) -> ATAuthCtx Wai.ResponseReceived
issueFixMediaH pid fid asset request send = do
  session <- Projects.getSession
  (_, explanation) <- issueFixForViewer pid fid session
  if Wai.requestMethod request `notElem` [H.methodGet, H.methodHead]
    then liftIO $ send $ Wai.responseLBS H.status405 [(Header.hAllow, "GET, HEAD"), (Header.hCacheControl, "private, no-store")] ""
    else do
      bytes <- either (const $ throwError err503{errHeaders = [(Header.hCacheControl, "private, no-store")]}) (pure . Artifacts.verifiedBytes) =<< Artifacts.readFixMedia explanation asset
      void $ issueFixForViewer pid fid session
      liftIO $ send $ rangedMedia request [(Header.hContentType, Artifacts.assetMime asset), (Header.hCacheControl, "private, no-store"), (Header.hVary, "Cookie, Authorization")] bytes


-- | Media bytes with single-range support, which Safari needs to play video.
rangedMedia :: Wai.Request -> [Header.Header] -> LBS.ByteString -> Wai.Response
rangedMedia request extra bytes = case selected of
  Nothing -> Wai.responseLBS H.status416 ((Header.hContentRange, "bytes */" <> encodeUtf8 (show size)) : headers) ""
  Just (status, (startByte, lastByte)) ->
    let byteCount = lastByte - startByte + 1
        responseHeaders = headers <> [(Header.hContentLength, encodeUtf8 $ show byteCount)] <> [(Header.hContentRange, encodeUtf8 $ "bytes " <> show startByte <> "-" <> show lastByte <> "/" <> show size) | status == H.status206]
        body = if Wai.requestMethod request == H.methodHead then "" else LBS.take (fromIntegral byteCount) $ LBS.drop (fromIntegral startByte) bytes
     in Wai.responseLBS status responseHeaders body
  where
    size = fromIntegral $ LBS.length bytes :: Integer
    headers = extra <> [(Header.hAcceptRanges, "bytes"), ("X-Content-Type-Options", "nosniff"), ("Content-Security-Policy", "default-src 'none'; sandbox")]
    selected = case lookup Header.hRange $ Wai.requestHeaders request of
      Just value
        | Wai.requestMethod request == H.methodGet
        , Just [range] <- Header.parseByteRanges value ->
            (H.status206,) <$> case range of
              Header.ByteRangeFrom startByte | startByte < size -> Just (startByte, size - 1)
              Header.ByteRangeFromTo startByte lastByte | startByte < size && startByte <= lastByte -> Just (startByte, min lastByte $ size - 1)
              Header.ByteRangeSuffix count | count > 0 -> Just (max 0 $ size - count, size - 1)
              _ -> Nothing
      _ -> Just (H.status200, (0, size - 1))


-- | Source around one stack frame, read from the repository linked to the project.
--
-- Every outcome renders as a line of prose inside the frame's panel rather than as an error
-- response: this is a progressive enhancement on a stack trace that already reads fine
-- without it, and a project that has never configured a code mapping must not be shown a
-- failure it did not cause. The reasons are distinguished, though — "no mapping covers this
-- path" and "that line is past the end of the file" have different fixes, and collapsing
-- them into silence sends the reader to configure something already configured.
codeContextH :: Projects.ProjectId -> Maybe Text -> Maybe Int -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders FrameSource)
codeContextH pid fileM lineM svcM revM = do
  _ <- Projects.sessionAndProject pid
  authCtx <- Effectful.Reader.Static.ask @AuthContext
  addRespHeaders =<< case (nonEmptyT fileM, lineM) of
    (Just path, Just n) -> either (SnippetUnavailable pid) SnippetFound <$> W.runHTTPWreqVia authCtx.httpManager (CodeContext.fetchSnippet authCtx.codeBlobCache authCtx.config pid svcM (nonEmptyT revM) path n)
    _ -> pure NoFrameLine


data FrameSource = NoFrameLine | SnippetUnavailable Projects.ProjectId CodeContext.SnippetError | SnippetFound CodeContext.Snippet
  deriving stock (Eq, Show)


instance ToHtml FrameSource where
  toHtmlRaw = toHtml
  toHtml = \case
    NoFrameLine -> note_ "This frame has no file and line to look up." Nothing
    -- An unmapped frame is the one failure the reader can act on from here, so it is the one
    -- that gets a control — carrying the path, so the form it opens is already filled in.
    SnippetUnavailable pid err -> note_ (CodeContext.snippetErrorMessage err) case err of
      CodeContext.NoMapping path -> Just $ urls.repositoriesGet pid Nothing (Just path)
      (CodeContext.CredentialGone; CodeContext.ReadFailed{}; CodeContext.ConnectionInvalid{}; CodeContext.LineOutOfRange{}) -> Nothing
    -- No empty-body arm: 'fetchSnippet' returns a 'Left' for a line past the end of the
    -- file, so a 'Snippet' that reaches here has source in it.
    SnippetFound s ->
      div_ [class_ "mt-1 rounded-md border border-strokeWeak overflow-hidden font-mono text-2xs leading-relaxed"]
        $ forM_ (zip [s.startLine ..] s.body) \(n, src) ->
          -- The failing line is marked by a background AND a gutter caret, never by
          -- colour alone: it is the one line in this panel a reader must not miss.
          div_ [class_ $ "flex " <> bool "" "bg-fillError-weak" (n == s.focusLine)] do
            span_ [class_ "shrink-0 w-12 px-2 text-right tabular-nums text-textWeak select-none border-r border-strokeWeak"] $ toHtml @Text (show n)
            span_ [class_ $ "shrink-0 w-3 text-center " <> bool "text-transparent" "text-textError" (n == s.focusLine)] $ toHtml @Text "›"
            span_ [class_ "px-2 whitespace-pre overflow-x-auto c-scroll"] $ toHtml src
    where
      note_ :: Monad m => Text -> Maybe Text -> HtmlT m ()
      note_ msg fixUrlM = div_ [class_ "pl-5 py-1 text-2xs text-textWeak italic flex items-center gap-2"] do
        toHtml msg
        whenJust fixUrlM \url -> a_ [href_ url, class_ "not-italic text-textBrand underline shrink-0"] "Choose a repository"


-- | Mapping form. Only @repo@ is required, and it arrives from a picker rather than a text
-- box — the account's repositories are a list we already hold, so typing one is an
-- opportunity to typo, not a choice.
--
-- @samplePath@ is a line pasted out of a real stack trace. When it is given, the two path
-- fields are derived from it against the repository's file list instead of being typed; see
-- 'CodeContext.deriveMapping'.
data CodeMappingForm = CodeMappingForm
  { repo :: Maybe Text
  , ref :: Maybe Text
  , service :: Maybe Text
  , samplePath :: Maybe Text
  , pathPrefix :: Maybe Text
  , sourceRoot :: Maybe Text
  , credentialId :: Maybe GitSync.GitHubCredentialId
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | The mapping editor. @sample@ carries a stack-frame path in from the frame that had no
-- mapping, so arriving from an unmapped trace lands on a form already holding the example it
-- needs.
data MemoryForm = MemoryForm {pageId :: Memory.PageId, version :: Word32, path :: Maybe Text, title :: Text, body :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | @NewPage@ carries the path to prefill; @Landing@ is the wiki index.
data WikiSelection = Landing | NewPage Text | ById Memory.PageId | ByPath Memory.PagePath


data WikiTree = WikiTree (Maybe Memory.Page) (Map Text WikiTree)


-- | Markdown rendered for the wiki, where @[[path|label]]@ links to another page.
data WikiDoc


instance Markdown.Rangeable (Markdown.Html WikiDoc) where
  ranged _ = id


-- | Valid targets become @wiki:@ hrefs that the renderer resolves to the project wiki; others stay plain text.
instance {-# OVERLAPPING #-} HasWikilinks (Markdown.Html WikiDoc) where
  wikilink target label = either (const label) (\path -> Markdown.addAttribute ("class", "wikilink") $ Markdown.link ("wiki:" <> Memory.pagePathText path) "" label) $ Memory.mkPagePath target


wikiGetH :: Projects.ProjectId -> [Text] -> Maybe Memory.PagePath -> Maybe Text -> Maybe Text -> Bool -> ATAuthCtx (RespHeaders (PageCtx WikiGet))
wikiGetH pid segments after search folder edit = do
  when (any (T.any (== '/')) segments) $ throwError err404
  selection <- if null segments then pure $ maybe Landing (NewPage . (\f -> bool (f <> "/") "" $ T.null f) . T.dropAround (== '/')) folder else either (const $ throwError err404) (pure . ByPath) $ Memory.mkPagePath $ T.intercalate "/" segments
  memoryPageH pid selection after (nonEmptyT $ T.strip <$> search) edit Nothing


memoryGetH :: Projects.ProjectId -> Maybe Memory.PageId -> ATAuthCtx (RespHeaders (PageCtx WikiGet))
memoryGetH pid page = memoryPageH pid (maybe Landing ById page) Nothing Nothing False Nothing


wikiPageUrl :: Projects.ProjectId -> Memory.PagePath -> Bool -> Text
wikiPageUrl pid path = urls.projectWikiGet pid (T.splitOn "/" $ Memory.pagePathText path) Nothing Nothing Nothing


memoryPostH :: Projects.ProjectId -> MemoryForm -> ATAuthCtx (RespHeaders (PageCtx WikiGet))
memoryPostH pid form = do
  requireReviewWrite pid
  session <- Projects.getSession
  -- A blank path, or one ending in a folder, takes its page name from the title.
  let named path = bool path (path <> slugify form.title) $ T.null path || "/" `T.isSuffixOf` path
  case (,) <$> traverse (Memory.mkPagePath . named . T.strip) form.path <*> (Memory.Document <$> Memory.mkMemoryText form.title <*> Memory.mkMemoryText form.body) of
    Left message -> redraft message
    Right (path, document) ->
      Memory.writePage pid form.pageId form.version path document (Memory.Member session.user.id) >>= \case
        Left Memory.StaleRevision -> redraft "This page changed while you were editing. Your draft is below. Open the latest revision before saving again."
        Left Memory.PathTaken -> redraft "Another page already uses this path. Your draft is below. Choose a different path."
        Right page -> do
          addSuccessToast "Wiki page saved" Nothing
          redirectCS $ wikiPageUrl pid page.path False
          memoryGetH pid $ Just form.pageId
  where
    redraft message = memoryPageH pid (ById form.pageId) Nothing Nothing False (Just (form, message))


data WikiGet = WikiGet
  { projectId :: Projects.ProjectId
  , canEdit :: Bool
  , editing :: Bool
  , pages :: [Memory.Page]
  , search :: Maybe Text
  , backlinks :: [Memory.Page]
  , history :: [Memory.Page]
  , form :: MemoryForm
  , message :: Maybe Text
  }
  deriving stock (Generic, Show)


memoryPageH :: Projects.ProjectId -> WikiSelection -> Maybe Memory.PagePath -> Maybe Text -> Bool -> Maybe (MemoryForm, Text) -> ATAuthCtx (RespHeaders (PageCtx WikiGet))
memoryPageH pid selection after search editRequested draft = do
  (session, _, bw) <- mkPageCtx pid
  when (Projects.isDemoGuest session.user) $ throwError err404
  canEdit <- maybe False (>= ProjectMembers.PEdit) <$> ProjectMembers.getSessionPermission pid session.user.id
  -- @newPath@ is the path a new page starts at; an editor following a link to a missing page gets one there.
  (selected, newPath) <- case selection of
    Landing -> pure (Nothing, Nothing)
    NewPage path -> pure (Nothing, Just path)
    ById page -> pure (Just page, Nothing)
    ByPath path ->
      Memory.pageAtPath pid path >>= \case
        Just page -> pure (Just page, Nothing)
        Nothing | canEdit -> pure (Nothing, Just $ Memory.pagePathText path)
        Nothing -> throwError err404
  pages <- Memory.pageWindow pid (maybe Memory.AllPages Memory.Matching search) after
  history <- maybe (pure []) (Memory.pageHistory pid) selected
  let current = listToMaybe history
  when (isJust selected && isNothing current && isNothing draft) $ throwError err404
  backlinks <- maybe (pure []) (\page -> Memory.pageWindow pid (Memory.LinkingTo page.path) Nothing) current
  fresh <- maybe (UUIDId <$> UUIDEff.genUUID) pure selected
  let edit = maybe (MemoryForm fresh 0 (newPath <|> Just "") "" "") (\page -> MemoryForm page.id (fromIntegral page.version) (Just $ Memory.pagePathText page.path) (Memory.memoryText page.document.title) (Memory.memoryText page.document.body)) current
  let editing = canEdit && (editRequested || isJust draft || isJust newPath)
      actions = div_ [class_ "flex items-center gap-2"] case (editing, current) of
        (True, _) -> do
          span_ [id_ "wiki-dirty", hidden_ "", class_ "text-xs text-textWeak", [__|on input from #wiki-form remove @hidden from me|]] "Unsaved changes"
          for_ current \page -> a_ [href_ $ wikiPageUrl pid page.path False, class_ "btn btn-ghost btn-sm", [__|on click if #wiki-dirty.hidden is false and not confirm('Discard unsaved changes?') halt the event|]] "Cancel"
          button_ [type_ "submit", term "form" "wiki-form", title_ "Save (\x2318S)", class_ "btn btn-primary btn-sm"] "Save page"
        (False, Just page) -> a_ (class_ "btn btn-primary btn-sm gap-1.5" : repositoryNavAttrs (wikiPageUrl pid page.path True)) $ faSprite_ "pen-to-square" "regular" "h-3.5 w-3.5" >> "Edit"
        (False, Nothing) -> a_ (class_ "btn btn-primary btn-sm gap-1.5" : repositoryNavAttrs (urls.projectWikiGet pid [] Nothing Nothing (Just "") False)) $ faSprite_ "plus" "regular" "h-3.5 w-3.5" >> "New page"
  addRespHeaders $ PageCtx (repositoryBWConfig bw pid Wiki Nothing canEdit True){pageActions = actions <$ guard canEdit} $ WikiGet pid canEdit editing pages search backlinks history (maybe edit fst draft) (snd <$> draft)


instance ToHtml WikiGet where
  toHtml WikiGet{projectId = pid, canEdit, editing, pages, search, backlinks, history, form, message} = toHtmlRaw $ repositoryLayout_ Nothing do
    let current = listToMaybe history
        base = urls.projectWikiGet pid [] Nothing Nothing Nothing False
        newPageUrl folder = urls.projectWikiGet pid [] Nothing Nothing (Just folder) False
        pageLink page = wikiPageUrl pid page.path False
        visible = take Memory.pageLimit pages
        displayed = visible <> [page | page <- maybeToList current, all ((/= page.id) . (.id)) visible]
        title page = toHtml $ Memory.memoryText page.document.title
        author = \case
          Memory.Member _ -> "Project member"
          Memory.Agent _ -> "Agent"
          Memory.Conversation _ -> "AI conversation"
          Memory.Run run -> a_ [href_ $ urls.aiRoutineRunGet pid run Nothing, class_ "underline underline-offset-2"] "Agent run"
        edited page = span_ [class_ "tabular-nums"] do
          toHtml @Text $ "Revision " <> show page.version <> " · "
          author page.author
          " · "
          localTimeFmt_ "MMM d, yyyy HH:mm" page.updatedAt
        baseSyntax = wikilinksSpec TitleAfterPipe <> gfmExtensions <> Markdown.defaultSyntaxSpec
        syntax = textOnlyHtml baseSyntax
        pageBody body = div_ [class_ "prose max-w-none break-words text-textStrong [&_pre]:overflow-x-auto"] $ case runIdentity $ Markdown.commonmarkWith syntax "" body of
          Left _ -> toHtml body
          Right (parsed :: Markdown.Html WikiDoc) -> toHtmlRaw $ sanitizeMarkdownHtml $ T.replace "href=\"wiki:" ("href=\"" <> base <> "/") $ toStrict $ Markdown.renderHtml parsed
        revisionLines page = ("Title: " <> Memory.memoryText page.document.title) : "" : lines (Memory.memoryText page.document.body)
        revisionDiff old new = pre_ [class_ "overflow-x-auto rounded-lg bg-fillWeak py-2 text-xs leading-relaxed"] $ for_ (Diff.getGroupedDiff (revisionLines old) (revisionLines new)) \case
          Diff.First removed -> diffLines "bg-fillError-weak text-textError" "- " removed
          Diff.Second added -> diffLines "bg-fillSuccess-weak text-textSuccess" "+ " added
          Diff.Both same _ -> diffLines "text-textWeak" "  " $ if length same > 5 then take 2 same <> ["\x22EF " <> show (length same - 4) <> " unchanged lines"] <> drop (length same - 2) same else same
          where
            diffLines cls sigil = traverse_ \line -> span_ [class_ $ "block whitespace-pre-wrap break-words px-2 " <> cls] $ toHtml @Text $ sigil <> line
        newPageIn folder = a_ ([Aria.label_ $ "New page in " <> folder, title_ "New page", class_ "btn btn-ghost btn-xs btn-square shrink-0 opacity-0 group-hover/row:opacity-100 focus-visible:opacity-100"] <> repositoryNavAttrs (newPageUrl folder)) $ faSprite_ "plus" "regular" "h-3 w-3"
    div_ [class_ "grid min-h-full md:grid-cols-[16rem_minmax(0,1fr)]"] do
      nav_ [Aria.label_ "Wiki pages", class_ "min-w-0 space-y-3 border-strokeWeak pb-6 md:sticky md:top-0 md:max-h-[calc(100dvh-8rem)] md:self-start md:overflow-y-auto md:border-r md:pr-3", term "preload" "mouseover"] do
        div_ [class_ "flex items-center justify-between gap-2 ps-2"] do
          span_ [class_ "text-xs font-semibold uppercase tracking-wider text-textWeak"] "Pages"
          when canEdit $ a_ ([Aria.label_ "New page", title_ "New page", class_ "btn btn-ghost btn-sm btn-square"] <> repositoryNavAttrs (newPageUrl "")) $ faSprite_ "plus" "regular" "h-3.5 w-3.5"
        form_ [method_ "get", action_ base, role_ "search"]
          $ searchInput_ "w-full" "Search pages" ([id_ "wiki-search", name_ "q", value_ $ fromMaybe "" search, hxGet_ base, hxTrigger_ "input changed delay:300ms, search", hxPushUrl_ "true"] <> morphTarget_ "repository-content")
        when (null pages) $ p_ [class_ "px-2 text-sm text-textWeak"] $ maybe "No pages yet." (\q -> toHtml $ "No pages match \x201C" <> q <> "\x201D.") search
        let insert page [] (WikiTree _ children) = WikiTree (Just page) children
            insert page (segment : rest) (WikiTree item children) = WikiTree item $ Map.alter (Just . insert page rest . fromMaybe (WikiTree Nothing mempty)) segment children
            tree = foldr (\page -> insert page $ T.splitOn "/" $ Memory.pagePathText page.path) (WikiTree Nothing mempty) displayed
            isCurrent item = Just item.id == ((.id) <$> current)
            link item = a_ ([class_ $ "flex min-w-0 items-center gap-2 rounded-md px-2 py-1.5 text-sm focus-visible:outline-2 focus-visible:outline-strokeFocus " <> bool "text-textWeak hover:bg-fillWeak hover:text-textStrong" "bg-fillBrand-weak font-medium text-textStrong" (isCurrent item), title_ $ Memory.pagePathText item.path] <> [term "aria-current" "page" | isCurrent item] <> repositoryNavAttrs (pageLink item)) do
              faSprite_ "file-lines" "regular" "h-3.5 w-3.5 shrink-0"
              span_ [class_ "truncate"] $ title item
            renderTree prefix (WikiTree _ children) = ul_ [class_ "space-y-px"] $ for_ (Map.toAscList children) \(segment, branch@(WikiTree page descendants)) -> li_ do
              let folder = T.intercalate "/" (prefix <> [segment])
                  holdsCurrent = maybe True (\item -> Memory.pagePathText item.path == folder || (folder <> "/") `T.isPrefixOf` Memory.pagePathText item.path) current
              if Map.null descendants
                then for_ page link
                else details_ ([class_ "group/folder"] <> [open_ "" | holdsCurrent]) do
                  summary_ [class_ "group/row flex cursor-pointer list-none items-center gap-1 rounded-md py-1 ps-1 pe-1 text-sm text-textStrong hover:bg-fillWeak [&::-webkit-details-marker]:hidden"] do
                    faSprite_ "chevron-right" "regular" "h-3 w-3 shrink-0 text-iconNeutral transition-transform group-open/folder:rotate-90"
                    faSprite_ "folder" "regular" "h-3.5 w-3.5 shrink-0 text-iconNeutral"
                    span_ [class_ "min-w-0 flex-1 truncate"] $ toHtml segment
                    when canEdit $ newPageIn folder
                  div_ [class_ "ms-3 border-s border-strokeWeak ps-1"] do
                    for_ page link
                    renderTree (prefix <> [segment]) branch
        case search of
          Nothing -> renderTree [] tree
          Just _ -> ul_ [class_ "space-y-px"] $ for_ visible \page -> li_ $ a_ (class_ "block rounded-md px-2 py-1.5 hover:bg-fillWeak" : repositoryNavAttrs (pageLink page)) do
            span_ [class_ "block truncate text-sm text-textStrong"] $ title page
            span_ [class_ "block truncate font-mono text-xs text-textWeak"] $ toHtml $ Memory.pagePathText page.path
        when (length pages > Memory.pageLimit) $ for_ (viaNonEmpty last visible) \page ->
          a_ (class_ "block px-2 py-1.5 text-sm text-textBrand hover:underline" : repositoryNavAttrs (urls.projectWikiGet pid [] (Just page.path) search Nothing False)) "More pages"
      article_ [class_ "min-w-0 pb-16 md:px-10"] do
        header_ [class_ "sticky top-0 z-10 flex min-h-12 flex-wrap items-center gap-x-3 gap-y-1 border-b border-strokeWeak bg-bgBase py-2"] do
          nav_ [Aria.label_ "Wiki breadcrumb", class_ "flex min-w-0 flex-1 items-center gap-1 text-sm text-textWeak"] do
            a_ (class_ "hover:text-textStrong" : repositoryNavAttrs base) "Wiki"
            for_ (maybe (bool [] ["New page"] editing) (T.splitOn "/" . Memory.pagePathText . (.path)) current) \segment -> do
              faSprite_ "chevron-right" "regular" "h-2.5 w-2.5 shrink-0"
              span_ [class_ "truncate last:text-textStrong"] $ toHtml segment
          unless editing $ for_ current $ p_ [class_ "text-xs text-textWeak"] . edited
        div_ [class_ "mx-auto max-w-3xl"] do
          unless editing $ case current of
            Just page -> div_ [class_ "space-y-6 pt-8"] do
              h2_ [class_ "text-3xl font-bold tracking-tight text-balance text-textStrong"] $ title page
              pageBody $ Memory.memoryText page.document.body
            Nothing -> div_ [class_ "space-y-4 pt-16"] do
              h2_ [class_ "text-2xl font-semibold tracking-tight text-textStrong"] "Project wiki"
              p_ [class_ "max-w-prose text-sm text-textWeak"] "Shared notes and runbooks for this project. Check dated conclusions against current source and telemetry."
              unless (null pages) $ section_ [Aria.labelledby_ "wiki-recent", class_ "space-y-1 pt-4"] do
                h3_ [id_ "wiki-recent", class_ "text-xs font-semibold uppercase tracking-wider text-textWeak"] "Recently updated"
                ul_ [class_ "divide-y divide-strokeWeak"] $ for_ (take 8 $ sortOn (Down . (.updatedAt)) visible) \page -> li_ $ a_ (class_ "flex items-baseline justify-between gap-4 py-2 hover:text-textBrand" : repositoryNavAttrs (pageLink page)) do
                  span_ [class_ "truncate text-sm text-textStrong"] $ title page
                  span_ [class_ "shrink-0 text-xs text-textWeak tabular-nums"] $ localTimeFmt_ "MMM d, HH:mm" page.updatedAt
          when editing $ div_ [class_ "pt-8"] do
            when (isNothing current) $ h2_ [class_ "sr-only"] "New page"
            form_ [id_ "wiki-form", method_ "post", action_ (urls.projectMemoryPost pid), hxPost_ (urls.projectMemoryPost pid), hxTarget_ "#repository-content", hxSelect_ "#repository-content", hxSwap_ "outerHTML", class_ "space-y-3", [__|on keydown[(metaKey or ctrlKey) and key is 's'] from window halt the event then call me.requestSubmit()|]] do
              input_ [type_ "hidden", name_ "pageId", value_ form.pageId.toText]
              input_ [type_ "hidden", name_ "version", value_ $ show form.version]
              for_ message $ p_ [id_ "memory-error", role_ "alert", class_ "rounded-lg bg-fillError-weak px-3 py-2 text-sm text-textError"] . toHtml
              term "wiki-editor" [class_ "block space-y-3", term "data-mode" "source"] do
                input_ ([id_ "memory-title", name_ "title", required_ "", maxlength_ "120", value_ form.title, placeholder_ "Untitled", Aria.label_ "Title", class_ "w-full rounded-md bg-transparent text-3xl font-bold tracking-tight text-textStrong placeholder:text-textWeak focus-visible:outline-none"] <> [Aria.describedby_ "memory-error" | isJust message])
                div_ [class_ "flex items-center gap-1.5 text-xs text-textWeak"] do
                  faSprite_ "folder" "regular" "h-3 w-3 shrink-0"
                  input_ ([id_ "memory-path", name_ "path", maxlength_ "512", placeholder_ "folder/page \x2014 blank uses the title", value_ $ fromMaybe "" form.path, Aria.label_ "Page path", class_ "min-w-0 flex-1 rounded bg-transparent px-1 py-0.5 font-mono text-xs text-textWeak placeholder:text-textWeak hover:bg-fillWeak focus-visible:bg-fillWeak focus-visible:outline-2 focus-visible:outline-strokeFocus"] <> [Aria.describedby_ "memory-error" | isJust message])
                  div_ [hidden_ "", term "data-editor-controls" ""]
                    $ select_ [term "data-editor-mode" "", Aria.label_ "Editing mode", class_ "select select-ghost select-xs w-auto text-textWeak"] do
                      option_ [value_ "rich"] "Rich text"
                      option_ [value_ "source"] "Markdown"
                label_ [term "for" "memory-body", id_ "memory-body-label", class_ "sr-only"] "Page content"
                textarea_ ([id_ "memory-body", name_ "body", required_ "", maxlength_ "16000", rows_ "18", class_ "textarea w-full font-mono text-sm leading-relaxed"] <> [Aria.describedby_ "memory-error" | isJust message]) $ toHtml form.body
                div_ [term "data-rich-editor" "", hidden_ "", class_ "-ms-12"] pass
                p_ [term "data-editor-status" "", role_ "status", class_ "text-xs text-textWeak"] "Markdown \x00B7 / for blocks \x00B7 [[path]] or [[path|label]] links a page \x00B7 \x2318S saves"
          unless (null backlinks) $ section_ [Aria.labelledby_ "wiki-backlinks", class_ "mt-12 space-y-2 border-t border-strokeWeak pt-4"] do
            h3_ [id_ "wiki-backlinks", class_ "flex items-center gap-1.5 text-xs font-semibold uppercase tracking-wider text-textWeak"] $ faSprite_ "link" "regular" "h-3 w-3" >> "Linked from"
            ul_ [class_ "flex flex-wrap gap-2"] $ for_ backlinks \page -> li_ $ a_ (class_ "inline-flex items-center gap-1.5 rounded-md bg-fillWeak px-2 py-1 text-sm text-textStrong hover:text-textBrand" : repositoryNavAttrs (pageLink page)) $ faSprite_ "file-lines" "regular" "h-3 w-3" >> title page
          unless (null history) $ toHtml $ disclosure_ [class_ "mt-6 border-t border-strokeWeak pt-4"] "text-xs font-semibold uppercase tracking-wider text-textWeak hover:text-textStrong" (faSprite_ "clock-rotate-left" "regular" "h-3 w-3" >> "Revision history") do
            when (length history == Memory.pageLimit) $ p_ [class_ "mt-3 text-sm text-textWeak"] $ toHtml @Text $ "Showing the " <> show Memory.pageLimit <> " most recent revisions. Older revisions remain stored."
            div_ [class_ "mt-3 divide-y divide-strokeWeak"] $ for_ (zip history $ map Just (drop 1 history) <> [Nothing]) \(page, previous) -> disclosure_ [class_ "py-3"] "text-sm text-textWeak" (edited page) do
              for_ previous \old -> div_ [class_ "mt-3 space-y-1"] do
                p_ [class_ "text-xs font-medium text-textWeak"] $ toHtml @Text $ "Changes from revision " <> show old.version
                revisionDiff old page
              h3_ [class_ "mt-3 text-sm font-semibold text-textStrong"] $ title page
              div_ [class_ "mt-2"] $ pageBody $ Memory.memoryText page.document.body


  toHtmlRaw = toHtml


repositoryBWConfig :: BWConfig -> Projects.ProjectId -> RepositoryTab -> Maybe Text -> Bool -> Bool -> BWConfig
repositoryBWConfig bw pid tab serviceM canEdit canReadWiki =
  let repositories t = urls.repositoriesGet pid t Nothing
   in bw
        { pageTitle = "Repositories"
        , menuItem = Just "Repositories"
        , pageTitleSuffix = serviceM
        , pageActions =
            a_ [href_ (urls.repositoryConnectGet pid Nothing), class_ "btn btn-sm btn-primary gap-2"] (faSprite_ "plus" "regular" "h-3.5 w-3.5" >> "Add repositories") <$ guard canEdit
        , navTabs =
            Just
              $ navTabStrip_
                NavLinks
                "Repository views"
                ""
                [(toHtml label, url, tab == value) | (value, label, url) <- [(Overview, "Repositories" :: Text, repositories Nothing), (PullRequests, "Pull requests", repositories $ Just PullRequests), (Fixes, "Issue fixes", repositories $ Just Fixes), (Usage, "Usage", repositories $ Just Usage), (Wiki, "Project wiki", urls.projectWikiGet pid [] Nothing Nothing Nothing False)], value /= Wiki || canReadWiki]
        }


repositoryLayout_ :: Maybe Text -> Html () -> Html ()
repositoryLayout_ serviceM content =
  div_ [class_ "h-full w-full overflow-y-auto"] do
    when (isJust serviceM) $ p_ [class_ "px-4 pt-4 text-sm text-textWeak"] "Source mappings that apply to this service, including mappings for all services."
    section_ [id_ "repository-content", class_ "min-w-0 p-4"] content


repositoryNavAttrs :: Text -> [Attribute]
repositoryNavAttrs url =
  [ href_ url
  , hxGet_ url
  , term "hx-select-oob" "#main-navbar:outerMorph"
  , hxPushUrl_ "true"
  , [__|on click set my.preloadState to 'DONE'|]
  ]
    <> morphTarget_ "repository-content"


repositoriesGetH :: Projects.ProjectId -> Maybe RepositoryTab -> Maybe Text -> ATAuthCtx (RespHeaders (PageCtx RepositoriesGet))
repositoriesGetH pid tabM sampleM = case fromMaybe Overview tabM of
  Overview -> repositoriesPageH pid $ OverviewPage sampleM Nothing
  PullRequests -> repositoriesPageH pid ReviewsPage
  Fixes -> issueFixesGetH pid Nothing
  Usage -> repositoriesPageH pid UsagePage
  Wiki -> fmap (\(PageCtx conf wiki) -> PageCtx conf $ RepositoryWiki wiki) <$> memoryGetH pid Nothing


-- | A repositories tab: a rendered view under the service it is scoped to, or the wiki.
data RepositoriesGet = RepositoryContent (Maybe Text) (Html ()) | RepositoryWiki WikiGet


instance ToHtml RepositoriesGet where
  toHtmlRaw = toHtml
  toHtml = \case
    RepositoryContent serviceM content -> toHtml $ repositoryLayout_ serviceM content
    RepositoryWiki wiki -> toHtml wiki


serviceRepositoriesGetH :: Projects.ProjectId -> Text -> ATAuthCtx (RespHeaders (PageCtx RepositoriesGet))
serviceRepositoriesGetH pid service = repositoriesPageH pid (OverviewPage Nothing $ Just service)


issueFixesGetH :: Projects.ProjectId -> Maybe Word32 -> ATAuthCtx (RespHeaders (PageCtx RepositoriesGet))
issueFixesGetH pid = repositoriesPageH pid . FixesPage . fromMaybe 0


data RepositoryView = OverviewPage (Maybe Text) (Maybe Text) | ReviewsPage | FixesPage Word32 | UsagePage


repositoriesPageH :: Projects.ProjectId -> RepositoryView -> ATAuthCtx (RespHeaders (PageCtx RepositoriesGet))
repositoriesPageH pid selection = do
  (session, _, bw) <- mkPageCtx pid
  canEdit <- maybe False (>= ProjectMembers.PEdit) <$> ProjectMembers.getSessionPermission pid session.user.id
  let (tab, serviceM) = case selection of
        OverviewPage _ service -> (Overview, service)
        ReviewsPage -> (PullRequests, Nothing)
        FixesPage _ -> (Fixes, Nothing)
        UsagePage -> (Usage, Nothing)
      canReadWiki = not $ Projects.isDemoGuest session.user
  content <- case selection of
    OverviewPage sampleM _ -> do
      mappings <- CodeContext.getCodeMappings pid
      syncs <- GitSync.getGitSyncs pid
      settings <- ImpactReviews.repositorySettings pid
      credentials <- GitSync.getGitHubCredentials pid
      repositories <- GitSync.getRepositories pid
      conflicts <- map HI.getOneColumn <$> Hasql.interp @[HI.OneColumn GitSync.GitHubSyncId] [HI.sql| SELECT DISTINCT sync_id FROM projects.repository_resources WHERE project_id = #{pid} AND conflicted |]
      let applicable = filter (\m -> maybe True (\service -> isNothing m.service || m.service == Just service) serviceM) mappings
          visible = filter (\repository -> isNothing serviceM || any (mappingInRepository credentials repository) applicable) repositories
      pure do
        unless (null $ GitSync.appInstallations credentials) $ div_ [hxGet_ (urls.codeMappingsInstallations pid), hxTrigger_ "load", hxSwap_ "outerHTML"] mempty
        let linked = [((c.host, c.apiBase, m.owner, m.repo), m) | m <- applicable, c <- credentials, c.id == m.credentialId]
            repositoryKey repository = (repository.host, repository.apiBase, repository.owner, repository.repo)
            servicesFor repository = sort . ordNub $ mapMaybe (\(key, m) -> guard (key == repositoryKey repository) *> m.service) linked
            repositoryUrl repository = maybe (urls.repositoryGet pid repository.id) (urls.repositorySourceGet pid repository.id Nothing . Just) sampleM
        toHtml
          $ Table.Table
            { Table.config = def{Table.elemID = "repositoriesTable", Table.renderAsTable = True}
            , Table.columns =
                [ Table.col
                    "Repository"
                    ( \repository -> div_ [class_ "min-w-0 space-y-1"] do
                        a_ [href_ $ repositoryUrl repository, class_ "font-medium text-textStrong hover:text-textBrand hover:underline break-all"] $ toHtml (repository.owner <> "/" <> repository.repo)
                        p_ [class_ "text-xs text-textWeak break-all"] $ toHtml $ fromMaybe (Git.hostLabel repository.host) repository.apiBase
                    )
                , Table.col "Services" (\repository -> span_ [class_ "text-xs text-textWeak break-words"] $ toHtml $ if any (\(key, m) -> key == repositoryKey repository && isNothing m.service) linked then "All services" else case servicesFor repository of [] -> "No services linked"; services -> T.intercalate ", " services)
                , Table.col
                    "Source context"
                    ( \repository ->
                        if repository.sourceEnabled && any ((== repositoryKey repository) . fst) linked
                          then colorChip_ SuccessBadge "circle-check" "Active"
                          else colorChip_ NeutralBadge "circle-info" $ if repository.sourceEnabled then "Needs setup" else "Off"
                    )
                , Table.col
                    "Production impact reviews"
                    ( \repository -> case find (\s -> repository.host == Git.GitHub && isNothing repository.apiBase && s.owner == T.toLower repository.owner && s.repo == T.toLower repository.repo) settings of
                        Just _ | null (servicesFor repository) -> colorChip_ WarningBadge "circle-info" "Link a service"
                        Just s -> colorChip_ (triggerBadge s.trigger) "circle-check" $ triggerLabel s.trigger
                        Nothing -> colorChip_ NeutralBadge "circle-info" "Not configured"
                    )
                , Table.col
                    "Configuration sync"
                    ( \repository -> case find (\s -> (s.host, s.apiBase, s.owner, s.repo) == repositoryKey repository) syncs of
                        Just s | s.id `elem` conflicts -> colorChip_ WarningBadge "circle-exclamation" "Conflicts need input"
                        Just s | s.exportPaused -> colorChip_ WarningBadge "circle-info" "Export paused"
                        Just s | isJust s.lastExportHash -> colorChip_ WarningBadge "code-branch" "Changes pending"
                        Just s | Just err <- s.lastError -> colorChip_ ErrorBadge "circle-exclamation" "Sync failed" >> p_ [class_ "text-xs text-textError break-words"] (toHtml err.message)
                        Just s | not s.syncEnabled -> colorChip_ NeutralBadge "circle-info" "Paused"
                        Just s | isJust s.announcedRevision -> colorChip_ WarningBadge "circle-info" "Changes pending"
                        Just s | isJust s.lastRevision -> colorChip_ SuccessBadge "circle-check" "Synced"
                        Just _ -> colorChip_ NeutralBadge "circle-info" "Awaiting first sync"
                        Nothing -> colorChip_ NeutralBadge "circle-info" "Not configured"
                    )
                , Table.col "" (const $ span_ [Aria.hidden_ "true", class_ "flex justify-end text-iconNeutral"] $ faSprite_ "chevron-right" "regular" "h-3.5 w-3.5")
                ]
            , Table.rows = V.fromList visible
            , Table.features =
                def
                  { Table.search = Just Table.ClientSide
                  , Table.searchPlaceholder = Just "Search repositories"
                  , Table.rowLink = Just repositoryUrl
                  , Table.zeroState =
                      Just
                        Table.ZeroState
                          { Table.icon = "code-branch"
                          , Table.title = maybe "Connect the repositories behind your services" (const "No repositories linked to this service") serviceM
                          , Table.description = if canEdit then maybe "Link services to their code for source context and production impact reviews. You can also connect repositories that only contain dashboards." (const "Choose a repository, then link this service in Configure source context.") serviceM else "Ask a project editor to link services to their source repositories."
                          , Table.action = Table.ESCustom $ when canEdit $ a_ [href_ (maybe (urls.repositoryConnectGet pid Nothing) (const $ urls.repositoriesGet pid Nothing Nothing) serviceM), class_ "btn btn-sm btn-primary"] $ toHtml @Text $ maybe "Connect repositories" (const "Choose a repository") serviceM
                          }
                  }
            }
    ReviewsPage -> do
      cfg <- (.config) <$> Effectful.Reader.Static.ask @AuthContext
      runs <- ImpactReviews.latestRuns pid
      usage <- ImpactReviews.usageTotals pid
      checks <- ImpactReviews.latestChecks pid
      pure $ div_ [class_ "space-y-4"] do
        p_ [class_ "text-sm text-textWeak max-w-2xl"] "Pull request reviews connect code changes to production telemetry. Configure reviews and evidence sharing in each repository."
        -- Accounting, not review state: kept one click away so the list leads.
        for_ (find (isNothing . (.runId)) usage) \total -> disclosure_ [] "text-xs text-textWeak hover:text-textStrong" "Model and sandbox usage for this project" $ div_ [class_ "mt-2 space-y-1 ps-5 text-xs text-textWeak"] do
          p_ $ toHtml $ "All time: " <> usageText total.usage
          p_ $ toHtml $ resourceText total.resources
          p_ "Model estimates are not customer charges. Compute, storage and video costs are not included. Refresh to see new usage."
        toHtml
          $ Table.Table
            { Table.config = def{Table.elemID = "pullRequestsTable", Table.renderAsTable = True}
            , Table.columns =
                [ Table.col "Repository" (\run -> span_ [class_ "font-medium text-textStrong break-all"] $ toHtml (run.owner <> "/" <> run.repo))
                , Table.col
                    "Pull request"
                    ( \run -> a_ [href_ $ "https://github.com/" <> run.owner <> "/" <> run.repo <> "/pull/" <> show run.number, target_ "_blank", rel_ "noopener noreferrer", class_ "inline-flex items-center gap-2 text-textBrand hover:underline whitespace-nowrap tabular-nums", Aria.label_ $ "Open pull request #" <> show run.number <> " in " <> run.owner <> "/" <> run.repo] do
                        toHtml @Text $ "#" <> show run.number
                        faSprite_ "arrow-up-right-from-square" "regular" "h-3 w-3"
                    )
                , Table.col
                    "Status"
                    ( \run -> case run.state of
                        ImpactReviews.Superseded -> span_ [class_ "inline-flex items-center gap-1.5 text-xs text-textWeak"] $ faSprite_ "clock-rotate-left" "regular" "h-3 w-3" >> "Superseded"
                        ImpactReviews.Completed -> colorChip_ SuccessBadge "circle-check" "Completed"
                        ImpactReviews.Incomplete -> colorChip_ WarningBadge "circle-exclamation" "Incomplete"
                        ImpactReviews.Queued -> colorChip_ NeutralBadge "clock" "Queued"
                        ImpactReviews.Reviewing -> colorChip_ BrandBadge "arrows-rotate" "Reviewing"
                    )
                , Table.col
                    "Result"
                    ( \run -> case AE.fromJSON <$> run.result of
                        Just (AE.Success (result :: ImpactReview.ReviewResult)) ->
                          let (toneM, icon, label) = case result.verdict of
                                ImpactReview.WorthChecking -> (Just WarningBadge, "triangle-exclamation", countNoun (length result.findings) "finding" <> " to check")
                                ImpactReview.CoverageUnknown -> (Just NeutralBadge, "circle-question", "Coverage unknown")
                                ImpactReview.NoFinding -> (Nothing, "circle-check", "No finding")
                              plain = span_ [class_ "inline-flex items-center gap-1.5 text-xs text-textWeak"] $ faSprite_ icon "regular" "h-3 w-3" >> toHtml label
                           in -- Only a current review's open question earns a chip; a superseded one's verdict is history.
                              maybe plain (\tone -> colorChip_ tone icon label) (toneM <* guard (run.state /= ImpactReviews.Superseded))
                        _ -> span_ [class_ "text-xs text-textWeak"] "\x2014"
                    )
                , Table.col "Revision" (\run -> code_ [class_ "text-xs text-textWeak", title_ run.revision] $ toHtml $ T.take 8 run.revision)
                , Table.col "Reviewed" (\run -> span_ [class_ "whitespace-nowrap text-xs text-textWeak tabular-nums"] $ localTimeFmt_ "MMM d, HH:mm" run.createdAt)
                , Table.col "" (\run -> dialogTrigger_ ("review-" <> run.id.toText) [class_ "btn btn-sm btn-ghost btn-square -me-2", Aria.label_ $ "View review for " <> run.owner <> "/" <> run.repo <> " #" <> show run.number] $ faSprite_ "chevron-right" "regular" "h-3.5 w-3.5")
                ]
            , Table.rows = V.fromList runs
            , Table.features =
                def
                  { Table.search = Just Table.ClientSide
                  , Table.searchPlaceholder = Just "Search pull requests"
                  , Table.rowAttrs = Just \run -> [class_ "cursor-pointer", data_ "review" ("review-" <> run.id.toText), [__|on click if not event.target.closest('a, button') call document.getElementById(@data-review).showModal() end|]]
                  , Table.zeroState =
                      Just
                        Table.ZeroState
                          { Table.icon = "code-branch"
                          , Table.title = "No pull requests reviewed yet"
                          , Table.description = "Link a GitHub repository and its services to review pull requests with production telemetry."
                          , Table.action = Table.ESCustom $ a_ [href_ $ urls.repositoriesGet pid Nothing Nothing, class_ "btn btn-sm btn-primary"] "Configure repositories"
                          }
                  }
            }
        forM_ runs \run -> nativeDialog_ ("review-" <> run.id.toText) (run.owner <> "/" <> run.repo <> " #" <> show run.number) "w-full max-w-4xl space-y-5 p-6" do
          div_ [class_ "flex flex-wrap items-center gap-3 text-xs text-textWeak -mt-3"] do
            toHtml @Text $ "Review " <> show run.state
            code_ [title_ run.revision] $ toHtml $ T.take 8 run.revision
          for_ (find ((== Just run.id) . (.runId)) usage) \total -> do
            p_ [class_ "mt-2 text-sm text-textWeak"] $ toHtml $ usageText total.usage
            p_ [class_ "text-sm text-textWeak"] $ toHtml $ resourceText total.resources
          let executions = [(receipt, replay) | ImpactReviews.RecordedCheck rid (Aeson receipt) replay <- checks, rid == run.id]
          unless (null executions) $ div_ [class_ "mt-3 space-y-2 text-sm"] do
            p_ [class_ "font-medium text-textStrong"] "Local regression checks"
            p_ [class_ "text-xs text-textWeak"] "Recorded execution results do not establish that a check covers the reported bug. Compute cost is unpriced."
            for_ (NE.groupAllWith ((.checkId) . fst) executions) \comparison@((representative, deployment) :| _) -> div_ [class_ "space-y-1"] do
              p_ [class_ "text-xs text-textWeak"] $ toHtml @Text case deployment of
                Nothing -> "Check " <> T.take 8 representative.checkId.toText
                Just replay -> "Deployed revision observed in " <> countNoun (fromIntegral replay.traces) "production trace" <> " · " <> replay.claim
              ul_ [class_ "space-y-1 text-textWeak"] $ for_ comparison \(receipt, release) -> do
                let status = case receipt.status of
                      Agent.Passed -> "passed"
                      Agent.Failed -> "assertion failed"
                      Agent.Blocked -> "setup blocked"
                      Agent.Invalidated -> "source changed"
                      Agent.TimedOut -> "timed out"
                      Agent.OutputLimit -> "output limit reached"
                      Agent.OutOfMemory -> "out of memory"
                      Agent.Cancelled -> "cancelled"
                      Agent.CleanupFailed -> "cleanup failed"
                li_ [class_ "flex flex-wrap items-baseline gap-2"] do
                  toHtml @Text case release of
                    Just replay | replay.fault /= Agent.PullRequest -> "Sandbox replay inconclusive"
                    Just _ -> "Sandbox replay " <> status
                    Nothing -> (case receipt.side of Agent.Base -> "Base"; Agent.Head -> "Head") <> ": " <> status
                  code_ [class_ "text-xs"] $ toHtml $ T.take 8 receipt.revision
                  span_ [class_ "tabular-nums"] $ toHtml @Text $ show receipt.durationMs <> " ms · " <> show receipt.cpus <> " vCPUs · " <> show receipt.memoryMiB <> " MiB"
          whenJust run.error $ p_ [class_ "text-sm text-textError break-words"] . toHtml
          case run.result of
            Nothing -> p_ [class_ "text-sm text-textWeak"] $ toHtml @Text case run.state of
              ImpactReviews.Queued -> "This review is queued."
              ImpactReviews.Reviewing -> "This review is in progress."
              ImpactReviews.Superseded -> "A newer revision replaced this review."
              ImpactReviews.Completed -> "No review result is available."
              ImpactReviews.Incomplete -> "No review result is available."
            Just value -> case AE.fromJSON value of
              AE.Error _ -> p_ [class_ "text-sm text-textWeak"] "The saved review could not be displayed. Rerun the review."
              AE.Success result -> do
                div_ [class_ "prose prose-sm max-w-none break-words [&_pre]:overflow-x-auto"] $ renderMarkdown (ImpactReview.renderReview cfg.hostUrl run ImpactReview.MonoscopeView result)
                toHtml $ ReviewRating pid run.id run.rating
                for_ (nonEmpty =<< result.knowledge) \notes -> disclosure_ [class_ "mt-3 text-sm text-textWeak"] "font-medium" "Service knowledge from this review" do
                  p_ [class_ "mt-2 text-xs"] "Agent conclusions from the recorded evidence window. Recheck against current code and telemetry."
                  ul_ [class_ "mt-2 space-y-2"] $ for_ notes \note -> li_ do
                    span_ [class_ "font-medium"] $ toHtml note.service
                    toHtml @Text $ ": " <> note.summary
          div_ [class_ "flex flex-wrap justify-end gap-2 border-t border-strokeWeak pt-4"] do
            form_ [method_ "dialog"] $ button_ [class_ "btn btn-sm btn-ghost", autofocus_] "Close"
            when (canEdit && run.revision == run.latestRevision && run.state /= ImpactReviews.Reviewing) $ button_ ([type_ "button", class_ "btn btn-sm btn-primary", hxPost_ (urls.impactReviewRetry pid run.id), [__|on click call (closest <dialog/>).close()|]] <> morphTarget_ "repository-content") "Rerun review"
    FixesPage page -> do
      (runs, rest) <- splitAt 20 <$> if Projects.isDemoGuest session.user then pure [] else IssueFixes.latestMediaForUser pid session.user.id page
      published <- IssueFixes.publications pid session.user.id $ map fst runs
      pure $ section_ [class_ "space-y-4"] do
        h2_ [class_ "text-base font-semibold text-textStrong"] "Issue fixes"
        p_ [class_ "text-sm text-textWeak"] "Completed fixes and their verification evidence. Available to project administrators."
        when (page == 0 && null runs) $ emptyState_ def{icon = Just "code", action = ESLink ((urls.issues pid).listGet Nothing Nothing Nothing Nothing Nothing Nothing Nothing [] []) "Open issues"} "No verified fixes yet" "Verified candidates appear here with their pull requests and any production evidence. Start one with Plan a fix on an issue."
        ul_ [class_ "divide-y divide-strokeWeak"] $ for_ runs \(fid, summary) -> li_ [class_ "py-3"] do
          a_ [href_ (urls.issueFixGet pid fid), class_ "text-sm text-textBrand hover:underline"] $ toHtml summary
          publicationStatus_ $ find ((== fid) . (.id)) published
        let link i = a_ $ class_ "btn btn-sm btn-ghost" : repositoryNavAttrs (urls.issueFixesGet pid $ Just i)
        when (page > 0) $ link (page - 1) "Newer fixes"
        unless (null rest) $ link (page + 1) "Older fixes"
    UsagePage -> usage_ <$> ImpactReviews.customerUsage session.user.id
  addRespHeaders $ PageCtx (repositoryBWConfig bw pid tab serviceM canEdit canReadWiki) $ RepositoryContent serviceM content
  where
    usage_ :: [ImpactReviews.ProjectUsage] -> Html ()
    usage_ rows = div_ [class_ "space-y-4"] do
      h2_ [class_ "text-base font-semibold text-textStrong"] "Agent usage by customer and project"
      p_ [class_ "text-sm text-textWeak"] "All-time review and issue-fix subtotals include only projects where you are an active administrator. Customer references use recorded billing snapshots. Older model receipts are marked when attributed on receipt."
      p_ [class_ "text-xs text-textWeak"] "Model estimates are not customer charges. Resource measurements have no prices. Only regression executions and retained explanations are measured; other resource usage is not yet metered."
      when (null rows) $ emptyState_ def{icon = Just "gauge"} "No agent usage yet" "Pull request reviews and issue fixes in projects you administer are metered here as they run."
      for_ (NE.groupBy ((==) `on` (\row -> maybeToRight row.projectId ((row.billingProvider,) <$> row.customerId))) rows) \projects@(row :| _) ->
        section_ [class_ "rounded-lg border border-strokeWeak p-4 space-y-3"] do
          h3_ [class_ "text-sm font-medium text-textStrong break-all"] $ case row.customerId of
            Nothing -> "No billing customer linked"
            Just cid -> do
              toHtml @Text $ case row.billingProvider of Projects.StripeProvider -> "Stripe customer "; Projects.LemonSqueezyProvider -> "Lemon Squeezy customer "; Projects.NoBillingProvider -> "Billing customer "
              code_ $ toHtml cid
          p_ [class_ "text-sm text-textWeak"] $ toHtml $ usageText $ F1.foldMap1 (.usage) projects
          p_ [class_ "text-sm text-textWeak"] $ toHtml $ resourceText $ F1.foldMap1 (.resources) projects
          ul_ [class_ "space-y-2"] $ for_ (NE.groupBy ((==) `on` (.projectId)) projects) \projectRows@(project :| _) -> li_ [class_ "flex flex-wrap items-baseline justify-between gap-2 text-sm"] do
            a_ [href_ (urls.repositoriesGet project.projectId (Just PullRequests) Nothing), class_ "text-textBrand hover:underline break-all"] $ toHtml project.title
            div_ [class_ "space-y-1 text-textWeak tabular-nums"] do
              p_ $ toHtml $ usageText $ F1.foldMap1 (.usage) projectRows
              p_ $ toHtml $ resourceText $ F1.foldMap1 (.resources) projectRows


resourceText :: Usage.ResourceUsage -> Text
resourceText total =
  "Sandbox allocation: "
    <> show total.checks
    <> " recorded regression executions · "
    <> show total.allocations
    <> " agent VM allocations · "
    <> seconds total.vcpuMs
    <> " vCPU-s · "
    <> seconds total.memoryMiBMs
    <> " MiB-s · "
    <> whole total.logBytes
    <> " log bytes"
    <> (if total.explanations == 0 then "" else " · retained explanations: " <> show total.explanations <> " · rendering: " <> seconds total.renderMs <> " s · media: " <> whole total.mediaBytes <> " bytes")
    <> (if total.cleanupFailures == 0 then "" else " · agent VM cleanup unconfirmed: " <> show total.cleanupFailures)
    <> (if total.unreportedAllocations == 0 then "" else " · attempts without an agent allocation receipt: " <> show total.unreportedAllocations)
    <> " · resource cost unavailable"
  where
    seconds value = toText $ showFFloat (Just 3) (realToFrac value / 1000 :: Double) ""
    whole = toText . formatScientific Fixed (Just 0)


usageText :: ImpactReviews.UsageCost -> Text
usageText total =
  ( if total.calls == 0
      then "No model usage reported"
      else
        (if total.unpricedCalls == total.calls then "Cost unavailable" else if total.costNanousd > 0 && total.costNanousd < 1000 then "<$0.000001 estimated" else "$" <> toText (showFFloat (Just 6) (realToFrac total.costNanousd / 1e9 :: Double) "") <> " estimated")
          <> " · calls: "
          <> show total.calls
          <> (if total.failedCalls == 0 then "" else " · " <> show total.failedCalls <> " failed")
          <> (if total.unpricedCalls == 0 then "" else " · " <> show total.unpricedCalls <> " unpriced (excluded from estimate)")
          <> (if total.lateAttributedCalls == 0 then "" else " · " <> show total.lateAttributedCalls <> " attributed on receipt (no attempt snapshot)")
  )
    <> (if total.unreportedCalls == 0 then "" else " · calls without usage: " <> show total.unreportedCalls <> " (cost unknown)")
    <> (if total.unreportedAttempts == 0 then "" else " · attempts without model receipts: " <> show total.unreportedAttempts <> " (cost unknown)")


triggerLabel :: ImpactReviews.ReviewTrigger -> Text
triggerLabel = \case
  ImpactReviews.ReadyPullRequests -> "Ready pull requests"
  ImpactReviews.AllPullRequests -> "Drafts and ready pull requests"
  ImpactReviews.WhenAsked -> "Only when asked"


-- | One repository's review settings as form fields; a repository without saved settings shows the defaults.
reviewSettingsFields_ :: Monad m => Projects.ProjectId -> Text -> Text -> Maybe ImpactReviews.ReviewSettings -> Maybe ImpactReviews.ProofEnvironment -> HtmlT m ()
reviewSettingsFields_ pid owner repo settings environment = do
  input_ [type_ "hidden", name_ "owner", value_ owner]
  input_ [type_ "hidden", name_ "repo", value_ repo]
  let fieldId name = Just $ owner <> "-" <> repo <> "-" <> name
      trigger = maybe ImpactReviews.defaultReviewTrigger (.trigger) settings
      evidence = bool "false" "true" $ any (.includeEvidence) settings
      check = fromMaybe ImpactReviews.CheckOff $ settings >>= (.proofCheck)
  formSelectField_ FieldSm "Review pull requests" "trigger" False $ options_ (Just $ toUrlPiece trigger) [(toUrlPiece t, triggerLabel t) | t <- universe]
  formSelectFieldWith_ FieldSm def{inputId = fieldId "proofCheck", info = Just "The GitHub App needs permission to write checks. To block merging, require Monoscope Proof in your GitHub branch rules."} "GitHub proof check" "proofCheck" False
    $ options_ (Just $ toUrlPiece check) [(toUrlPiece ImpactReviews.CheckOff, "Off"), (toUrlPiece ImpactReviews.CheckReport, "Fail on contradicted claims"), (toUrlPiece ImpactReviews.CheckRequired, "Require every claim to be proven")]
  formSelectFieldWith_ FieldSm def{inputId = fieldId "recheckProofs", info = Just "Finds the deployed revision from production traces, then reruns saved checks in isolated VMs without credentials. At most one check per project each hour."} "Recheck proofs after deployment" "recheckProofs" False
    $ options_ (Just $ bool "false" "true" $ (settings >>= (.recheckProofs)) == Just True) [("false", "Off"), ("true", "Replay passing checks")]
  formSelectFieldWith_ FieldSm def{inputId = fieldId "maintainFixes", info = Just "Reverifies a draft against a newer base or repairs its failed CI. Needs autonomous autofix, and a branch nobody else has changed."} "Update generated drafts" "maintainFixes" False
    $ options_ (Just $ bool "false" "true" $ (settings >>= (.maintainFixes)) == Just True) [("false", "Only on request"), ("true", "Allow one automatic revision")]
  formSelectFieldWith_ FieldSm def{inputId = fieldId "includeEvidence", info = Just "Private repositories get aggregates and links until you choose; public ones always get links only."} "Production evidence in GitHub" "includeEvidence" False $ options_ (Just evidence) [("false", "Links only"), ("true", "Aggregates and links")]
  formField_ FieldSm def{placeholder = "my-ci-app[bot]", extraAttrs = [pattern_ "[\\s,]*([\\w\\-]+\\[[Bb][Oo][Tt]\\]([\\s,]+|$))*", title_ botNameHint], value = foldMap (unwords . toList . (.trustedBots)) settings, inputId = fieldId "trusted-bots", info = Just "Reviews act on comments from these GitHub Apps as they do on members' comments, and ignore other bots. List only Apps that never repost other people's text."} "Trusted bots" "trustedBots" False Nothing
  let saved = any (.credentials) environment
  div_ [class_ "basis-full sm:col-span-2"] $ formField_ FieldSm def{inputType = "textarea", placeholder = "STRIPE_SECRET_KEY=sk_test_…", inputId = fieldId "credentials", hint = if saved then Just "Saved and encrypted. Enter KEY=value lines to replace them." else Nothing, info = Just "Optional test-mode keys, one KEY=value per line. Proofs get them as environment variables; without them, proofs use Monoscope's provider stubs."} "Test credentials for proofs" "credentials" False Nothing
  when saved $ formCheckbox_ FieldSm "Remove saved test credentials" "removeCredentials" [value_ "true"]
  environmentStatus_ pid owner repo environment


-- | How far a repository's proof environment has got, so a reader sees why its proofs do or do not run.
-- Monoscope learns it from setup runs; nothing here needs configuring.
environmentStatus_ :: Monad m => Projects.ProjectId -> Text -> Text -> Maybe ImpactReviews.ProofEnvironment -> HtmlT m ()
environmentStatus_ pid owner repo environment = div_ [class_ "flex basis-full flex-wrap items-center gap-2 text-xs text-textWeak sm:col-span-2"] do
  span_ [class_ "inline-flex items-center gap-1 font-medium text-textStrong"] $ "Proof environment" >> infoTip_ (owner <> "-" <> repo <> "-environment-info") "Proof environment" "Monoscope sets this up and repairs it on its own after reviews and merges."
  uncurry (`colorChip_` "flask") $ case (.stage) =<< environment of
    Nothing -> (NeutralBadge, "Set up by the next review")
    Just 0 -> (ErrorBadge, "Setup failing")
    Just 1 -> (WarningBadge, "Builds, but no app answers")
    Just 2 -> (WarningBadge, "App answers, no logins yet")
    Just 3 -> (WarningBadge, "Logins work, browser not proven")
    Just _ -> (SuccessBadge, "Browser proofs ready")
  for_ environment \env -> do
    for_ env.setupSeconds \seconds -> span_ $ toHtml @Text $ show seconds <> " s to start"
    for_ env.revision \revision -> span_ [class_ "font-mono"] $ toHtml $ "at " <> T.take 7 revision
    when env.large $ span_ "12 GiB checks"
    -- Reviews keep the guide in the wiki; a repository that wants it versioned copies it to .monoscope/PROOF.md.
    a_ [class_ "link", href_ $ urls.projectWikiGet pid ["proof-guides", env.owner, env.repo] Nothing Nothing Nothing False, title_ "What reviews learned about proving this repository's changes. Copy it to .monoscope/PROOF.md to keep it in the repository."] "Proof guide"
    for_ env.failure \failure -> details_ [class_ "basis-full"] do
      summary_ [class_ "cursor-pointer text-textError"] "Last setup error"
      pre_ [class_ "mt-1 max-h-48 overflow-auto whitespace-pre-wrap rounded bg-fillWeaker p-2"] $ toHtml $ T.takeEnd 2000 failure


-- | Asks-only reviews are quiet until someone comments, so they read as neutral, not active.
triggerBadge :: ImpactReviews.ReviewTrigger -> BadgeColor
triggerBadge = \case ImpactReviews.WhenAsked -> NeutralBadge; (ImpactReviews.ReadyPullRequests; ImpactReviews.AllPullRequests) -> SuccessBadge


askHint :: Text
askHint = "Comment @monoscope review on any pull request to ask for a review, or @monoscope prove it to also record proof."


data ReviewReadiness
  = ReviewReady ImpactReviews.ReviewSettings
  | ReviewNeedsRoutine
  | ReviewNeedsWorker
  | ReviewNeedsService
  | ReviewNeedsApp
  | ReviewNeedsServer
  | ReviewUnsupportedHost
  deriving stock (Show)


data RepositoryGet = RepositoryGet
  { repository :: GitSync.Repository
  , mappings :: [CodeContext.CodeMapping]
  , dashboardSync :: Maybe GitSync.GitHubSync
  , reviewReadiness :: ReviewReadiness
  , reviewSettings :: Maybe ImpactReviews.ReviewSettings
  , proofEnvironment :: Maybe ImpactReviews.ProofEnvironment
  , resources :: [RepositorySync.Resource]
  , conflictVersions :: [(UUIDId "repository_resource", Maybe RepositorySync.Definition)]
  , folderCandidates :: [RepositorySync.FolderCandidate]
  , analysis :: Maybe GitSync.RepositoryAnalysis
  , permission :: Maybe ProjectMembers.Permissions
  }
  deriving stock (Show)


repositoryGetH :: Projects.ProjectId -> GitSync.RepositoryId -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositoryGetH pid rid = do
  (session, _, bw) <- mkPageCtx pid
  repository <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  credentials <- GitSync.getGitHubCredentials pid
  allMappings <- CodeContext.getCodeMappings pid
  syncs <- GitSync.getGitSyncs pid
  settings <- ImpactReviews.repositorySettings pid
  proofEnvironment <- find (\e -> (e.owner, e.repo) == (T.toLower repository.owner, T.toLower repository.repo)) <$> ImpactReviews.proofEnvironments pid
  routine <- Issues.getEventRoutine pid Issues.EventPullRequest
  workerRunning <- ImpactReviews.reviewWorkerRunning =<< Time.currentTime
  cfg <- (.config) <$> Effectful.Reader.Static.ask @AuthContext
  permission <- ProjectMembers.getSessionPermission pid session.user.id
  let mappings = filter (mappingInRepository credentials repository) allMappings
      dashboardSync = find (\s -> (s.host, s.apiBase, s.owner, s.repo) == (repository.host, repository.apiBase, repository.owner, repository.repo)) syncs
      reviewSettings = find (\s -> s.owner == T.toLower repository.owner && s.repo == T.toLower repository.repo) settings
      reviewReadiness
        | repository.host /= Git.GitHub || isJust repository.apiBase = ReviewUnsupportedHost
        | any T.null ([cfg.githubAppWebhookSecret, cfg.githubAppId, cfg.githubAppPrivateKey] :: [Text]) = ReviewNeedsServer
        | not (any (isJust . (.service)) mappings) = ReviewNeedsService
        | Just s <- reviewSettings = if not workerRunning then ReviewNeedsWorker else maybe ReviewNeedsRoutine (const $ ReviewReady s) routine
        | otherwise = ReviewNeedsApp
  resources <- maybe (pure []) (RepositorySync.resources pid . (.id)) dashboardSync
  conflictVersions <- forM (filter (.conflicted) resources) $ \resource -> (resource.id,) <$> RepositorySync.localDefinition resource
  folderCandidates <- RepositorySync.folderCandidates pid
  analysis <- GitSync.getRepositoryAnalysis pid rid
  addRespHeaders $ PageCtx bw{prePageTitle = Just "Repositories", pageTitle = repository.owner <> "/" <> repository.repo, menuItem = Just "Repositories"} RepositoryGet{repository, mappings, dashboardSync, reviewReadiness, reviewSettings, proofEnvironment, resources, conflictVersions, folderCandidates, analysis, permission}


newtype ConflictForm = ConflictForm {useGit :: Bool}
  deriving stock (Generic)
  deriving anyclass (FromForm)


data FolderForm = FolderForm {kind :: RepositorySync.ResourceKind, localId :: UUID.UUID}
  deriving stock (Generic)
  deriving anyclass (FromForm)


repositoryAnalyzePostH :: Projects.ProjectId -> GitSync.RepositoryId -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositoryAnalyzePostH pid rid = do
  requireReviewWrite pid
  _ <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  ctx <- Effectful.Reader.Static.ask @AuthContext
  liftIO $ withResource ctx.jobsPool \conn -> Jobs.enqueueJob conn "background_jobs" $ Jobs.AnalyzeRepository pid rid
  addSuccessToast "Analysis queued" (Just "Existing settings and disabled capabilities are preserved.")
  repositoryGetH pid rid


repositoryResumePostH :: Projects.ProjectId -> GitSync.RepositoryId -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositoryResumePostH pid rid = do
  requireReviewWrite pid
  page <- repositoryGetH pid rid
  for_ (getResponse page).content.dashboardSync \sync -> do
    result <- withRepositoryPullRequest pid sync \conn repo number -> Git.editPullRequest conn repo number Git.PullRequestEdit{state = Just Git.Open, title = Nothing, body = Nothing}
    case result of
      Left err -> addErrorToast "Could not resume export" (Just err)
      Right () -> do
        Hasql.interpExecute_ [HI.sql| UPDATE projects.git_sync SET export_paused = false, last_export_hash = NULL WHERE project_id = #{pid} AND id = #{sync.id} |]
        ctx <- Effectful.Reader.Static.ask @AuthContext
        liftIO $ withResource ctx.jobsPool \conn -> Jobs.enqueueJob conn "background_jobs" $ Jobs.GitSyncRepository pid sync.id
  repositoryGetH pid rid


repositoryFolderPostH :: Projects.ProjectId -> GitSync.RepositoryId -> FolderForm -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositoryFolderPostH pid rid form = do
  requireReviewWrite pid
  page <- repositoryGetH pid rid
  let content = (getResponse page).content
  candidate <- RepositorySync.folderCandidates pid >>= maybe (throwError err404) pure . find (\item -> item.kind == form.kind && item.localId == form.localId)
  sync <- maybe (throwError err404) pure content.dashboardSync
  let kind = T.toLower $ show @Text candidate.kind
      directory = if candidate.kind == RepositorySync.Dashboard then "dashboards/" else "monitors/"
      path = (if T.null sync.pathPrefix then "" else sync.pathPrefix <> "/") <> directory <> kind <> "-" <> show candidate.localId <> ".yaml"
  assignment <- if candidate.kind == RepositorySync.Dashboard then void <$> GitSync.assignDashboardRepository pid (UUIDId candidate.localId) sync.id else pure $ Right ()
  case assignment of
    Left GitSync.BuiltInReadOnly -> addErrorToast "Could not move dashboard" (Just readOnlyMessage)
    Left _ -> addErrorToast "Could not move dashboard" (Just "Its repository assignment changed. Refresh and try again.")
    Right () -> do
      RepositorySync.registerResource pid sync.id candidate.kind candidate.localId path
      ctx <- Effectful.Reader.Static.ask @AuthContext
      liftIO $ withResource ctx.jobsPool \conn -> Jobs.enqueueJob conn "background_jobs" $ Jobs.GitSyncRepository pid sync.id
  repositoryGetH pid rid


-- | Stops syncing one resource: it stays in Monoscope and its file stays in the repository (#680).
repositoryDetachPostH :: Projects.ProjectId -> GitSync.RepositoryId -> UUIDId "repository_resource" -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositoryDetachPostH pid rid resourceId = do
  requireReviewWrite pid
  page <- repositoryGetH pid rid
  resource <- maybe (throwError err404) pure $ find (\item -> item.id == resourceId && isNothing item.detachedAt) (getResponse page).content.resources
  RepositorySync.detach resource
  addSuccessToast "Detached from Git" (Just "It stays in Monoscope. Its file stays in the repository, and sync no longer changes either.")
  repositoryGetH pid rid


repositoryConflictPostH :: Projects.ProjectId -> GitSync.RepositoryId -> UUIDId "repository_resource" -> ConflictForm -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositoryConflictPostH pid rid resourceId form = do
  requireReviewWrite pid
  page <- repositoryGetH pid rid
  resource <- maybe (throwError err404) pure $ find (\item -> item.id == resourceId && item.conflicted) (getResponse page).content.resources
  if form.useGit
    then do
      let incoming = traverse (first toText . AET.parseEither AE.parseJSON) resource.remoteDefinition
      case incoming of
        Left err -> addErrorToast "Could not apply Git version" (Just err)
        Right definition -> do
          observed <- RepositorySync.resourceSnapshot resource
          whenLeftM_ (RepositorySync.importDefinition resource observed definition) (addErrorToast "Could not apply Git version" . Just)
    else Hasql.interpExecute_ [HI.sql| UPDATE projects.repository_resources SET merged_definition = remote_definition, local_baseline = remote_definition, remote_definition = NULL, conflicted = false WHERE id = #{resource.id} AND project_id = #{pid} AND conflicted AND remote_definition IS NOT DISTINCT FROM #{resource.remoteDefinition}::jsonb |]
  ctx <- Effectful.Reader.Static.ask @AuthContext
  liftIO $ withResource ctx.jobsPool \conn -> Jobs.enqueueJob conn "background_jobs" $ Jobs.GitSyncRepository pid resource.syncId
  repositoryGetH pid rid


withRepositoryPullRequest :: Projects.ProjectId -> GitSync.GitHubSync -> (forall es. W.HTTP :> es => Git.GitConn -> Git.RepoRef -> Int -> Eff es (Either Text ())) -> ATAuthCtx (Either Text ())
withRepositoryPullRequest pid observed action = case observed.pullRequestNumber of
  Nothing -> pure $ Right ()
  Just number -> do
    ctx <- Effectful.Reader.Static.ask @AuthContext
    runExceptT do
      sync <- ExceptT $ maybeToRight "This sync connection is unavailable." <$> GitSync.getGitSyncByIdDecrypted (encodeUtf8 ctx.config.apiKeyEncryptionSecretKey) pid observed.id GitSync.ExportDashboards
      credentials <- hoistEither $ maybeToRight "Reconnect the repository account." $ GitSync.syncCreds sync
      token <- ExceptT $ GitSync.githubToken ctx.config.githubAppId ctx.config.githubAppPrivateKey credentials
      conn <- hoistEither $ first Git.gitConnErrorMessage $ GitSync.syncConn ctx.tenantManager sync token
      ExceptT $ action conn (GitSync.syncRepoRef sync) (fromIntegral number)


repositoryDeleteH :: Projects.ProjectId -> GitSync.RepositoryId -> ATAuthCtx (RespHeaders (Done RepositoryRemoval))
repositoryDeleteH pid rid = do
  requireReviewWrite pid
  page <- repositoryGetH pid rid
  closed <-
    maybe
      (pure $ Right ())
      ( \sync -> withRepositoryPullRequest pid sync $ \conn repo number -> runExceptT do
          pr <- ExceptT $ Git.getConfigurationPullRequest conn repo number
          when (pr.state == "open") $ ExceptT $ Git.editPullRequest conn repo number Git.PullRequestEdit{state = Just Git.Closed, title = Nothing, body = Nothing}
      )
      (getResponse page).content.dashboardSync
  done =<< case closed of
    Left err -> pure $ PullRequestNotClosed err
    Right () ->
      GitSync.removeRepository pid rid >>= \case
        Left GitSync.ConnectionMissing -> throwError err404
        Left GitSync.SyncRunning -> pure RemovalBlockedBySync
        Right () -> pure $ RepositoryRemoved pid


-- | A blocked removal answers 200 with its reason, rendered inside the still-open confirmation dialog.
data RepositoryRemoval = RepositoryRemoved Projects.ProjectId | RemovalBlockedBySync | PullRequestNotClosed Text
  deriving stock (Eq, Show)


instance Outcome RepositoryRemoval where
  outcomeBody = \case
    RepositoryRemoved _ -> mempty
    RemovalBlockedBySync -> p_ [role_ "alert", class_ "text-sm text-textWarning"] "A sync is running. Try removing the repository again when it finishes."
    PullRequestNotClosed err -> p_ [role_ "alert", class_ "text-sm text-textError"] $ toHtml $ "Could not close the configuration PR. The repository is still connected. " <> err
  outcomeRedirect = \case
    RepositoryRemoved pid -> Just $ urls.repositoriesGet pid Nothing Nothing
    (RemovalBlockedBySync; PullRequestNotClosed _) -> Nothing
  outcomeToast = \case
    RepositoryRemoved _ -> Just $ Toast SuccessToast "Repository removed" (Just "Dashboards, monitors, and review history are retained.") Nothing
    (RemovalBlockedBySync; PullRequestNotClosed _) -> Nothing


-- | Posts one change and morphs the repository page around it.
repositoryForm_ :: Monad m => Text -> [Attribute] -> HtmlT m () -> HtmlT m ()
repositoryForm_ url attrs = form_ $ [method_ "post", action_ url, hxPost_ url] <> morphTarget_ "repository-detail" <> attrs


-- | Files that need a decision come first; once any do, the settled ones collapse below them.
syncedResources_ :: Bool -> RepositoryGet -> Html ()
syncedResources_ canEdit page = panel_ Raised def{icon = Just "dashboard"} "Synced resources" do
  if null conflicts
    then list settled
    else div_ [class_ "space-y-3"] do
      callout_ WarningBadge (Just $ counted (length conflicts) "conflict") "Choose which version of each file to keep."
      list conflicts
      unless (null settled) $ disclosure_ [class_ "space-y-1"] "text-sm text-textBrand" (toHtml $ counted (length settled) "other file") $ list settled
  where
    pid = page.repository.projectId
    rid = page.repository.id
    row, detach, forPath :: RepositorySync.Resource -> Html ()
    (conflicts, settled) = partition (.conflicted) page.resources
    list = ul_ [class_ "divide-y divide-strokeWeak"] . foldMap row
    forPath resource = span_ [class_ "sr-only"] $ toHtml $ " " <> resource.filePath
    detach resource =
      repositoryForm_ (urls.repositoryDetachPost pid rid resource.id) [hxConfirm_ "Stop syncing this file? It stays in Monoscope and in the repository."]
        $ button_ [type_ "submit", class_ "btn btn-sm btn-ghost"]
        $ "Detach"
        >> forPath resource
    resolve resource useGit label consequence =
      repositoryForm_ (urls.repositoryConflictPost pid rid resource.id) [hxConfirm_ consequence] do
        input_ [type_ "hidden", name_ "useGit", value_ useGit]
        button_ [type_ "submit", class_ "btn btn-sm btn-outline"] $ label >> forPath resource
    row resource = li_ [class_ "space-y-2 p-3"] do
      let active = join $ lookup resource.id page.conflictVersions
          noun = if resource.kind == RepositorySync.Dashboard then "dashboard" else "monitor"
      div_ [class_ "flex flex-wrap items-center justify-between gap-x-6 gap-y-2"] do
        div_ [class_ "min-w-0 space-y-1"] do
          code_ [class_ "block text-xs text-textStrong break-all"] $ toHtml resource.filePath
          when resource.conflicted $ for_ ([t | (t, True) <- [("Deleted in Monoscope", isNothing active), ("Deleted in Git", isNothing resource.remoteDefinition)]] :: [Text]) $ p_ [class_ "text-xs text-textWarning"] . toHtml
          when (isJust resource.detachedAt) $ p_ [class_ "text-xs text-textWeak"] "Detached: kept in Monoscope, not synced"
        when canEdit $ div_ [class_ "flex flex-wrap items-center gap-2"] do
          when resource.conflicted do
            resolve resource "false" "Keep Monoscope version"
              $ if isJust active then "Keep the Monoscope version of this " <> noun <> "? Monoscope proposes it to Git, replacing the merged version." else "Keep this " <> noun <> " deleted? Monoscope proposes deleting its file from Git."
            resolve resource "true" "Use Git version" $ case (active, resource.remoteDefinition) of
              (_, Nothing) -> "Delete this " <> noun <> " from Monoscope? Its file was deleted in Git."
              (Nothing, Just _) -> "Restore this " <> noun <> " in Monoscope from the Git version?"
              (Just _, Just _) -> "Replace this " <> noun <> " with the Git version? Changes made in Monoscope are lost."
          when (isNothing resource.detachedAt) $ detach resource
      when resource.conflicted
        $ disclosure_ [class_ "min-w-0 open:space-y-3"] "text-sm text-textBrand" ("Compare versions" >> forPath resource)
        $ div_ [class_ "grid min-w-0 gap-4 md:grid-cols-2"]
        $ for_ ([("Active in Monoscope", Yaml.encode . AE.toJSON <$> active), ("Merged Git version", Yaml.encode <$> resource.remoteDefinition)] :: [(Text, Maybe ByteString)]) \(label, version) -> div_ [class_ "min-w-0 space-y-2"] do
          h4_ [class_ "text-sm font-medium text-textStrong"] $ toHtml label
          pre_ [class_ "max-h-80 overflow-auto rounded-lg bg-fillWeak p-3 text-xs text-textWeak"] $ toHtml @Text $ maybe "Deleted" decodeUtf8 version
    counted :: Int -> Text -> Text
    counted n noun = show n <> " " <> noun <> (if n == 1 then "" else "s")


instance ToHtml RepositoryGet where
  toHtml page = section_ [id_ "repository-detail", class_ "@container/repository w-full min-w-0 space-y-5 p-4 sm:p-6"] do
    let repository = page.repository
        pid = repository.projectId
        rid = repository.id
        canEdit = maybe False (>= ProjectMembers.PEdit) page.permission
        syncLink = a_ [href_ (urls.repositoryDashboardGet pid rid), class_ "btn btn-sm btn-outline"] $ if canEdit then "Configure sync" else "View sync"
    header_ [class_ "flex flex-wrap items-center justify-between gap-x-6 gap-y-3"] do
      div_ [class_ "min-w-0 space-y-1"] do
        p_ [class_ "text-sm text-textStrong break-all"] $ toHtml $ fromMaybe (Git.hostLabel repository.host) repository.apiBase
      when canEdit $ repositoryForm_ (urls.repositoryAnalyzePost pid rid) [] $ button_ [type_ "submit", term "data-tippy-content" "Links matching services and turns on dashboard sync. Runs daily; run it now after new services start reporting.", class_ "btn btn-sm btn-outline gap-2"] do
        faSprite_ "arrows-rotate" "regular" "h-3.5 w-3.5"
        "Analyze repository"
    whenJust (page.analysis >>= (.error)) $ \err -> p_ [role_ "status", class_ "text-sm text-textError"] $ toHtml $ "Setup needs attention: " <> err
    whenJust (page.analysis >>= (.suggestions)) $ \suggestions -> when (null page.mappings) $ div_ [class_ "rounded-xl border border-strokeWeak p-4 space-y-2"] do
      p_ [class_ "text-sm font-medium text-textStrong"] "Service mapping needs input"
      p_ [class_ "text-sm text-textWeak break-words"] $ toHtml $ if null suggestions.services then "No service names have been observed yet. Link a service when its telemetry arrives." else "Observed services: " <> T.intercalate ", " (take 12 suggestions.services)
    div_ [class_ "grid min-w-0 items-start gap-5 @min-[64rem]/repository:grid-cols-2 @min-[64rem]/repository:grid-rows-[auto_1fr]"] do
      section_ [class_ "min-w-0 @min-[64rem]/repository:col-start-1 @min-[64rem]/repository:row-start-1", Aria.label_ "Services and source context"]
        $ panel_ Raised def{icon = Just "code-branch"} "Services and source context"
        $ div_ [class_ "space-y-4"] do
          bool (colorChip_ NeutralBadge "circle-info" "Disabled") (colorChip_ SuccessBadge "circle-check" "Enabled") repository.sourceEnabled
          if null page.mappings
            then p_ [class_ "text-sm text-textWeak"] "Link a service to see failing code in its stack traces."
            else div_ [class_ "divide-y divide-strokeWeak rounded-lg bg-fillWeak"] $ forM_ page.mappings \mapping -> div_ [class_ "flex flex-wrap items-start justify-between gap-3 p-3"] do
              div_ [class_ "min-w-0 space-y-1"] do
                p_ [class_ "text-sm font-medium text-textStrong break-words"] $ toHtml $ fromMaybe "All services" mapping.service
                p_ [class_ "text-xs text-textWeak break-all"] $ toHtml $ scopeLabel mapping
              code_ [class_ "rounded bg-bgBase px-2 py-1 text-xs text-textWeak break-all"] $ toHtml mapping.ref
          div_ [class_ "flex flex-wrap items-center gap-2"] do
            a_ [href_ (urls.repositorySourceGet pid rid Nothing Nothing), class_ "btn btn-sm btn-outline"] $ (if canEdit then "Configure" else "View") >> span_ [class_ "sr-only"] " source context"
            when canEdit $ repositoryForm_ (urls.repositorySourceEnabledPost pid rid) [] do
              input_ [type_ "hidden", name_ "enabled", value_ (if repository.sourceEnabled then "false" else "true")]
              button_ [type_ "submit", class_ "btn btn-sm btn-ghost"] $ (if repository.sourceEnabled then "Disable" else "Enable") >> span_ [class_ "sr-only"] " source context"
      section_ [class_ "min-w-0 @min-[64rem]/repository:col-start-2 @min-[64rem]/repository:row-start-1 @min-[64rem]/repository:row-span-2", Aria.label_ "Production impact reviews"]
        $ panel_ Raised def{icon = Just "code-pull-request"} "Production impact reviews"
        $ div_ [class_ "space-y-4"] do
          let routineUrl = urls.aiRoutinesGet pid <> "#routine-production-impact-review"
              setupRequired = (,True) . callout_ WarningBadge (Just "Setup required")
              (readiness, blocked) = case page.reviewReadiness of
                ReviewReady settings -> (,False) do
                  div_ [class_ "flex items-center gap-1"] $ colorChip_ (triggerBadge settings.trigger) "circle-check" (triggerLabel settings.trigger) >> infoTip_ "ask-review-info" "asking for a review" askHint
                ReviewNeedsWorker -> setupRequired "No review worker has checked in for three minutes, so reviews are waiting. Ask your administrator to start one (docs/agent-operations.md)."
                ReviewNeedsRoutine -> setupRequired do
                  p_ "Reviews start once the review routine is active."
                  a_ [href_ routineUrl, class_ "btn btn-sm btn-outline mt-2"] "Set up review routine"
                ReviewNeedsService -> setupRequired "Link a named service so reviews can find its production telemetry."
                ReviewNeedsApp -> setupRequired "Connect this repository through the GitHub App to get automatic reviews."
                ReviewNeedsServer -> setupRequired "An administrator must configure the GitHub App and webhook first."
                ReviewUnsupportedHost -> (callout_ NeutralBadge (Just "Unavailable") "Automatic reviews support GitHub.com only.", True)
          readiness
          when (canEdit && repository.host == Git.GitHub && isNothing repository.apiBase) $ repositoryForm_ (urls.repositoryReviewsPost pid rid) [class_ "grid items-start gap-3 sm:grid-cols-2"] do
            reviewSettingsFields_ pid repository.owner repository.repo page.reviewSettings page.proofEnvironment
            button_ [type_ "submit", class_ $ "btn btn-sm mb-1 justify-self-start sm:col-span-2 " <> bool "btn-primary" "btn-outline" blocked] "Save review settings"
          div_ [class_ "flex flex-wrap items-center gap-x-4 gap-y-2"] do
            a_ [href_ (urls.repositoriesGet pid (Just PullRequests) Nothing), class_ "btn btn-sm btn-outline"] "Review history"
            unless blocked $ a_ [href_ routineUrl, class_ "inline-flex min-h-6 items-center text-sm text-textBrand hover:underline"] "Review routine"
      section_ [class_ "min-w-0 @min-[64rem]/repository:col-start-1 @min-[64rem]/repository:row-start-2", Aria.label_ "Dashboards and monitors"]
        $ panel_ Raised def{icon = Just "dashboard"} "Dashboards and monitors"
        $ div_ [class_ "space-y-4"] do
          case page.dashboardSync of
            Nothing -> div_ [class_ "space-y-3"] do
              p_ [class_ "text-sm text-textWeak"] "Keep dashboards and monitors as files, changed through pull requests."
              syncLink
            Just sync -> do
              whenJust sync.lastError \err -> div_ [role_ "status"] $ callout_ ErrorBadge (Just $ case err.operation of GitSync.ImportDashboards -> "Import from the repository failed"; GitSync.ExportDashboard _ -> "Export to the repository failed"; GitSync.ExportDashboards -> "Export to the repository failed") $ span_ [class_ "break-words"] $ toHtml err.message
              div_ [class_ "flex items-center gap-1 text-sm text-textWeak"] do
                span_ [class_ "break-all"] $ toHtml $ sync.branch <> " · " <> GitSync.getDashboardsPath sync
                infoTip_ "sync-info" "configuration sync" "Edits in Monoscope apply immediately. Git changes apply once merged into this branch."
              div_ [class_ "flex flex-wrap items-center gap-2"] do
                let (tone, icon, label)
                      | not sync.syncEnabled = (NeutralBadge, "circle-info", "Disabled")
                      | sync.exportPaused = (WarningBadge, "circle-pause", "Export paused")
                      | any (.conflicted) page.resources = (WarningBadge, "triangle-exclamation", "Conflicts")
                      | isJust sync.lastExportHash = (BrandBadge, "code-pull-request", "Changes proposed")
                      | isJust sync.lastRevision = (SuccessBadge, "circle-check", "Synced")
                      | otherwise = (NeutralBadge, "circle-info", "Preparing folder")
                colorChip_ tone icon label
                whenJust sync.pullRequestNumber $ \number -> a_ [href_ ("https://github.com/" <> sync.owner <> "/" <> sync.repo <> "/pull/" <> show number), target_ "_blank", rel_ "noopener noreferrer", class_ "inline-flex min-h-6 items-center text-sm text-textBrand hover:underline"] $ toHtml $ "PR #" <> show @Text number
              syncLink
              when (canEdit && sync.exportPaused) $ repositoryForm_ (urls.repositoryResumePost pid rid) [] $ button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Resume export"
              when canEdit $ toHtml $ disclosure_ [class_ "space-y-3"] "text-sm text-textBrand" "Move existing resources into this folder" do
                for_ ([RepositorySync.Dashboard, RepositorySync.Query, RepositorySync.Uptime, RepositorySync.Cron] :: [RepositorySync.ResourceKind]) \kind -> do
                  let candidates = filter ((== kind) . (.kind)) page.folderCandidates
                  unless (null candidates) $ repositoryForm_ (urls.repositoryFolderPost pid rid) [class_ "flex flex-wrap items-end gap-2"] do
                    input_ [type_ "hidden", name_ "kind", value_ $ T.toLower $ show kind]
                    formSelectField_ FieldSm (show kind) "localId" True $ for_ candidates \candidate -> option_ [value_ $ show candidate.localId] $ toHtml candidate.title
                    button_ [type_ "submit", class_ "btn btn-sm btn-ghost"] "Move into folder"
    unless (null page.resources) $ toHtml $ syncedResources_ canEdit page
    when canEdit do
      dialogTrigger_ "remove-repository-dialog" [class_ "btn btn-sm btn-ghost text-textError hover:bg-fillError-weak"] "Remove repository"
      nativeDialog_ "remove-repository-dialog" ("Remove " <> repository.owner <> "/" <> repository.repo <> "?") "space-y-4 p-6" do
        p_ [class_ "text-sm text-textWeak"] "Source context, reviews and sync stop. Dashboards, monitors and review history are kept, and you can reconnect later."
        div_ [id_ "remove-repository-feedback"] ""
        div_ [class_ "flex flex-wrap justify-end gap-2"] do
          form_ [method_ "dialog"] $ button_ [class_ "btn btn-sm btn-ghost", autofocus_] "Cancel"
          button_ [type_ "button", hxDelete_ (urls.repositoryDelete pid rid), hxTarget_ "#remove-repository-feedback", hxSwap_ "innerHTML", term "hx-disable" "this", hxIndicator_ "#remove-repository-indicator", class_ "btn btn-sm bg-fillError-strong text-textInverse-strong hover:opacity-90 gap-2"] do
            "Remove repository"
            htmxIndicator_ "remove-repository-indicator" LdXS
  toHtmlRaw = toHtml


mappingInRepository :: [GitSync.GitHubCredential] -> GitSync.Repository -> CodeContext.CodeMapping -> Bool
mappingInRepository credentials repository mapping =
  (mapping.owner, mapping.repo)
    == (repository.owner, repository.repo)
    && any (\c -> c.id == mapping.credentialId && (c.host, c.apiBase) == (repository.host, repository.apiBase)) credentials


repositorySourceGetH :: Projects.ProjectId -> GitSync.RepositoryId -> Maybe GitSync.GitHubCredentialId -> Maybe Text -> ATAuthCtx (RespHeaders (PageCtx RepositorySourceGet))
repositorySourceGetH pid rid cid sample = do
  (_, _, bw) <- mkPageCtx pid
  repository <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  content <- codeMappingsContent pid sample cid (Just repository)
  addRespHeaders $ PageCtx bw{prePageTitle = Just "Repositories", pageTitle = repository.owner <> "/" <> repository.repo, pageTitleUrl = Just $ urls.repositoryGet pid rid, pageTitleSuffix = Just "Source context", menuItem = Just "Repositories"} $ RepositorySourceGet $ MappingsPanel content


newtype RepositorySourceGet = RepositorySourceGet MappingsPanel


repoSubPage_ :: Monad m => Text -> Text -> HtmlT m () -> HtmlT m ()
repoSubPage_ heading intro body = section_ [class_ "w-full min-w-0 space-y-6 p-4 sm:p-6"] do
  header_ [class_ "space-y-2"] do
    h1_ [class_ "text-xl font-semibold text-textStrong"] $ toHtml heading
    p_ [class_ "text-sm text-textWeak max-w-2xl"] $ toHtml intro
  body


morphPostForm_ :: Monad m => Text -> Text -> Text -> HtmlT m () -> HtmlT m ()
morphPostForm_ url targetId indicatorId = form_ (class_ "space-y-4" : morphPostAttrs_ url targetId indicatorId)


instance ToHtml RepositorySourceGet where
  toHtmlRaw = toHtml
  toHtml (RepositorySourceGet panel) =
    repoSubPage_ "Source context" "Link this repository to the services it builds. Stack traces and pull request reviews use these mappings to find the right code and production telemetry."
      $ div_ [id_ "code-mappings-content"] (toHtml panel)


repositorySourcePostH :: Projects.ProjectId -> GitSync.RepositoryId -> CodeMappingForm -> ATAuthCtx (ActionResult MappingRejection MappingsPanel)
repositorySourcePostH pid rid form = act do
  requireReviewWrite pid
  repository <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  cid <- maybe (throwError err403) pure (form.credentialId <|> repository.credentialId)
  account <- codeContextCredential pid (Just cid) >>= maybe (throwError err403) pure
  unless ((account.host, account.apiBase) == (repository.host, repository.apiBase)) $ throwError err403
  saved <- saveCodeMapping pid form{repo = Just (repository.owner <> "/" <> repository.repo), credentialId = Just account.id}
  forM saved \() -> MappingsPanel . toHtml . getResponse <$> repositorySourceGetH pid rid (Just account.id) (nonEmptyT form.samplePath)


newtype SourceContextForm = SourceContextForm {enabled :: Bool}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


repositorySourceEnabledPostH :: Projects.ProjectId -> GitSync.RepositoryId -> SourceContextForm -> ATAuthCtx (RespHeaders (PageCtx RepositoryGet))
repositorySourceEnabledPostH pid rid form = do
  requireReviewWrite pid
  _ <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  Hasql.interpExecute_ [HI.sql| UPDATE projects.repositories SET source_enabled = #{form.enabled} WHERE project_id = #{pid} AND id = #{rid} |]
  repositoryGetH pid rid


repositoryReviewsPostH :: Projects.ProjectId -> GitSync.RepositoryId -> ImpactReviews.ReviewSettingsForm -> ATAuthCtx (RespHeaders (Done (ReviewChange (PageCtx RepositoryGet))))
repositoryReviewsPostH pid rid form = do
  requireReviewWrite pid
  repository <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  unless (repository.host == Git.GitHub && isNothing repository.apiBase) $ throwError err403
  saved <- saveReviewSettings pid repository.owner repository.repo form
  done . saved . getResponse =<< repositoryGetH pid rid


botNameHint :: Text
botNameHint = "Use the full app name, such as my-ci-app[bot]"


-- | Saves a repository's review settings, and replaces or removes its test credentials when the form asks.
-- A trusted bot without its @[bot]@ suffix refuses the whole form.
saveReviewSettings :: Projects.ProjectId -> Text -> Text -> ImpactReviews.ReviewSettingsForm -> ATAuthCtx (a -> ReviewChange a)
saveReviewSettings pid owner repo form = maybe (SettingsSaved <$ save) (pure . BotsRefused) $ nonEmpty notBots
  where
    (bots, notBots) = partition ("[bot]" `T.isSuffixOf`) $ ordNub $ words $ T.toLower $ T.replace "," " " $ fold form.trustedBots
    save = do
      ImpactReviews.updateSettings pid ImpactReviews.ReviewSettings{owner = T.toLower owner, repo = T.toLower repo, trigger = form.trigger, proofCheck = form.proofCheck, maintainFixes = form.maintainFixes, recheckProofs = form.recheckProofs, includeEvidence = form.includeEvidence, trustedBots = V.fromList bots}
      key <- encodeUtf8 . (.config.apiKeyEncryptionSecretKey) <$> Effectful.Reader.Static.ask @AuthContext
      let replacement
            | form.removeCredentials == Just True = Just Nothing
            | otherwise = Just <$> mfilter (not . T.null . T.strip) form.credentials
      for_ replacement \credentials ->
        whenLeftM_ (either (pure . Left) (ImpactReviews.setTestCredentials key pid owner repo) (traverse ImpactReviews.parseTestCredentials credentials))
          $ addErrorToast "Test credentials were not saved"
          . Just
          . ImpactReviews.credentialsErrorText


-- | The view re-rendered after a review change.
data ReviewChange a = SettingsSaved a | BotsRefused (NonEmpty Text) a | RerunQueued a | Rated a
  deriving stock (Foldable, Show)


instance ToHtml a => Outcome (ReviewChange a) where
  outcomeBody = foldMap toHtml
  outcomeToast = \case
    SettingsSaved _ -> Just "Review settings saved"
    BotsRefused names _ -> Just $ Toast ErrorToast "Review settings were not saved" (Just $ botNameHint <> ". Check: " <> T.intercalate ", " (toList names)) Nothing
    RerunQueued _ -> Nothing
    Rated _ -> Just "Thanks, your answer is recorded"


repositorySourceDeleteH :: Projects.ProjectId -> GitSync.RepositoryId -> CodeContext.CodeMappingId -> ATAuthCtx (RespHeaders (Done MappingsPanel))
repositorySourceDeleteH pid rid mid = do
  requireReviewWrite pid
  repository <- GitSync.getRepository pid rid >>= maybe (throwError err404) pure
  credentials <- GitSync.getGitHubCredentials pid
  mappings <- CodeContext.getCodeMappings pid
  unless (any (\m -> m.id == mid && mappingInRepository credentials repository m) mappings) $ throwError err404
  CodeContext.deleteCodeMapping pid mid
  done . MappingsPanel . toHtml . getResponse =<< repositorySourceGetH pid rid Nothing Nothing


-- | The panel, rebuilt from scratch after every change. Listing the account's repositories is
-- a GitHub call, so it happens once here rather than per render inside the view.
--
-- Without a linked account there is nothing to map onto, so the page says so and offers the
-- one control that fixes it rather than a form whose every submission would be discarded.
codeMappingsEditorGetH :: Projects.ProjectId -> Maybe GitSync.GitHubCredentialId -> Maybe Text -> ATAuthCtx (RespHeaders MappingsPanel)
codeMappingsEditorGetH pid credentialM sampleM = do
  _ <- Projects.sessionAndProject pid
  addRespHeaders . MappingsPanel =<< codeMappingsContent pid sampleM credentialM Nothing


codeMappingsContent :: Projects.ProjectId -> Maybe Text -> Maybe GitSync.GitHubCredentialId -> Maybe GitSync.Repository -> ATAuthCtx (Html ())
codeMappingsContent pid sampleM credentialM repositoryM = do
  session <- Projects.getSession
  -- The demo guest edits the demo, but its GitHub credential reaches operator repositories.
  canEdit <- (not (Projects.isDemoGuest session.user) &&) . maybe False (>= ProjectMembers.PEdit) <$> ProjectMembers.getSessionPermission pid session.user.id
  allAccounts <- if canEdit then codeContextCredentials pid else GitSync.getGitHubCredentials pid
  let accounts = filter (\c -> maybe True (\r -> (r.host, r.apiBase) == (c.host, c.apiBase)) repositoryM) allAccounts
      requested = credentialM <|> (repositoryM >>= (.credentialId))
  selected <- if canEdit then codeContextCredential pid requested else pure Nothing
  let credM = selected >>= \c -> guard (any ((== c.id) . (.id)) accounts && (isNothing repositoryM || isJust requested)) $> c
  mappings <- filter (\m -> maybe True (\r -> mappingInRepository accounts r m) repositoryM) <$> CodeContext.getCodeMappings pid
  repoResult <- maybe (pure $ Right []) (credentialRepos ((\r -> (r.owner, r.repo)) <$> repositoryM)) credM
  reviewSettings <- filter (\settings -> maybe True (\r -> r.host == Git.GitHub && isNothing r.apiBase && (settings.owner, settings.repo) == (T.toLower r.owner, T.toLower r.repo)) repositoryM) <$> ImpactReviews.repositorySettings pid
  environments <- ImpactReviews.proofEnvironments pid
  authConfig <- (.config) <$> Effectful.Reader.Static.ask @AuthContext
  let environmentOf settings = find (\e -> (e.owner, e.repo) == (settings.owner, settings.repo)) environments
  pure $ div_ [class_ "space-y-6"] do
    unless canEdit $ p_ [class_ "text-sm text-textWeak"] "A project editor can configure source context and pull request reviews."
    unless (null mappings) $ section_ [class_ "space-y-3 rounded-xl border border-strokeWeak p-4 sm:p-5"] do
      h2_ [class_ "text-base font-semibold text-textStrong"] "Linked services"
      div_ [class_ "divide-y divide-strokeWeak rounded-lg bg-fillWeak"] $ forM_ mappings (mappingRow_ canEdit)
    when (canEdit && not (null accounts) && isNothing repositoryM)
      $ form_
        ( [ action_ editorUrl
          , method_ "get"
          , hxGet_ editorUrl
          , hxTrigger_ "change"
          , hxTarget_ "#code-mappings-content"
          , hxIndicator_ "#code-account-indicator"
          , term "hx-disable" "#code-mappings-content input, #code-mappings-content select, #code-mappings-content button"
          , class_ "space-y-2"
          ]
            <> scopedSwap
        )
      $ do
        input_ [type_ "hidden", name_ "sample", value_ sample]
        formSelectField_ FieldSm "Repository account" "credentialId" True do
          option_ ([value_ "", disabled_ "disabled"] <> [selected_ "selected" | isNothing credM]) "Choose an account"
          forM_ accounts \account ->
            option_
              ([value_ account.id.toText] <> [selected_ "selected" | Just account.id == ((.id) <$> credM)])
              $ toHtml
              $ account.account
              <> " · "
              <> fromMaybe (Git.hostLabel account.host) account.apiBase
        htmxIndicator_ "code-account-indicator" LdXS
    when canEdit $ case credM of
      Nothing | null accounts -> do
        p_ [class_ "text-sm text-textWeak max-w-2xl"] "Connect an account to link your services to source code and production impact reviews. The same connection can sync dashboards."
        a_ [href_ (urls.repositoryConnectGet pid Nothing), class_ "btn btn-sm btn-primary gap-2"] do
          faSprite_ "code-branch" "regular" "w-3.5 h-3.5"
          "Connect an account"
      Nothing -> p_ [class_ "text-sm text-textWeak"] "Choose an account to link another repository. Existing service mappings keep their own account."
      Just cred -> do
        p_ [class_ "text-sm text-textWeak"] "Link services and source paths. The same service links are used by pull request reviews."
        case repoResult of
          Left _ -> div_ [role_ "alert", class_ "space-y-2"] do
            p_ [class_ "text-sm text-textError"] "Could not load repositories from this account. Check its access or retry; you can still enter a repository name below."
            button_ ([type_ "button", hxGet_ editorUrl, hxInclude_ "#code-mappings-content form[action]", hxTarget_ "#code-mappings-content", hxIndicator_ "#code-account-indicator", term "hx-disable" "#code-mappings-content input, #code-mappings-content select, #code-mappings-content button", class_ "btn btn-sm btn-ghost"] <> scopedSwap) "Retry"
          Right _ -> pass
        addMappingForm_ (fromRight [] repoResult) cred
    when (isNothing repositoryM) $ section_ [class_ "pt-6 space-y-3 border-t border-strokeWeak"] do
      h3_ [class_ "text-sm font-semibold text-textStrong"] "Production impact reviews"
      p_ [class_ "text-xs text-textWeak"] $ toHtml $ "The Production impact review routine reviews pull requests for linked repositories. " <> askHint
      a_ [href_ (urls.aiRoutinesGet pid <> "#routine-production-impact-review"), class_ "text-sm text-textBrand hover:underline"] "Manage review routine and runs"
      when (T.null authConfig.githubAppWebhookSecret) $ p_ [class_ "text-xs text-textError"] "Reviews need a GitHub App webhook secret. Ask your Monoscope administrator to configure it."
      when (null reviewSettings) $ p_ [class_ "text-xs text-textWeak"] "Link a repository using a GitHub App installation to enable automatic reviews."
      forM_ reviewSettings \settings ->
        if canEdit
          then form_ ([class_ "flex flex-wrap items-end gap-3 rounded-lg border border-strokeWeak p-3", hxPost_ (maybe (urls.impactReviewSettingsPost pid) (urls.repositoryReviewsPost pid . (.id)) repositoryM), hxTarget_ "#code-mappings-content"] <> scopedSwap) $ do
            span_ [class_ "text-sm font-medium text-textStrong"] $ toHtml (settings.owner <> "/" <> settings.repo)
            reviewSettingsFields_ pid settings.owner settings.repo (Just settings) (environmentOf settings)
            button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Save review settings"
          else div_ [class_ "space-y-1 rounded-lg border border-strokeWeak p-3"] do
            p_ [class_ "text-sm font-medium text-textStrong break-all"] $ toHtml $ settings.owner <> "/" <> settings.repo
            colorChip_ NeutralBadge "code-branch" $ triggerLabel settings.trigger
            p_ [class_ "text-xs text-textWeak"] $ if settings.includeEvidence then "Production evidence: aggregates and links" else "Production evidence: links only"
            environmentStatus_ pid settings.owner settings.repo (environmentOf settings)
  where
    sample = fromMaybe "" sampleM
    editorUrl = maybe (urls.codeMappingsEditor pid Nothing Nothing) (\r -> urls.repositorySourceGet pid r.id Nothing Nothing) repositoryM
    postUrl = maybe (urls.codeMappingsPost pid) (urls.repositorySourcePost pid . (.id)) repositoryM
    scopedSwap = [attr | isJust repositoryM, attr <- [hxSelect_ "#code-mappings-content", hxSwap_ "outerMorph"]]

    -- One linked repository, read as a sentence rather than as five columns of path fragments.
    mappingRow_ :: Bool -> CodeContext.CodeMapping -> Html ()
    mappingRow_ canEdit cm = div_ [class_ "grid grid-cols-[auto_minmax(0,1fr)_auto] items-center gap-x-3 gap-y-2 px-3 py-3 text-sm"] do
      faSprite_ "github" "regular" "w-3.5 h-3.5 shrink-0 text-iconNeutral"
      span_ [class_ "min-w-0 font-medium text-textStrong break-all"] $ toHtml (cm.owner <> "/" <> cm.repo)
      when canEdit
        $ button_
          ( [ class_ "ml-auto shrink-0 btn btn-xs btn-ghost text-textError gap-1"
            , hxDelete_ (maybe (urls.codeMappingsDelete pid cm.id) (\r -> urls.repositorySourceDelete pid r.id cm.id) repositoryM)
            , hxTarget_ "#code-mappings-content"
            , Aria.label_ ("Unlink " <> cm.owner <> "/" <> cm.repo)
            ]
              <> scopedSwap
          )
        $ do
          faSprite_ "link-slash" "regular" "w-3 h-3"
          "Unlink"
      div_ [class_ "col-start-2 col-span-2 flex flex-wrap items-center gap-2 text-2xs text-textWeak"] do
        span_ [class_ "rounded-sm border border-strokeWeak px-1 font-mono break-all"] $ toHtml cm.ref
        span_ [class_ "break-words"] $ toHtml (scopeLabel cm)
        whenJust cm.service $ span_ [class_ "rounded-sm border border-strokeWeak px-1 break-all"] . toHtml

    -- Add a repository. One picker and, when the paths are not already repo-relative, one
    -- pasted stack-trace line — everything else is derived or defaulted, and the raw fields stay
    -- available under Advanced for the cases the derivation cannot reach.
    addMappingForm_ :: [Git.GitRepo] -> GitSync.GitHubCredential -> Html ()
    addMappingForm_ repos credential =
      form_
        ( [ class_ "space-y-4 rounded-xl border border-strokeWeak bg-bgBase p-4 sm:p-5"
          , hxPost_ postUrl
          , hxTarget_ "#code-mappings-content"
          , hxIndicator_ "#code-mapping-indicator"
          ]
            <> scopedSwap
        )
        $ do
          h2_ [class_ "text-base font-semibold text-textStrong"] "Link a service"
          input_ [type_ "hidden", name_ "credentialId", value_ credential.id.toText]
          div_ [class_ "grid grid-cols-1 gap-4 sm:grid-cols-2"] do
            -- Each option carries its own default branch, so the Branch field below can fill
            -- itself in and a repo whose trunk is not called "main" needs no correction.
            case repositoryM of
              Just repository -> input_ [type_ "hidden", name_ "repo", value_ (repository.owner <> "/" <> repository.repo)]
              Nothing | null repos -> formField_ FieldSm def{inputId = Just "code-mapping-repo", placeholder = "checkout-service"} "Repository" "repo" True Nothing
              Nothing -> formField_ FieldSm def{inputId = Just "code-mapping-repo"} "Repository" "repo" True
                $ Just
                $ select_ [id_ "code-mapping-repo", name_ "repo", required_ "true", class_ "select select-sm w-full cursor-pointer"]
                $ forM_ repos \r ->
                  option_ [value_ r.fullName, term "data-branch" r.defaultBranch] $ toHtml r.fullName
            formField_
              FieldSm
              def
                { value = maybe "main" (.defaultBranch) (case repositoryM of Nothing -> listToMaybe repos; Just repository -> find ((== repository.owner <> "/" <> repository.repo) . (.fullName)) repos)
                , placeholder = "main"
                , extraAttrs = [[__| on load or change from #code-mapping-repo set my value to #code-mapping-repo.selectedOptions[0].dataset.branch |] | not (null repos), isNothing repositoryM]
                }
              "Branch"
              "ref"
              False
              Nothing
            formField_ FieldSm def{placeholder = "any service"} "Service" "service" False Nothing
          -- The picker can only offer what the installation was granted, so a missing repository
          -- is a narrower grant rather than a bug in the list, and this is where it is widened.
          when (isNothing repositoryM) $ whenJust credential.installationId $ installationSettingsLink_ . GitSync.installationSettingsUrl
          formField_
            FieldSm
            def{value = sample, placeholder = "/srv/app/services/checkout.py"}
            "A file path from one of your stack traces"
            "samplePath"
            False
            Nothing
          p_ [class_ "text-xs text-textWeak"] "Paste one line's path and we work out how it lines up with the repository. Leave it blank if your traces already print repo-relative paths."
          disclosure_ [] "text-xs font-medium text-textWeak hover:text-textStrong" "Advanced: set the paths myself"
            $ div_ [class_ "grid grid-cols-1 gap-3 md:grid-cols-2 pt-3"] do
              formField_ FieldSm def{inputId = Just "code-mapping-path-prefix", placeholder = "/srv/app/"} "Strip from frame path" "pathPrefix" False Nothing
              formField_ FieldSm def{placeholder = "src"} "Directory inside the repo" "sourceRoot" False Nothing
          div_ [class_ "flex items-center gap-2"] do
            button_ [class_ "btn btn-sm btn-primary", type_ "submit"] $ if isJust repositoryM then "Link service" else "Link repository"
            htmxIndicator_ "code-mapping-indicator" LdXS
          p_ [class_ "text-2xs text-textWeak"] "Spans that report their commit sha are read at that revision; the branch above is the fallback for those that don't."


-- | Cache successful provider listings; an unavailable account is distinct from an empty one.
-- With an @(owner, repo)@, that one repository as the credential reads it.
credentialRepos :: Maybe (Text, Text) -> GitSync.GitHubCredential -> ATAuthCtx (Either Text [Git.GitRepo])
credentialRepos repositoryM cred = do
  ctx <- Effectful.Reader.Static.ask @AuthContext
  cached <- liftIO $ Cache.lookup ctx.repoListCache cred.id
  let known = case repositoryM of
        Nothing -> cached
        Just (owner, repo) -> pure <$> find ((== owner <> "/" <> repo) . (.fullName)) (fold cached)
  case known of
    Just repos -> pure $ Right repos
    Nothing ->
      ( runExceptT do
          conn <- repoConn ctx cred
          case repositoryM of
            Nothing -> ExceptT $ maybe (Git.listTokenRepos conn) (const $ Git.listRepos conn) cred.installationId
            Just (owner, repo) -> pure <$> ExceptT (Git.fetchRepository conn $ Git.RepoRef owner repo "HEAD")
      )
        >>= \case
          Left err -> Left err <$ Log.logWarn "Could not list repositories" (cred.projectId, Git.hostSlug cred.host, err)
          Right repos -> do
            when (isNothing repositoryM) $ liftIO $ Cache.insert ctx.repoListCache cred.id repos
            pure $ Right repos


newtype RepositoryConnectForm = RepositoryConnectForm
  { repoFullName :: [Text]
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data RepositoryConnectGet = RepositoryConnectGet
  { projectId :: Projects.ProjectId
  , hasData :: Bool
  , onboarding :: Bool
  , accounts :: [GitSync.GitHubCredential]
  , credential :: Maybe GitSync.GitHubCredential
  , repositories :: Either Text [Git.GitRepo]
  , selected :: [Text]
  , connectionError :: Maybe Text
  }
  deriving stock (Show)


repositoryConnectGetH :: Projects.ProjectId -> Maybe GitSync.GitHubCredentialId -> ATAuthCtx (RespHeaders (PageCtx RepositoryConnectGet))
repositoryConnectGetH pid cid = do
  requireReviewWrite pid
  addRespHeaders =<< repositoryConnectPage pid cid


repositoryConnectPage :: Projects.ProjectId -> Maybe GitSync.GitHubCredentialId -> ATAuthCtx (PageCtx RepositoryConnectGet)
repositoryConnectPage projectId cid = do
  (_, project, bw) <- mkPageCtx projectId
  accounts <- codeContextCredentials projectId
  selectedAccount <- codeContextCredential projectId cid
  repositories <- maybe (pure $ Right []) (credentialRepos Nothing) selectedAccount
  let credential = find (\account -> Just account.id == ((.id) <$> selectedAccount)) accounts
  hasData <- if Projects.isOnboarding project.paymentPlan then Activation.reachedMilestone projectId Activation.AppTraffic else pure False
  pure $ PageCtx bw{prePageTitle = Just "Repositories", pageTitle = "Connect repositories", menuItem = Just "Repositories"} RepositoryConnectGet{projectId, hasData, onboarding = Projects.isOnboarding project.paymentPlan, accounts, credential, repositories, selected = [], connectionError = Nothing}


repositoryConnectPostH :: Projects.ProjectId -> Maybe GitSync.GitHubCredentialId -> RepositoryConnectForm -> ATAuthCtx (RespHeaders (PageCtx RepositoryConnectGet))
repositoryConnectPostH pid cid form = do
  requireReviewWrite pid
  page <- repositoryConnectPage pid cid
  let selected = ordNub form.repoFullName
  result <- runExceptT do
    account <- hoistEither $ maybeToRight "Choose an account connected to this project." page.content.credential
    available <- hoistEither page.content.repositories
    when (null selected) $ hoistEither $ Left "Select at least one repository."
    repositories <- forM selected \name ->
      hoistEither $ maybeToRight ("Repository access is unavailable: " <> name <> ". Check account access and try again.") $ find ((== name) . (.fullName)) available
    existing <- lift $ GitSync.getRepositories pid
    forM_ repositories \repository -> do
      connected <- ExceptT $ maybeToRight "This account is no longer connected. Choose another account and try again." <$> GitSync.connectRepository pid account.id repository
      unless (any ((== connected.id) . (.id)) existing) $ lift do
        ctx <- Effectful.Reader.Static.ask @AuthContext
        liftIO $ withResource ctx.jobsPool \jobsConn -> Jobs.enqueueJob jobsConn "background_jobs" $ Jobs.AnalyzeRepository pid connected.id
  case result of
    Left err -> addRespHeaders page{content = page.content{selected, connectionError = guard (isRight page.content.repositories) $> err}}
    Right () -> do
      let linkedApp = isJust (page.content.credential >>= (.installationId))
          nextStep = if linkedApp && page.content.hasData then Projects.Alerts else Projects.AutoInstrument
      finishRepositoryConnection page nextStep (urls.repositoriesGet pid Nothing Nothing)
      addRespHeaders page


finishRepositoryConnection :: PageCtx a -> Projects.OnboardingStep -> Text -> ATAuthCtx ()
finishRepositoryConnection page nextStep destination = do
  let onboarding = mfilter (Projects.isOnboarding . (.paymentPlan)) page.conf.currProject
  routineResult <- trySync $ for_ onboarding \project -> do
    ctx <- Effectful.Reader.Static.ask @AuthContext
    whenJustM (Issues.provisionRoutineTemplate project Issues.autoImproveTemplate) \routine -> enqueueAIRoutine ctx routine.id routine.scheduledAt
  case routineResult of
    Left err -> do
      Log.logAttention "Auto Improve setup failed" ((.id) <$> onboarding, displayException err)
      addErrorToast "Repository access saved, but Auto Improve needs attention" (Just "Check your project routines.")
    Right () -> addSuccessToast "Repository access saved" (Just "We’re checking for services and configuration files.")
  redirectCS $ maybe destination (\project -> stepUrl project.id nextStep) onboarding


repositorySetupNote_ :: Monad m => Projects.ProjectId -> HtmlT m ()
repositorySetupNote_ pid = do
  p_ [class_ "text-sm text-textWeak"] "Connecting also enables Auto Improve. Each Monday it checks production data for a code improvement and reports its findings without changing your code."
  a_ [href_ $ stepUrl pid Projects.AutoInstrument, class_ "text-sm text-textBrand hover:underline"] "Back to project setup"


instance ToHtml RepositoryConnectGet where
  toHtml page = repoSubPage_ "Connect repositories" "Choose repositories to add. Monoscope analyzes their services and enables source context, PR reviews, and dashboard and monitor sync where setup is clear. This can post reviews and open configuration PRs. You can disable each capability at any time." do
    when page.onboarding $ repositorySetupNote_ page.projectId
    let connectionUrl = urls.repositoryConnectGet page.projectId ((.id) <$> page.credential)
    div_ [id_ "repository-connect-content", class_ "space-y-5 rounded-xl border border-strokeWeak bg-bgBase p-4 sm:p-5"] do
      unless (null page.accounts || page.onboarding && length page.accounts == 1 && isJust page.credential) $ form_
        ([action_ (urls.repositoryConnectGet page.projectId Nothing), method_ "get", hxGet_ (urls.repositoryConnectGet page.projectId Nothing), hxTrigger_ "change", hxPushUrl_ (if page.onboarding then "false" else "true"), hxIndicator_ "#repository-account-indicator", class_ "space-y-2"] <> morphTarget_ "repository-connect-content")
        do
          formSelectField_ FieldSm "Repository account" "credentialId" True do
            option_ ([value_ "", disabled_ "disabled"] <> [selected_ "selected" | isNothing page.credential]) "Choose an account"
            forM_ page.accounts \account -> option_ ([value_ account.id.toText] <> [selected_ "selected" | Just account.id == ((.id) <$> page.credential)]) $ toHtml $ account.account <> " · " <> fromMaybe (Git.hostLabel account.host) account.apiBase
          htmxIndicator_ "repository-account-indicator" LdXS
      whenJust page.connectionError $ p_ [role_ "alert", class_ "text-sm text-textError break-words"] . toHtml
      case page.credential of
        Nothing -> p_ [class_ "text-sm text-textWeak"] $ if null page.accounts then "Connect an account to choose its repositories." else "Choose an account to see the repositories it can access."
        Just account -> do
          case page.repositories of
            Left _ -> callout_ ErrorBadge Nothing $ div_ [role_ "alert", class_ "space-y-2"] do
              p_ [class_ "text-sm text-textError"] "Could not load repositories. Retry, or ask an administrator to check this connection."
              a_ ([id_ "repository-connect-retry", href_ connectionUrl, hxGet_ connectionUrl, class_ "btn btn-sm btn-ghost"] <> morphTarget_ "repository-connect-content") "Retry"
            Right [] -> p_ [role_ "status", class_ "text-sm text-textWeak"] "No repositories are available to this account. Grant repository access or connect another account."
            Right repositories -> do
              let connectOnly = morphPostForm_ connectionUrl "repository-connect-content" "repository-connect-indicator" do
                    when (length repositories > 8) $ searchInput_ "w-full" "Filter repositories" [filterInputAttr_ ".repository-choice"]
                    div_ [class_ "max-h-96 overflow-y-auto c-scroll rounded-xl border border-strokeWeak divide-y divide-strokeWeak"] $ forM_ repositories \repository ->
                      label_ [class_ "repository-choice flex min-h-11 cursor-pointer items-center gap-3 p-3 hover:bg-fillWeak has-[:checked]:bg-fillBrand-weak", term "data-filter" (T.toLower repository.fullName)] do
                        input_ ([type_ "checkbox", name_ "repoFullName", value_ repository.fullName, class_ "checkbox checkbox-sm shrink-0"] <> [checked_ | repository.fullName `elem` page.selected])
                        span_ [class_ "min-w-0 flex-1 text-sm text-textStrong break-all"] $ toHtml repository.fullName
                        when repository.private $ span_ [class_ "text-xs text-textWeak shrink-0"] "Private"
                    submitBtn_ "repository-connect-indicator" "Connect selected repositories"
              if page.onboarding && isJust account.installationId
                then do
                  morphPostForm_ connectionUrl "repository-connect-content" "setup-indicator" do
                    when page.hasData $ p_ [id_ "repository-data-received", class_ "text-sm text-textSuccess"] "Data received. Select a repository to continue to alerts."
                    when (length repositories > 8) $ searchInput_ "w-full" "Filter repositories" [filterInputAttr_ ".setup-choice"]
                    div_ [class_ "max-h-96 overflow-y-auto c-scroll space-y-2"] $ forM_ repositories \repository ->
                      button_ [type_ "submit", name_ "repoFullName", value_ repository.fullName, class_ "setup-choice w-full flex flex-wrap items-center justify-between gap-3 p-3 rounded-lg border border-strokeWeak hover:bg-fillWeak hover:border-strokeBrand-strong focus-visible:outline-2 focus-visible:outline-strokeBrand-strong text-left text-sm cursor-pointer", term "data-filter" (T.toLower repository.fullName)] do
                        span_ [class_ "flex items-center gap-2 min-w-0 font-medium text-textStrong"] do
                          faSprite_ "code-branch" "regular" "size-4 shrink-0 text-iconNeutral"
                          span_ [class_ "break-all"] $ toHtml repository.fullName
                          when repository.private $ span_ [title_ "Private repository"] do
                            faSprite_ "lock" "regular" "size-3.5 text-iconNeutral"
                            span_ [class_ "sr-only"] "Private"
                        span_ [class_ "btn btn-primary btn-sm min-h-10 gap-2 max-sm:w-full"] do
                          "Select repository"
                          faSprite_ "arrow-right" "regular" "size-3.5"
                    htmxIndicator_ "setup-indicator" LdXS
                  p_ [class_ "text-sm text-textWeak"] "Selecting a repository links it to this project without changing your code."
                  details_ [class_ "space-y-3"] do
                    summary_ [class_ "text-sm text-textBrand cursor-pointer"] "Connect multiple repositories"
                    connectOnly
                else connectOnly
      let accountOptions :: Monad m => HtmlT m () -> HtmlT m ()
          accountOptions content
            | page.onboarding && isJust page.credential = details_ [class_ "space-y-3"] do
                summary_ [class_ "text-sm text-textBrand cursor-pointer"] "Can’t find your repository?"
                content
            | otherwise = content
      accountOptions do
        whenJust (page.credential >>= (.installationId)) $ p_ [class_ "text-sm"] . installationSettingsLink_ . GitSync.installationSettingsUrl
        div_ [class_ "flex flex-wrap items-center gap-3 border-t border-strokeWeak pt-4"] do
          a_ [href_ (urls.githubAppInstall page.projectId (Just $ if page.onboarding then "onboarding" else "code")), class_ "btn btn-sm btn-outline gap-2"] do
            faSprite_ "github" "regular" "h-4 w-4"
            if any ((== Git.GitHub) . (.host)) page.accounts then "Connect another GitHub account" else "Connect GitHub"
          unless page.onboarding $ a_ [href_ (urls.repositoryTokenGet page.projectId), class_ "btn btn-sm btn-outline"] "Connect GitLab, Bitbucket, Gitea or a token"
  toHtmlRaw = toHtml


data RepositoryTokenForm = RepositoryTokenForm
  { host :: Git.GitHost
  , apiBase :: Maybe Text
  , repoFullName :: Text
  , accessToken :: Text
  , replaceToken :: Maybe Bool
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)


data RepositoryTokenGet = RepositoryTokenGet
  { projectId :: Projects.ProjectId
  , onboarding :: Bool
  , host :: Git.GitHost
  , apiBase :: Maybe Text
  , repoFullName :: Text
  , connectionError :: Maybe Text
  }
  deriving stock (Show)


repositoryTokenPage :: Projects.ProjectId -> ATAuthCtx (PageCtx RepositoryTokenGet)
repositoryTokenPage pid = do
  requireReviewWrite pid
  (_, project, bw) <- mkPageCtx pid
  pure $ PageCtx bw{prePageTitle = Just "Repositories", pageTitle = "Connect repositories", pageTitleUrl = Just $ urls.repositoryConnectGet pid Nothing, pageTitleSuffix = Just "Token", menuItem = Just "Repositories"} $ RepositoryTokenGet pid (Projects.isOnboarding project.paymentPlan) Git.GitHub Nothing "" Nothing


repositoryTokenGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (PageCtx RepositoryTokenGet))
repositoryTokenGetH pid = addRespHeaders =<< repositoryTokenPage pid


repositoryTokenPostH :: Projects.ProjectId -> RepositoryTokenForm -> ATAuthCtx (RespHeaders (PageCtx RepositoryTokenGet))
repositoryTokenPostH pid form = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  page <- repositoryTokenPage pid
  ctx <- Effectful.Reader.Static.ask @AuthContext
  let encKey = encodeUtf8 ctx.config.apiKeyEncryptionSecretKey
      fullName = T.strip form.repoFullName
      token = T.strip form.accessToken
      safePage = page{content = (page.content :: RepositoryTokenGet){host = form.host, apiBase = form.apiBase, repoFullName = fullName}}
  result <- runExceptT do
    conn <- hoistEither $ first Git.gitConnErrorMessage $ Git.mkGitConn ctx.tenantManager form.host form.apiBase token
    let (owner, name) = Git.splitFullName fullName
    when (T.null owner || T.null name) $ hoistEither $ Left "Enter the full repository name, such as team/checkout."
    repository <- ExceptT $ first (const "Could not access this repository. Check its name, server URL, and token permissions.") <$> Git.fetchRepository conn (Git.RepoRef owner name "HEAD")
    let (accountOwner, _) = Git.splitFullName repository.fullName
        accountName = if form.host == Git.GitHub then T.toLower accountOwner else accountOwner
        origin = rightToMaybe . Git.normalizeOrigin =<< mfilter (not . T.null . T.strip) form.apiBase
    accounts <- lift $ GitSync.getGitHubCredentials pid
    let observed = find (\c -> (c.host, c.apiBase, c.account) == (form.host, origin, accountName)) accounts
    whenJust observed \existing -> do
      when (isJust existing.installationId) $ hoistEither $ Left "This owner is connected through the GitHub App. Choose its existing account or grant the App access to this repository."
      plain <- lift $ GitSync.getGitHubCredential encKey pid existing.id
      when (form.replaceToken /= Just True && (plain >>= (.accessToken)) /= Just token)
        $ hoistEither
        $ Left "This owner already has a saved token. Use that connection, or select Replace saved token to update it for all repositories using this account."
    account <- ExceptT $ maybeToRight "This account changed while connecting. Reload and check its saved connection before trying again." <$> GitSync.saveTokenCredential encKey pid form.host origin accountName token observed
    existing <- lift $ GitSync.getRepositories pid
    connected <- ExceptT $ maybeToRight "This account is no longer available. Try connecting again." <$> GitSync.connectRepository pid account.id repository
    unless (any ((== connected.id) . (.id)) existing) $ lift $ liftIO $ withResource ctx.jobsPool \jobsConn -> Jobs.enqueueJob jobsConn "background_jobs" $ Jobs.AnalyzeRepository pid connected.id
    lift $ liftIO $ Cache.delete ctx.repoListCache account.id
    pure connected
  case result of
    Left err -> addRespHeaders safePage{content = (safePage.content :: RepositoryTokenGet){connectionError = Just err}}
    Right repository -> do
      finishRepositoryConnection page Projects.AutoInstrument (urls.repositoryGet pid repository.id)
      addRespHeaders safePage


instance ToHtml RepositoryTokenGet where
  toHtml page = repoSubPage_ "Connect with a token" "Monoscope analyzes this repository and configures source context and configuration sync where supported. Automatic PR reviews require the GitHub App. You can disable each capability later." do
    when page.onboarding $ repositorySetupNote_ page.projectId
    div_ [id_ "repository-token-content", class_ "space-y-4 rounded-xl border border-strokeWeak bg-bgBase p-4 sm:p-5"] do
      whenJust page.connectionError $ p_ [role_ "alert", class_ "text-sm text-textError break-words"] . toHtml
      morphPostForm_ (urls.repositoryTokenPost page.projectId) "repository-token-content" "repository-token-indicator" do
        formSelectField_ FieldSm "Git host" "host" True $ forM_ (universe @Git.GitHost) \host ->
          option_ ([value_ (Git.hostSlug host)] <> [selected_ "selected" | host == page.host]) $ toHtml $ Git.hostLabel host
        formField_ FieldSm def{value = fromMaybe "" page.apiBase, placeholder = "https://git.example.com"} "Server URL (for self-hosted Git)" "apiBase" False Nothing
        formField_ FieldSm def{value = page.repoFullName, placeholder = "team/checkout"} "Full repository name" "repoFullName" True Nothing
        formField_ FieldSm def{inputType = "password", extraAttrs = [autocomplete_ "new-password"]} "Access token" "accessToken" True Nothing
        p_ [class_ "text-xs text-textWeak"] "The token needs read access to this repository. Dashboard sync will also need write access if you enable it later."
        details_ [class_ "space-y-3 rounded-lg bg-fillWeak p-3"] do
          summary_ [class_ "cursor-pointer text-sm text-textWeak"] "Replacing an existing connection?"
          formCheckbox_ FieldMd "Replace saved token" "replaceToken" [value_ "true"]
          p_ [class_ "text-xs text-textWeak"] "This updates the source-access token for every repository using this owner’s account on this Git host."
        submitBtn_ "repository-token-indicator" "Connect repository"
  toHtmlRaw = toHtml


-- | Adopt existing dashboard grants when source access has not been configured yet.
codeContextCredentials :: Projects.ProjectId -> ATAuthCtx [GitSync.GitHubCredential]
codeContextCredentials pid =
  GitSync.getGitHubCredentials pid >>= \case
    [] -> do
      encKey <- encodeUtf8 @Text . (.apiKeyEncryptionSecretKey) . (.config) <$> Effectful.Reader.Static.ask @AuthContext
      syncs <- GitSync.getGitSyncsDecrypted encKey pid
      forM_ syncs \sync -> GitSync.upsertGitHubCredential encKey pid sync.host sync.apiBase sync.owner sync.installationId sync.accessToken
      GitSync.getGitHubCredentials pid
    accounts -> pure accounts


-- | Only a single account can be chosen implicitly; posted IDs remain project-scoped.
codeContextCredential :: Projects.ProjectId -> Maybe GitSync.GitHubCredentialId -> ATAuthCtx (Maybe GitSync.GitHubCredential)
codeContextCredential pid requested = do
  accounts <- codeContextCredentials pid
  let selected = requested <|> case accounts of [account] -> Just account.id; _ -> Nothing
  encKey <- encodeUtf8 @Text . (.apiKeyEncryptionSecretKey) . (.config) <$> Effectful.Reader.Static.ask @AuthContext
  maybe (pure Nothing) (GitSync.getGitHubCredential encKey pid) selected


-- | A connection to the credential's host, minted per call because installation tokens expire.
repoConn :: (IOE :> es, W.HTTP :> es) => AuthContext -> GitSync.GitHubCredential -> ExceptT Text (Eff es) Git.GitConn
repoConn ctx cred = do
  creds <- hoistEither $ maybeToRight "That credential has neither an installation nor a token." $ GitSync.credentialCreds cred
  token <- ExceptT $ GitSync.githubToken ctx.config.githubAppId ctx.config.githubAppPrivateKey creds
  hoistEither $ first Git.gitConnErrorMessage $ GitSync.credentialConn ctx.tenantManager cred token


-- | Save a mapping. The two path fields are derived from the sample frame path when one is
-- given and they were left blank, which is the path most users take — nobody knows offhand
-- that their container mounts the app at @\/srv\/app@.
codeMappingsPostH :: Projects.ProjectId -> CodeMappingForm -> ATAuthCtx (ActionResult MappingRejection MappingsPanel)
codeMappingsPostH pid form = act do
  saved <- saveCodeMapping pid form
  forM saved \() -> MappingsPanel <$> codeMappingsContent pid (nonEmptyT form.samplePath) form.credentialId Nothing


-- | The mappings panel or page as re-rendered after a mapping is saved.
newtype MappingsPanel = MappingsPanel (Html ())
  deriving newtype (ToHtml)
  deriving (Outcome) via Rendered MappingsPanel


-- | Why a code mapping was not saved.
data MappingRejection = NoAccount | NoRepository | RepositoryUnreadable Text Text | NoFileMatches Text Text Text
  deriving stock (Eq, Show)


instance Refusal MappingRejection where
  refusalMessage = \case
    NoAccount -> "Choose a repository account"
    NoRepository -> "Pick a repository"
    RepositoryUnreadable{} -> "Could not work out the mapping"
    NoFileMatches{} -> "Could not work out the mapping"
  refusalDetail = \case
    NoAccount -> Just "Select an account connected to this project, or connect another account."
    NoRepository -> Nothing
    RepositoryUnreadable repo err -> Just $ "Could not read " <> repo <> ": " <> err
    NoFileMatches repo ref sample -> Just $ "No file in " <> repo <> "@" <> ref <> " lines up with " <> sample <> ". Check the branch, or fill the paths in under Advanced."


saveCodeMapping :: Projects.ProjectId -> CodeMappingForm -> ATAuthCtx (Either MappingRejection ())
saveCodeMapping pid form = do
  requireReviewWrite pid
  credM <- codeContextCredential pid form.credentialId
  let sample = nonEmptyT form.samplePath
  case (credM, nonEmptyT form.repo) of
    (Just cred, Just repo) -> do
      let ref = fromMaybe "main" $ nonEmptyT form.ref
          (owner, name) = case Git.splitFullName repo of ("", shortName) -> (cred.account, shortName); fullName -> fullName
          repoRef = GitSync.RepoRef owner name ref
          typed = (fromMaybe "" form.pathPrefix, fromMaybe "" form.sourceRoot)
      -- The credential must read the repo itself: its blobs are fetched and served under it.
      readable <- credentialRepos (Just (owner, name)) cred
      derived <- case (readable, sample) of
        (Left err, _) -> pure $ Left $ RepositoryUnreadable repo err
        (_, Just s) | typed == ("", "") -> deriveFromRepo cred repoRef s
        _ -> pure $ Right typed
      forM derived \(prefix, root) -> do
        CodeContext.insertCodeMapping pid cred.id repoRef (nonEmptyT form.service) prefix root
        addSuccessToast (repo <> " linked") Nothing
    (Nothing, _) -> pure $ Left NoAccount
    (_, Nothing) -> pure $ Left NoRepository
  where
    -- Work the two path fields out of one real frame path by matching it against the repo's
    -- file list. The file that matched is dropped: what the user checks is the mapping the row
    -- then spells out, not a path they would have to compare by eye.
    deriveFromRepo :: GitSync.GitHubCredential -> GitSync.RepoRef -> Text -> ATAuthCtx (Either MappingRejection (Text, Text))
    deriveFromRepo cred repoRef sample = do
      ctx <- Effectful.Reader.Static.ask @AuthContext
      W.runHTTPWreqVia ctx.httpManager $ runExceptT do
        let unreadable :: Either Text b -> Either MappingRejection b
            unreadable = first (RepositoryUnreadable repoRef.repo)
        conn <- ExceptT $ unreadable <$> runExceptT (repoConn ctx cred)
        -- Whole tree, not a prefix: the point is to find where the frame path lands, and we do not
        -- yet know which directory that is. Paths only, so Bitbucket's missing blob shas cost nothing.
        (_, entries) <- ExceptT $ unreadable <$> Git.fetchTree conn repoRef ""
        hoistEither
          $ maybeToRight (NoFileMatches repoRef.repo repoRef.ref sample)
          $ (\(prefix, root, _) -> (prefix, root))
          <$> CodeContext.deriveMapping (map (.path) entries) sample


codeMappingsDeleteH :: Projects.ProjectId -> CodeContext.CodeMappingId -> ATAuthCtx (RespHeaders (Done MappingsPanel))
codeMappingsDeleteH pid mid = do
  requireReviewWrite pid
  CodeContext.deleteCodeMapping pid mid
  done . MappingsPanel =<< codeMappingsContent pid Nothing Nothing Nothing


-- | What a mapping covers, in the terms the reader has: frame paths, not columns.
--
-- >>> import Data.Default (def)
-- >>> scopeLabel def
-- "all frames \8594 repo root"
-- >>> scopeLabel def{CodeContext.pathPrefix = "/srv/app/", CodeContext.sourceRoot = "src"}
-- "frames under /srv/app/ \8594 src/"
scopeLabel :: CodeContext.CodeMapping -> Text
scopeLabel cm = from <> " → " <> to
  where
    from = if T.null cm.pathPrefix then "all frames" else "frames under " <> cm.pathPrefix
    to = if T.null cm.sourceRoot then "repo root" else T.dropWhileEnd (== '/') cm.sourceRoot <> "/"


impactReviewSettingsPostH :: Projects.ProjectId -> ImpactReviews.ReviewSettingsForm -> ATAuthCtx (RespHeaders (Done (ReviewChange MappingsPanel)))
impactReviewSettingsPostH pid form = do
  requireReviewWrite pid
  saved <- saveReviewSettings pid form.owner form.repo form
  done . saved . MappingsPanel =<< codeMappingsContent pid Nothing Nothing Nothing


impactReviewRetryH :: Projects.ProjectId -> ImpactReviews.ReviewId -> ATAuthCtx (RespHeaders (Done (ReviewChange (PageCtx RepositoriesGet))))
impactReviewRetryH pid rid = do
  requireReviewWrite pid
  ImpactReviews.retryRun pid rid
  done . RerunQueued . getResponse =<< repositoriesPageH pid ReviewsPage


-- | The GitHub comment's Yes and No links went unused, so review quality had no signal; the review asks here too.
data ReviewRating = ReviewRating Projects.ProjectId ImpactReviews.ReviewId (Maybe ImpactReviews.Rating)
  deriving stock (Show)


instance ToHtml ReviewRating where
  toHtmlRaw = toHtml
  toHtml (ReviewRating pid rid current) = div_ [id_ ("review-rating-" <> rid.toText), class_ "flex flex-wrap items-center gap-2 text-sm"] do
    span_ [class_ "text-textWeak"] "Did this review get it right?"
    for_ @[] [(ImpactReviews.Up, "Yes" :: Text), (ImpactReviews.Down, "No")] \(rating, label) ->
      button_ [type_ "button", class_ "btn btn-xs btn-outline aria-pressed:btn-active", term "aria-pressed" (if current == Just rating then "true" else "false"), hxPost_ (urls.impactReviewRating pid rid rating), hxTarget_ ("#review-rating-" <> rid.toText), hxSwap_ "outerHTML"] $ toHtml label


impactReviewRatingH :: Projects.ProjectId -> ImpactReviews.ReviewId -> ImpactReviews.Rating -> ATAuthCtx (RespHeaders (Done (ReviewChange ReviewRating)))
impactReviewRatingH pid rid rating = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PView pid
  unlessM (ImpactReviews.rateRun pid rid rating) $ throwError err404
  done $ Rated $ ReviewRating pid rid (Just rating)


-- | GitHub App installations that cannot deliver review comments or let Monoscope answer them: each one's settings link and what it lacks.
newtype InstallationGaps = InstallationGaps [(Text, NonEmpty Text)]


instance ToHtml InstallationGaps where
  toHtmlRaw = toHtml
  toHtml (InstallationGaps gaps) = unless (null gaps) $ div_ [class_ "mb-4 space-y-2"] $ for_ gaps \(url, missing) ->
    callout_ WarningBadge (Just "Accept Monoscope's GitHub permissions") do
      p_ $ toHtml $ "This installation lacks " <> T.intercalate ", " (toList missing) <> ", so Monoscope misses review comments and cannot answer @monoscope in them."
      externalLink_ [href_ url, target_ "_blank", rel_ "noopener"] "Review the installation on GitHub"


installationGapsGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders InstallationGaps)
installationGapsGetH pid = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PView pid
  cfg <- (.config) <$> Effectful.Reader.Static.ask @AuthContext
  credentials <- GitSync.getGitHubCredentials pid
  gaps <- forM (GitSync.appInstallations credentials) \i ->
    GitSync.getInstallation cfg.githubAppId cfg.githubAppPrivateKey i >>= \case
      Left err -> Nothing <$ Log.logWarn "GitHub App installation could not be read" (i, err)
      Right installation -> pure $ viaNonEmpty (GitSync.installationSettingsUrl i,) (GitSync.installationGaps installation)
  addRespHeaders $ InstallationGaps $ catMaybes gaps


requireReviewWrite :: Projects.ProjectId -> ATAuthCtx ()
requireReviewWrite = void . ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit
