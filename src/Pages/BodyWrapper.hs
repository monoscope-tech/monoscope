module Pages.BodyWrapper (bodyWrapper, Dep (..), loadDeps, highlightJs_, frontendBuild, BWConfig (..), llmCallsUrl, apiCatalogUrl, stepUrl, PageCtx (..), NavigationResponse (..), navigationResponse, mkPageCtx, mkProjectPageCtx, mkAIPageCtx, settingsContentTarget, navTabAttrs, dashboardSectionTags, dashboardSection, checkFreeTierStatus, externalHeadScripts_, navSearchGetH, AiComposerMode (..), openAiComposerAttr_) where

import Data.Aeson qualified as AE
import Data.CaseInsensitive qualified as CI
import Data.Default (Default, def)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID qualified as UUID
import Data.HashMap.Strict qualified as HM
import Data.List (lookup, partition)
import Data.Text qualified as T
import Data.Time (UTCTime, diffDays, diffUTCTime, utctDay)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Tuple.Extra (fst3, uncurry3)
import Data.Vector qualified as V
import Effectful (Eff, (:>))
import Effectful.Concurrent.Async (concurrently)
import Effectful.Reader.Static qualified as EffReader
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxConfirm_, hxDelete_, hxGet_, hxIndicator_, hxPost_, hxPushUrl_, hxSelect_, hxSwap_, hxTarget_, hxTrigger_, hxVals_)
import Lucid.Hyperscript (__)
import Models.Apis.Investigations qualified as Investigations
import Models.Apis.Issues qualified as Issues
import Models.Apis.SchemaCatalog qualified as SchemaCatalog
import Models.Projects.DashboardTemplates (getDashboardTemplates, withCurrentTags)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects (OnboardingStep (..))
import Models.Projects.Projects qualified as Projects
import NeatInterpolation (text)
import Pages.CommandPalette qualified as CommandPalette
import Pages.Components qualified as Components
import Pages.LogExplorer.LogItem qualified as LogItem
import Pkg.DeriveUtils (DB, UUIDId (..), assetUrl)
import Pkg.ViteAsset (viteAssetFile)
import PyF
import Relude hiding (ask)
import System.Config (AuthContext (..), DeploymentEnv (Dev), EnvConfig (..))
import System.Types (ATAuthCtx, RespHeaders, addRespHeaders)
import Utils (FieldMenuCtx (..), FreeTierStatus (..), LoadingSize (..), LoadingType (..), faSprite_, fieldContextMenuItems_, fieldMenuActions, fmtInt, freeTierUsageBanner, freeTierUsageStatus, loadingIndicatorWith_, navTabAttrs, popoverPanel_, popoverTrigger_, scriptJson, uiToggle_)
import Web.I18n qualified as I18n
import Web.Links


-- | Page-handler bootstrap. Loads (session, project), reads AuthContext, and seeds
-- a BWConfig with the always-set fields (sessM, currProject, config). Caller updates
-- the returned BWConfig with handler-specific fields via record syntax.
mkPageCtx :: Projects.ProjectId -> ATAuthCtx (Projects.Session, Projects.Project, BWConfig)
mkPageCtx = mkPageCtxWithScope True


-- | Project lists have no telemetry scope; keep the checklist and conversation navigation.
mkProjectPageCtx :: Projects.ProjectId -> ATAuthCtx (Projects.Session, Projects.Project, BWConfig)
mkProjectPageCtx = mkPageCtxWithScope False


mkPageCtxWithScope :: Bool -> Projects.ProjectId -> ATAuthCtx (Projects.Session, Projects.Project, BWConfig)
mkPageCtxWithScope withScope pid = do
  (sess, project, bw) <- mkAIPageCtx pid
  viewerPermission <- fromMaybe ProjectMembers.PView <$> ProjectMembers.getSessionPermission pid sess.user.id
  templates <- getDashboardTemplates bw.config
  let now = bw.shellNow
  ((facetsM, (navDashboards, navIssues)), (activationProgressM, conversations)) <-
    concurrently
      ( concurrently
          (if withScope then SchemaCatalog.getFacetSummary (Just [envField, serviceField]) pid "otel_logs_and_spans" now now else pure Nothing)
          ( concurrently
              (Dashboards.selectNavDashboards pid)
              (Issues.searchNavIssues pid Nothing (navFlyoutLimit + 1))
          )
      )
      ( concurrently
          (if V.elem "checklist_dismissed" project.onboardingStepsCompleted then pure Nothing else Just <$> activationProgress pid (V.elem (show Integration) project.onboardingStepsCompleted))
          (Issues.listVisibleConversations pid viewerPermission (Investigations.MemberViewer sess.user.id))
      )
  let options field = V.fromList $ sort [v.value | SchemaCatalog.FacetData m <- (.facetJson) <$> maybeToList facetsM, v <- HM.findWithDefault [] field m, not (T.null v.value)]
  pure (sess, project, bw{activationProgressM, conversations, navDashboards = withCurrentTags templates <$> navDashboards, navIssues, envOptions = options envField, serviceOptions = options serviceField})
  where
    envField = "resource.deployment.environment.name"
    serviceField = "resource.service.name"


-- | Minimal authenticated shell for AI threads. The AI execution path loads its own
-- facet context when a prompt is submitted; rendering an existing conversation does
-- not need to transfer and decode that document or query onboarding progress.
-- Conversation navigation is loaded alongside the selected thread by the page handler.
mkAIPageCtx :: Projects.ProjectId -> ATAuthCtx (Projects.Session, Projects.Project, BWConfig)
mkAIPageCtx pid = do
  (sess, project) <- Projects.sessionAndProject pid
  appCtx <- EffReader.ask @AuthContext
  now <- Time.currentTime
  requestId <- UUIDId <$> UUID.genUUID
  pure (sess, project, def{sessM = Just sess, currProject = Just project, config = appCtx.config, shellNow = now, composerRequestId = Just requestId})


-- | The checklist is a statement of customer value, not of which links someone clicked.
-- Ingestion is verified by the existing Integration step, which is recorded only after an
-- event query succeeds. The remaining milestones are live facts so deleting a dashboard,
-- monitor, or test record cannot leave the shell claiming a project is activated.
data ActivationProgress = ActivationProgress
  { ingestionVerified :: Bool
  , hasDashboard :: Bool
  , hasMonitor :: Bool
  , hasTestNotification :: Bool
  }
  deriving stock (Show)


activationProgress :: Hasql.Hasql :> es => Projects.ProjectId -> Bool -> Eff es ActivationProgress
activationProgress pid ingestionVerified = do
  (hasDashboard, hasMonitor, hasTestNotification) <-
    HI.getOneRow
      <$> Hasql.interp
        [HI.sql|
        SELECT
          EXISTS (SELECT 1 FROM projects.dashboards WHERE project_id = #{pid}),
          EXISTS (SELECT 1 FROM monitors.query_monitors WHERE project_id = #{pid} AND deleted_at IS NULL)
            OR EXISTS (SELECT 1 FROM apis.prometheus_scrape_configs WHERE project_id = #{pid} AND kind = 'uptime'),
          EXISTS (SELECT 1 FROM apis.notification_test_history WHERE project_id = #{pid} AND status = 'sent')
      |]
  pure ActivationProgress{..}


-- | Right-side tippy tooltip attrs (this file's fixed placement for every tooltip).
tippyRight_ :: Text -> [Attribute]
tippyRight_ content = [term "data-tippy-placement" "right", term "data-tippy-content" content]


menu :: I18n.Language -> Projects.ProjectId -> [(Text, Text, Text)]
menu lang pid =
  [ ("Home", urls.homeGet pid, "house")
  , (I18n.t lang "nav.dashboards", dashboardsUrl pid, "dashboard")
  , (I18n.t lang "nav.explorer", Components.logExplorerUrl pid, "explore")
  , (I18n.t lang "nav.issues", issuesUrl pid Nothing, "bug")
  , (I18n.t lang "nav.monitors", (urls.monitors pid).listGet Nothing Nothing, "list-check")
  , ("Real User Monitoring", urls.rumRedirect pid [] [], "web")
  , ("Product Analytics", urls.productRedirect pid [], "users")
  , (I18n.t lang "nav.infrastructure", (urls.traces pid).hostsGetH Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing, "server")
  , ("LLM & Agents", (urls.traces pid).llmGetH Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing, "sparkles")
  , (I18n.t lang "nav.api_catalog", apiCatalogUrl pid Nothing, "swap")
  , ("Repositories", urls.repositoriesGet pid Nothing Nothing, "code-branch")
  ]


-- | The tags that file a dashboard under a product's 'menu' entry (named in English), most useful first.
-- @database@ is what the shipped database templates carry.
dashboardSectionTags :: [(Text, Text)]
dashboardSectionTags =
  [ ("rum", "Real User Monitoring")
  , ("product-analytics", "Product Analytics")
  , ("infrastructure", "Infrastructure")
  , ("llm", "LLM & Agents")
  , ("monitors", "Monitors")
  , ("endpoints", "API Catalog")
  , ("database", "Infrastructure")
  ]


-- | The product a dashboard belongs to: its first tag that names one.
--
-- >>> dashboardSection ["checkout", "RUM", "llm"]
-- Just "Real User Monitoring"
-- >>> dashboardSection ["overview", "http", "logs"]
-- Nothing
dashboardSection :: [Text] -> Maybe Text
dashboardSection = listToMaybe . mapMaybe ((`lookup` dashboardSectionTags) . T.toLower)


-- | Every GenAI span in the Explorer (charts, facets, columns, the span drawer), filtered on the
-- promoted @gen_ai.operation.name@ column.
llmCallsUrl :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Text
llmCallsUrl pid since from to = (urls.logExplorer pid).logExplorerGet (Just "attributes.gen_ai.operation.name != null") Nothing since from to Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing


dashboardsUrl :: Projects.ProjectId -> Text
dashboardsUrl pid = urls.dashboardsGetList pid Nothing Nothing Nothing Nothing Nothing Nothing def


issuesUrl :: Projects.ProjectId -> Maybe Text -> Text
issuesUrl pid tabM = (urls.issues pid).listGet tabM Nothing Nothing Nothing Nothing Nothing Nothing [] []


apiCatalogUrl :: Projects.ProjectId -> Maybe Text -> Text
apiCatalogUrl pid requestTypeM = urls.apiCatalogGet pid Nothing Nothing requestTypeM Nothing Nothing Nothing Nothing


-- | Onboarding checklist widget for the sidenav
onboardingChecklist_ :: Projects.Project -> ActivationProgress -> Html ()
onboardingChecklist_ project progressState = do
  let pid = project.id
      items =
        [ (progressState.ingestionVerified, ("Instrument your stack", stepUrl pid Instrument, "paper-plane"))
        , (progressState.hasMonitor, ("Add uptime or alert monitor", stepUrl pid MonitorUrl, "heart-pulse"))
        , (progressState.hasDashboard, ("Create a dashboard", dashboardsUrl pid, "dashboard"))
        , (progressState.hasTestNotification, ("Connect alert channel", urls.projects.integrationGet pid, "envelope"))
        ]
          :: [(Bool, (Text, Text, Text))]
      doneCount = length $ filter fst items
      totalCount = length items
      progress = show doneCount <> "/" <> show totalCount :: Text
  unless (doneCount == totalCount)
    $ div_ [id_ "onboarding-checklist", class_ "mt-5 pt-3 border-t border-strokeWeak"] do
      -- Collapsed state: rocket icon
      div_ [class_ "flex justify-center group-has-[#sidenav-toggle:checked]/pg:hidden"] do
        a_ ([href_ $ urls.projects.onboading pid Nothing, class_ "relative tap-target"] <> tippyRight_ ("Getting Started (" <> progress <> ")")) do
          faSprite_ "rocket" "regular" "w-4 h-4 text-textWeak"
      -- Expanded state: full checklist
      div_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block bg-fillWeaker rounded-lg p-2.5"] do
        div_ [class_ "flex items-center justify-between mb-1.5 pl-1.5"] do
          div_ [class_ "flex items-center gap-2"] do
            faSprite_ "rocket" "regular" "w-2.5 h-2.5 text-textWeak"
            span_ [class_ "text-xs font-medium text-textStrong"] "Getting Started"
          div_ [class_ "flex items-center gap-3"] do
            span_ [class_ "text-xs text-textWeak tabular-nums"] $ toHtml progress
            button_
              [ class_ "text-textWeak opacity-50 hover:opacity-100 hover:text-textStrong tap-target cursor-pointer"
              , Aria.label_ "Dismiss getting started checklist"
              , hxPost_ $ urls.projects.onboardingDismissChecklist pid
              , hxTarget_ "#onboarding-checklist"
              , hxSwap_ "delete"
              ]
              $ faSprite_ "xmark" "regular" "w-2.5 h-2.5"
        div_ [class_ "h-0.5 w-full bg-strokeWeak rounded-full overflow-hidden mb-2"]
          $ div_ [class_ "h-full bg-strokeBrand-strong rounded-full transition-[width]", style_ $ "width:" <> show (doneCount * 100 `div` totalCount) <> "%"] ""
        div_ [class_ "flex flex-col gap-0.5"] do
          forM_ (sortWith (Down . fst) items) \(done, (label, link, icon)) ->
            a_
              [ href_ link
              , class_ $ "flex items-center gap-2 px-2 py-1 rounded-md text-xs transition-colors " <> bool "text-textStrong font-medium hover:bg-fillWeak" "text-textWeak opacity-60" done
              ]
              do
                if done
                  then faSprite_ "circle-check" "solid" "w-3.5 h-3.5 text-textSuccess shrink-0"
                  else faSprite_ icon "regular" "w-3.5 h-3.5 shrink-0"
                span_ [class_ "truncate"] $ toHtml label


data PageCtx a = PageCtx
  { conf :: BWConfig
  , content :: a
  }
  deriving stock (Generic, Show)


instance ToHtml a => ToHtml (PageCtx a) where
  {-# INLINE toHtml #-}
  toHtml (PageCtx bwcfg child) = toHtmlRaw $ bodyWrapper bwcfg (toHtml child)
  {-# INLINE toHtmlRaw #-}
  toHtmlRaw (PageCtx bwcfg child) = toHtmlRaw $ bodyWrapper bwcfg (toHtmlRaw child)


-- | A page URL can remain a normal, shareable document URL while an htmx navigation
-- receives only the part it is going to swap.  The fragment is intentionally supplied
-- by the page, rather than inferred from a CSS selector: callers can include the
-- corresponding OOB navigation/breadcrumb updates in the same response.
--
-- Keeping this contract here prevents every tabbed page from inventing a separate
-- @/content@ endpoint or weakening its full-page fallback.
data NavigationResponse a
  = NavigationFull (PageCtx a)
  | NavigationPartial a (Html ())


instance ToHtml a => ToHtml (NavigationResponse a) where
  toHtml = \case
    NavigationFull page -> toHtml page
    NavigationPartial _ fragment -> toHtmlRaw fragment
  toHtmlRaw = toHtml


navigationResponse :: Maybe Text -> PageCtx a -> Html () -> NavigationResponse a
navigationResponse hxRequest page fragment =
  maybe (NavigationFull page) (const $ NavigationPartial page.content fragment) hxRequest


-- | A library pages load on first use. The shell's @<head>@ is the same on every page because a
-- boosted link swaps #main-content only: whatever a page put in its own head never reached a page
-- entered by link (dashboards rendered un-hydrated until a hard refresh).
data Dep = GridStack | HighlightJs | SqlFormatter | SwaggerUi | Tagify
  deriving stock (Bounded, Enum, Eq, Show)


-- | Loaded in order: a language pack registers on the core that precedes it.
depAssets :: Dep -> [Text]
depAssets = \case
  GridStack -> ["/public/assets/deps/gridstack/gridstack-all.js"]
  HighlightJs -> ["/public/assets/deps/highlightjs/highlight.min.js", "/public/assets/deps/highlightjs/elixir.min.js"]
  SqlFormatter -> ["/public/assets/deps/highlightjs/sql-formatter.min.js"]
  SwaggerUi -> ["/public/assets/deps/swagger-ui/swagger-ui.css", "/public/assets/css/swagger-ui-theme.css", "/public/assets/deps/swagger-ui/swagger-ui-bundle.js"]
  Tagify -> ["/public/assets/css/thirdparty/tagify.min.css", "/public/assets/deps/tagify/tagify.min.js"]


-- | A JS promise that settles once the DOM is parsed and every dep has loaded; each dep loads once.
loadDeps :: [Dep] -> Text
loadDeps ds = "window.loadDeps(" <> T.intercalate ", " ["'" <> show d <> "'" | d <- ds] <> ")"


-- | Highlights the page's code snippets in the reader's theme, including ones swapped in later.
highlightJs_ :: Monad m => HtmlT m ()
highlightJs_ = do
  link_ [rel_ "stylesheet", href_ (assetUrl "/public/assets/deps/highlightjs/atom-one-light.min.css"), id_ "hljs-light"]
  link_ [rel_ "stylesheet", href_ (assetUrl "/public/assets/deps/highlightjs/atom-one-dark.min.css"), id_ "hljs-dark"]
  script_
    $ loadDeps [HighlightJs]
    <> """
       .then(() => {
         const theme = () => { const dark = document.body.dataset.theme === 'dark'; for (const [id, off] of [['hljs-light', dark], ['hljs-dark', !dark]]) { const el = document.getElementById(id); if (el) el.disabled = off; } };
         const highlight = root => document.getElementById('hljs-light') && root.querySelectorAll('code:not(.hljs)').forEach(el => hljs.highlightElement(el));
         theme();
         highlight(document);
         // Once per document; the theme toggle, cookie restore and OS preference all write body's data-theme.
         if (window.__hljsHooked) return;
         window.__hljsHooked = true;
         new MutationObserver(theme).observe(document.body, { attributeFilter: ['data-theme'] });
         document.addEventListener('htmx:after:swap', e => highlight(e.target));
       });
       """


-- TODO: Rename to pageCtx
data BWConfig = BWConfig
  { sessM :: Maybe Projects.Session
  , currProject :: Maybe Projects.Project
  , prePageTitle :: Maybe Text
  , pageTitle :: Text
  , pageTitleUrl :: Maybe Text -- Link for a parent breadcrumb with a dynamic route.
  , pageTitleSuffix :: Maybe Text -- Additional breadcrumb after pageTitle (e.g., tab name)
  , pageTitleModalId :: Maybe Text -- Modal ID for renaming page title
  , pageTitleSuffixModalId :: Maybe Text -- Modal ID for renaming suffix (e.g., tab)
  , pageTitleSwitcherUrl :: Maybe Text -- The title opens a list of its siblings, fetched on first open, to switch to
  , menuItem :: Maybe Text -- Use PageTitle if menuItem is not set
  , navTabs :: Maybe (Html ())
  , pageActions :: Maybe (Html ())
  , docsLink :: Maybe Text
  , isSettingsPage :: Bool
  , freeTierStatus :: FreeTierStatus
  , hideNavbar :: Bool -- When True, hides the entire navbar
  , pageProvidesLogDetails :: Bool -- Explorer supplies its resizable panel; other project pages use the shell drawer.
  , globalDrawerContent :: Maybe (Html ())
  , config :: EnvConfig -- Environment configuration for telemetry
  , envOptions :: V.Vector Text
  -- ^ Deployment environments this project has actually reported, for the app-wide picker.
  -- Seeded by 'mkPageCtx' from the learned facet values, so it is the same set the Log
  -- Explorer's facet sidebar offers.
  , serviceOptions :: V.Vector Text
  , activationProgressM :: Maybe ActivationProgress
  , navDashboards :: [Dashboards.NavDashboard]
  , navIssues :: [Issues.NavIssue]
  , conversations :: [Issues.ConversationSummary]
  , activeConversationId :: Maybe (UUIDId "conversation")
  , composerRequestId :: Maybe (UUIDId "ai_routine_run")
  , shellNow :: UTCTime
  , guestTheme :: Maybe Text -- Theme for pages without a session (the session's theme wins otherwise)
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default)


-- | The frontend bundle this server serves. Every response carries it (System.Server), so a tab
-- still running an earlier bundle notices on its next request and reloads once.
frontendBuild :: Text
frontendBuild = $(viteAssetFile "index.html")


bodyWrapper :: BWConfig -> Html () -> Html ()
bodyWrapper bcfg child = do
  let isProd = bcfg.config.environment /= Dev
      -- One condition for the SDK <script> and the constructor that needs it. They were two
      -- different conditions, and the constructor's omitted `isProd`: any non-prod deploy
      -- carrying a telemetry key rendered `new Monoscope(...)` with nothing having loaded it.
      browserMonitoring = isProd && bcfg.config.enableBrowserMonitoring && bcfg.config.telemetryApiKey /= ""
      initialTheme = maybe (fromMaybe "dark" bcfg.guestTheme) (.theme) bcfg.sessM
      themeColor = bool "#fbfcfd" "#111316" (initialTheme == "dark")
      projectTimeZone = mfilter (not . T.null) $ (.timeZone) <$> bcfg.currProject
  doctype_
  -- The theme is on <html> too: overscroll reveals html's background, which sits outside body's tokens.
  html_ ([lang_ "en", term "data-theme" initialTheme] <> [data_ "timezone" tz | tz <- maybeToList projectTimeZone]) do
    head_ do
      title_ $ toHtml bcfg.pageTitle
      meta_ [charset_ "UTF-8"]
      meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1.0"]
      meta_ [name_ "description", content_ $ "Monoscope — " <> bcfg.pageTitle]
      meta_ [httpEquiv_ "X-UA-Compatible", content_ "ie=edge"]
      -- Before first paint, so a resized sidebar never flashes its default width.
      script_ "try{const w=localStorage.getItem('resizer-sidenav_width');if(w)document.documentElement.style.setProperty('--sidenav-w',w)}catch{}"
      -- Keep htmx 4's explicit inheritance instead of letting htmx-2-compat switch the
      -- implicit model back on. Attributes meant to inherit say so (`hx-preload:inherited`
      -- on body / settings nav / dashboard tabs); everything else stays local, which also
      -- stops table containers leaking their own hx-get/hx-trigger onto ~80 descendants.
      -- NB `useExplicitInheritace` is spelled that way in the compat extension.
      meta_ [name_ "htmx-config", content_ "{\"compat\":{\"useExplicitInheritace\":true}}"]
      -- favicon items
      link_ [rel_ "apple-touch-icon", sizes_ "180x180", href_ "/public/apple-touch-icon.png"]
      link_ [rel_ "icon", type_ "image/png", sizes_ "32x32", href_ "/public/favicon-32x32.png"]
      link_ [rel_ "icon", type_ "image/png", sizes_ "16x16", href_ "/public/favicon-16x16.png"]
      link_ [rel_ "manifest", href_ "/public/site.webmanifest"]
      link_ [rel_ "mask-icon", href_ "/public/safari-pinned-tab.svg", term "color" "#5bbad5"]
      meta_ [name_ "msapplication-TileColor", content_ "#da532c"]
      meta_ [name_ "theme-color", content_ themeColor, id_ "theme-color-meta"]
      meta_ [name_ "monoscope-build", content_ frontendBuild]

      -- Resource hints. Avatars are served from /api/avatar (same origin) and easepick's
      -- CSS is self-hosted now, so only the origins actually contacted are listed — an
      -- unused preconnect costs a real connection the browser then throws away.
      when (isProd && bcfg.config.enableBrowserMonitoring)
        $ link_ [rel_ "preconnect", href_ "https://unpkg.com"]

      -- Preload critical CSS and Inter before their stylesheet declarations are
      -- encountered. Inter uses a block period, so fallback glyphs never paint.
      link_ [rel_ "preload", href_ (assetUrl "/public/assets/css/tailwind.min.css"), term "as" "style"]
      link_ [rel_ "preload", href_ "/public/assets/fonts/InterVariable-Latin.woff2", term "as" "font", type_ "font/woff2", term "crossorigin" "anonymous"]

      let css href = link_ [rel_ "stylesheet", type_ "text/css", href_ href]
          -- Toasts and the session replayer are post-interaction UI.
          deferredCss href =
            link_ [rel_ "preload", term "as" "style", href_ href, onload_ "this.onload=null;this.rel='stylesheet'"]
          -- A late extension must bind the DOM that HTMX may already have processed.
          deferScript src = script_ ([src_ src, defer_ "true"] <> [onload_ "htmx.process(document.body)" | src == assetUrl "/public/assets/deps/htmx/hx-live-4.js"]) ("" :: Text)
      deferredCss $ assetUrl "/public/assets/css/thirdparty/rrweb.css"
      mapM_
        css
        [ assetUrl "/public/assets/deps/gridstack/gridstack.min.css" -- every rule is scoped under .grid-stack
        , assetUrl "/public/assets/css/tailwind.min.css"
        , assetUrl "/public/assets/web-components/dist/css/index.css"
        ]

      mapM_
        deferScript
        [ assetUrl "/public/assets/deps/htmx/htmx-4.0.0.min.js"
        , -- Must load immediately after htmx: restores implicit attribute inheritance
          -- (v4 requires `:inherited` otherwise) and 4xx/5xx no-swap. The app's own
          -- listeners use v4 event names directly, so the shim's legacy-name replay is
          -- only load-bearing for third-party code (hyperscript binds the legacy load event).
          assetUrl "/public/assets/deps/htmx/htmx-2-compat.js"
        , assetUrl "/public/assets/deps/htmx/hx-preload-4.js"
        , -- Reactive DOM bindings (`:checked="…"`, `:class`, …) so UI state that CSS
          -- can't derive on its own stays declarative instead of scripted.
          assetUrl "/public/assets/deps/htmx/hx-live-4.js"
        , assetUrl "/public/assets/js/main.js"
        , -- Dropped with the htmx 4 upgrade: multi-swap and response-targets had no
          -- users (no `multi:` swaps, no hx-target-4xx/5xx) and no v4 port; idiomorph
          -- is superseded by built-in outerMorph; preload.js and json-enc-2.js call the
          -- removed defineExtension API (v4 preload ships above; json-enc and
          -- forward-page-params are re-registered in main.ts via registerExtension).
          assetUrl "/public/assets/js/thirdparty/_hyperscript_web0_9_93.min.js"
        ]
      script_ [src_ (assetUrl "/public/assets/deps/lit/lit-html.js"), type_ "module", defer_ "true"] ("" :: Text)
      let deps = decodeUtf8 $ AE.encode $ HM.fromList [(show @Text d, map assetUrl $ depAssets d) | d <- universe @Dep]
      script_
        [text|
        {
          const urls = ${deps}, loading = {};
          const dom = new Promise(r => document.readyState === 'loading' ? document.addEventListener('DOMContentLoaded', r, {once: true}) : r());
          const inject = url => new Promise((onload, onerror) => document.head.append(Object.assign(document.createElement(url.endsWith('.css') ? 'link' : 'script'), url.endsWith('.css') ? {rel: 'stylesheet', href: url} : {src: url}, {onload, onerror})));
          // One retry per asset: a deploy or a flaky network fails single requests.
          const load = url => inject(url).catch(() => inject(url));
          const dep = name => loading[name] ??= urls[name].reduce((p, url) => p.then(() => load(url)), dom).catch(e => { delete loading[name]; throw e; });
          window.loadDeps = (...names) => Promise.all(names.map(dep));
        }
        |]
      mapM_
        deferScript
        [ assetUrl "/public/assets/deps/easepick/bundle.min.js"
        , assetUrl "/public/assets/js/thirdparty/luxon.min.js"
        , assetUrl "/public/assets/js/thirdparty/popper2_11_4.min.js"
        , assetUrl "/public/assets/js/thirdparty/tippy6_3_7.umd.min.js"
        ]

      -- Vendored (not unpkg): a third-party CDN must never sit on our critical path — a
      -- slow or unreachable CDN stalled first paint for every visitor. defer keeps even
      -- the local copy off the parser.
      when browserMonitoring $ script_ [src_ $ assetUrl "/public/assets/deps/monoscope/monoscope-0.13.6.min.js", defer_ ""] ("" :: Text)

      -- Hashed URLs for assets the TS bundle references by path (see web-components/src/assets.ts).
      -- Those references can't carry a compile-time hash of their own, and /public/assets/* is
      -- served with a year-long max-age — an un-versioned sprite URL would pin returning users
      -- to a sprite sheet that predates every icon added since.
      let echartsURL = assetUrl "/public/assets/deps/echarts/echarts.min.js" :: Text
          echartsThemeURL = assetUrl "/public/assets/roma-echarts.js" :: Text
          spriteSolidURL = assetUrl "/public/assets/svgs/fa-sprites/solid.svg" :: Text
          spriteRegularURL = assetUrl "/public/assets/svgs/fa-sprites/regular.svg" :: Text
          worldMapURL = assetUrl "/public/assets/deps/world-110m.json" :: Text
      script_
        [text|window.assetUrls = {
          echarts: "${echartsURL}", echartsTheme: "${echartsThemeURL}",
          spriteSolid: "${spriteSolidURL}", spriteRegular: "${spriteRegularURL}", worldMap: "${worldMapURL}"
        };|]

      script_ [type_ "module", src_ frontendBuild] ("" :: Text)

      when isProd
        $ script_
          [text|
        !function(e,t,n,s,u,a){e.twq||(s=e.twq=function(){s.exe?s.exe.apply(s,arguments):s.queue.push(arguments);},s.version='1.1',s.queue=[],u=t.createElement(n),u.async=!0,u.src='https://static.ads-twitter.com/uwt.js',
        a=t.getElementsByTagName(n)[0],a.parentNode.insertBefore(u,a))}(window,document,'script');
        twq('config','om5gt');
        |]

      -- The service worker was deleted on 2026-08-31. It was a checked-in workbox
      -- bundle regenerated only by a manual `make update-service-worker`, so its
      -- precache manifest pinned content-hashed chunk URLs from whenever someone last
      -- ran it (2026-08-06). 20 of its 104 entries no longer existed, and workbox
      -- fails the whole install if any precache entry 404s — so it had not installed
      -- successfully in three weeks, and could never self-correct. Precaching hashed
      -- chunks is also the wrong strategy here: they are already immutable by hash,
      -- so the SW added no caching benefit and one more way to serve a dead chunk.
      --
      -- Clients that installed it before then still have a live worker, and an
      -- unregistered SW is not removed by deleting the script. Keep this sweep until
      -- ~2026-12 so returning tabs drop theirs.
      script_
        [text|
        if ("serviceWorker" in navigator) {
          navigator.serviceWorker.getRegistrations()
            .then(rs => rs.forEach(r => r.unregister()))
            .catch(() => {});
        }
          |]
      script_
        [type_ "text/hyperscript"]
        [text|
          behavior LogItemMenuable
            on click
              if I match <.with-context-menu/> then
                remove <.log-item-cloned-menu /> then remove .with-context-menu from <.with-context-menu />
              else
                remove <.log-item-cloned-menu /> then remove .with-context-menu from <.with-context-menu /> then
                get #log-item-context-menu-tmpl.innerHTML then put it after me then add .with-context-menu to me then
                _hyperscript.processNode(.log-item-cloned-menu) then htmx.process(next <.log-item-cloned-menu/>) then
                for el in <.log-item-cloned-menu .ctx-key/> set el's textContent to (my @data-field-path or 'field') end then
                for el in <.log-item-cloned-menu .ctx-val/> set el's textContent to (my @data-field-value or 'value') end
              end
            end
          end
          -- Delegated variant for JSON trees: ONE listener on the tree container serves every
          -- field row (a per-leaf menu/listener froze the browser once enough detail panels
          -- had been opened). Clones the same #log-item-context-menu-tmpl into the clicked
          -- .log-item-field-parent, whose data-field-path/value the menu items read via closest.
          behavior FieldMenuDelegate
            on click
              set anchor to event.target.closest('.log-item-field-parent')
              if no anchor or anchor matches .with-context-menu then
                remove <.log-item-cloned-menu /> then remove .with-context-menu from <.with-context-menu />
                exit
              end
              remove <.log-item-cloned-menu /> then remove .with-context-menu from <.with-context-menu /> then
              get #log-item-context-menu-tmpl.innerHTML then put it at the end of anchor then add .with-context-menu to anchor then
              set menu to anchor.querySelector('.log-item-cloned-menu') then
              call _hyperscript.processNode(menu) then call htmx.process(menu) then
              for el in <.ctx-key/> in menu set el's textContent to (anchor's @data-field-path or 'field') end then
              for el in <.ctx-val/> in menu set el's textContent to (anchor's @data-field-value or 'value') end
            end
          end
    |]

    body_ [class_ "h-full w-full bg-bgBase text-textStrong group/pg", term "data-theme" initialTheme, term "hx-preload:inherited" "mouseover delay:80ms"] do
      -- Skip to main content link for keyboard users (accessibility)
      a_ [class_ "sr-only focus:not-sr-only focus:absolute focus:top-4 focus:left-4 focus:z-[100000] focus:bg-bgRaised focus:px-4 focus:py-2 focus:rounded-lg focus:text-textBrand focus:shadow-lg focus:ring-2 focus:ring-strokeFocus", href_ "#main-content"] "Skip to main content"
      -- HTMX progress bar for long operations
      div_ [id_ "htmx-progress", class_ "htmx-progress"] ""
      case bcfg.sessM of
        Nothing ->
          main_ [class_ "flex flex-col grow  h-screen overflow-y-hidden", id_ "main-content"]
            $ section_ [class_ "flex-1 overflow-y-auto"] child
        Just sess -> do
          -- Command palette (shell rendered inline, dynamic items lazy-loaded)
          whenJust bcfg.currProject \p -> do
            CommandPalette.paletteShell_ p.id >> aiComposerShell_ p.id >> aiThreadRenameShell_
            -- Outside #main-content, so the assistant and its running sessions survive navigation.
            div_ [id_ "ai-dock", hxGet_ $ urls.aiDockGet p.id Nothing Nothing, hxTrigger_ "load", hxSwap_ "outerMorph"] ""
          -- Mobile nav toggle (CSS-only sidebar control, only rendered when sidebar exists)
          when (isJust bcfg.currProject)
            $ uiToggle_ [class_ "hidden", id_ "mobile-nav-toggle", [__|on load if window.innerWidth < 768 then set #sidenav-toggle.checked to true|]]
          section_ [class_ "flex h-screen flex-col"] do
            forM_ bcfg.currProject \project -> do
              when (sess.user.isSudo && project.id /= Projects.demoProjectId && not (V.any ((== project.id) . (.id)) sess.persistentSession.projects.getProjects))
                $ div_ [id_ "super-admin-banner", role_ "status", class_ "flex shrink-0 items-center justify-center gap-2 border-b border-strokeWarning-strong bg-fillWarning-weak px-3 py-1 text-xs text-textStrong"] do
                  faSprite_ "shield-check" "regular" "h-3 w-3 shrink-0"
                  span_ $ toHtml $ "You are a super admin in a customer's project · " <> project.title
              when (Projects.isFreeTier project.paymentPlan && Projects.projectProvider project /= Projects.NoBillingProvider)
                $ div_ [id_ "billing-downgrade-banner", role_ "alert", class_ "flex shrink-0 flex-wrap items-center justify-center gap-x-3 gap-y-1 border-b border-strokeWarning-strong bg-fillWarning-weak px-4 py-2 text-xs text-textStrong"] do
                  span_ "Your paid subscription is no longer active. This project has been downgraded to Free."
                  a_ [href_ $ urls.manageBillingGet project.id, class_ "font-medium text-textBrand underline underline-offset-2"] "Review billing or change plan"
                  -- A cancelled Stripe sub can't be revived from the portal; checkout starts a new one and collects what's owed.
                  let stripe = Projects.projectProvider project == Projects.StripeProvider
                  a_ ([href_ $ urls.manageBillingGet project.id, class_ "font-medium text-textBrand underline underline-offset-2"] <> bool [hxGet_ $ urls.projects.manageSubscriptionGet project.id, term "hx-preload" "false"] [] stripe)
                    $ bool "Update payment method" "Reactivate subscription" stripe
            -- Keep fixed fullscreen panels and drawers below the project notices.
            section_ [class_ "relative flex flex-row flex-1 min-h-0 overflow-hidden", style_ "contain: layout"] do
              when (isJust bcfg.currProject)
                $ label_ [term "for" "mobile-nav-toggle", class_ "fixed inset-0 bg-black/50 backdrop-blur-xs z-40 hidden group-has-[#mobile-nav-toggle:checked]/pg:max-md:block cursor-default", Aria.label_ "Close menu"] ""
              foldMap (\project -> sideNav sess project bcfg) bcfg.currProject
              section_ [class_ "h-full overflow-y-hidden grow flex flex-col"] do
                when (sess.persistentSession.user.getUser.email == "hello@monoscope.tech") loginBanner
                -- Empty navbar anchor so OOB morph can remove non-settings navbar
                if bcfg.isSettingsPage || bcfg.hideNavbar
                  then nav_ [id_ "main-navbar", class_ "hidden"] ""
                  else navbar bcfg (foldMap (\p -> menu sess.lang p.id) bcfg.currProject)
                main_ [id_ "main-content", class_ "overflow-y-auto h-full grow"] do
                  whenJust bcfg.currProject (\p -> freeTierUsageBanner (urls.manageBillingGet p.id) bcfg.freeTierStatus)
                  if bcfg.isSettingsPage
                    then maybe child (\p -> settingsWrapper p.id bcfg.pageTitle child) bcfg.currProject
                    else child
                  unless bcfg.pageProvidesLogDetails $ forM_ bcfg.currProject \p -> do
                    LogItem.detailsPanel_ p.id Nothing LogItem.DrawerPanel
                    LogItem.traceOverlay_ p.id.toText LogItem.DrawerPanel Nothing
                div_ [class_ "h-0 shrink"] do
                  Components.drawer_ "global-data-drawer" (isJust bcfg.globalDrawerContent) Nothing bcfg.globalDrawerContent ""
                  -- Picks the dashboard a widget is added (from the explorer) or copied (from a dashboard) to.
                  Components.floatingDialogShell_ "dashboards-modal"
                    $ div_ [class_ "modal-box !w-full !max-w-lg !overflow-visible !rounded-none !border-0 !bg-transparent !p-0 !shadow-none"]
                    $ Components.pickerCard_
                      def
                        { Components.cardClass = "w-full max-w-lg"
                        , Components.placeholder = "Search dashboards\x2026"
                        , Components.inputAttrs = [id_ "dashboards-modal-search", autofocus_]
                        , Components.inputTrailing = do
                            span_ [class_ "badge badge-ghost badge-xs max-w-48 shrink-0 gap-1 truncate text-2xs text-textWeak"] do
                              span_ [id_ "dashboards-modal-title"] "Add to dashboard"
                              span_ [id_ "dashboards-modal-widget-title", class_ "truncate before:me-1 before:content-['\xb7'] empty:hidden"] ""
                            button_ [type_ "button", [__|on click call (closest <dialog/>).close()|], Aria.label_ "Close", class_ "inline-flex size-6 shrink-0 cursor-pointer items-center justify-center rounded-md text-iconNeutral transition-colors hover:bg-fillHover hover:text-textStrong"]
                              $ faSprite_ "xmark" "regular" "h-3.5 w-3.5"
                        , Components.afterList =
                            forM_ bcfg.currProject \p -> details_ [class_ "group/new border-t border-strokeWeak", [__|on toggle if my.open call #dashboards-modal-new-title.focus() end|]] do
                              summary_ [class_ "flex cursor-pointer list-none items-center gap-2 px-3 py-2 text-sm text-textStrong hover:bg-fillHover focus-visible:bg-fillWeak focus-visible:outline-none [&::-webkit-details-marker]:hidden"] do
                                Components.pickerIcon_ "plus"
                                span_ [class_ "flex-1"] "New dashboard with this widget"
                                faSprite_ "chevron-down" "regular" "size-3 text-iconNeutral transition-transform duration-150 group-open/new:rotate-180"
                              form_ [hxPost_ (urls.dashboardsPost p.id), class_ "flex gap-2 px-3 pb-2.5 pt-1"] do
                                input_ [type_ "hidden", name_ "file", value_ ""]
                                input_ [type_ "hidden", id_ "dashboards-modal-widget-id", name_ "copyWidgetId"]
                                input_ [type_ "hidden", id_ "dashboards-modal-source-dashboard-id", name_ "sourceDashboardId"]
                                -- Only set for a widget that lives on no dashboard, whose definition
                                -- exists solely on the client; the picker rows PUT it as the new widget.
                                input_ [type_ "hidden", id_ "dashboards-modal-widget-json", name_ "widgetJson"]
                                input_ [type_ "text", id_ "dashboards-modal-new-title", name_ "title", required_ "", autocomplete_ "off", placeholder_ "Dashboard name", Aria.label_ "New dashboard name", class_ "input input-sm min-w-0 grow max-md:text-base"]
                                button_ [type_ "submit", class_ "btn btn-sm btn-primary shrink-0", term "hx-disable" "this"] "Create"
                        , Components.hints = Components.pickerHints_ "Select" True
                        }
                    $ Components.PickerSlot
                    $ div_
                      [ id_ "dashboards-modal-content"
                      , hxGet_ (foldMap (\p -> urls.dashboardsGetList p.id Nothing (Just "true") Nothing Nothing Nothing Nothing def) bcfg.currProject)
                      , hxTrigger_ "loadDashboards"
                      , hxSelect_ "#dashboard-picker"
                      , hxSwap_ "innerHTML"
                      , -- The source id is spread in only when set: a widget that lives on no
                        -- dashboard would otherwise send `source_dashboard_id=`, which is not
                        -- a UUID, and the whole request 400s.
                        hxVals_ "js:{copy_widget_id: document.getElementById('dashboards-modal-widget-id').value, ...(document.getElementById('dashboards-modal-source-dashboard-id').value ? {source_dashboard_id: document.getElementById('dashboards-modal-source-dashboard-id').value} : {})}"
                      ]
                    $ div_ [class_ "space-y-1 p-2", Aria.label_ "Loading dashboards", role_ "status"]
                    $ replicateM_ 4 (div_ [class_ "skeleton h-9 w-full rounded-lg"] "")

      when isProd $ externalHeadScripts_ bcfg.config
      globalTemplates_
      script_
        [text|
          window.dataLayer = window.dataLayer || [];
          function gtag(){dataLayer.push(arguments);}

          // These two stay inline rather than moving to the bundle with the rest of the page
          // chrome: the theme block below calls getCookie while the document is still
          // parsing, so it can apply the saved theme before first paint. The bundle is a
          // deferred module and does not run until parsing finishes, which would both throw
          // here and flash the wrong theme.
          // NB: string concatenation, not JS template literals. This block is a neat-interpolation
          // quasi-quote, whose own dollar-brace syntax would consume them before GHC saw them.
          function setCookie(cname, cvalue, exdays = 365) {
            const d = new Date();
            d.setTime(d.getTime() + (exdays * 24 * 60 * 60 * 1000));
            document.cookie = cname + "=" + cvalue + ";expires=" + d.toUTCString() + ";path=/";
          }

          function getCookie(cname) {
            const name = cname + "=";
            const ca = decodeURIComponent(document.cookie).split(';');
            for (let i = 0; i < ca.length; i++) {
              const c = ca[i].trim();
              if (c.startsWith(name)) return c.substring(name.length);
            }
            return "";
          }

          function syncThemeToggles(theme) {
            ['dark-mode-toggle', 'dark-mode-toggle-navbar'].forEach(id => {
              const el = document.getElementById(id);
              if (el) el.checked = theme === 'dark';
            });
          }

          function applyTheme(theme) {
            [document.documentElement, document.body].forEach(el => el.setAttribute('data-theme', theme));
            document.getElementById('theme-color-meta').content = theme === 'dark' ? '#111316' : '#fbfcfd';
          }

          // Suppresses transitions across the swap so the theme change doesn't flash.
          function applyThemeSmooth(theme) {
            document.documentElement.classList.add('no-transition');
            applyTheme(theme);
            requestAnimationFrame(() => document.documentElement.classList.remove('no-transition'));
          }

          function toggleDarkMode() {
            const newTheme = document.body.getAttribute('data-theme') === 'dark' ? 'light' : 'dark';
            applyThemeSmooth(newTheme);
            setCookie('theme', newTheme, 365);
            syncThemeToggles(newTheme);
          }

          // Match the server default: keep SSR data-theme unless a cookie explicitly overrides it.
          // OS theme changes must not override the dashboard's theme.
          applyTheme(getCookie('theme') || document.documentElement.getAttribute('data-theme') || 'dark');

          window.addEventListener('DOMContentLoaded', () => syncThemeToggles(document.body.getAttribute('data-theme')));
      |]
      let userM = (.persistentSession.user.getUser) <$> bcfg.sessM
          -- Spliced into inline scripts: a project title holding </script> or a quote ran as
          -- code on every page of the project, for every member and for sudo staff.
          email = scriptJson $ maybe "" (CI.original . (.email)) userM
          name = scriptJson $ maybe "" (\u -> u.firstName <> " " <> u.lastName) userM
          -- undefined, not "", for a signed-out visitor: the SDK skips it rather than naming everyone "".
          userId = maybe "undefined" (scriptJson . (.id.toText)) userM
          pidT = foldMap (.id.toText) bcfg.currProject
          pTitle = scriptJson $ foldMap (.title) bcfg.currProject
          telemetryApiKey = bcfg.config.telemetryApiKey
          telemetryServiceName = bcfg.config.telemetryServiceName
      script_
        [text| window.addEventListener("load", (event) => {
                  if (typeof posthog !== 'undefined' && posthog && posthog.people && posthog.people.set_once) {
                    posthog.people.set_once({email: ${email}, name: ${name}, projectId: "${pidT}", projectTitle: ${pTitle}});
                  }
                  // echarts.connect('default');
                });
      |]
      -- Constructed on DOMContentLoaded, not inline: the SDK <script> above is `defer`, so it
      -- executes after the parser finishes — after this inline script would have run. Calling
      -- the constructor directly threw `Monoscope is not defined` on every page load and no
      -- browser telemetry was ever collected from the dashboard. Deferred scripts are
      -- guaranteed to run before DOMContentLoaded fires, so this is the earliest safe moment.
      when browserMonitoring
        $ let enableReplay = bool "false" "true" bcfg.config.enableSessionReplay
           in script_
                [text|
                  window.addEventListener('DOMContentLoaded', () => {
                    window.monoscope = new Monoscope({
                      apiKey: "${telemetryApiKey}",
                      serviceName: "${telemetryServiceName}",
                      exporterEndpoint: "https://otel.monoscopehq.com/v1/traces",
                      debug: undefined,
                      sessionReplay: ${enableReplay},
                      user: {
                        id: ${userId},
                        email: ${email},
                        name: ${name}
                      }
                    });
                  });
              |]
  where
    -- Focused prompt capture shared by the sidebar's chat and routine launchers.
    -- A conversation is created only after submission, so abandoned drafts never pollute
    -- the thread list. The resulting page uses the same history renderer as issue chat.
    aiComposerShell_ :: Projects.ProjectId -> Html ()
    aiComposerShell_ pid =
      Components.floatingDialog_
        "ai-composer-modal"
        (span_ [class_ "group-has-[#ai-composer-routine:checked]/dialog:hidden"] "New chat" >> span_ [class_ "hidden group-has-[#ai-composer-routine:checked]/dialog:inline"] "New routine")
        ("Start", ["⌘/Ctrl", "↵"])
        [id_ "ai-composer-panel", hxPost_ $ urls.aiThreadsPost pid, hxSwap_ "none", term "hx-disabled-elt" "find button[type='submit']"]
        do
          forM_ bcfg.composerRequestId $ \requestId -> input_ [type_ "hidden", name_ "requestId", value_ requestId.toText]
          Components.segmented_ "m-2 grid w-fit grid-cols-2 rounded-lg bg-fillWeak p-0.5 text-xs" "Conversation type" "mode" "ai-composer-" [("chat", "Chat"), ("routine", "Routine")]
          div_ [class_ "border-b border-base-300 px-3"] do
            textarea_
              [ id_ "ai-composer-input"
              , name_ "query"
              , rows_ "3"
              , maxlength_ "4000"
              , required_ "required"
              , autofocus_
              , data_ "submit-on-mod-enter" ""
              , placeholder_ "Describe what you want Monoscope to investigate…"
              , Aria.label_ "Instructions"
              , class_ "no-focus-ring min-h-24 w-full resize-none bg-transparent py-3 text-base leading-6 text-textStrong outline-none placeholder:text-textWeak sm:text-sm sm:leading-5"
              ]
              ""
          div_ [class_ "hidden group-has-[#ai-composer-routine:checked]/dialog:flex items-center justify-between gap-3 border-b border-base-300 px-4 py-3"] do
            label_ [Lucid.for_ "ai-routine-interval", class_ "text-xs font-medium text-textStrong"] "Run every"
            select_ [id_ "ai-routine-interval", name_ "intervalMinutes", disabled_ "disabled", term "hx-live:disabled" "!q('#ai-composer-routine').checked", class_ "select select-sm h-8 min-h-8 border-strokeWeak bg-bgRaised text-base text-textStrong sm:text-xs"] do
              option_ [value_ "60", class_ "bg-bgRaised text-textStrong"] "Hour"
              option_ [value_ "1440", selected_ "selected", class_ "bg-bgRaised text-textStrong"] "Day"
              option_ [value_ "10080", class_ "bg-bgRaised text-textStrong"] "Week"
          p_ [class_ "hidden group-has-[#ai-composer-routine:checked]/dialog:block px-4 py-3 text-xs text-textWeak"] "New routines act automatically within your current role, including requested project changes, knowledge updates, and publications. You can switch to Observe or pause the routine from its conversation."
        do
          span_ [class_ "group-has-[#ai-composer-routine:checked]/dialog:hidden"] "Start chat"
          span_ [class_ "hidden group-has-[#ai-composer-routine:checked]/dialog:inline"] "Start routine"
          faSprite_ "arrow-right" "regular" "h-3 w-3"

    aiThreadRenameShell_ :: Html ()
    aiThreadRenameShell_ =
      Components.floatingDialog_ "ai-thread-rename-modal" "Rename chat" ("Save", ["↵"]) [id_ "ai-thread-rename-form", hxPost_ "#", hxSwap_ "none"] (Components.dialogField_ "ai-thread-rename-input" "conversationTitle" "Chat title" "Production changes today" [maxlength_ "100", required_ "required"]) "Save"


projectsDropDown :: Projects.Project -> V.Vector Projects.Project -> Html ()
projectsDropDown currProject projects =
  Components.pickerCard_
    def
      { Components.cardClass = "w-full"
      , Components.cardAttrs = [term "data-menu" "true"]
      , Components.placeholder = "Search projects\x2026"
      , Components.hints = Components.pickerHints_ "Open" True
      }
    $ Components.PickerItems "max-h-72" [id_ "projectsContainer"] do
      forM_ (zip [0 :: Int ..] $ V.toList projects) \(idx, project) -> do
        let isActive = currProject.id == project.id
        Components.pickerItem_
          a_
          def
            { Components.extraClass = "project_item"
            , Components.active = idx == 0
            , Components.selected = isActive
            , Components.leading = span_ [class_ "flex size-4 shrink-0 items-center justify-center rounded bg-fillBrand-weak text-2xs font-semibold text-textBrand"] $ toHtml $ T.take 1 project.title
            }
          project.title
          ([href_ $ urls.homeGet project.id, data_ "search" (T.toLower project.title)] <> [term "aria-current" "page" | isActive])
      Components.pickerSeparator_
      let actionLink attrs icon label =
            Components.pickerItem_ a_ def{Components.leading = Components.pickerIcon_ icon} label (data_ "search" (T.toLower label) : attrs)
      actionLink [href_ urls.projects.listGet] "grid" "All projects"
      actionLink [href_ urls.projects.onboardingProject] "plus" "New project"
      when (currProject.paymentPlan `elem` ["UsageBased", "GraduatedPricing"])
        $ actionLink [term "hx-preload" "false", hxGet_ $ urls.projects.manageSubscriptionGet currProject.id] "dollar-sign" "Manage billing"
      Components.pickerEmpty_ "No matching projects"


sideNav :: Projects.Session -> Projects.Project -> BWConfig -> Html ()
sideNav sess project bcfg = aside_ [class_ "group/nav relative z-40 bg-fillWeaker max-md:bg-bgBase text-sm max-md:fixed max-md:z-50 max-md:w-60 max-md:h-full max-md:-translate-x-full max-md:transition-transform group-has-[#mobile-nav-toggle:checked]/pg:max-md:translate-x-0 md:min-w-13 md:w-13 md:shrink-0 group-has-[#sidenav-toggle:checked]/pg:md:w-[var(--sidenav-w,15rem)] h-full md:transition-[width] duration-200 ease-out flex flex-col justify-between", id_ "side-nav-menu"] do
  -- Right edge (desktop): collapsed it expands on click; expanded it drags to resize (resizer.ts), double-click collapses.
  label_ [term "for" "sidenav-toggle", class_ "max-md:hidden group-has-[#sidenav-toggle:checked]/pg:hidden absolute right-0 top-0 bottom-0 w-1 border-r border-strokeWeak cursor-e-resize hover:border-strokeBrand-strong transition-colors z-10", Aria.label_ "Expand sidebar"] ""
  div_
    [ class_ "max-md:hidden hidden group-has-[#sidenav-toggle:checked]/pg:block absolute -right-1 inset-y-0 z-10 w-2 cursor-col-resize touch-none after:absolute after:inset-y-0 after:left-1/2 after:w-px after:-translate-x-1/2 after:bg-strokeWeak after:transition-[background-color,width] after:duration-100 hover:after:w-0.5 hover:after:bg-strokeBrand-strong focus-visible:outline-none focus-visible:after:w-0.5 focus-visible:after:bg-strokeFocus"
    , role_ "separator"
    , tabindex_ "0"
    , Aria.label_ "Resize sidebar"
    , title_ "Drag to resize · double-click to collapse"
    , term "aria-orientation" "vertical"
    , term "aria-valuemin" "200"
    , term "aria-controls" "side-nav-menu"
    , data_ "resize-target" "side-nav-menu"
    , data_ "resize-key" "sidenav_width"
    , data_ "resize-var" "--sidenav-w"
    , data_ "min" "200"
    , data_ "max" "420"
    , [__|on dblclick set #sidenav-toggle.checked to false then trigger change on #sidenav-toggle|]
    ]
    ""
  div_ [class_ "relative z-[1] px-1 group-has-[#sidenav-toggle:checked]/pg:px-2 flex flex-col grow min-h-0 overflow-hidden"] do
    uiToggle_ ([class_ "hidden", id_ "sidenav-toggle", [__|on change call setCookie("isSidebarClosed", `${me.checked}`) then send "toggle-sidebar" to <body/>|]] <> [checked_ | sess.isSidebarClosed])
    -- Project picker + Toggle (context + sidebar control)
    div_ [class_ "pt-2 flex flex-col group-has-[#sidenav-toggle:checked]/pg:flex-row items-center gap-1 group-has-[#sidenav-toggle:checked]/pg:gap-2 group/ctx"] do
      div_ [class_ "block group-has-[#sidenav-toggle:checked]/pg:flex-1 group-has-[#sidenav-toggle:checked]/pg:min-w-0"] do
        button_
          ( [ type_ "button"
            , class_ "flex flex-row w-full text-textStrong hover:bg-fillHover gap-2 items-center rounded-lg cursor-pointer py-1 justify-center group-has-[#sidenav-toggle:checked]/pg:px-2 group-has-[#sidenav-toggle:checked]/pg:bg-fillWeak transition-colors duration-100"
            , Aria.haspopup_ "dialog"
            , Aria.label_ $ "Switch project, current: " <> project.title
            ]
              <> tippyRight_ (project.title <> " — Switch project")
              <> popoverTrigger_ "project-picker-pop"
          )
          do
            span_ [class_ "w-8 h-8 group-has-[#sidenav-toggle:checked]/pg:w-6 group-has-[#sidenav-toggle:checked]/pg:h-6 rounded-lg group-has-[#sidenav-toggle:checked]/pg:rounded-md bg-fillBrand-weak text-textBrand text-sm group-has-[#sidenav-toggle:checked]/pg:text-xs font-semibold flex items-center justify-center shrink-0"] $ toHtml $ T.take 1 project.title
            span_ [class_ "grow hidden group-has-[#sidenav-toggle:checked]/pg:block overflow-x-hidden whitespace-nowrap truncate"] $ toHtml project.title
            span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:flex shrink-0"] $ faSprite_ "angles-up-down" "regular" "w-4 text-textWeak"
        Components.pickerPopover_
          "project-picker-pop"
          "group-has-[#sidenav-toggle:not(:checked)]/pg:dropdown-right group-has-[#sidenav-toggle:not(:checked)]/pg:ml-2 w-72"
          [role_ "dialog", Aria.label_ "Project switcher"]
          $ projectsDropDown project (Projects.getProjects $ Projects.projects sess.persistentSession)
      -- Toggle sidebar (desktop: toggles sidenav-toggle, mobile: closes mobile-nav-toggle)
      label_
        ( [ term "for" "sidenav-toggle"
          , role_ "button"
          , tabindex_ "0"
          , class_ "max-md:hidden size-6 cursor-pointer text-textWeak hover:text-textStrong flex items-center justify-center group-has-[#sidenav-toggle:checked]/pg:text-strokeStrong transition-colors duration-150 focus-visible:outline-2 focus-visible:outline-offset-2"
          , Aria.label_ "Toggle sidebar"
          , Aria.expanded_ (bool "true" "false" sess.isSidebarClosed)
          , Aria.controls_ "side-nav-menu"
          , Components.keyboardActivateAttr_
          , term "hx-live:aria-expanded" "String(!q('#sidenav-toggle').checked)"
          ]
            <> tippyRight_ "Expand sidebar"
        )
        do
          faSprite_ "side-chevron-left-in-box" "regular" "h-3.5 w-3.5 rotate-180 group-has-[#sidenav-toggle:checked]/pg:rotate-0 group-has-[#sidenav-toggle:checked]/pg:h-5 group-has-[#sidenav-toggle:checked]/pg:w-5"
      label_ [term "for" "mobile-nav-toggle", role_ "button", tabindex_ "0", class_ "md:!hidden max-md:flex cursor-pointer text-strokeStrong min-w-6 min-h-6 items-center focus-visible:outline-2 focus-visible:outline-offset-2", Aria.label_ "Close menu", Components.keyboardActivateAttr_] $ faSprite_ "side-chevron-left-in-box" "regular" "h-5 w-5 pointer-events-none"
    -- Search
    let searchScript = [__|on click send paletteToggle to #cmd-palette-global|]
    div_ [class_ "mt-3 pb-2 flex items-center justify-center"] do
      -- Expanded: search input trigger
      button_ [class_ "border border-strokeWeak hidden group-has-[#sidenav-toggle:checked]/pg:flex items-center gap-2 px-2 py-1 flex-1 rounded-md text-textWeak text-sm hover:bg-fillHover hover:text-textStrong transition-colors duration-100 cursor-pointer", searchScript] do
        faSprite_ "sidebar-search" "regular" "w-3.5 h-3.5 shrink-0"
        span_ [class_ "flex-1 text-left"] "Search..."
        kbd_ [class_ "kbd kbd-xs"] "\x2318K"
      -- Collapsed: search icon
      button_ ([class_ "group-has-[#sidenav-toggle:checked]/pg:hidden flex items-center justify-center p-2 rounded-lg hover:bg-fillHover text-textWeak hover:text-textStrong cursor-pointer transition-colors duration-100", searchScript, Aria.label_ "Search"] <> tippyRight_ "Search (\x2318K)") do
        faSprite_ "sidebar-search" "regular" "w-4 h-4"
    let defaultView = bool "menu" "ai" (bcfg.menuItem == Just "AI") :: Text
    Components.segmentedWith_
      [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:grid grid-cols-2 rounded-lg bg-fillWeak p-0.5 text-xs"]
      "Sidebar view"
      "nav-view"
      "nav-view-"
      [ (view, label, [checked_ | view == defaultView] <> [term "hx-live" ("if (!this.dataset.seeded) { this.dataset.seeded = '1'; this.checked = this.value === (sessionStorage.getItem('sidebar-view') || '" <> defaultView <> "') }"), [__|on input call sessionStorage.setItem('sidebar-view', my.value)|]])
      | (view, label) <- [("menu", "Navigate"), ("ai", "Agents")]
      ]
    nav_ [id_ "main-sidenav", class_ "mt-2 min-h-0 overflow-x-hidden overflow-y-auto flex flex-col gap-1 text-textWeak group-has-[#nav-view-ai:checked]/nav:hidden [&_.main-nav-link.active]:bg-fillBrand-weak [&_.main-nav-link.active]:text-textStrong [&_.main-nav-link.active]:font-medium [&_.main-nav-link.active]:border-l-strokeBrand-strong [&_.main-nav-link.active]:border-y-transparent [&_.main-nav-link.active]:border-r-transparent [&_.main-nav-link.active_.nav-icon]:text-textBrand", [__|on click set #mobile-nav-toggle.checked to false end|]] do
      let flyoutLink (label, link) =
            a_ ([href_ link, class_ "flex items-center gap-2 rounded-lg px-2.5 py-1.5 text-sm text-textWeak hover:bg-fillWeak hover:text-textStrong whitespace-nowrap transition-colors duration-75"] <> navTabAttrs) label
          searchableFlyoutBody kind listId placeholder footerLabel footerHref beforeList initialRows = do
            div_ [class_ "flex items-center gap-2 border-b border-strokeWeak px-2.5"] do
              faSprite_ "sidebar-search" "regular" "size-3.5 shrink-0 text-textWeak"
              input_
                [ type_ "search"
                , name_ "q"
                , data_ "picker-input" ""
                , autocomplete_ "off"
                , placeholder_ placeholder
                , Aria.label_ (T.dropWhileEnd (== '…') placeholder)
                , class_ "no-focus-ring min-w-0 flex-1 bg-transparent py-2 text-xs text-textStrong outline-none placeholder:text-textWeak"
                , hxGet_ $ urls.navSearchGet project.id (Just kind) Nothing
                , hxTrigger_ "input changed delay:150ms, search"
                , hxTarget_ $ "#" <> listId
                , hxSwap_ "innerHTML"
                , term "hx-preload" "false"
                , [__|on keydown[key is 'Escape'] if my value set my value to '' then send input to me else call me.blur() end|]
                ]
            beforeList
            div_ [id_ listId, role_ "listbox", Aria.label_ footerLabel, class_ "max-h-72 overflow-y-auto overscroll-contain p-1 flex flex-col gap-0.5"] initialRows
            div_ [class_ "border-t border-strokeWeak p-1"]
              $ flyoutLink (faSprite_ "grid" "regular" "size-3 shrink-0 text-iconNeutral" >> span_ (toHtml footerLabel), footerHref)
          renderNavItem mTitle mUrl fIcon = do
            -- Page handlers name the section in English; labels may be translated.
            let sectionTitle = fromMaybe mTitle $ lookup mUrl [(url, title) | (title, url, _) <- menu I18n.En project.id]
                isActive = fromMaybe pageTitle menuItem == sectionTitle
                -- A dashboard filed under a product keeps Dashboards lit, quieter, beside it.
                activeCls
                  | isActive = " active"
                  | bcfg.prePageTitle == Just sectionTitle = " bg-fillWeak text-textStrong font-medium active-parent"
                  | otherwise = ""
                isDashboards = sectionTitle == "Dashboards"
                isIssues = sectionTitle == "Issues"
                isSearchable = isDashboards || isIssues
                standardItems = navFlyoutItems project.id sectionTitle
                -- These products' own "Dashboard" link already opens the built-in one.
                tagged = [d | d <- bcfg.navDashboards, dashboardSection (V.toList d.tags) == Just sectionTitle, d.baseTemplate `notElem` map Just ["rum.yaml", "product-analytics.yaml"]]
                hasFlyout = if isDashboards then not (null bcfg.navDashboards) else isIssues || not (null standardItems)
            ( if hasFlyout
                then
                  div_
                    [ class_ "relative group/flyout"
                    , [__|on mouseenter
                        if document.activeElement and document.activeElement.closest('.nav-flyout') and not my.contains(document.activeElement) call document.activeElement.blur() end
                        set flyout to my.querySelector('.nav-flyout')
                        set sidebarBounds to my.closest('aside').getBoundingClientRect()
                        set workspaceBounds to my.closest('aside').parentElement.getBoundingClientRect()
                        set flyoutLeft to Math.max(workspaceBounds.left + 8, Math.min(sidebarBounds.right + 4, workspaceBounds.right - flyout.offsetWidth - 8)) - workspaceBounds.left
                        set flyoutTop to Math.max(workspaceBounds.top + 8, Math.min(my.getBoundingClientRect().top, workspaceBounds.bottom - flyout.offsetHeight - 8)) - workspaceBounds.top
                        set flyout.style.left to `${flyoutLeft}px`
                        set flyout.style.top to `${flyoutTop}px`
                        set flyout.dataset.placed to ''
                      end|]
                    ]
                else id
              )
              do
                a_
                  ( -- The visible label is display:none while the rail is collapsed, which
                    -- takes it out of the accessibility tree too — without this the whole
                    -- sidenav is a column of unnamed links. Same string, so it never
                    -- disagrees with the label shown when expanded.
                    [ href_ mUrl
                    , Aria.label_ mTitle
                    , class_ $ "main-nav-link relative group-has-[#sidenav-toggle:checked]/pg:px-4 gap-3 py-2 flex no-wrap shrink-0 justify-center group-has-[#sidenav-toggle:checked]/pg:justify-start items-center rounded-lg overflow-x-hidden overflow-y-hidden hover:bg-fillWeak hover:text-textStrong transition-colors duration-100" <> activeCls
                    ]
                      <> [term "aria-current" "page" | isActive]
                      <> (if hasFlyout then [] else tippyRight_ mTitle)
                      <> navTabAttrs
                  )
                  do
                    faSprite_ fIcon "regular" "nav-icon w-4 h-4 shrink-0"
                    span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block whitespace-nowrap truncate"] $ toHtml mTitle
                    when hasFlyout $ span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block ml-auto text-textWeak"] $ faSprite_ "chevron-right" "regular" "w-3 h-3"
                -- Shown only once placed: a morph after clicking a link resets the inline position while the
                -- pointer is still over the item, which used to flash the flyout at the viewport's corner. Only a
                -- placed flyout transitions, or losing its place would fade it out from that corner.
                when hasFlyout
                  $ div_
                    ( [class_ $ "nav-flyout max-md:hidden invisible opacity-0 group-hover/flyout:data-placed:visible group-hover/flyout:data-placed:opacity-100 [&:focus-within]:data-placed:visible [&:focus-within]:data-placed:opacity-100 max-h-[70vh] flex flex-col fixed top-0 left-0 z-50 bg-bgOverlay border border-strokeWeak rounded-xl shadow-lg data-placed:transition-[opacity,visibility] data-placed:duration-100 before:content-[''] before:absolute before:-left-2 before:inset-y-0 before:w-2 " <> bool "min-w-48" "picker-card w-68" isSearchable]
                        <> [Components.listboxNavAttr_ | isSearchable]
                    )
                  $ if
                    | isDashboards ->
                        searchableFlyoutBody "dashboards" "nav-dashboards-list" "Filter dashboards\x2026" "All dashboards" (dashboardsUrl project.id) mempty (navDashboardRows_ project.id bcfg.navDashboards)
                    | isIssues ->
                        searchableFlyoutBody
                          "issues"
                          "nav-issues-list"
                          "Filter issues\x2026"
                          "All issues"
                          (issuesUrl project.id Nothing)
                          ( div_ [class_ "flex items-center gap-1 border-b border-strokeWeak px-1.5 py-1"]
                              $ forM_ ["Inbox", "Acknowledged", "Archived"] \tab ->
                                a_ ([href_ $ issuesUrl project.id (Just tab), class_ "flex-1 rounded-md px-1.5 py-1 text-center text-2xs font-medium text-textWeak hover:bg-fillWeak hover:text-textStrong transition-colors"] <> navTabAttrs) $ toHtml tab
                          )
                          (navIssueRows_ project.id bcfg.navIssues)
                    | otherwise -> do
                        div_ [class_ "px-3 pt-2 pb-1 text-2xs font-medium text-textWeak"] $ toHtml mTitle
                        div_ [class_ "overflow-y-auto overscroll-contain p-1 pt-0.5 flex flex-col gap-0.5"] do
                          mapM_ (flyoutLink . first toHtml) standardItems
                          unless (null tagged) do
                            div_ [class_ "px-2 pt-2 pb-1 text-2xs font-medium text-textWeak"] $ toHtml $ I18n.t sess.lang "nav.dashboards"
                            forM_ tagged \d -> do
                              let title = Dashboards.dashTitle d.title
                              flyoutLink (navDashboardIcon_ d >> span_ [class_ "max-w-64 truncate", title_ title] (toHtml title), navDashboardUrl project.id d)
      let (primary, secondary) = splitAt 5 $ menu sess.lang project.id
      mapM_ (uncurry3 renderNavItem) primary
      div_ [class_ "border-t border-strokeWeak/50 my-1.5 mx-2"] ""
      mapM_ (uncurry3 renderNavItem) secondary
      whenJust bcfg.activationProgressM $ onboardingChecklist_ project
      div_ [class_ "border-t border-strokeWeak my-2"] ""
      renderNavItem "Settings" (urls.projects.settingsGet project.id) "gear"
      a_
        ( [ href_ "https://monoscopehq.com/docs/"
          , target_ "blank"
          , Aria.label_ "Docs"
          , class_ "main-nav-link relative group-has-[#sidenav-toggle:checked]/pg:px-4 gap-3 py-2 flex no-wrap shrink-0 justify-center group-has-[#sidenav-toggle:checked]/pg:justify-start items-center rounded-lg overflow-x-hidden overflow-y-hidden hover:bg-fillWeak hover:text-textStrong transition-colors duration-100"
          ]
            <> tippyRight_ "Docs"
        )
        do
          faSprite_ "circle-question" "regular" "nav-icon w-4 h-4 shrink-0"
          span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:flex items-center gap-1.5 whitespace-nowrap truncate"] do
            "Docs"
            faSprite_ "arrow-up-right" "regular" "w-3 h-3 text-textWeak"
    nav_ [id_ "ai-conversation-nav", Aria.label_ "AI conversations", class_ "hidden group-has-[#nav-view-ai:checked]/nav:flex mt-1.5 min-h-0 overflow-y-auto flex-col gap-px text-textWeak"] do
      let newAIAction active icon label action = button_
            ([type_ "button", Aria.label_ label, class_ $ "w-full group-has-[#sidenav-toggle:checked]/pg:px-2.5 gap-2 py-1.5 flex items-center justify-center group-has-[#sidenav-toggle:checked]/pg:justify-start rounded-md text-sm font-medium focus-visible:outline-2 focus-visible:outline-offset-2 active:scale-[0.96] transition-[color,background-color,scale] duration-100 cursor-pointer" <> bool " text-textStrong hover:bg-fillWeak" " text-textBrand hover:bg-fillBrand-weak" active, action] <> tippyRight_ label)
            do
              faSprite_ icon "regular" $ bool "w-3 h-3 shrink-0" "w-3.5 h-3.5 shrink-0" active
              span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block"] $ toHtml label
      div_ [class_ "flex flex-col gap-px group-has-[#sidenav-toggle:checked]/pg:px-1"] do
        newAIAction True "plus" "New chat" (openAiComposerAttr_ ComposerChat)
        newAIAction False "clock-rotate-left" "New routine" (openAiComposerAttr_ ComposerRoutine)
      div_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block border-t border-strokeWeak/40 my-1 mx-2"] ""
      when (length bcfg.conversations > 15) $ div_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block px-1 pb-1"] do
        div_ [class_ "relative"] do
          span_ [class_ "pointer-events-none absolute inset-y-0 start-2 flex items-center text-textWeak"] $ faSprite_ "sidebar-search" "regular" "h-3 w-3"
          input_
            [ type_ "search"
            , Aria.label_ "Filter recent conversations"
            , placeholder_ "Filter recent…"
            , class_ "h-7 w-full rounded-md border border-strokeWeak bg-bgBase ps-7 pe-2 text-xs placeholder:text-textWeak focus:border-strokeFocus focus:outline-none"
            , Components.filterInputAttr_ "#ai-conversation-nav .ai-thread-item"
            ]
        p_ [class_ "hidden px-2 py-2 text-xs text-textWeak", term "hx-live:.hidden" "q('.ai-thread-item:not(.hidden) in #ai-conversation-nav').count > 0"] "No matching conversations"
      let routines = filter (isJust . (.routineKind)) bcfg.conversations
          chats = filter Issues.isPersonConversation bcfg.conversations
          conversationHref c = urls.aiThreadGet project.id c.conversationId Nothing
          scheduleLabel c
            | isJust c.routineRunningSince = "Running now"
            | not c.routineActive = "Paused"
            | otherwise = maybe (foldMap Issues.routineKindLabel c.routineKind) (\t -> "Next " <> toText (formatTime defaultTimeLocale "%-d %b, %H:%M UTC" t)) c.routineNextRunAt
          relativeTime t =
            let seconds = max 0 $ floor (diffUTCTime bcfg.shellNow t) :: Int
             in if
                  | seconds < 60 -> "now"
                  | seconds < 3600 -> show (seconds `div` 60) <> "m"
                  | seconds < 86400 -> show (seconds `div` 3600) <> "h"
                  | seconds < 604800 -> show (seconds `div` 86400) <> "d"
                  | otherwise -> toText $ formatTime defaultTimeLocale "%-d %b" t
          sectionLink :: Text -> Text -> Int -> Html ()
          sectionLink href label count = a_ [href_ href, class_ "hidden group-has-[#sidenav-toggle:checked]/pg:flex items-center justify-between rounded-md px-2 py-1.5 text-2xs font-medium text-textWeak hover:bg-fillWeak hover:text-textStrong focus-visible:outline-2 focus-visible:outline-offset-1 transition-colors"] do
            span_ [] $ toHtml label
            span_ [class_ "text-2xs tabular-nums text-textDisabled"] $ toHtml $ fmtInt count
          timeGroupLabel label = div_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block px-2 pb-0.5 pt-1 text-2xs font-medium text-textDisabled"] $ toHtml label
          threadLink c =
            let isActive = bcfg.activeConversationId == Just c.conversationId
                href = conversationHref c
                actionsId = "ai-thread-actions-" <> c.conversationId.toText
             in div_ [data_ "filter" c.title, class_ $ "ai-thread-item group/thread relative flex min-w-0 items-center rounded-md text-textWeak/80 hover:bg-fillWeak/70 hover:text-textStrong transition-[color,background-color] duration-100" <> bool "" " text-textStrong font-medium" isActive] do
                  a_ ([href_ href, Aria.label_ c.title, class_ "flex min-w-0 flex-1 items-center justify-center py-1 group-has-[#sidenav-toggle:checked]/pg:justify-start group-has-[#sidenav-toggle:checked]/pg:ps-2 group-has-[#sidenav-toggle:checked]/pg:pe-1 focus-visible:outline-2 focus-visible:outline-offset-2"] <> [term "aria-current" "page" | isActive] <> tippyRight_ c.title) do
                    faSprite_ "comment" "regular" "group-has-[#sidenav-toggle:checked]/pg:hidden w-3.5 h-3.5 shrink-0"
                    span_ [class_ $ "hidden group-has-[#sidenav-toggle:checked]/pg:block me-2 h-1 w-1 shrink-0 rounded-full " <> bool "bg-transparent" "bg-fillBrand-strong" isActive, Aria.hidden_ "true"] ""
                    span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block min-w-0 flex-1 truncate leading-5"] $ toHtml c.title
                  span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block shrink-0 pe-2 text-2xs tabular-nums text-textDisabled group-hover/thread:opacity-0 group-focus-within/thread:opacity-0 transition-opacity duration-100", title_ $ toText $ formatTime defaultTimeLocale "%e %b %Y, %H:%M UTC" c.updatedAt] $ toHtml $ relativeTime c.updatedAt
                  Components.actionMenu_
                    actionsId
                    True
                    [ Aria.label_ $ "Actions for " <> c.title
                    , class_ "absolute end-0.5 hidden h-6 w-6 items-center justify-center rounded text-textWeak opacity-0 hover:bg-fillHover hover:text-textStrong group-has-[#sidenav-toggle:checked]/pg:flex group-hover/thread:opacity-100 group-focus-within/thread:opacity-100 focus-visible:opacity-100 focus-visible:outline-2 focus-visible:outline-offset-1 transition-[color,background-color,opacity] duration-100"
                    ]
                    (faSprite_ "ellipsis" "regular" "h-3.5 w-3.5")
                    [class_ "menu-sm w-44 rounded-lg p-1"]
                    do
                      li_ [] $ a_ [href_ href] "Open chat"
                      li_ []
                        $ button_
                          [ type_ "button"
                          , data_ "thread-title" c.title
                          , data_ "title-url" $ urls.aiThreadTitlePost project.id c.conversationId
                          , [__|on click
                            set #ai-thread-rename-input.value to my.dataset.threadTitle
                            set the @hx-post of #ai-thread-rename-form to my.dataset.titleUrl
                            call #ai-thread-rename-modal.showModal()|]
                          ]
                          "Rename"
                      when (c.conversationType == Issues.CTWeb && isNothing c.routineKind) $ li_ [] $ form_ [class_ "w-full", hxPost_ $ urls.aiRoutinePost project.id c.conversationId, hxSwap_ "none", hxConfirm_ "Turn this chat into a daily routine?"] do
                        input_ [type_ "hidden", name_ "intervalMinutes", value_ "1440"]
                        button_ [type_ "submit", class_ "w-full text-start"] "Make daily routine"
                      li_ [] $ button_ [type_ "button", class_ "text-textError", hxDelete_ $ urls.aiThreadDelete project.id c.conversationId, hxSwap_ "none", hxConfirm_ "Delete this chat and its message history? This cannot be undone."] "Delete chat"
          activeType = (.conversationType) <$> find ((== bcfg.activeConversationId) . Just . (.conversationId)) bcfg.conversations
          routineCard c = do
            -- A PR thread is listed under its routine, so the routine marks where you are.
            let isActive = bcfg.activeConversationId == Just c.conversationId || (activeType == Just Issues.CTPullRequest && c.routineKind == Just Issues.SchedulePullRequest)
                cadenceLabel = foldMap Issues.routineKindLabel c.routineKind
                statusLabel = scheduleLabel c
                stateLabel
                  | isJust c.routineRunningSince = "Running"
                  | c.routineActive = "Active"
                  | otherwise = "Paused"
                nextRunLabel =
                  c.routineNextRunAt <&> \t ->
                    if utctDay t == utctDay bcfg.shellNow
                      then toText $ formatTime defaultTimeLocale "%H:%M" t
                      else toText $ formatTime defaultTimeLocale "%-d %b" t
                href = conversationHref c
            a_
              ( [ href_ href
                , Aria.label_ $ c.title <> ", " <> cadenceLabel
                , data_ "thread-title" c.title
                , class_ "ai-thread-item group-has-[#sidenav-toggle:checked]/pg:hidden flex items-center justify-center rounded-md py-1.5 text-textBrand hover:bg-fillBrand-weak focus-visible:outline-2 focus-visible:outline-offset-2 transition-colors duration-100"
                ]
                  <> tippyRight_ (c.title <> " — " <> cadenceLabel)
              )
              $ faSprite_ "clock" "regular" "h-3.5 w-3.5"
            a_
              ( [ href_ href
                , data_ "thread-title" c.title
                , Aria.label_ $ c.title <> ", " <> stateLabel <> ", " <> cadenceLabel
                , class_ $ "ai-thread-item hidden min-w-0 items-center rounded-md px-2 py-1.5 hover:bg-fillWeak focus-visible:outline-2 focus-visible:outline-offset-2 group-has-[#sidenav-toggle:checked]/pg:flex " <> bool "" "bg-fillWeak" isActive
                ]
                  <> [term "aria-current" "page" | isActive]
              )
              do
                span_ [class_ "min-w-0 flex-1"] do
                  span_ [class_ "block truncate font-medium text-textStrong"] $ toHtml c.title
                  span_ [class_ "flex min-w-0 items-center gap-1 text-2xs font-normal leading-4 text-textWeak"] do
                    span_
                      [ class_
                          $ "h-1.5 w-1.5 shrink-0 rounded-full "
                          <> if
                            | isJust c.routineRunningSince -> "bg-fillBrand-strong"
                            | c.routineActive -> "bg-fillSuccess-strong"
                            | otherwise -> "bg-fillWeak border border-strokeWeak"
                      , Aria.hidden_ "true"
                      ]
                      ""
                    span_ [] $ toHtml stateLabel
                    span_ [Aria.hidden_ "true"] "·"
                    span_ [class_ "truncate"] $ toHtml cadenceLabel
                    whenJust nextRunLabel $ span_ [class_ "ms-auto shrink-0 tabular-nums text-textDisabled", title_ statusLabel] . toHtml
      sectionLink (urls.aiRoutinesGet project.id) "Routines" (length routines)
      unless (null routines) $ div_ [class_ "flex flex-col gap-px px-0.5 group-has-[#sidenav-toggle:not(:checked)]/pg:px-0"] $ mapM_ routineCard routines
      sectionLink (urls.aiThreadsGet project.id) "Conversations" (length chats)
      unless (null chats) do
        let ageInDays c = diffDays (utctDay bcfg.shellNow) (utctDay c.updatedAt)
            -- On every page, a menu each: hundreds of chats made pages 3 MB heavier. The open one stays, however old.
            (recent, earlier) = splitAt 30 chats
            (today, beforeToday) = partition ((<= 0) . ageInDays) $ recent <> filter ((== bcfg.activeConversationId) . Just . (.conversationId)) earlier
            (thisWeek, older) = partition ((<= 7) . ageInDays) beforeToday
            renderTimeGroup label threads = unless (null threads) do
              timeGroupLabel label
              mapM_ threadLink threads
        renderTimeGroup "Today" today
        renderTimeGroup "This week" thisWeek
        renderTimeGroup "Older" older
        unless (null earlier) $ a_ [href_ $ urls.aiThreadsGet project.id, class_ "hidden group-has-[#sidenav-toggle:checked]/pg:block rounded-md px-2 py-1.5 text-xs text-textBrand hover:bg-fillWeak focus-visible:outline-2 focus-visible:outline-offset-1"] "All conversations"

  div_ [class_ "relative z-[1] py-2.5 px-2 group-has-[#sidenav-toggle:checked]/pg:px-3 border-t border-strokeWeak flex flex-col gap-1"] do
    let currUser = sess.persistentSession.user.getUser
        userIdentifier = bool (CI.original currUser.email) (currUser.firstName <> " " <> currUser.lastName) (currUser.firstName /= "" || currUser.lastName /= "")
    label_ [class_ "flex group-has-[#sidenav-toggle:not(:checked)]/pg:hidden cursor-pointer gap-2 items-center px-2 py-2 rounded-lg hover:bg-fillWeak transition-colors duration-100", Aria.label_ "Toggle dark mode"] do
      faSprite_ "sun-bright" "regular" "h-4 w-4 shrink-0 text-textWeak"
      uiToggle_ [class_ "toggle toggle-sm theme-controller", id_ "dark-mode-toggle", Aria.label_ "Use dark appearance", onclick_ "toggleDarkMode()"]
      faSprite_ "moon-stars" "regular" "h-4 w-4 shrink-0 text-textWeak"
    button_ ([type_ "button", class_ "group-has-[#sidenav-toggle:checked]/pg:hidden flex justify-center items-center py-2 rounded-lg hover:bg-fillWeak cursor-pointer transition-colors duration-100", Aria.label_ "Toggle dark mode", onclick_ "toggleDarkMode()"] <> tippyRight_ "Toggle dark mode") do
      span_ [class_ "dark:hidden"] $ faSprite_ "sun-bright" "regular" "h-4 w-4 text-textWeak"
      span_ [class_ "hidden dark:inline-flex"] $ faSprite_ "moon-stars" "regular" "h-4 w-4 text-textWeak"
    -- User avatar popover
    div_ [class_ "block group/user"] do
      button_
        ( [ type_ "button"
          , class_ "flex items-center gap-2 py-2 px-1 rounded-lg hover:bg-fillWeak cursor-pointer w-full justify-center group-has-[#sidenav-toggle:checked]/pg:justify-start"
          , Aria.haspopup_ "true"
          , Aria.label_ $ userIdentifier <> ", user menu"
          ]
            <> popoverTrigger_ "user-menu-pop"
        )
        do
          span_ ([class_ "relative flex h-8 w-8 shrink-0 items-center justify-center rounded-full bg-fillPress text-xs font-medium text-textStrong outline outline-1 outline-black/10 dark:outline-white/10"] <> tippyRight_ userIdentifier) do
            span_ [data_ "avatar-initials" "", Aria.hidden_ "true"] $ toHtml $ T.toUpper $ T.take 2 $ foldMap (T.take 1) $ words userIdentifier
            img_ [class_ "absolute inset-0 h-8 w-8 rounded-full", src_ $ "/api/avatar/" <> currUser.id.toText, alt_ userIdentifier, loading_ "lazy", term "decoding" "async", width_ "32", height_ "32"]
          span_ [class_ "hidden group-has-[#sidenav-toggle:checked]/pg:flex items-center gap-1 overflow-hidden flex-1"] do
            span_ [class_ "truncate text-sm"] $ toHtml userIdentifier
            faSprite_ "chevron-down" "regular" "w-3 h-3 text-textWeak shrink-0 ml-auto transition-transform duration-150 rotate-180 group-focus-within/user:rotate-0"
      ul_ ([class_ "dropdown dropdown-top menu menu-md bg-bgRaised rounded-box shadow-lg border border-strokeWeak w-56 mb-2", role_ "menu"] <> popoverPanel_ "user-menu-pop") do
        div_ [class_ "px-3 py-2 text-sm"] do
          div_ [class_ "font-medium text-textStrong truncate"] $ toHtml userIdentifier
          div_ [class_ "text-textWeak text-xs truncate"] $ toHtml $ CI.original currUser.email
        div_ [class_ "divider my-0"] ""
        li_ [class_ "menu-title px-3 pt-2"] $ toHtml $ I18n.t sess.lang "nav.language"
        -- onclick rewrites the redirect to the current path so the user stays put instead of bouncing to /.
        let langLink code lang labelKey =
              li_ [] $ a_
                [ href_ $ "/set_language/" <> code <> "?redirect_to=/"
                , class_ "flex items-center justify-between"
                , onclick_ $ "this.href='/set_language/" <> code <> "?redirect_to='+encodeURIComponent(location.pathname+location.search);return true;"
                ]
                do
                  toHtml $ I18n.t sess.lang labelKey
                  when (sess.lang == lang) $ faSprite_ "check" "regular" "w-3 h-3"
        langLink "en" I18n.En "nav.language.english"
        langLink "es" I18n.Es "nav.language.spanish"
        div_ [class_ "divider my-0"] ""
        li_ [] $ a_ [href_ "/device", class_ "flex items-center gap-2"] do
          faSprite_ "link" "regular" "w-4 h-4"
          toHtml $ I18n.t sess.lang "nav.linked_assistants"
        li_ [] $ Components.signOutButton_ [class_ "flex items-center gap-2 text-textError"] do
          faSprite_ "arrow-right-from-bracket" "regular" "w-4 h-4"
          toHtml $ I18n.t sess.lang "nav.logout"
  where
    pageTitle = fromMaybe bcfg.pageTitle bcfg.prePageTitle
    menuItem = if bcfg.isSettingsPage then Just "Settings" else bcfg.menuItem


navbar :: BWConfig -> [(Text, Text, Text)] -> Html ()
navbar bcfg menuL =
  nav_ [id_ "main-navbar", class_ "grid w-full grid-cols-[minmax(0,1fr)_auto] items-center border-b border-strokeWeak px-4 py-1 max-md:px-2 max-md:py-1"] do
    -- The bar has two intentional anchors: orientation and sibling navigation lead;
    -- scope and time trail. The flexible first column owns all compression so the
    -- operational context never wanders into the middle of a wide viewport.
    div_ [class_ "flex min-w-0 items-center gap-0 overflow-hidden"] do
      div_ [class_ "flex min-w-0 shrink items-center gap-1 overflow-hidden text-textStrong"] do
        when (isJust bcfg.currProject) do
          label_ [term "for" "mobile-nav-toggle", role_ "button", tabindex_ "0", class_ "md:!hidden max-md:flex group-has-[#mobile-nav-toggle:checked]/pg:max-md:!hidden cursor-pointer text-strokeStrong p-2 -m-2 items-center justify-center focus-visible:outline-2 focus-visible:outline-offset-2", Aria.label_ "Open menu", Components.keyboardActivateAttr_] $ faSprite_ "side-chevron-left-in-box" "regular" "h-5 w-5 rotate-180 pointer-events-none"
          div_ [class_ "md:!hidden max-md:block group-has-[#mobile-nav-toggle:checked]/pg:max-md:!hidden w-px h-5 bg-strokeWeak ms-2"] ""
        whenJust bcfg.prePageTitle \pt -> whenJust (find ((== pt) . fst3) menuL) \(_, url, icon) -> do
          a_ ([class_ "max-md:hidden p-1 hover:bg-fillWeak inline-flex items-center justify-center gap-1 rounded-md text-sm", href_ url] <> navTabAttrs) do
            faSprite_ icon "regular" "w-4 h-4 text-strokeStrong"
            toHtml pt
          faSprite_ "chevron-right" "regular" "w-3 h-3 max-md:hidden"
        h1_ [class_ "flex min-w-0 items-center text-textStrong"] do
          -- On phones the active nav tab names the page, so the title gives the row to the tabs.
          let cap = bool "" " max-md:hidden" (isJust bcfg.navTabs)
              targetPageM = bcfg.pageTitleUrl <|> ((\p link -> link p.id) <$> bcfg.currProject <*> (Components.getTargetPage bcfg.pageTitle <* bcfg.pageTitleSuffix))
          case bcfg.pageTitleSwitcherUrl of
            Just switcherUrl -> do
              button_
                ( [ type_ "button"
                  , class_ "inline-flex min-w-0 items-center gap-1.5 rounded-md p-1 py-2 text-xl font-semibold leading-none text-textStrong cursor-pointer hover:bg-fillWeak focus-visible:outline-2 focus-visible:outline-offset-2 max-md:text-sm"
                  , Aria.haspopup_ "dialog"
                  , Aria.label_ $ "Switch from " <> bcfg.pageTitle
                  , title_ bcfg.pageTitle
                  ]
                    <> popoverTrigger_ "page-title-switcher"
                )
                do
                  span_ [id_ "pageTitleText", class_ $ "max-w-[40ch] truncate" <> cap] $ toHtml bcfg.pageTitle
                  faSprite_ "chevron-down" "regular" "size-3.5 shrink-0 text-iconNeutral"
              Components.pickerPopover_
                "page-title-switcher"
                "mt-1 w-80"
                [ role_ "dialog"
                , Aria.label_ (fromMaybe "Page" bcfg.prePageTitle <> " switcher")
                , hxGet_ switcherUrl
                , hxTrigger_ "toggle once"
                , hxSwap_ "innerHTML"
                ]
                $ div_ [class_ "flex justify-center rounded-xl border border-strokeWeak bg-bgOverlay py-8 shadow-2xl"]
                $ loadingIndicatorWith_ LdSM LdDots ""
            Nothing -> case targetPageM of
              Just targetPage -> a_ ([class_ $ "max-w-[40ch] truncate rounded-md p-1 py-2 text-xl font-semibold leading-none text-textStrong hover:bg-fillWeak max-md:text-sm" <> cap, href_ targetPage, id_ "pageTitleText", title_ bcfg.pageTitle] <> navTabAttrs) $ toHtml bcfg.pageTitle
              Nothing -> case bcfg.pageTitleModalId of
                Just modalId -> Components.dialogTrigger_ modalId [class_ $ "max-w-[40ch] truncate rounded-md p-1 py-2 text-xl font-semibold leading-none text-textStrong cursor-pointer hover:bg-fillWeak focus-visible:outline-2 focus-visible:outline-offset-2 max-md:text-sm" <> cap, id_ "pageTitleText", title_ bcfg.pageTitle, Aria.label_ $ "Rename " <> bcfg.pageTitle] $ toHtml bcfg.pageTitle
                Nothing -> span_ [class_ $ "max-w-[40ch] truncate p-1 py-2 text-xl font-semibold leading-none text-textStrong max-md:text-sm" <> cap, id_ "pageTitleText", title_ bcfg.pageTitle] $ toHtml bcfg.pageTitle
          -- Show tab/suffix in breadcrumbs if present (with ID for htmx out-of-band updates)
          span_ [id_ "pageTitleSuffix", class_ "max-md:hidden flex items-center gap-1"] $ whenJust bcfg.pageTitleSuffix \suffix -> do
            faSprite_ "chevron-right" "regular" "w-3 h-3"
            case bcfg.pageTitleSuffixModalId of
              Just modalId -> Components.dialogTrigger_ modalId [class_ "font-medium text-xl p-1 leading-none text-textWeak cursor-pointer hover:bg-fillWeak rounded-md focus-visible:outline-2 focus-visible:outline-offset-2", id_ "pageTitleSuffixText", Aria.label_ $ "Rename " <> suffix] $ toHtml suffix
              Nothing -> span_ [class_ "font-medium text-xl p-1 leading-none text-textWeak", id_ "pageTitleSuffixText"] $ toHtml suffix
        whenJust bcfg.docsLink \link -> a_ ([class_ "-ms-0.5 max-md:hidden inline-flex h-8 w-8 shrink-0 items-center justify-center rounded-md text-iconBrand hover:bg-fillWeak focus-visible:outline-2 focus-visible:outline-offset-2", href_ link, term "hx-preload" "false", target_ "_blank", rel_ "noopener", Aria.label_ "Open documentation for this page"] <> tippyRight_ "Open documentation for this page") $ faSprite_ "circle-question" "regular" "w-4 h-4"
      when (isJust bcfg.navTabs) headerDivider_
      whenJust bcfg.navTabs $ div_ [class_ "min-w-0 max-w-full overflow-x-auto [scrollbar-width:none] [&::-webkit-scrollbar]:hidden data-[overflowing=true]:[mask-image:linear-gradient(to_right,transparent,black_1rem,black_calc(100%-1rem),transparent)]", data_ "nav-tab-strip" ""]
    div_ [class_ $ "ms-auto flex shrink-0 items-center justify-end gap-0 text-sm" <> bool " max-md:hidden" "" (isJust bcfg.pageActions)] do
      let hasScope = not (V.null bcfg.envOptions && V.null bcfg.serviceOptions)
      when hasScope $ div_ [class_ "flex items-center gap-2", data_ "header-scope" "", role_ "group", Aria.label_ "Global telemetry scope"] do
        scopePicker_ EnvScope (bcfg.sessM >>= (.environment)) bcfg.envOptions
        scopePicker_ ServiceScope (bcfg.sessM >>= (.service)) bcfg.serviceOptions
      when (hasScope && isJust bcfg.pageActions) headerDivider_
      whenJust bcfg.pageActions $ div_ [class_ "flex items-center", data_ "header-actions" ""]
    script_
      [text|
      (() => {
        const navbar = document.currentScript?.closest('#main-navbar');
        const strip = navbar?.querySelector('[data-nav-tab-strip]');
        if (!strip) return;
        const sync = () => {
          strip.dataset.overflowing = String(strip.scrollWidth > strip.clientWidth + 1);
        };
        requestAnimationFrame(() => {
          strip.querySelector('[aria-current="page"]')?.scrollIntoView({block: 'nearest', inline: 'nearest'});
          sync();
        });
        if (window.ResizeObserver) new ResizeObserver(sync).observe(strip);
      })();
    |]
  where
    -- A single divider treatment keeps the title/tabs and scope/actions boundaries
    -- optically consistent. Spacing belongs to the divider so either neighbour can
    -- disappear without leaving a stray gap behind.
    headerDivider_ = div_ [class_ "mx-4 hidden h-4 w-px shrink-0 bg-strokeWeak opacity-70 md:block", Aria.hidden_ "true"] ""


data Scope = EnvScope | ServiceScope


-- | App-wide environment/service selector, in the shape Datadog puts in its top bar: pick it
-- once and every telemetry surface stays scoped to it. The selection lives in the URL so
-- navigation and shared links preserve it. Hidden when the project has never reported a value:
-- a picker whose only option is "All" is furniture, not a control.
scopePicker_ :: Scope -> Maybe Text -> V.Vector Text -> Html ()
scopePicker_ scope selected options =
  unless (V.null options) $ div_ [class_ "relative", data_ "scope-picker" ""] do
    let current = fromMaybe fallback selected
    button_
      ( [ class_ "group inline-flex h-8 items-center gap-1.5 rounded-lg border border-strokeWeak bg-bgRaised px-2.5 shadow-xs hover:border-strokeStrong hover:bg-fillWeak focus-visible:border-strokeFocus cursor-pointer aria-busy:opacity-60"
        , type_ "button"
        , id_ $ popId <> "-trigger"
        , Aria.label_ $ "Global " <> noun <> " scope: " <> current
        , term "data-tippy-content" $ "Global scope: apply this " <> noun <> " to every telemetry page"
        ]
          <> popoverTrigger_ popId
      )
      do
        span_ [class_ $ "group-aria-busy:hidden" <> bool "" " md:max-2xl:hidden" (isJust selected)] $ faSprite_ icon "regular" "w-3.5 h-3.5 text-iconNeutral"
        span_ [class_ "hidden group-aria-busy:block"] $ faSprite_ "spinner" "regular" "w-3.5 h-3.5 animate-spin text-iconBrand"
        -- Until the bar has room to spare a scope is its value, or its icon when unset: the page's tabs come first.
        span_ [class_ $ "truncate font-normal text-textWeak max-md:hidden " <> maybe "max-w-32 max-2xl:hidden" (const "max-w-20 2xl:max-w-32") selected, id_ $ popId <> "-label"] $ toHtml $ fromMaybe shortFallback selected
        faSprite_ "chevron-down" "regular" "w-3 h-3 text-iconNeutral"
    Components.pickerPopover_ popId "dropdown-end mt-1 w-72" []
      $ Components.pickerCard_
        def
          { Components.cardClass = "w-full"
          , Components.placeholder = searchPlaceholder
          , Components.hints = Components.pickerHints_ "Select" True
          }
      -- Nothing (all) is always offered: a scope value that has gone quiet must not be able
      -- to strand a reader in a view with no data and no way out.
      -- The URL is the scope store. The dataset carries arbitrary service/environment names
      -- without embedding them in executable text; the one-line handler preserves every other
      -- query parameter through the shared URL helper.
      $ Components.PickerItems "max-h-72" [] do
        forM_ (zip [0 :: Int ..] $ Nothing : (Just <$> V.toList options)) \(idx, option) -> do
          let isSelected = option == selected
              label = fromMaybe fallback option
          Components.pickerItem_
            button_
            def{Components.active = idx == 0, Components.selected = isSelected, Components.leading = Components.pickerIcon_ icon}
            label
            [ type_ "button"
            , term "aria-pressed" (bool "false" "true" isSelected)
            , data_ "scope-key" key
            , data_ "scope-value" (fromMaybe "" option)
            , data_ "search" (T.toLower label)
            , [__|on click call window.setQueryParamAndReload(my.dataset.scopeKey, my.dataset.scopeValue)|]
            ]
        Components.pickerEmpty_ "No matching results"
  where
    (popId, icon, noun, key, fallback, shortFallback, searchPlaceholder) = case scope of
      EnvScope -> ("env-picker", "layer-group", "deployment environment", "environment", "All environments", "All envs", "Search environments\x2026")
      ServiceScope -> ("service-picker", "cube", "service", "service_scope", "All services", "All services", "Search services\x2026")


globalTemplates_ :: Html ()
globalTemplates_ = do
  template_ [id_ "log-item-context-menu-tmpl"] do
    ul_ [class_ "log-item-cloned-menu dropdown-content z-50 menu p-2 shadow-sm bg-bgRaised rounded-box w-96 max-w-[92vw] absolute", tabindex_ "0"] do
      fieldContextMenuItems_ DynamicField fieldMenuActions
  let toastTmpl :: Text -> Bool -> Text -> Html () -> Html ()
      toastTmpl tmplId isError icon fallback =
        template_ [id_ tmplId]
          $ div_ ([class_ "toast-animate flex items-center gap-3 p-2 ps-4 rounded-box bg-bgRaised text-textStrong shadow-toast max-md:w-full md:w-96"] <> if isError then [role_ "alert"] else [[__|init wait 8s then remove me|]]) do
            span_ [Aria.hidden_ "true", class_ $ "grid size-8 shrink-0 place-items-center rounded-full " <> bool "bg-fillSuccess-weak text-textSuccess" "bg-fillError-weak text-textError" isError] $ faSprite_ icon "regular" "size-4"
            span_ [class_ "min-w-0 flex-1 text-sm leading-normal"] do
              span_ [class_ "title block break-words text-pretty"] fallback
              span_ [class_ "detail block break-words text-pretty text-xs text-textWeak empty:hidden"] ""
            a_ [class_ "link hidden shrink-0 rounded-lg px-2 py-1.5 text-sm font-medium text-textBrand no-underline hover:bg-fillHover focus-visible:outline-2 focus-visible:outline-textBrand [&[href]]:inline-flex"] "Open"
            button_ [type_ "button", Aria.label_ "Dismiss notification", class_ "grid size-10 max-md:size-11 shrink-0 place-items-center rounded-lg text-iconNeutral hover:bg-fillHover hover:text-textStrong focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-textBrand transition-colors", [__|on click remove closest .toast-animate|]] $ faSprite_ "xmark" "regular" "size-3"
  toastTmpl "successToastTmpl" False "circle-check" "Something succeeded"
  toastTmpl "errorToastTmpl" True "circle-exclamation" "Something failed"
  section_ [class_ "fixed bottom-0 right-0 z-[70] p-4 max-md:left-0 space-y-2 pointer-events-none [&>*]:pointer-events-auto", id_ "toastsParent", Aria.live_ "polite", term "aria-relevant" "additions"] ""
  script_
    [type_ "text/javascript"]
    [text|
    document.addEventListener('DOMContentLoaded', function(){
      for (const [eventName, type] of [['triggerToast', null], ['successToast', 'success'], ['errorToast', 'error']]) {
        document.body.addEventListener(eventName, function(e){
          const toasts = type ? e.detail.value.map(message => [type, message]) : e.detail.value;
          toasts.forEach(function(toastEvent){
            const template = document.getElementById(toastEvent[0].toLowerCase()+'ToastTmpl');
            const clone = document.importNode(template.content, true);
            clone.querySelector('.title').textContent = toastEvent[1];
            clone.querySelector('.detail').textContent = toastEvent[2] || '';
            // No link to the page the reader is already on.
            const href = toastEvent[3];
            if (href && new URL(href, location.href).pathname !== location.pathname) clone.querySelector('.link').href = href;
            document.getElementById("toastsParent").appendChild(clone);
            _hyperscript.processNode(document.querySelector("#toastsParent"));
          })
        })
      }
    })
  |]


loginBanner :: Html ()
loginBanner = do
  div_ [class_ "flex items-center justify-between border-b border-strokeWeak bg-fillWeak max-md:px-2 px-4 py-1.5 gap-2 text-sm max-md:text-xs max-md:flex-wrap"] do
    div_ [class_ "flex items-center gap-2"] do
      faSprite_ "flask" "regular" "h-4 w-4 text-iconBrand"
      span_ [class_ "font-medium text-textStrong"] "Demo Project"
      span_ [class_ "hidden sm:inline text-textWeak"] "· Explore Monoscope's features"
    div_ [class_ "flex items-center gap-2 max-md:gap-1.5 max-md:ml-auto"] do
      a_ [class_ "text-textBrand hover:underline underline-offset-2 max-md:hidden", href_ "https://monoscopehq.com/docs/onboarding/"] "Docs"
      a_ [class_ "py-1 px-2.5 rounded-lg bg-fillWeak hover:bg-fillHover text-textStrong border border-strokeWeak text-xs font-medium max-md:hidden", href_ "https://calendar.app.google/1a4HG5GZYv1sjjZG6"] "Book Demo"
      a_ [class_ "py-1 px-2.5 rounded-lg bg-fillBrand-strong hover:opacity-90 text-textInverse-strong text-xs font-medium", href_ "/login?screen_hint=signup"] "Start Free Trial"


settingsWrapper :: Projects.ProjectId -> Text -> Html () -> Html ()
settingsWrapper pid current pageHtml =
  section_ [class_ "flex max-md:flex-col h-full w-full"] do
    nav_ [id_ "settings-nav", class_ "md:w-52 shrink-0 md:h-full max-md:px-3 max-md:py-2.5 p-4 md:pt-8 max-md:border-b max-md:border-b-strokeWeak md:border-r md:border-r-strokeWeak max-md:overflow-x-auto max-md:scrollbar-hide", term "hx-preload:inherited" "mouseover delay:80ms"] do
      h1_ [class_ "text-lg pl-3 font-semibold text-textStrong max-md:hidden"] "Settings"
      ul_ [class_ "flex max-md:flex-row max-md:flex-nowrap md:flex-col md:mt-4 gap-0.5 w-full [&_.settings-nav-link]:hover:bg-fillWeak [&_.settings-nav-link]:text-textWeak [&_.settings-nav-link.active]:bg-fillBrand-weak [&_.settings-nav-link.active]:text-textBrand [&_.settings-nav-link.active]:hover:bg-fillBrand-weak"] do
        li_ [class_ "md:hidden shrink-0"]
          $ label_ [term "for" "mobile-nav-toggle", role_ "button", tabindex_ "0", class_ "flex items-center px-2.5 py-2 rounded-lg cursor-pointer text-strokeStrong hover:bg-fillWeak focus-visible:outline-2 focus-visible:outline-offset-2", Aria.label_ "Open menu", Components.keyboardActivateAttr_]
          $ faSprite_ "side-chevron-left-in-box" "regular" "shrink-0 h-4.5 w-4.5 rotate-180"
        forM_ (navBottomList pid) \(linkText, link, iconName) ->
          li_ []
            $ a_
              ( [ class_ $ "settings-nav-link flex gap-2 md:gap-3 items-center px-2.5 md:px-3 py-2 rounded-lg whitespace-nowrap" <> bool "" " active" (current == linkText)
                , href_ link
                , hxGet_ link
                , term "hx-select-oob" "#settings-nav:outerMorph"
                , hxPushUrl_ "true"
                , hxIndicator_ "#settings-loading"
                , [__|on click set my.preloadState to 'DONE'|]
                ]
                  <> Components.morphTarget_ "settings-content"
                  <> tippyRight_ linkText
              )
              do
                faSprite_ iconName "regular" "shrink-0 h-4 w-4"
                span_ [class_ "text-sm font-medium"] (toHtml linkText)
    section_ [id_ "settings-content", class_ "relative w-full h-full overflow-y-auto", Aria.label_ current] do
      div_ [id_ "settings-loading", class_ "htmx-indicator absolute inset-0 z-10 bg-bgBase/60 flex items-center justify-center"] do
        loadingIndicatorWith_ LdMD LdSpinner "text-textBrand"
      pageHtml


-- | Settings nav entries as @(title, url, icon)@ — the same shape as 'menu', so a
-- reader never has to check which of the three strings is which.
navBottomList :: Projects.ProjectId -> [(Text, Text, Text)]
navBottomList pid =
  [ ("Project", urls.projects.settingsGet pid, "gear")
  , ("API Keys", urls.apiGet pid, "key")
  , ("Team", urls.projects.membersManageGet pid, "users")
  , ("Integrations", urls.projects.integrationGet pid, "arrows-turn-right")
  , ("Prometheus", urls.prometheusSettingsGet pid, "objects-column")
  , ("Storage", urls.bringS3 pid, "bucket")
  , ("Billing", urls.manageBillingGet pid, "dollar")
  , ("Audit log", urls.auditLogGet pid Nothing Nothing Nothing, "clock-rotate-left")
  ]


navFlyoutLimit :: Int
navFlyoutLimit = 20


navDashboardIcon_ :: Dashboards.NavDashboard -> Html ()
navDashboardIcon_ d = if d.starred then faSprite_ "star" "solid" "size-3 shrink-0 text-iconWarning" else faSprite_ "dashboard" "regular" "size-3 shrink-0 text-iconNeutral"


navDashboardUrl :: Projects.ProjectId -> Dashboards.NavDashboard -> Text
navDashboardUrl pid d = urls.dashboardsGet pid d.id Nothing Nothing Nothing Nothing []


navDashboardRows_ :: Projects.ProjectId -> [Dashboards.NavDashboard] -> Html ()
navDashboardRows_ pid ds
  | null ds = Components.pickerNoMatches_ "No matching dashboards"
  | otherwise = do
      forM_ (take navFlyoutLimit ds) \d -> do
        let title = Dashboards.dashTitle d.title
        Components.pickerItem_
          a_
          def
            { Components.extraClass = "!py-1.5 !px-2.5"
            , Components.filterable = False
            , Components.leading = navDashboardIcon_ d
            }
          title
          (href_ (navDashboardUrl pid d) : title_ title : navTabAttrs)
      when (length ds > navFlyoutLimit)
        $ p_ [class_ "px-2.5 py-1.5 text-center text-2xs text-textWeak"] "Showing top 20 \xb7 type to search all"


navIssueRows_ :: Projects.ProjectId -> [Issues.NavIssue] -> Html ()
navIssueRows_ pid is
  | null is = Components.pickerNoMatches_ "No matching issues"
  | otherwise = do
      forM_ (take navFlyoutLimit is) \i ->
        Components.pickerItem_
          a_
          def
            { Components.extraClass = "!py-1.5 !px-2.5"
            , Components.filterable = False
            , Components.leading = faSprite_ "bug" "regular" $ "size-3 shrink-0 " <> bool "text-iconNeutral" "text-iconError" i.critical
            , Components.trailing = maybe mempty (span_ [class_ "max-w-20 shrink-0 truncate text-2xs text-textWeak"] . toHtml) (mfilter (not . T.null) i.service)
            }
          i.title
          (href_ ((urls.issues pid).detailGet i.id Nothing Nothing Nothing Nothing Nothing Nothing) : title_ i.title : navTabAttrs)
      when (length is > navFlyoutLimit)
        $ p_ [class_ "px-2.5 py-1.5 text-center text-2xs text-textWeak"] "Showing top 20 \xb7 type to search all"


navSearchGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders (Html ()))
navSearchGetH pid kindM qM = do
  _ <- Projects.sessionAndProject pid
  addRespHeaders =<< case kindM of
    Just "dashboards" -> navDashboardRows_ pid <$> Dashboards.searchNavDashboards pid qM (navFlyoutLimit + 1)
    Just "issues" -> navIssueRows_ pid <$> Issues.searchNavIssues pid qM (navFlyoutLimit + 1)
    _ -> pure mempty


navFlyoutItems :: Projects.ProjectId -> Text -> [(Text, Text)]
navFlyoutItems pid = \case
  "Explorer" -> [(label, link pid) | (label, link) <- Components.explorerTabs]
  "Infrastructure" -> [(label, link pid Nothing Nothing Nothing) | (label, link) <- Components.infrastructureTabs]
  "Real User Monitoring" -> [("Dashboard", urls.rumRedirect pid [] []), ("Sessions", urls.rumRedirect pid ["sessions"] [])]
  "Product Analytics" -> [("Dashboard", urls.productRedirect pid []), ("People", urls.productRedirect pid [("activeTabSlug", Just "persons")]), ("Cohorts", urls.cohortsGet pid)]
  "LLM & Agents" -> [(label, (urls.traces pid).llmGetH (Just view) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing) | (label, view) <- [("Conversations", "conversations"), ("Evals", "evals"), ("Datasets", "datasets"), ("Prompts", "prompts")]]
  -- API Docs carries no host: it is the whole project's learned spec. The
  -- per-host and per-endpoint scopes are reached from the catalog rows.
  "API Catalog" -> [("Incoming", apiCatalogUrl pid (Just "Incoming")), ("Outgoing", apiCatalogUrl pid (Just "Outgoing")), ("API Docs", urls.apiCatalogDocs pid Nothing (Just "Incoming") Nothing)]
  "Monitors" -> [("Uptime checks", (urls.monitors pid).uptimeGet), ("Cron monitors", (urls.monitors pid).cronGet), ("Status pages", (urls.monitors pid).statusPagesGet), ("Alerts", (urls.monitors pid).listGet Nothing Nothing), ("New alert", Components.logExplorerUrl pid <> "#create-alert-toggle")]
  "Settings" -> [(t, l) | (t, l, _) <- navBottomList pid]
  _ -> []


data AiComposerMode = ComposerChat | ComposerRoutine


-- | Opens @#ai-composer-modal@ with the chosen mode radio selected.
openAiComposerAttr_ :: AiComposerMode -> Attribute
openAiComposerAttr_ = \case
  ComposerChat -> [__|on click set #ai-composer-input.value to '' then set #ai-composer-chat.checked to true then call #ai-composer-modal.showModal()|]
  ComposerRoutine -> [__|on click set #ai-composer-input.value to '' then set #ai-composer-routine.checked to true then call #ai-composer-modal.showModal()|]


settingsContentTarget :: Text
settingsContentTarget = "#settings-content"


externalHeadScripts_ :: EnvConfig -> Html ()
externalHeadScripts_ config = do
  -- Ad and analytics tags load only with consent, by the landing site's rule (its consent.liquid): the
  -- visitor's ms_consent choice on the shared domain wins, else consent outside the EEA/UK/CH by time
  -- zone, an unreadable zone counting as inside. No noscript pixels: without JS there is no consent.
  script_
    [raw|window.msConsent = (function () { var c = (document.cookie.match(/(?:^|; )ms_consent=(granted|denied)/) || [])[1]; if (c) return c === 'granted'; var tz = ''; try { tz = Intl.DateTimeFormat().resolvedOptions().timeZone || ''; } catch (e) {} return !!tz && !/^(Europe|Arctic)\/|^Atlantic\/(Reykjavik|Canary|Madeira|Azores|Faroe)|^Asia\/(Nicosia|Famagusta)/.test(tz); })();|]
  let withConsent :: Text -> Html ()
      withConsent js = script_ ("if (window.msConsent) {" <> js <> "}")
  -- Google Ads
  whenJust config.googleAdsConversionId $ \conversionId ->
    withConsent
      [fmt|
            var g = document.createElement('script'); g.async = true; g.src = 'https://www.googletagmanager.com/gtag/js?id={conversionId}'; document.head.appendChild(g);
            window.dataLayer = window.dataLayer || [];
            window.gtag = function(){{dataLayer.push(arguments);}};
            gtag('js', new Date());
            gtag('config', '{conversionId}'); |]

  -- Facebook Pixel Code
  when (isJust config.facebookPixelId1 || isJust config.facebookPixelId2) $ do
    let fbInit pixelId = [fmt|fbq('init', '{pixelId}'); fbq('track', 'PageView');|]
        pixelInitScript = foldMap fbInit $ catMaybes [config.facebookPixelId1, config.facebookPixelId2]
    -- The fbq queue exists at once and only the library download waits, so a conversion tracked
    -- in the first 3s is queued rather than dropped.
    withConsent
      [fmt|
      !function(f,b,e,v,n,t,s)
    {{if(f.fbq)return;n=f.fbq=function(){{n.callMethod?
    n.callMethod.apply(n,arguments):n.queue.push(arguments)}};
    if(!f._fbq)f._fbq=n;n.push=n;n.loaded=!0;n.version='2.0';
    n.queue=[];t=b.createElement(e);t.async=!0;
    t.src=v;s=b.getElementsByTagName(e)[0];
    setTimeout(function(){{s.parentNode.insertBefore(t,s)}},3000)}}(window,document,'script',
    'https://connect.facebook.net/en_US/fbevents.js');
      {pixelInitScript}
      |]
  -- End Facebook Pixel Code

  -- Google Tag Manager
  whenJust config.googleTagManagerId $ \gtmId ->
    withConsent
      [fmt|
    (function(w,d,s,l,i){{w[l]=w[l]||[];w[l].push({{'gtm.start':
    new Date().getTime(),event:'gtm.js'}});var f=d.getElementsByTagName(s)[0],
    j=d.createElement(s),dl=l!='dataLayer'?'&l='+l:'';j.async=true;j.src=
    'https://www.googletagmanager.com/gtm.js?id='+i+dl;f.parentNode.insertBefore(j,f);
    }})(window,document,'script','dataLayer','{gtmId}');
      |]
  -- End Google Tag Manager

  -- LinkedIn pixel
  whenJust config.linkedInPartnerId $ \partnerId -> do
    withConsent
      [fmt|
    _linkedin_partner_id = "{partnerId}"; window._linkedin_data_partner_ids = window._linkedin_data_partner_ids || [];
    window._linkedin_data_partner_ids.push(_linkedin_partner_id);
      |]
    withConsent
      [raw|
    setTimeout(function(){
    (function(l) { if (!l){window.lintrk = function(a,b){window.lintrk.q.push([a,b])}; window.lintrk.q=[]} var s = document.getElementsByTagName("script")[0]; var b = document.createElement("script"); b.type = "text/javascript";b.async = true; b.src = "https://snap.licdn.com/li.lms-analytics/insight.min.js"; s.parentNode.insertBefore(b, s);})(window.lintrk);
                  },3000);
      |]
  -- End LinkedIn

  -- PostHog
  whenJust config.postHogApiKey $ \apiKey -> do
    let apiHost = fromMaybe "https://eu.i.posthog.com" config.postHogApiHost
    withConsent
      [fmt|
(function() {{
    !function(t,e){{var o,n,p,r;e.__SV||(window.posthog=e,e._i=[],e.init=function(i,s,a){{function g(t,e){{var o=e.split(".");2==o.length&&(t=t[o[0]],e=o[1]),t[e]=function(){{t.push([e].concat(Array.prototype.slice.call(arguments,0)))}}}}(p=t.createElement("script")).type="text/javascript",p.crossOrigin="anonymous",p.async=!0,p.src=s.api_host.replace(".i.posthog.com","-assets.i.posthog.com")+"/static/array.js",(r=t.getElementsByTagName("script")[0]).parentNode.insertBefore(p,r);var u=e;for(void 0!==a?u=e[a]=[]:a="posthog",u.people=u.people||[],u.toString=function(t){{var e="posthog";return"posthog"!==a&&(e+="."+a),t||(e+=" (stub)"),e}},u.people.toString=function(){{return u.toString(1)+".people (stub)"}},o="init Ce Ls Ns Te As js capture Xe calculateEventProperties qs register register_once register_for_session unregister unregister_for_session Gs getFeatureFlag getFeatureFlagPayload isFeatureEnabled reloadFeatureFlags updateEarlyAccessFeatureEnrollment getEarlyAccessFeatures on onFeatureFlags onSurveysLoaded onSessionId getSurveys getActiveMatchingSurveys renderSurvey canRenderSurvey canRenderSurveyAsync identify setPersonProperties group resetGroups setPersonPropertiesForFlags resetPersonPropertiesForFlags setGroupPropertiesForFlags resetGroupPropertiesForFlags reset get_distinct_id getGroups get_session_id get_session_replay_url alias set_config startSessionRecording stopSessionRecording sessionRecordingStarted captureException loadToolbar get_property getSessionProperty Hs Us createPersonProfile Ws Os Js opt_in_capturing opt_out_capturing has_opted_in_capturing has_opted_out_capturing get_explicit_consent_status is_capturing clear_opt_in_out_capturing zs debug L Bs getPageViewId captureTraceFeedback captureTraceMetric".split(" "),n=0;n<o.length;n++)g(u,o[n]);e._i.push([i,s,a])}},e.__SV=1)}}(document,window.posthog||[]);
    posthog.init('{apiKey}', {{
        api_host: '{apiHost}',
        defaults: '2025-05-24',
        person_profiles: 'identified_only'
    }})
}})();
        |]
  -- Ad conversions. Signup fires on the first page after the auth callback created the account
  -- (its one-shot cookie); activation arrives as an @adConversion@ HX-Trigger. The event id is the
  -- one Pkg.AdConversions sends to Meta's Conversions API and the Google offline-upload order id.
  let sendTo labelM = fromMaybe "" $ (\aw label -> aw <> "/" <> label) <$> config.googleAdsConversionId <*> labelM
      signupTo = sendTo config.googleAdsSignupLabel
      activatedTo = sendTo config.googleAdsActivationLabel
      purchaseTo = sendTo config.googleAdsPurchaseLabel
  script_
    [text|
      window.adConversion = function(name, id) {
        var eventId = name + '-' + id, sendTo = {signup: '${signupTo}', activated: '${activatedTo}'}[name];
        if (sendTo && window.gtag) gtag('event', 'conversion', {send_to: sendTo, transaction_id: eventId});
        if (window.fbq) name === 'signup' ? fbq('track', 'CompleteRegistration', {}, {eventID: eventId}) : fbq('trackCustom', 'Activated', {}, {eventID: eventId});
        if (window.posthog) posthog.capture(name);
      };
      window.adPurchaseSendTo = '${purchaseTo}';
      document.addEventListener('adConversion', function(e) { e.detail.value.forEach(function(c) { adConversion(c.name, c.id); }); });
      (function() {
        var signup = document.cookie.match(/(?:^|; )monoscope_signup=([^;]+)/);
        if (signup) { document.cookie = 'monoscope_signup=; Max-Age=0; path=/; secure'; adConversion('signup', signup[1]); }
      })();
    |]
  -- Crisp chat. Unset or empty CRISP_WEBSITE_ID disables the widget.
  whenJust (mfilter (not . T.null) config.crispWebsiteId) $ \websiteId ->
    script_
      [fmt|window.$crisp = []; window.CRISP_WEBSITE_ID = "{websiteId}"; (function () {{ d = document; s = d.createElement("script"); s.src = "https://client.crisp.chat/l.js"; s.async = 1; d.getElementsByTagName("head")[0].appendChild(s); }})();|]


-- | The free-tier banner state for a project: same meter and cap as the ingest gate.
checkFreeTierStatus :: (DB es, EffReader.Reader AuthContext :> es, Time.Time :> es) => Projects.ProjectId -> Text -> Eff es FreeTierStatus
checkFreeTierStatus pid paymentPlan = do
  enabled <- EffReader.asks @AuthContext (.config.enableFreetier)
  case Projects.freeTierDailyLimit enabled paymentPlan of
    Nothing -> pure NotFreeTier
    Just limit -> freeTierUsageStatus limit <$> (Projects.samplingToday pid =<< Time.currentTime)


stepUrl :: Projects.ProjectId -> OnboardingStep -> Text
stepUrl pid = urls.projects.onboading pid . Just
