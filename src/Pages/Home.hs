-- | A project's Home: the first page after login. It answers "what needs me today?" from across
-- the platform — an AI ask box, the golden signals, today's new issues beside today's
-- improvements, what AI routines flagged, charts from starred dashboards, and a direct line to
-- the Monoscope team over Slack Connect.
module Pages.Home (homeGetH, HomeGet (..), HomeData (..), highlightDismissPostH, HighlightDismissed, slackConnectPostH, SlackConnectCard (..)) where

import Data.Aeson qualified as AE
import Data.CaseInsensitive qualified as CI
import Data.Default (def)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Display (display)
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, zonedTimeToUTC)
import Effectful.Error.Static (throwError)
import Effectful.Reader.Static (ask)
import Effectful.Time qualified as Time
import GHC.Records (HasField (..))
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxIndicator_, hxPost_, hxSwap_, hxTarget_)
import Lucid.Hyperscript (__)
import Models.Apis.Incidents qualified as Incidents
import Models.Apis.Integrations qualified as Integrations
import Models.Apis.Issues qualified as Issues
import Models.Apis.Monitors qualified as Monitors
import Models.Projects.Activation qualified as Activation
import Models.Projects.DashboardTemplates (askTemplates, loadDashboardFromVM, templateList, templateTab)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.OnboardingInstrument qualified as OI
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Client (HttpException)
import Pages.AIThreads (promptField_, threadUrl)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), apiCatalogUrl, mkPageCtx, stepUrl)
import Pages.Components (BadgeColor (..), agoText, copyButton_, logExplorerUrl, toneCls)
import Pages.Dashboards (dashboardUrl)
import Pages.Issues (issueDetailUrl, issuePreview_, issuesListUrl, renderIssueTitle_, severityTone)
import Pages.Onboarding (setupNotice_)
import Pkg.Components.Widget qualified as Widget
import Pkg.DeriveUtils (SortOrder (..), UUIDId (..))
import Pkg.Slack qualified as Slack
import Relude hiding (ask)
import Servant (err302, errHeaders)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Logging (logAttention)
import System.Types (ATAuthCtx, Outcome (..), RespHeaders, Toast (..), ToastLevel (..), addRespHeaders, done)
import System.Types qualified
import Text.Slugify (slugify)
import UnliftIO.Exception (catch)
import Utils (countNoun, faSprite_, fmtInt, formatWithCommas, navTabAttrs, popoverPanel_, popoverTrigger_)
import Web.Auth (mcpPath)
import Web.Links (CookieProtectedRoutes (..), MonitorsRoutes' (..), ProjectsRoutes' (..), TelemetryRoutes' (..), urls)


newtype HomeGet = HomePage (PageCtx HomeData)
  deriving (ToHtml) via (PageCtx HomeData)


data SetupAction
  = ChooseRepositories GitSync.GitHubCredentialId
  | CheckSetup OI.PendingSetup
  | ConnectApplication
  | ConnectGitHub
  | SendData
  | ExploreTraffic


data HomeData = HomeData
  { pid :: Projects.ProjectId
  , firstName :: Text
  , now :: UTCTime
  , hostUrl :: Text
  , newIssues :: [Issues.IssueL]
  , newIssueCount :: Int
  , openIssueCount :: Int
  , resolved :: [Issues.ResolvedIssue]
  , highlights :: [Issues.HomeHighlight]
  , routines :: [Issues.ConversationSummary]
  , recents :: [Projects.RecentView]
  , starredDashboards :: [Dashboards.DashboardVM]
  , glance :: [Widget.Widget]
  , starred :: [(Dashboards.DashboardVM, [Widget.Widget])]
  , firing :: [Monitors.QueryMonitor]
  , monitorCount :: Int
  , activeIncidents :: Int
  , members :: [ProjectMembers.ProjectMemberVM]
  , setup :: Maybe SetupAction
  , slack :: Maybe SlackConnectCard
  -- ^ Absent on servers with no Slack bot (self-hosted), where no channel can exist.
  }


instance ToHtml HomeData where
  toHtml = toHtml . home_
  toHtmlRaw = toHtml


homeGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders HomeGet)
homeGetH pid = do
  (sess, project, bw) <- mkPageCtx pid
  -- Only an admin can settle the plan that ends onboarding, so once setup is done nobody else is sent back to it.
  when (Projects.isOnboarding project.paymentPlan) do
    admin <- any (>= ProjectMembers.PAdmin) <$> ProjectMembers.getSessionPermission pid sess.user.id
    when (admin || show Projects.Alerts `notElem` project.onboardingStepsCompleted)
      $ throwError err302{errHeaders = [("Location", encodeUtf8 $ urls.projects.onboading pid Nothing)]}
  now <- Time.currentTime
  let dayAgo = addUTCTime (-86400) now
      inbox = Issues.inboxFilters{Issues.hideLowSeverity = True}
  (newIssues, newIssueCount) <- Issues.selectIssues pid Issues.PIssueL inbox{Issues.timeRange = Just (dayAgo, now), Issues.period = "24h", Issues.limit = 5}
  (_, openIssueCount) <- Issues.selectIssues pid Issues.PIssue inbox{Issues.limit = 0}
  resolved <- Issues.resolvedIssuesSince pid dayAgo
  highlights <- Issues.liveHighlights pid
  templates <- templateList <$> askTemplates
  dashboards <- filter (isJust . (.starredSince)) <$> Dashboards.selectDashboardsSortedBy pid Desc Dashboards.DSUpdatedAt
  slackConnect <- Integrations.getSlackConnect pid
  monitors <- filter (isNothing . (.deactivatedAt)) <$> Monitors.queryMonitorsAll pid
  activeIncidents <- length <$> Incidents.listEpisodes pid (Just Incidents.EpisodeActive) 50
  members <- ProjectMembers.selectActiveProjectMembers pid
  setup <-
    if any (\m -> m.userId == sess.user.id && m.permission >= ProjectMembers.PEdit) members && not (Projects.isDemoGuest sess.user)
      then do
        connection <- GitSync.githubConnection pid
        let fresh = project.createdAt >= addUTCTime (-(7 * 86400)) now
        case connection of
          GitSync.Installed cid -> pure $ Just $ ChooseRepositories cid
          GitSync.NoInstallation | not fresh -> pure Nothing
          _ -> do
            traffic <- Activation.reachedMilestone pid Activation.AppTraffic
            case (connection, traffic) of
              (GitSync.Linked, False) -> do
                pending <- OI.pendingSetup pid
                pure $ (CheckSetup <$> pending) <|> (guard fresh $> SendData)
              (GitSync.Linked, True) -> pure $ guard fresh $> ExploreTraffic
              _ -> pure $ Just $ if traffic then ConnectGitHub else ConnectApplication
      else pure Nothing
  recents <- Projects.recentViews sess.user.id pid
  appCtx <- ask @AuthContext
  let slackConfigured = not $ T.null appCtx.config.slackConnectBotToken
  -- Every tile states the same window, so a number on Home always means "the last 24 hours".
  -- Signed like a dashboard's, or /widget refuses a viewer the raw-SQL tiles.
  let window = Widget.signWidgetSql appCtx.config.apiKeyEncryptionSecretKey pid [] . Widget.pinWidget (dayAgo, now)
      glance = map window $ take 1 (templateTab Dashboards.overviewTemplate "Overview" []) <> stackWidgets
      -- A widget's id names its DOM elements, so one shown twice (a starred overview repeats the
      -- golden signals) loads into the first copy and leaves the second a skeleton forever.
      pick seen vm = let ws = take 4 [window w | w <- mapMaybe (homeWidget vm) $ foldMap Dashboards.allWidgets $ loadDashboardFromVM templates vm, all (`S.notMember` seen) (domId w)] in (seen <> S.fromList (mapMaybe domId ws), (vm, ws))
      starred = take 2 $ filter (not . null . snd) $ snd $ mapAccumL pick (S.fromList $ mapMaybe domId $ foldMap flat glance) dashboards
      flat w = w : foldMap (concatMap flat) w.children
      domId w = w.id <|> (slugify <$> w.title)
      routines = filter (.routineActive) bw.conversations
      email = T.toLower $ CI.original sess.user.email
  addRespHeaders
    $ HomePage
    $ PageCtx bw{pageTitle = "Home", menuItem = Just "Home"}
    $ HomeData{pid, firstName = sess.user.firstName, now, newIssues, newIssueCount, openIssueCount, resolved, highlights, routines, recents, starredDashboards = dashboards, glance, starred, firing = filter ((/= Monitors.MSNormal) . (.currentStatus)) monitors, monitorCount = length monitors, activeIncidents, members, setup, slack = SlackConnectCard pid email slackConnect Nothing <$ guard slackConfigured, hostUrl = appCtx.config.hostUrl}
  where
    -- Charts that render on their own: a widget needing its dashboard's variables or constants would only show an error here.
    homeWidget vm w = do
      guard $ w.wType `elem` [Widget.WTTimeseries, Widget.WTTimeseriesLine, Widget.WTTimeseriesStat, Widget.WTStat]
      guard $ not $ any (\q -> any (`T.isInfixOf` q) ["{{var-", "{{const-"]) (catMaybes [w.query, w.sql])
      pure w{Widget._projectId = Just pid, Widget._dashboardId = Just vm.id.toText, Widget.standalone = Just True}
    -- Volume per signal, beside the golden signals: what this project actually sends.
    stackWidgets :: [Widget.Widget]
    stackWidgets =
      [ stat "home-stack-logs" "Logs" "file-lines" "logs" "kind == \"log\""
      , stat "home-stack-spans" "Spans" "diagram-project" "spans" "kind != \"log\" and kind != null"
      , stat "home-stack-pageviews" "Page views" "web" "views" "name == \"documentLoad\" or name startswith \"Pageview \""
      , stat "home-stack-llm" "LLM calls" "sparkles" "calls" "attributes.gen_ai.operation.name != null"
      ]
      where
        stat wid title icon unit q =
          def
            { Widget.id = Just wid
            , Widget.wType = Widget.WTTimeseriesStat
            , Widget.title = Just title
            , Widget.icon = Just icon
            , Widget.query = Just $ q <> " | summarize count() by bin_auto(timestamp)"
            , Widget.unit = Just unit
            , Widget.summarizeBy = Just Widget.SBSum
            , Widget.layout = Just def{Widget.w = Just 3, Widget.h = Just 2}
            , Widget._projectId = Just pid
            }


home_ :: HomeData -> Html ()
home_ d = div_ [class_ "w-full h-full overflow-y-auto c-scroll"] $ div_ [class_ "mx-auto max-w-5xl px-4 sm:px-8 pt-10 pb-16 flex flex-col gap-12"] do
  section_ [class_ "flex flex-col gap-5", Aria.label_ "Ask Monoscope AI"] do
    header_ [class_ "flex flex-wrap items-end justify-between gap-4"] do
      div_ [class_ "flex flex-col gap-1"] do
        p_ [class_ "text-3xl font-semibold tracking-tight text-textStrong text-balance"] $ toHtml $ "Hello" <> foldMap (", " <>) (guarded (not . T.null) d.firstName) <> "."
        p_ [class_ "text-sm text-textWeak"] $ toHtml $ formatTime defaultTimeLocale "%A, %-d %B" d.now
      connectAgent_
    askBox_
    statusBar_
  forM_ d.setup \action -> do
    let prompt :: Text -> Text -> Text -> Html ()
        prompt message label url = div_ [class_ "flex flex-wrap items-center justify-between gap-3 rounded-lg border border-strokeWeak p-4"] do
          p_ [class_ "text-sm"] $ toHtml message
          a_ [href_ url, class_ "btn btn-sm btn-primary"] $ toHtml label
    case action of
      ChooseRepositories cid -> prompt "GitHub is installed. Choose which repositories Monoscope can review." "Choose repositories for PR reviews" (urls.repositoryConnectGet d.pid (Just cid))
      CheckSetup run -> setupNotice_ (Just d.pid) run
      ConnectApplication -> prompt "Connect a repository and send your first request with your coding agent." "Connect your application" (stepUrl d.pid Projects.AutoInstrument)
      ConnectGitHub -> prompt "Your app is sending data. Connect its repository for pull request reviews." "Connect GitHub" (urls.githubAppInstall d.pid (Just "code") Nothing)
      SendData -> prompt "Your repository is connected. Run your app locally to see your first request." "Start sending data" (stepUrl d.pid Projects.Instrument)
      ExploreTraffic -> prompt "Your repository is connected and Monoscope has received application data." "Explore live requests" (logExplorerUrl d.pid)
  whenJust (mfilter (not . (.invited)) d.slack) slackConnectCard_
  alerts_
  let flagged kind = filter ((== kind) . (.kind)) d.highlights
      issueCards = map (highlightCard_ d.pid d.now) (flagged Issues.HKIssue) <> map issueCard_ d.newIssues
      improvementCards = map (highlightCard_ d.pid d.now) (flagged Issues.HKImprovement) <> map resolvedCard_ d.resolved
  div_ [class_ "grid grid-cols-1 lg:grid-cols-2 gap-x-6 gap-y-10"] do
    column_ "Today's issues" (d.newIssueCount + length (flagged Issues.HKIssue)) (Just ("All issues", issuesListUrl d.pid))
      $ if null issueCards
        then case d.setup of
          (Just ConnectApplication; Just SendData; Just CheckSetup{}) -> quiet_ "code" "Waiting for your first app event."
          _ -> quiet_ "circle-check" "Nothing new broke in the last 24 hours."
        else sequence_ (take 5 issueCards)
    column_ "Today's improvements" (length d.resolved + length (flagged Issues.HKImprovement)) Nothing
      $ if null improvementCards
        then quiet_ "arrow-trend-up" "Resolved issues and AI-confirmed wins from the last 24 hours land here."
        else sequence_ (take 5 improvementCards)
  jumpBackIn_
  unless (null $ flagged Issues.HKInsight) $ section_ [class_ "flex flex-col gap-2", Aria.label_ "For you today"] do
    sectionHead_ "For you today" (Just $ length $ flagged Issues.HKInsight) $ Just ("AI routines", urls.aiRoutinesGet d.pid)
    div_ [class_ "flex flex-col"] $ forM_ (flagged Issues.HKInsight) feedRow_
  section_ [class_ "flex flex-col gap-3", Aria.label_ "Your stack"] do
    sectionHead_ ("Your stack" >> windowNote_) Nothing $ Just ("Overview dashboard", urls.dashboardRedirectGet d.pid ([] :: [(Text, Maybe Text)]))
    Widget.embeddedWidgets_ d.pid d.glance
    div_ [class_ "flex flex-wrap gap-2"] $ forM_ stackLinks \(icon, label, href) ->
      a_ ([href_ href, class_ "inline-flex items-center gap-1.5 rounded-full bg-fillWeak px-3 py-1.5 text-xs text-textWeak hover:text-textStrong hover:bg-fillHover transition-colors"] <> navTabAttrs) $ faSprite_ icon "regular" "w-3.5 h-3.5" >> label
  forM_ d.starred \(vm, ws) -> section_ [class_ "flex flex-col gap-3", Aria.label_ vm.title] do
    sectionHead_ (faSprite_ "star" "solid" "w-3.5 h-3.5 text-iconNeutral" >> toHtml vm.title >> windowNote_) Nothing $ Just ("Open dashboard", dashboardUrl d.pid vm.id Nothing [])
    Widget.embeddedWidgets_ d.pid ws
  homeFooter_
  where
    stackLinks :: [(Text, Html (), Text)]
    stackLinks =
      [ ("explore", "Logs & traces", logExplorerUrl d.pid)
      , ("web", "Real user monitoring", urls.rumRedirect d.pid [] [])
      , ("sparkles", "LLM & agents", (urls.traces d.pid).llmGetH Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
      , ("list-check", "Monitors", (urls.monitors d.pid).listGet Nothing Nothing)
      , ("heart-pulse", "Uptime", (urls.monitors d.pid).uptimeGet)
      , ("satellite-dish", "Status pages", (urls.monitors d.pid).statusPagesGet)
      , ("code-branch", "Repositories", urls.repositoriesGet d.pid Nothing Nothing)
      , ("plug", "Integrations", urls.projects.integrationGet d.pid)
      , ("swap", "API catalog", apiCatalogUrl d.pid Nothing)
      ]

    -- One prompt that connects any coding agent (Claude Code, Codex, Cursor…) to this project.
    connectAgent_ :: Html ()
    connectAgent_ = div_ [class_ "relative"] do
      div_ [class_ "inline-flex items-center rounded-full surface-raised text-sm font-medium text-textStrong shadow-[0_0_0_1px_var(--color-strokeWeak)] hover:shadow-[0_0_0_1px_var(--color-strokeStrong)] transition-shadow"] do
        button_ ([type_ "button", class_ "inline-flex items-center gap-2.5 rounded-s-full ps-3.5 pe-2 py-2 active:scale-[0.96] transition-transform duration-100 cursor-pointer"] <> popoverTrigger_ "connect-agent-pop") do
          span_ [class_ "flex items-center gap-1.5 text-iconNeutral", Aria.hidden_ "true"] $ forM_ ["brand-claude", "brand-openai", "brand-cursor"] \icon -> faSprite_ icon "solid" "w-4 h-4"
          "Connect your agent with MCP"
        button_
          [ type_ "button"
          , Aria.label_ "Copy the agent setup prompt"
          , class_ "rounded-e-full ps-1.5 pe-3.5 py-2 text-iconNeutral hover:text-textStrong active:scale-[0.96] transition-[color,scale] duration-100 cursor-pointer"
          , [__|on click call navigator.clipboard.writeText(#agent-prompt.textContent) then add .copied to me then put 'Copied the agent setup prompt' into #agent-copy-status then wait 1.5s then remove .copied from me|]
          ]
          $ span_ [class_ "copy-icon"]
          $ faSprite_ "copy" "regular" "w-4 h-4"
        span_ [id_ "agent-copy-status", role_ "status", class_ "sr-only"] ""
      div_ ([class_ "dropdown dropdown-end z-50 mt-2 w-[min(30rem,calc(100vw-2rem))] rounded-2xl border border-strokeWeak bg-bgRaised p-5 shadow-lg flex flex-col gap-4", role_ "dialog", Aria.label_ "Connect your agent with MCP"] <> popoverPanel_ "connect-agent-pop") do
        div_ [class_ "flex flex-col gap-1"] do
          p_ [class_ "text-base font-semibold text-textStrong"] "Connect your coding agent"
          p_ [class_ "text-sm text-textWeak"] "Copy one prompt into Claude Code, Codex or Cursor. It does these three steps."
        ol_ [class_ "flex flex-col gap-3"] do
          setupStep_ "1" "Add Monoscope's skills" $ cmd_ "npx skills add monoscope-tech/skills"
          setupStep_ "2" "Install the CLI and log in" $ cmd_ "curl -fsSL https://monoscopehq.com/install.sh | sh"
          setupStep_ "3" "Connect the MCP server" do
            cmd_ serverUrl
            p_ [class_ "text-xs text-textWeak"] do
              "Sign in with Monoscope. For clients without OAuth, use a Bearer token. "
              a_ ([href_ $ urls.apiGet d.pid, class_ "text-textBrand hover:underline"] <> navTabAttrs) "Create a key"
        pre_ [id_ "agent-prompt", hidden_ ""] $ toHtml prompt
        div_ [class_ "flex items-center justify-between gap-3 border-t border-strokeWeak pt-4"] do
          a_ [href_ "https://monoscopehq.com/docs/", target_ "_blank", rel_ "noopener", class_ "text-xs text-textWeak hover:text-textBrand"] "MCP and CLI docs"
          copyButton_ "btn btn-sm btn-primary gap-1.5" "w-3.5 h-3.5" "#agent-prompt.textContent" []
      where
        host = T.dropWhileEnd (== '/') d.hostUrl
        serverUrl = host <> mcpPath
        setupStep_ :: Text -> Text -> Html () -> Html ()
        setupStep_ n label body = li_ [class_ "flex gap-3"] do
          span_ [class_ "flex size-5 shrink-0 items-center justify-center rounded-full bg-fillWeak text-[11px] font-semibold tabular-nums text-textWeak"] $ toHtml n
          div_ [class_ "flex min-w-0 flex-1 flex-col gap-1.5"] do
            p_ [class_ "text-sm font-medium text-textStrong"] $ toHtml label
            body
        cmd_ :: Text -> Html ()
        cmd_ t = code_ [class_ "block overflow-x-auto c-scroll whitespace-nowrap rounded-lg bg-fillWeak px-2.5 py-1.5 font-mono text-xs text-textStrong"] $ toHtml t
        prompt =
          unlines
            [ "Connect to my Monoscope project " <> d.pid.toText <> ":"
            , "1. Add the skills: npx skills add monoscope-tech/skills"
            , "2. Install the CLI and log in: curl -fsSL https://monoscopehq.com/install.sh | sh && monoscope auth login && monoscope config set project " <> d.pid.toText
            , "3. Add the remote HTTP MCP server " <> serverUrl <> " and let me sign in with Monoscope using OAuth."
            , "Then list today's open issues to confirm."
            ]

    -- Monitors that are firing now, or one calm line when none are.
    alerts_ :: Html ()
    alerts_ = section_ [class_ "flex flex-col gap-3", Aria.label_ "Alerts"] do
      sectionHead_ "Alerts" (guarded (> 0) $ length d.firing) $ Just ("All monitors", (urls.monitors d.pid).listGet Nothing Nothing)
      if null d.firing
        then div_ [class_ "flex flex-wrap items-center gap-x-4 gap-y-1 rounded-2xl surface-raised px-4 py-3 text-sm shadow-[0_0_0_1px_var(--color-strokeWeak)]"] do
          span_ [class_ "inline-flex items-center gap-2 font-medium text-textStrong"]
            $ if d.monitorCount == 0
              then faSprite_ "bell-slash" "regular" "w-4 h-4 text-iconNeutral" >> "No custom monitors yet."
              else faSprite_ "circle-check" "regular" "w-4 h-4 text-iconSuccess" >> "All clear. No monitors are firing."
          when (d.monitorCount > 0) $ span_ [class_ "text-textWeak"] $ toHtml $ countNoun d.monitorCount "monitor" <> " watching" <> bool "" (" · " <> countNoun d.activeIncidents "active incident") (d.activeIncidents > 0)
          when (d.monitorCount == 0) $ a_ ([href_ $ (urls.monitors d.pid).listGet Nothing Nothing, class_ "ms-auto text-textBrand hover:underline"] <> navTabAttrs) "Create a monitor"
        else div_ [class_ "flex flex-col divide-y divide-strokeWeak overflow-hidden rounded-2xl surface-raised shadow-[0_0_0_1px_var(--color-strokeWeak)]"] $ forM_ d.firing \m -> do
          let alerting = m.currentStatus == Monitors.MSAlerting
          a_ ([href_ $ (urls.monitors d.pid).overviewGet m.id.toText, class_ "flex items-center gap-3 px-4 py-3 hover:bg-fillWeak transition-colors"] <> navTabAttrs) do
            span_ [class_ $ "size-2 shrink-0 rounded-full " <> bool "bg-fillWarning-strong" "bg-fillError-strong" alerting] ""
            span_ [class_ $ "shrink-0 text-xs font-medium " <> bool "text-textWarning" "text-textError" alerting] $ bool "Warning" "Alerting" alerting
            span_ [class_ "min-w-0 truncate text-sm font-medium text-textStrong"] $ toHtml m.alertConfig.title
            span_ [class_ "ms-auto shrink-0 text-xs text-textWeak tabular-nums"] $ toHtml $ formatWithCommas m.currentValue <> foldMap (" " <>) m.alertConfig.unit <> foldMap ((" · since " <>) . agoText d.now) (Monitors.latestTrigger m)

    homeFooter_ :: Html ()
    homeFooter_ = footer_ [class_ "flex flex-wrap items-center gap-x-6 gap-y-3 border-t border-strokeWeak pt-6 text-xs text-textWeak"] do
      a_ ([href_ $ urls.projects.membersManageGet d.pid, class_ "inline-flex items-center gap-2 hover:text-textStrong"] <> navTabAttrs) do
        span_ [class_ "flex -space-x-1.5"] $ forM_ (take 4 d.members) \m ->
          span_ [class_ "flex size-6 items-center justify-center rounded-full bg-fillWeak text-[10px] font-semibold uppercase text-textStrong ring-2 ring-bgBase", title_ $ CI.original m.email] $ toHtml $ T.take 1 m.first_name <> T.take 1 m.last_name
        toHtml $ bool (countNoun (length d.members) "member" <> " · Invite") "Just you so far · Invite teammates" (length d.members <= 1)
      a_ [href_ "https://monoscopehq.com/docs/", target_ "_blank", rel_ "noopener", class_ "hover:text-textStrong"] "Documentation"
      a_ ([href_ $ urls.apiGet d.pid, class_ "hover:text-textStrong"] <> navTabAttrs) "API keys"
      a_ ([href_ $ urls.projects.settingsGet d.pid, class_ "hover:text-textStrong"] <> navTabAttrs) "Project settings"

    askBox_ :: Html ()
    askBox_ = div_ [class_ "flex flex-col gap-2.5"] do
      form_ [id_ "home-ask-form", hxPost_ $ urls.aiThreadsPost d.pid, hxTarget_ "this", hxSwap_ "none", hxIndicator_ "#home-ask-loader"] do
        promptField_ "home-ask" "Ask about your system — “why is checkout slower today?”" [autofocus_]
        input_ [type_ "hidden", name_ "mode", value_ "chat"]
      div_ [class_ "flex flex-wrap gap-2"] $ forM_ suggestions \q ->
        button_ [type_ "button", class_ "rounded-full bg-fillWeak px-3 py-1.5 text-xs text-textWeak hover:text-textStrong hover:bg-fillHover active:scale-[0.96] transition-[color,background-color,scale] duration-100 cursor-pointer", data_ "q" q, [__|on click set #home-ask.value to @data-q then call #home-ask-form.requestSubmit()|]] $ toHtml q
      where
        suggestions =
          [ "What changed in the last 24 hours?"
          , "Which endpoints got slower today?"
          , "Summarize today's errors"
          , "Are any services close to their limits?"
          ]

    statusBar_ :: Html ()
    statusBar_ = div_ [class_ "grid grid-cols-2 sm:grid-cols-5 gap-px overflow-hidden rounded-xl bg-strokeWeak shadow-[0_0_0_1px_var(--color-strokeWeak)]"] do
      stat_ (issuesListUrl d.pid) d.openIssueCount "Open issues" ""
      stat_ (issuesListUrl d.pid) d.newIssueCount "New today" (bool "" "text-textError" (d.newIssueCount > 0))
      stat_ (issuesListUrl d.pid) (length d.resolved) "Resolved today" (bool "" "text-textSuccess" (not $ null d.resolved))
      stat_ (urls.aiRoutinesGet d.pid) (length $ filter (isJust . (.conversationId)) d.highlights) "Flagged by AI" ""
      case length d.routines of
        0 -> a_ ([href_ $ urls.aiRoutinesGet d.pid, class_ "col-span-2 sm:col-span-1 flex flex-col justify-center gap-0.5 surface-raised px-4 py-3 hover:bg-fillWeak transition-colors"] <> navTabAttrs) do
          span_ [class_ "inline-flex items-center gap-1.5 text-sm font-medium text-textStrong"] $ faSprite_ "sparkles" "regular" "w-3.5 h-3.5 text-iconBrand" >> "Set up a routine"
          span_ [class_ "text-xs text-textWeak"] "AI that watches for you"
        n -> stat_ (urls.aiRoutinesGet d.pid) n (bool "AI routines watching" "AI routine watching" (n == 1)) ""
      where
        stat_ :: Text -> Int -> Html () -> Text -> Html ()
        stat_ href n label tone = a_ ([href_ href, class_ "flex flex-col gap-0.5 surface-raised px-4 py-3 hover:bg-fillWeak transition-colors"] <> navTabAttrs) do
          span_ [class_ $ "text-xl font-semibold tabular-nums text-textStrong " <> tone] $ toHtml (fmtInt n)
          span_ [class_ "text-xs text-textWeak"] label

    issueCard_ :: Issues.IssueL -> Html ()
    issueCard_ i = homeCard_ a_ (href_ (issueDetailUrl d.pid i.base.id) : navTabAttrs) do
      let label = T.toTitle $ display i.base.severity
      cardMeta_ (Just $ fromMaybe NeutralBadge $ severityTone i.base.severity) label ("#" <> show i.base.seqNum) do
        span_ [class_ "font-medium text-textStrong"] $ toHtml label
        span_ [class_ "ml-auto shrink-0"] $ toHtml $ agoText d.now $ zonedTimeToUTC i.base.createdAt
      p_ [class_ "text-[15px] leading-snug font-medium text-textStrong line-clamp-2 break-words"] $ renderIssueTitle_ i.base
      issuePreview_ Nothing i
      let buckets = toList i.activityBuckets
          peak = foldr max 1 buckets
          fill = bool "bg-fillWarning-strong" "bg-fillError-strong" (i.base.severity == Issues.Critical)
      unless (all (== 0) buckets) $ div_ [class_ "flex h-6 items-end gap-0.5", role_ "img", Aria.label_ "Events per hour over the last 24 hours"] $ forM_ buckets \n ->
        span_ [class_ $ "flex-1 rounded-[2px] " <> bool "bg-fillWeak" fill (n > 0), style_ $ "height:" <> show @Text (bool 12 (max 25 $ n * 100 `div` peak) (n > 0)) <> "%"] ""
      when (i.eventCount > 0) $ p_ [class_ "text-xs text-textWeak tabular-nums"] $ toHtml $ countNoun i.eventCount "event" <> bool "" (" · " <> countNoun i.usersCount "user") (i.usersCount > 0)

    resolvedCard_ :: Issues.ResolvedIssue -> Html ()
    resolvedCard_ r = homeCard_ a_ (href_ (issueDetailUrl d.pid r.id) : navTabAttrs) do
      cardMeta_ Nothing "Resolved" ("#" <> show r.seqNum) do
        span_ [class_ "inline-flex items-center gap-1 text-textSuccess"] $ faSprite_ "circle-check" "regular" "w-3 h-3" >> bool "Resolved" "Auto-resolved" (r.event == Issues.IEAutoResolved)
        whenJust r.service $ span_ [class_ "truncate"] . toHtml
        span_ [class_ "ml-auto shrink-0"] $ toHtml $ agoText d.now r.resolvedAt
      p_ [class_ "text-[15px] leading-snug font-medium text-textStrong line-clamp-2 break-words"] $ toHtml r.title

    feedRow_ :: Issues.HomeHighlight -> Html ()
    feedRow_ h = div_ [id_ $ "highlight-" <> h.id.toText, class_ "group/card relative -mx-3 flex gap-3 rounded-xl px-3 py-3 hover:bg-fillWeak transition-colors"] do
      span_ [class_ "flex size-8 shrink-0 items-center justify-center rounded-lg bg-fillInformation-weak"] $ faSprite_ "lightbulb" "regular" "w-4 h-4 text-iconInformation"
      div_ [class_ "min-w-0 flex-1 flex flex-col gap-0.5 pe-8"] do
        highlightTitle_ "text-sm" h
        unless (T.null h.detail) $ p_ [class_ "text-sm text-textWeak line-clamp-2 text-pretty"] $ toHtml h.detail
        div_ [class_ "flex items-center gap-1.5 text-xs text-textWeak"] do
          highlightSource_ d.pid h
          span_ [class_ "opacity-40"] "·"
          toHtml $ agoText d.now h.updatedAt
      dismiss_ d.pid h

    jumpBackIn_ :: Html ()
    jumpBackIn_ = section_ [class_ "group/jump flex flex-col gap-3", Aria.label_ "Jump back in"] do
      div_ [class_ "flex items-baseline gap-5"] do
        h2_ [class_ "text-base font-semibold text-textStrong"] "Jump back in"
        div_ [role_ "radiogroup", Aria.label_ "Show", class_ "flex items-baseline gap-4 text-sm"] do
          tab_ "home-jump-recent" "Recent" True
          tab_ "home-jump-starred" "Starred" False
      div_ [class_ "group-has-[#home-jump-starred:checked]/jump:hidden"] $ if null recent then quiet_ "clock-rotate-left" "Dashboards, issues, monitors and AI threads you open show up here." else grid_ recent
      div_ [class_ "hidden group-has-[#home-jump-starred:checked]/jump:block"] $ if null starred then quiet_ "star" "Star a dashboard to keep it one click from Home." else grid_ starred
      where
        tab_ :: Text -> Text -> Bool -> Html ()
        tab_ tid label checked = label_ [class_ "cursor-pointer rounded text-textWeak hover:text-textStrong has-[:checked]:font-medium has-[:checked]:text-textStrong has-[:focus-visible]:outline-2 has-[:focus-visible]:outline-offset-2 has-[:focus-visible]:outline-strokeFocus transition-colors"] do
          input_ $ [type_ "radio", name_ "home-jump-tabs", id_ tid, class_ "sr-only"] <> [checked_ | checked]
          toHtml label
        grid_ :: [(Text, Text, Text, Text)] -> Html ()
        grid_ items = div_ [class_ "grid grid-cols-1 sm:grid-cols-2 lg:grid-cols-4 gap-2"] $ forM_ items \(icon, title, sub, href) ->
          a_ [href_ href, class_ "flex items-center gap-3 rounded-xl p-2 hover:bg-fillWeak transition-colors min-w-0"] do
            span_ [class_ "flex size-9 shrink-0 items-center justify-center rounded-lg surface-raised shadow-[0_0_0_1px_var(--color-strokeWeak)]"] $ faSprite_ icon "regular" "w-4 h-4 text-iconNeutral"
            span_ [class_ "flex flex-col min-w-0"] do
              span_ [class_ "text-sm font-medium text-textStrong truncate"] $ toHtml (title :: Text)
              span_ [class_ "text-xs text-textWeak truncate"] $ toHtml (sub :: Text)
        slackItem = [("slack", "#" <> c.channelName, "Shared with the Monoscope team", Integrations.slackConnectUrl c) | Just s <- [d.slack], s.invited, Just c <- [s.connect]]
        recent = slackItem <> [(viewIcon v.kind, v.title, viewLabel v.kind <> " · " <> agoText d.now v.viewedAt, v.url) | v <- d.recents]
        starred = [("dashboard", vm.title, "Starred dashboard", dashboardUrl d.pid vm.id Nothing []) | vm <- d.starredDashboards]
        viewIcon, viewLabel :: Projects.ViewKind -> Text
        viewIcon = \case
          Projects.VKDashboard -> "dashboard"
          Projects.VKIssue -> "bug"
          Projects.VKMonitor -> "list-check"
          Projects.VKThread -> "sparkles"
        viewLabel = \case
          Projects.VKDashboard -> "Dashboard"
          Projects.VKIssue -> "Issue"
          Projects.VKMonitor -> "Monitor"
          Projects.VKThread -> "AI thread"


windowNote_ :: Html ()
windowNote_ = span_ [class_ "text-xs font-normal text-textWeak"] "· last 24 hours"


sectionHead_ :: Html () -> Maybe Int -> Maybe (Text, Text) -> Html ()
sectionHead_ title countM linkM = div_ [class_ "flex items-center gap-2"] do
  h2_ [class_ "inline-flex items-center gap-1.5 text-base font-semibold text-textStrong"] title
  whenJust countM $ span_ [class_ "rounded-md bg-fillWeak px-1.5 text-xs font-medium tabular-nums text-textWeak"] . toHtml . fmtInt
  whenJust linkM \(label, href) -> a_ ([href_ href, class_ "ml-auto inline-flex items-center gap-1 text-xs text-textWeak hover:text-textBrand"] <> navTabAttrs) do
    toHtml label
    faSprite_ "arrow-right" "regular" "w-3 h-3 rtl:-scale-x-100"


column_ :: Html () -> Int -> Maybe (Text, Text) -> Html () -> Html ()
column_ title n linkM body = section_ [class_ "flex flex-col gap-3 min-w-0"] do
  sectionHead_ title (Just n) linkM
  div_ [class_ "flex flex-col gap-3"] body


quiet_ :: Text -> Text -> Html ()
quiet_ icon msg = div_ [class_ "flex items-center gap-3 rounded-2xl border border-dashed border-strokeWeak px-4 py-5 text-sm text-textWeak"] do
  span_ [class_ "flex size-8 shrink-0 items-center justify-center rounded-full bg-fillWeak"] $ faSprite_ icon "regular" "w-4 h-4"
  toHtml msg


homeCard_ :: ([Attribute] -> Html () -> Html ()) -> [Attribute] -> Html () -> Html ()
homeCard_ el attrs = el (class_ "group/card relative flex flex-col gap-2.5 min-w-0 rounded-2xl surface-raised p-4 shadow-[0_0_0_1px_var(--color-strokeWeak)] hover:shadow-[0_0_0_1px_var(--color-strokeStrong)] transition-shadow" : attrs)


-- | A card's identity row: a toned dot and id (the dot's meaning is repeated in text for screen readers), then context.
-- The dot is severity's, so a card whose context already names its outcome passes 'Nothing'.
cardMeta_ :: Maybe BadgeColor -> Text -> Text -> Html () -> Html ()
cardMeta_ toneM dotLabel ident context = div_ [class_ "flex items-center gap-2 min-w-0 text-xs text-textWeak"] do
  span_ [class_ "inline-flex shrink-0 items-center gap-1.5 rounded-md bg-fillWeak px-1.5 py-0.5 font-medium tabular-nums text-textStrong"] do
    whenJust toneM \tone -> do
      span_ [class_ $ "size-1.5 rounded-full bg-current " <> (\(_, _, _, fg) -> fg) (toneCls tone)] ""
      span_ [class_ "sr-only"] $ toHtml dotLabel
    toHtml ident
  context


-- | An agent-flagged issue or win, in the same card as the issues beside it.
highlightCard_ :: Projects.ProjectId -> UTCTime -> Issues.HomeHighlight -> Html ()
highlightCard_ pid now h = homeCard_ div_ [id_ $ "highlight-" <> h.id.toText] do
  let (tone, label) = case h.kind of
        Issues.HKIssue -> (ErrorBadge, "Flagged issue")
        Issues.HKImprovement -> (SuccessBadge, "Improvement")
        Issues.HKInsight -> (NeutralBadge, "Insight")
  cardMeta_ (Just tone) label (maybe "Auto" (const "AI") h.conversationId) do
    highlightSource_ pid h
    span_ [class_ "ml-auto shrink-0 pe-6"] $ toHtml $ agoText now h.updatedAt
  highlightTitle_ "text-[15px] leading-snug" h
  unless (T.null h.detail) $ p_ [class_ "text-sm text-textWeak line-clamp-3 text-pretty"] $ toHtml h.detail
  dismiss_ pid h


highlightTitle_ :: Text -> Issues.HomeHighlight -> Html ()
highlightTitle_ size h = maybe title (\l -> a_ [href_ l, class_ "hover:underline underline-offset-2"] title) h.link
  where
    title = p_ [class_ $ size <> " font-medium text-textStrong line-clamp-2 break-words"] $ toHtml h.title


highlightSource_ :: Projects.ProjectId -> Issues.HomeHighlight -> Html ()
highlightSource_ pid h = span_ [class_ "inline-flex min-w-0 items-center gap-1"] do
  faSprite_ (maybe "chart-line" (const "sparkles") h.conversationId) "regular" "w-3 h-3 shrink-0"
  maybe (span_ [class_ "truncate"] $ toHtml h.source) (\c -> a_ [href_ $ threadUrl pid c, class_ "truncate hover:text-textBrand"] $ toHtml h.source) h.conversationId


dismiss_ :: Projects.ProjectId -> Issues.HomeHighlight -> Html ()
dismiss_ pid h =
  button_
    [ type_ "button"
    , Aria.label_ $ "Dismiss: " <> h.title
    , class_ "absolute top-2 right-2 rounded-lg p-1.5 text-iconNeutral opacity-0 group-hover/card:opacity-100 focus-visible:opacity-100 [@media(hover:none)]:opacity-100 hover:bg-fillHover transition-opacity cursor-pointer"
    , hxPost_ $ urls.homeHighlightDismissPost pid h.id
    , hxTarget_ $ "#highlight-" <> h.id.toText
    , hxSwap_ "outerHTML"
    ]
    $ faSprite_ "xmark" "regular" "w-3.5 h-3.5"


-- | The Slack Connect channel between this project and the Monoscope team, from the viewer's side.
data SlackConnectCard = SlackConnectCard {pid :: Projects.ProjectId, email :: Text, connect :: Maybe Integrations.SlackConnect, failure :: Maybe Integrations.SlackConnectFailure}


instance HasField "invited" SlackConnectCard Bool where
  getField c = maybe False (any (\i -> i.email == c.email && Integrations.inviteSettled i.status) . (.invites)) c.connect


instance ToHtml SlackConnectCard where
  toHtml = toHtml . slackConnectCard_
  toHtmlRaw = toHtml


instance Outcome SlackConnectCard where
  outcomeBody = toHtml
  outcomeToast c
    | c.invited = Just $ Toast SuccessToast ("Slack Connect invite sent to " <> c.email) (Just "Accept it in Slack to join the channel.") Nothing
    | otherwise = Nothing


slackConnectCard_ :: SlackConnectCard -> Html ()
slackConnectCard_ c = div_ [id_ "slack-connect-card", class_ "flex flex-wrap items-center gap-4 rounded-2xl surface-raised p-4 shadow-[0_0_0_1px_var(--color-strokeWeak)]"] do
  span_ [class_ "flex size-10 shrink-0 items-center justify-center rounded-xl bg-fillWeak"] $ faSprite_ "slack" "solid" "w-5 h-5"
  div_ [class_ "min-w-0 flex-1 flex flex-col gap-0.5"] do
    p_ [class_ "text-sm font-medium text-textStrong"] $ case c.connect of
      Just ch | c.invited -> toHtml $ "Invite to #" <> ch.channelName <> " sent to " <> c.email
      Just ch -> toHtml $ "Your team has a shared Slack channel: #" <> ch.channelName
      Nothing -> "Talk to Monoscope engineers in Slack"
    p_ [class_ "text-xs text-textWeak"] $ toHtml case (c.failure, c.connect) of
      (Just err, _) -> failureMessage err
      (_, Just ch) | Just (Integrations.InviteFailed e) <- (.status) <$> find ((== c.email) . (.email)) ch.invites -> "Your last invite failed (" <> e <> "). Try again, or email hello@monoscope.tech."
      (_, Just _) | c.invited -> "Accept it in Slack. If your workspace needs admin approval, your Slack admin gets a request."
      (_, Just _) -> "We'll send a Slack Connect invite to " <> c.email <> " so you can join your teammates and our engineers there."
      (_, Nothing)
        | demo -> "Your own projects get a private Slack Connect channel with our engineers. It isn't available on the demo project."
        | otherwise -> "A private Slack Connect channel between your team and ours for setup help, alert tuning and feature requests. We'll invite " <> c.email <> " and every project member."
  unless demo
    $ button_
      [ type_ "button"
      , class_ "btn btn-sm"
      , hxPost_ $ urls.slackConnectPost c.pid
      , hxTarget_ "#slack-connect-card"
      , hxSwap_ "outerHTML"
      , term "hx-disabled-elt" "this"
      ]
    $ case c.connect of
      Just _ | c.invited -> "Resend invite"
      _ -> "Invite me"
  whenJust (guarded (const c.invited) =<< c.connect) \ch ->
    a_ [href_ $ Integrations.slackConnectUrl ch, target_ "_blank", rel_ "noopener", class_ "btn btn-sm btn-ghost"] "Open in Slack"
  where
    demo = c.pid == Projects.demoProjectId
    failureMessage = \case
      Integrations.BotTokenUnset -> "Slack Connect isn't set up on this server yet. Email hello@monoscope.tech and we'll add you by hand."
      Integrations.SlackUnavailable retryAt -> "Slack is rate limiting us or unreachable" <> foldMap (\t -> "; try again after " <> toText (formatTime defaultTimeLocale "%H:%M UTC" t)) retryAt <> "."
      Integrations.OutsideCompany domain -> "This channel is shared by everyone at " <> domain <> ", so we only invite " <> domain <> " addresses. Ask a teammate there to add you in Slack."
      err -> "We couldn't send your invite automatically, so our team has been alerted and will invite you by hand. Slack said: " <> Integrations.failureCode err <> "."


slackConnectPostH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (System.Types.Done SlackConnectCard))
slackConnectPostH pid = do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  appCtx <- ask @AuthContext
  let email = T.toLower $ CI.original sess.user.email
  -- Rate limits and HTTP failures throw from the Slack client; the card answers with them instead.
  let unavailable retryAt e = Left (Integrations.SlackUnavailable retryAt) <$ logAttention "Slack Connect request failed" (AE.object ["project_id" AE..= pid, "error" AE..= (e :: Text)])
  result <-
    Integrations.syncProjectSlackConnect appCtx.config pid True (Just email)
      `catch` (\e@(Slack.SlackRateLimited at) -> unavailable (Just at) (show e))
      `catch` (\(e :: Slack.SlackHttpFailure) -> unavailable Nothing (show e))
      `catch` (\(e :: HttpException) -> unavailable Nothing (show e))
  connect <- Integrations.getSlackConnect pid
  done $ SlackConnectCard pid email connect $ leftToMaybe result


data HighlightDismissed = HighlightDismissed


instance Outcome HighlightDismissed


highlightDismissPostH :: Projects.ProjectId -> UUIDId "home_highlight" -> ATAuthCtx (RespHeaders (System.Types.Done HighlightDismissed))
highlightDismissPostH pid hid = do
  _ <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PEdit pid
  Issues.dismissHighlight pid hid
  done HighlightDismissed
