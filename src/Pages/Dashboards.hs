module Pages.Dashboards (
  authorizeClientSql,
  authorizeClientWidget,
  dashboardGetH,
  DashboardViewForm (..),
  dashboardViewPostH,
  InvalidViewName (..),
  SavedViews (..),
  dashboardViewDeleteH,
  dashboardViewsGetH,
  dashboardTabGetH,
  dashboardSettledPostH,
  dashboardTabRenamePatchH,
  entrypointRedirectGetH,
  dashboardUrl,
  rumRedirectH,
  DashboardGet (..),
  DashboardSettleSample (..),
  DashboardNavigation (..),
  dashboardsGetH,
  dashboardNewGetH,
  DashboardNew (..),
  DashboardsGet (..),
  DashboardFilters (..),
  dashboardsPostH,
  DashboardForm (..),
  dashboardWidgetPutH,
  dashboardWidgetReorderPatchH,
  WidgetReorderItem (..),
  dashboardDeleteH,
  dashboardRenamePatchH,
  EditRefusal (..),
  DashboardRenamed,
  LayoutSaved,
  WidgetCopied (..),
  DashboardRenameForm (..),
  dashboardDuplicatePostH,
  dashboardStarPostH,
  StarButton (..),
  DashboardBulkActionForm (..),
  DashboardBulkAction (..),
  DashboardRes (..),
  DashboardsGetD (..),
  dashboardDuplicateWidgetPostH,
  dashboardWidgetNewGetH,
  dashboardWidgetExpandGetH,
  WidgetEditor (..),
  processEagerWidget,
  stillAwaiting,
  ownWindow,
  lazyWidget,
  widgetMetrics,
  getDashAndVM,
  findTabBySlug,
  WidgetData,
  resolveDashboardParams,
  addVariableDefaults,
  dashboardBulkActionPostH,
  TabRenameForm (..),
  TabRenamed,
  -- Widget alerts
  WidgetAlertForm (..),
  widgetAlertUpsertH,
  widgetAlertDeleteH,
  widgetAlertToggleH,
  WidgetMonitorRejection (..),
  WidgetSaved (..),
  WidgetMonitorSaved (..),
  WidgetMonitorRemoved (..),
  WidgetMonitorStatus (..),
  -- SQL debug preview
  widgetSqlPreviewGetH,
  SqlPreview (..),
  widgetSqlTextGetH,
  -- YAML schema editing
  YamlForm (..),
  dashboardYamlGetH,
  DashboardYaml (..),
  dashboardSwitcherGetH,
  DashboardSwitcher (..),
  dashboardYamlPutH,
  YamlSave (..),
  apiDashboardData,
) where

import Control.Lens
import Data.Aeson qualified as AE
import Data.Char (isAlphaNum)
import Data.Default
import Data.Effectful.Hasql qualified
import Data.Effectful.UUID qualified as UUID
import Data.Effectful.Wreq qualified as Wreq
import Data.Generics.Labels ()
import Data.HashMap.Lazy qualified as HM
import Data.List (lookup)
import Data.Map qualified as Map
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Display (display)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Vector qualified as V
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, IOE, (:>))
import Effectful.Concurrent (Concurrent)
import Effectful.Concurrent.Async (concurrently, pooledForConcurrently)
import Effectful.Error.Static (Error, throwError)
import Effectful.Labeled qualified
import Effectful.Log (Log)
import Effectful.Reader.Static (Reader, ask)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Base (makeElement)
import Lucid.Htmx (hxConfirm_, hxDelete_, hxExt_, hxGet_, hxPatch_, hxPost_, hxPut_, hxSwapOob_, hxSwap_, hxTarget_, hxTrigger_, hxVals_)
import Lucid.Hyperscript (__)
import Models.Apis.Cohorts qualified as Cohorts
import Models.Apis.Issues qualified as Issues
import Models.Apis.LogQueries qualified as LogQueries
import Models.Apis.MonitorDefinitions (MonitorInput (..), compileAlertSql, keepOwnEmails, monitorFromInput, monitorToInput)
import Models.Apis.Monitors qualified as Monitors
import Models.Apis.SchemaCatalog qualified as SchemaCatalog
import Models.Projects.DashboardTemplates (Editable, ReadOnly (..), askTemplates, create, detach, duplicate, editableIn, getDashboardTemplates, loadDashboardFromVM, templateList, updateSchema, updateTags, updateTitle, withCurrentTags)
import Models.Projects.Dashboards (dashTitle)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.ProjectMembers qualified as ManageMembers
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.ServiceGraph (ServiceGraph (..), ServiceNode (..), endpointDependencyGraphForRange)
import NeatInterpolation
import OpenTelemetry.Attributes qualified as OA
import Pages.BodyWrapper
import Pages.Charts.Charts qualified as Charts
import Pages.Components (EmptyStateCfg (..), EmptyStateSize (..), FieldCfg (..), FieldSize (..), emptyState_, filterInputAttr_, formField_, primaryButton_, tagInput_)
import Pages.Components qualified as Components
import Pages.GitSync qualified as GitSyncPage
import Pages.Issues qualified as IssuesPage
import Pages.Monitors qualified as Alerts
import Pkg.Components.LogQueryBox (LogQueryBoxConfig (..), logQueryBox_)
import Pkg.Components.ServiceMap (endpointDependencyMapPanel_)
import Pkg.Components.Table (Table (..))
import Pkg.Components.Table qualified as Table
import Pkg.Components.TimePicker qualified as TimePicker
import Pkg.Components.Widget qualified as Widget
import Pkg.DeriveUtils (UUIDId (..), WrappedEnumSC (..), assetUrl)
import Pkg.Metrics qualified as Metrics
import Pkg.Parser (QueryComponents (..), SqlQueryCfg (..), TemplateLang (..), applyScopedQuery, audienceFilters, audienceKql, browserKql, constantToKQLList, constantToSQLList, defSqlQueryCfg, fillQueryTemplate, kqlConstants, mkScopedQuery, pickedVar, queryASTToComponents, replacePlaceholders, variablePresetsKQL)
import Pkg.Parser.Expr (sqlStringLit)
import Pkg.Parser.Stats (parseQueryDiagnosed, queryErrorText)
import Pkg.SchemaLearning qualified as SchemaLearning
import Relude hiding (ask)
import Servant (NoContent (..), ServerError, err302, err400, err404, errBody, errHeaders)
import Servant.API (Header)
import Servant.API.ResponseHeaders (Headers, addHeader)
import System.Config (AuthContext (..), EnvConfig (..), withDemoSlotEff)
import System.FilePath.Posix (takeDirectory)
import System.Logging qualified as Log
import System.Tracing (Tracing, withSpan_)
import System.Types
import Text.Slugify (slugify)
import UnliftIO qualified
import UnliftIO.Exception (try)
import Utils
import Web.ApiTypes qualified as ApiT
import Web.FormUrlEncoded (FromForm (..), parseUnique, toListStable)
import Web.HttpApiData (parseUrlPiece)
import Web.Links


-- | Server-rendered dashboard data: one request returns every widget on the
-- (optionally selected) tab with its query already run, so a non-browser client
-- can draw the dashboard without re-implementing constant/variable resolution
-- or firing one request per widget. This is what @monoscope dashboards render@
-- uses to paint charts in a terminal.
apiDashboardData :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> ATBaseCtx ApiT.DashboardData
apiDashboardData pid did tabM widgetM sinceM fromM toM allParams = do
  vm <- Dashboards.getDashboardByProjectId pid did `whenNothingM` ApiT.refuse (ApiT.NotFound ApiT.RDashboard)
  (_, dash) <- getDashAndVM pid did Nothing
  now <- Time.currentTime
  let timeParams = (sinceM, fromM, toM)
      allTabs = fold dash.tabs
  (dash', params) <- resolveDashboardParams Nothing pid now timeParams allParams dash
  -- No `tabs:` key means the widgets live at the top level; with tabs, an
  -- unknown --tab is a 404 rather than a silently empty render.
  (tabName, tabWidgets) <- case (allTabs, tabM) of
    ([], _) -> pure (Nothing, [])
    (t : _, Nothing) -> pure (Just t.name, t.widgets)
    (_, Just wanted) ->
      findTabBySlug allTabs wanted
        & maybe (ApiT.refuse $ ApiT.TabNotFound wanted) (\(_, t) -> pure (Just t.name, t.widgets))
  -- Most dashboards leave widget ids unset, so --widget also matches a
  -- slugified title ("p95-latency"); otherwise there'd be no way to name one.
  let matches wanted w = w.id == Just wanted || (slugify <$> w.title) == Just (slugify wanted)
      selected = filter (\w -> maybe True (`matches` w) widgetM) (dash'.widgets <> tabWidgets)
  widgets <- pooledForConcurrently selected (renderWidgetTree timeParams params)
  -- The window comes from the request, not from scraping a widget's result:
  -- every widget shares it, and a dashboard with no widgets should still say
  -- which range it was asked about.
  let (fromT, toT, _) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceM fromM toM)
  pure
    ApiT.DashboardData
      { id = did
      , title = vm.title
      , tab = tabName
      , tabs = (.name) <$> allTabs
      , since = sinceM
      , from = epochMs <$> fromT
      , to = epochMs <$> toT
      , widgets
      }
  where
    epochMs = round . (* 1000) . utcTimeToPOSIXSeconds

    renderWidgetTree :: (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Widget.Widget -> ATBaseCtx ApiT.RenderedWidget
    renderWidgetTree timeParams params w = do
      let blank = maybe True (T.null . T.strip)
      md <- if blank w.query && blank w.sql then pure def else widgetMetrics pid timeParams params w
      kids <- pooledForConcurrently (fold w.children) (renderWidgetTree timeParams params)
      pure
        ApiT.RenderedWidget
          { id = w.id
          , title = w.title
          , subtitle = w.subtitle
          , wType = w.wType
          , unit = w.unit
          , query = w.query
          , layout = w.layout
          , summarizeBy = w.summarizeBy
          , value = md.dataFloat
          , headers = V.toList md.headers
          , rows = V.toList (V.toList <$> md.dataset)
          , textRows = V.toList (V.toList <$> md.dataText)
          , stats = md.stats
          , error = md.error
          , columns = maybe [] (map (.title)) w.columns
          , children = kids
          }


folderFromPath :: Maybe Text -> Text
folderFromPath = maybe "" \path -> case takeDirectory (toString path) of
  "." -> ""
  dir -> toText dir <> "/"


-- | Git file path for a dashboard: folder (trailing slash normalized) + generated filename.
dashFilePath :: Text -> Text -> Text
dashFilePath dir title = (if T.null dir || T.last dir == '/' then dir else dir <> "/") <> GitSync.titleToFilePath title


normalizeWidgetId :: Text -> Text
normalizeWidgetId = T.replace "Expanded" ""


-- | After any dashboard change: refresh file_path/file_sha (only when the content changed;
-- template-based and repository-owned dashboards are skipped — the latter keep the provider's
-- file version until a successful push replaces it), then queue a git push if configured.
syncDashboardAndQueuePush :: Projects.ProjectId -> Dashboards.DashboardId -> ATAuthCtx ()
syncDashboardAndQueuePush pid dashId = do
  dashM <- Dashboards.getDashboardByIdUnscoped dashId
  forM_ dashM \dash -> when (isJust dash.schema && isNothing dash.gitSyncId) do
    teams <- ManageMembers.getTeamsById dash.projectId (coerce dash.teams)
    let schema = GitSync.buildSchemaWithMeta dash.schema dash.title (V.toList dash.tags) (map (.handle) teams)
        filePath = dashFilePath (folderFromPath dash.filePath) dash.title
        newSha = GitSync.computeContentSha $ GitSync.dashboardToYaml schema
    when (dash.fileSha /= Just newSha || dash.filePath /= Just filePath)
      $ void
      $ GitSync.updateDashboardGitInfo [(dashId, filePath, newSha)]
  GitSyncPage.queueGitSyncPush pid dashId


data DashboardGet = DashboardGet Projects.ProjectId Dashboards.DashboardId Dashboards.Dashboard Dashboards.DashboardVM [(Text, Maybe Text)]


instance ToHtml DashboardGet where
  toHtml (DashboardGet pid dashId dash dashVM allParams) = toHtml $ dashboardPage_ pid dashId dash dashVM allParams
  toHtmlRaw = toHtml


-- | A bounded, client-measured dashboard completion sample. The handler verifies the
-- dashboard belongs to the active project; dimensions intentionally exclude both ids.
data DashboardSettleSample = DashboardSettleSample
  { durationMs :: Int
  , responseBytes :: Int
  , navigation :: DashboardNavigation
  }
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake DashboardSettleSample


data DashboardNavigation = DashboardInitial | DashboardLink | DashboardTab
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON) via WrappedEnumSC 'Nothing "Dashboard" DashboardNavigation


dashboardSettledPostH :: Projects.ProjectId -> Dashboards.DashboardId -> DashboardSettleSample -> ATAuthCtx NoContent
dashboardSettledPostH pid dashId sample = do
  _ <- Projects.sessionAndProject pid
  _ <- Dashboards.getDashboardByProjectId pid dashId `whenNothingM` throwError err404
  let valid = sample.durationMs >= 0 && sample.durationMs <= 600000 && sample.responseBytes >= 0 && sample.responseBytes <= 50000000
      -- Experience budgets, not request timeouts: tabs must paint quickly, while an
      -- initial dashboard gets enough room for grid hydration and its first widget wave.
      (mode, budgetMs) = case sample.navigation of
        DashboardInitial -> ("initial" :: Text, 8000)
        DashboardLink -> ("link", 8000)
        DashboardTab -> ("tab", 1500)
  unless valid $ throwError err400{errBody = "invalid dashboard performance sample"}
  Metrics.recordMs Metrics.dashboardTimeToSettled (fromIntegral sample.durationMs) [("navigation", OA.toAttribute mode)]
  Metrics.recordMs Metrics.dashboardResponseBytes (fromIntegral sample.responseBytes) [("navigation", OA.toAttribute mode)]
  when (sample.durationMs > budgetMs) $ Metrics.bump Metrics.dashboardSettlementBudgetExceeded [("navigation", OA.toAttribute mode)]
  pure NoContent


-- | A rename prompt: a 'Components.floatingDialog_' of fields over Cancel / Save changes.
actionPickerModal_ :: Text -> Text -> [Attribute] -> Html () -> Html ()
actionPickerModal_ modalId title formAttrs fields =
  Components.floatingDialog_ modalId (toHtml title) ("Save", ["↵"]) (hxTrigger_ "submit" : formAttrs) fields "Save changes"


actionPickerField_ :: Text -> Text -> Text -> Text -> [Attribute] -> Html ()
actionPickerField_ label name placeholder value extra = label_ [Lucid.for_ name, class_ "flex flex-col gap-1.5 text-xs font-medium text-textStrong"] do
  toHtml label
  input_ $ [class_ "no-focus-ring h-10 w-full rounded-md border border-base-300 bg-transparent px-3 text-sm font-normal outline-none transition-[border-color,box-shadow] duration-150 placeholder:text-textDisabled focus:border-strokeBrand-strong focus:ring-2 focus:ring-strokeBrand-weak", id_ name, name_ name, placeholder_ placeholder, value_ value] <> extra


dashboardVariables_ :: Projects.ProjectId -> Dashboards.DashboardId -> [Dashboards.Variable] -> [Attribute] -> Html ()
dashboardVariables_ pid dashId variables extraAttrs = div_ ([id_ "dashboard-variables", class_ "contents"] <> extraAttrs) $ unless (null variables) do
  uiToggle_ [class_ "hidden peer/vars", id_ "dash-vars-toggle"]
  label_ [Lucid.for_ "dash-vars-toggle", class_ "md:hidden cursor-pointer text-xs text-textWeak bg-fillWeaker border border-strokeWeak rounded-lg px-2 py-1 flex items-center gap-1 peer-checked/vars:hidden"] do
    faSprite_ "filter" "regular" "w-3 h-3"
    "Filters"
  label_ [Lucid.for_ "dash-vars-toggle", class_ "md:hidden cursor-pointer text-xs text-textWeak bg-fillWeak border border-strokeWeak rounded-lg px-2 py-1 hidden peer-checked/vars:flex items-center gap-1"] do
    faSprite_ "filter" "regular" "w-3 h-3"
    "Hide Filters"
  div_ [class_ "max-md:hidden max-md:peer-checked/vars:flex flex gap-2 flex-wrap md:flex-nowrap md:shrink-0 md:has-[#dash-vars-more:checked]:flex-wrap md:has-[#dash-vars-more:checked]:shrink max-md:w-full max-md:pt-1"] do
    -- Past four variables, unset ones after the third fold behind "+N" so the tab row keeps one line.
    let folds i var = length variables > 4 && i >= 3 && all T.null var.value
        hidden = length [() | (i, var) <- zip [0 :: Int ..] variables, folds i var]
    when (hidden > 0) do
      uiToggle_ [class_ "hidden peer/more", id_ "dash-vars-more"]
      label_ [Lucid.for_ "dash-vars-more", class_ "order-last self-end h-9 px-3 inline-flex items-center rounded-lg border border-strokeWeak bg-bgRaised text-sm text-textWeak cursor-pointer hover:border-strokeStrong hover:text-textStrong peer-checked/more:hidden", Aria.label_ $ "Show " <> show hidden <> " more filters"] $ toHtml $ "+" <> show @Text hidden
    forM_ (zip [0 :: Int ..] variables) \(i, var) -> fieldset_ ([class_ $ "dash-variable max-md:w-full pl-3 pr-2.5 border border-strokeWeak bg-bgRaised rounded-lg text-sm hover:border-strokeStrong focus-within:border-strokeFocus has-[[data-invalid]]:border-strokeError-strong" <> memptyIfFalse (folds i var) " hidden peer-checked/more:block"] <> foldMap (pure . title_) var.helpText) do
      legend_ [class_ "ml-1 px-1 text-xs leading-none text-textWeak whitespace-nowrap cursor-pointer", [__|on click call (next .tagify__input).focus()|]] do
        toHtml $ fromMaybe var.key var.title
        when (var.required == Just True) $ span_ [class_ "text-textError"] (span_ [Aria.hidden_ "true"] " *" >> span_ [class_ "sr-only"] " (required)")
      let whitelist = encodeText $ map (\opt -> let v = maybeToMonoid (opt !!? 0) in AE.object ["value" AE..= v, "name" AE..= fromMaybe v (opt !!? 1)]) (fold var.options)

      div_ [class_ "flex items-center gap-2 h-7 max-md:h-9"] do
        input_
          $ [ type_ "text"
            , name_ var.key
            , class_ "dash-variable-input"
            , data_ "project-id" pid.toText
            , data_ "dashboard-id" dashId.toText
            , data_ "tagify" ""
            , data_ "tagify-whitelist" whitelist
            , data_ "tagify-enforce-whitelist" ""
            , data_ "tagify-text-prop" "name"
            , data_ "tagify-query-sql" $ foldMap (.statement) var.sql
            , data_ "tagify-sql-sig" $ fold var.sqlSig
            , -- Which store the statement belongs to. Without it the client-side
              -- refresh below re-runs a postgres-only statement (apis.endpoints)
              -- against TimeFusion and the variable silently stops updating.
              data_ "tagify-db-source" $ foldMap (display . (.source)) var.sql
            , data_ "tagify-query" $ maybeToMonoid var.query
            , data_ "tagify-reload-on-change" $ maybe "false" (T.toLower . show) var.reloadOnChange
            , value_ $ maybeToMonoid var.value
            ]
          -- Multi vars must carry NO tagify-mode attr (main.ts only sets options.mode
          -- when present); a second data_ attr would be (<>)-merged by Lucid.
          <> memptyIfFalse (var.multi /= Just True) [data_ "tagify-mode" "select"]
        faSprite_ "chevron-down" "regular" "h-3 w-3 shrink-0 text-iconNeutral pointer-events-none"


data DashboardViewForm = DashboardViewForm {name :: Text, params :: [(Text, Maybe Text)]}
  deriving stock (Generic, Show)


instance FromForm DashboardViewForm where
  fromForm form = DashboardViewForm <$> parseUnique "name" form <*> pure (filter ((/= "name") . fst) $ second Just <$> toListStable form)


data InvalidViewName = InvalidViewName
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "View name must contain 1–100 characters." InvalidViewName


-- | The saved-views menu, re-rendered after every change.
data SavedViews = SavedViews Projects.ProjectId Dashboards.DashboardId Dashboards.Dashboard Dashboards.DashboardVM [(Text, Maybe Text)]
  deriving (Outcome) via Rendered SavedViews


instance ToHtml SavedViews where
  toHtml (SavedViews pid did dash vm params) = toHtml $ dashboardViews_ pid did dash vm params []
  toHtmlRaw = toHtml


dashboardViewPostH :: Projects.ProjectId -> Dashboards.DashboardId -> DashboardViewForm -> ATAuthCtx (ActionResult InvalidViewName SavedViews)
dashboardViewPostH pid did form = act do
  let name = T.strip form.name
  if T.null name || T.length name > 100
    then pure $ Left InvalidViewName
    else Right <$> savedViewH pid did form.params (ChangeViews \dash -> Dashboards.setSavedView pid did name $ Just $ variableValues dash form.params)


dashboardViewDeleteH :: Projects.ProjectId -> Dashboards.DashboardId -> Text -> [(Text, Maybe Text)] -> ATAuthCtx (RespHeaders SavedViews)
dashboardViewDeleteH pid did name params = addRespHeaders =<< savedViewH pid did params (ChangeViews \_ -> Dashboards.setSavedView pid did name Nothing)


dashboardViewsGetH :: Projects.ProjectId -> Dashboards.DashboardId -> [(Text, Maybe Text)] -> ATAuthCtx (RespHeaders SavedViews)
dashboardViewsGetH pid did params = addRespHeaders =<< savedViewH pid did params ListViews


-- | Listing is part of reading the page; changing views is shared state, so only an editor member writes it.
data ViewsAccess = ListViews | ChangeViews (Dashboards.Dashboard -> ATAuthCtx (Maybe (V.Vector Dashboards.DashboardView)))


savedViewH :: Projects.ProjectId -> Dashboards.DashboardId -> [(Text, Maybe Text)] -> ViewsAccess -> ATAuthCtx SavedViews
savedViewH pid did params access = do
  let (authorize, viewsAfter) = case access of
        ListViews -> (void $ Projects.sessionAndProject pid, \vm _ -> pure $ Just vm.savedViews)
        ChangeViews change -> (void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid, const change)
  authorize
  (vm, dash) <- getDashAndVM pid did Nothing
  savedViews <- viewsAfter vm dash `whenNothingM` throwError err404{errBody = "Dashboard with ID not found. ID:" <> encodeUtf8 did.toText}
  pure $ SavedViews pid did dash vm{Dashboards.savedViews = savedViews} params


-- | Effective value of every dashboard variable: the @var-@ param, else its default.
variableValues :: Dashboards.Dashboard -> [(Text, Maybe Text)] -> Map Text Text
variableValues dash params = Map.fromList [(v.key, fold $ join (lookup ("var-" <> v.key) params) <|> v.value) | v <- fold dash.variables]


dashboardViews_ :: Projects.ProjectId -> Dashboards.DashboardId -> Dashboards.Dashboard -> Dashboards.DashboardVM -> [(Text, Maybe Text)] -> [Attribute] -> Html ()
dashboardViews_ pid did dash vm params extraAttrs =
  -- Variable edits only rewrite the URL client-side, so re-render to keep the active/edited state honest.
  div_ ([id_ "dashboard-views", class_ $ "flex items-center gap-2 shrink-0 " <> memptyIfFalse (isJust dash.tabs) "ml-auto max-md:ml-0", hxGet_ $ urls.dashboardViewsGet pid did [], hxTrigger_ "update-query[!event.detail?.source] from:window", hxSwap_ "outerMorph"] <> swapVals <> extraAttrs) do
    Components.savedViewsMenu_
      Components.SavedViewsMenu
        { menuId = "dashboard-views-menu"
        , active = (.name) . fst <$> (matched <|> applied)
        , edited = isNothing matched && isJust applied
        , views =
            [ Components.SavedView v.name (link $ context <> viewParams v <> [("view", Just v.name)]) (memptyIfFalse deletable $ Just ([hxConfirm_ ("Delete view " <> v.name <> "?"), hxDelete_ $ urls.dashboardViewDelete pid did v.name [(activeTabSlugKey, tab)]] <> swapAttrs))
            | (v, deletable) <- toList availableViews
            ]
        , save = hxPost_ (urls.dashboardViewPost pid did) : swapAttrs
        , saveFields = input_ [type_ "hidden", name_ activeTabSlugKey, value_ $ fromMaybe "" tab]
        , clear = link context <$ find (\(k, v) -> "var-" `T.isPrefixOf` k && not (all T.null v)) params
        }
    span_ [class_ "w-px h-6 bg-strokeWeak max-md:hidden"] ""
  where
    tab = join (lookup activeTabSlugKey params) >>= \slug -> slug <$ findTabBySlug (fold dash.tabs) slug
    navTarget = maybe WholePage (const TabPanel) tab
    link ps = let url = dashboardUrl pid did tab ps in href_ url : dashboardContentNavAttrs navTarget url
    viewParams v = [("var-" <> k, Just x) | (k, x) <- Map.toList v.variables, k `elem` map (.key) (fold dash.variables)]
    matched = find ((== variableValues dash params) . variableValues dash . viewParams . fst) availableViews
    -- The view last picked from the menu; it reads as edited once the variables drift from it.
    applied = join (lookup "view" params) >>= (`Map.lookup` availableViews)
    swapVals = [hxVals_ "js:{...Object.fromEntries(Array.from(new URLSearchParams(location.search)).filter(([key]) => key !== 'name')), ...window.getTimeRange?.()}"]
    swapAttrs = [hxTarget_ "#dashboard-views", hxSwap_ "outerHTML"] <> swapVals
    context = filter (\(k, _) -> not (any (`T.isPrefixOf` k) ["var-", "const-"]) && k `notElem` [activeTabSlugKey, "name", "expand", "view"]) params
    -- Saved views shadow same-named template views; only saved ones are deletable.
    availableViews = Map.fromList [(v.name, (v, saved)) | (saved, vs) <- [(False, fold dash.views), (True, toList vm.savedViews)], v <- vs]


dashboardPage_ :: Projects.ProjectId -> Dashboards.DashboardId -> Dashboards.Dashboard -> Dashboards.DashboardVM -> [(Text, Maybe Text)] -> Html ()
dashboardPage_ pid dashId dash dashVM allParams = do
  -- The chart runtime every widget fetches.
  forM_ ["/public/assets/deps/echarts/echarts.min.js", "/public/assets/roma-echarts.js"] \path ->
    link_ [rel_ "preload", term "as" "script", href_ $ assetUrl path]
  let dashIdText = dashId.toText
      allTabs = fold dash.tabs
      activeTabSlug = join (lookup activeTabSlugKey allParams)
      activeTabInfo = activeTabSlug >>= findTabBySlug allTabs
      activeTabIdx = maybe 0 fst activeTabInfo
      -- Slug used for content/widget-order, falling back to the first tab when unset
      renderTabSlug = dash.tabs *> (activeTabSlug <|> ((.slug) <$> listToMaybe allTabs))
      renderTab = renderTabSlug >>= findTabBySlug allTabs <&> snd
  let readOnly = dash.readOnly == Just True
  unless readOnly
    $ actionPickerModal_ "pageTitleModalId" "Edit details" [hxPatch_ (urls.dashboardRenamePatch pid dashId), hxSwap_ "innerHTML", hxTarget_ "#pageTitleText"]
    $ div_ [class_ "flex flex-col gap-3 p-3"] do
      actionPickerField_ "Dashboard title" "title" "Insert new title" (dashTitle dashVM.title) [autofocus_]
      actionPickerField_ "Folder" "fileDir" "reports/" (folderFromPath dashVM.filePath) []
      actionPickerField_ "Tags" "tags" "rum, checkout" (T.intercalate ", " $ V.toList dashVM.tags) [Aria.describedby_ "dashboard-tags-help"]
      p_ [id_ "dashboard-tags-help", class_ "text-xs text-textWeak text-pretty"] do
        "Separate tags with commas. These also highlight a product in the menu: "
        toHtml $ T.intercalate ", " (map fst dashboardSectionTags) <> "."

  when (isJust dash.tabs && not readOnly)
    $ actionPickerModal_ "tabRenameModalId" "Rename tab" [hxPatch_ (urls.dashboardTabRenamePatch pid dashId (fromMaybe "" activeTabSlug)), hxSwap_ "none"]
    $ div_ [class_ "p-3"]
    $ actionPickerField_ "Tab name" "newName" "Enter tab name" (maybe "" ((.name) . snd) activeTabInfo) [autofocus_]

  when (isJust dash.variables || isJust dash.tabs) $ div_ [class_ "flex bg-bgRaised backdrop-blur-xs max-md:px-2 px-4 py-1 md:min-h-[49px] max-md:py-0.5 gap-4 max-md:gap-2 items-center flex-wrap md:flex-nowrap sticky top-0 z-10"] do
    -- Tabs section (on the left) - now using htmx for lazy loading
    whenJust dash.tabs \tabs -> dashboardTabStrip_ pid dashId activeTabIdx (fold dash.variables) tabs allParams []

    -- Views + variables, pushed to the right (variables collapsible on mobile)
    unless (null $ fold dash.variables) $ dashboardViews_ pid dashId dash dashVM allParams []
    whenJust dash.variables \_ -> dashboardVariables_ pid dashId (Dashboards.variablesForTab dash renderTab) []
  let widgetOrderUrl = urls.dashboardWidgetReorderPatchH pid dashId renderTabSlug
      constants = constantsJson allParams

  let visibleWidgetCount = maybe (length dash.widgets) (maybe 0 (length . (.widgets)) . (!!? activeTabIdx)) dash.tabs
  section_ [class_ "h-full"] $ div_ ([class_ "mx-auto mb-20 pt-2 pb-6 max-md:pb-20 max-md:px-2 px-4 gap-3.5 w-full flex flex-col group/pg", id_ "dashboardPage", data_ "constants" constants, data_ "var-values" (varValuesJson allParams), data_ "dashboard-id" dashIdText, data_ "widget-count" (show visibleWidgetCount), data_ "settled-url" (urls.dashboardSettledPost pid dashId)] <> [data_ "read-only" "" | readOnly]) do
    -- Only warn when a constant actually ran and returned zero rows (Just []).
    -- result == Nothing means the query was skipped (nothing references it) or
    -- failed (logged separately) — neither is a "no data" condition.
    let emptyConstants = [c.key | c <- fold dash.constants, c.result == Just []]
    unless (null emptyConstants) $ div_ [class_ "alert alert-warning text-sm"] do
      faSprite_ "circle-exclamation" "regular" "w-4 h-4"
      span_ $ toHtml $ "Constants with no data: " <> T.intercalate ", " emptyConstants
    div_ [class_ "dashboard-grid-wrapper relative isolate z-0 min-h-[400px]"] do
      case dash.tabs of
        Just tabs ->
          -- Tab system with htmx lazy loading - only render active tab content.
          -- Grid re-init after a swap is the document-level listener's job (see this page's script).
          div_
            [ class_ "dashboard-tabs-container"
            , id_ "dashboard-tabs-content"
            , data_ "constants" constants
            ]
            $ whenJust (tabs !!? activeTabIdx) \activeTab ->
              -- An unanswered required variable IS the tab's content, not a modal over
              -- it. Rendering the widgets underneath meant every one of them ran with
              -- the variable interpolated to '' and reported "no data in the selected
              -- time range" — a lie about the data rather than a prompt — and dismissing
              -- the modal left that as the whole page.
              maybe (widgetCanvas_ pid dashId (Just (activeTabIdx, activeTab.slug)) activeTab.widgets) (variablePickerModal_ pid dashId renderTabSlug allParams) $ findVarToPrompt renderTab (fold dash.variables)
        Nothing -> maybe (widgetCanvas_ pid dashId Nothing (dash :: Dashboards.Dashboard).widgets) (variablePickerModal_ pid dashId activeTabSlug allParams) $ findVarToPrompt Nothing (fold dash.variables)

    -- Hidden form for widget order PATCH via HTMX (tab slug hardcoded in URL)
    unless readOnly $ widgetOrderTriggerForm_ widgetOrderUrl

    -- ?expand=<widgetId> opens the widget in the global drawer. drawerLoadAttrs_ already
    -- checks the drawer toggle and fires its change handler (body overflow + focus trap),
    -- and htmx processes the swapped content itself.
    whenJust (join $ lookup "expand" allParams) \wid ->
      div_ (hxTrigger_ "load" : drawerLoadAttrs_ (urls.dashboardWidgetExpandGet pid dashId wid Nothing)) pass


-- | The hidden form that persists a drag/resize. Every layout edit the reader makes goes
-- through it, so a failure here loses their work — and until the error handlers below it
-- did so in total silence: the widget stayed where it was dropped, and the change was gone
-- on the next load. `hx-vals` runs `buildWidgetOrder`, which throws outright if the
-- web-components bundle failed to load (a stale asset manifest after a deploy will do it),
-- and htmx swallows that into an event nothing was listening for.
widgetOrderTriggerForm_ :: Text -> Html ()
widgetOrderTriggerForm_ url =
  form_
    [ id_ "widget-order-trigger"
    , class_ "hidden"
    , hxPatch_ url
    , hxVals_ "js:{...buildWidgetOrder(getActiveGrid())}"
    , hxExt_ "json-enc"
    , hxSwap_ "none"
    , hxTrigger_ "widget-order-changed from:body"
    , -- Scoped to this form rather than a global handler: the app aborts requests on
      -- purpose elsewhere (the log detail panel uses hx-sync="this:replace"), and those
      -- must not toast.
      [__|on htmx:responseError or htmx:sendError or htmx:error
            send errorToast(value: ['Layout not saved — your change may be lost on reload.']) to document.body|]
    ]
    ""


-- | Flatten a secured-query result set into plain text rows.
queryRowsToText :: V.Vector (V.Vector AE.Value) -> [[Text]]
queryRowsToText = map (map valueToText . V.toList) . V.toList
  where
    valueToText = \case
      AE.String t -> t
      AE.Number n -> show n
      AE.Bool b -> bool "false" "true" b
      AE.Null -> ""
      v -> encodeText v


-- | Resolve one variable. @asked@ says the page itself may have to offer its options.
processVariable :: WidgetData es => Bool -> Projects.ProjectId -> UTCTime -> (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Dashboards.Variable -> Eff es Dashboards.Variable
processVariable asked pid now (sinceStr, fromDStr, toDStr) allParams variableBase = do
  secret <- (.config.apiKeyEncryptionSecretKey) <$> ask @AuthContext
  let (fromD, toD, _) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceStr fromDStr toDStr)
      variable' = Dashboards.replaceDashboardVariables pid fromD toD allParams now variableBase
      variable = variable'{Dashboards.value = maybe variable'.value (const $ pickedVar allParams variable'.key) $ lookup ("var-" <> variable'.key) allParams}
      template = (.statement) <$> variableBase.sql
      withTemplateStatement v = v & #sql .~ variableBase.sql & #query .~ variableBase.query & #sqlSig .~ (Widget.sqlSignature secret pid allParams def{Widget.sql = template, Widget.dbSource = (.source) <$> variableBase.sql} <$ template)

  -- Prefer the precomputed facet catalog (a single indexed jsonb read) over a
  -- live DISTINCT scan of the day partition — the latter blocks page render for
  -- seconds on high-volume projects (e.g. the databases-tab picker).
  facetOpts <- case variable.facetField of
    Just field -> do
      docM <- SchemaCatalog.getSummary Nothing pid
      pure $ docM >>= \(d :: SchemaLearning.SummaryDoc) -> HM.lookup field d.topValuesByField <&> \tk -> map (one . fst) $ sortWith (Down . snd) $ HM.toList tk.top
    Nothing -> pure Nothing
  -- The rendered input carries its statement so the client can re-fetch options when a
  -- parent variable changes. Handing it the *substituted* statement froze the parent's
  -- value into it ("host='frontend-proxy'"), so picking another domain re-fetched the
  -- old domain's endpoints forever. Only this function's own queries want the
  -- substitution; put the template back before the variable reaches the view.
  fmap withTemplateStatement case facetOpts of
    Just opts | not (null opts) -> pure variable{Dashboards.options = Just opts}
    -- Dependent variables (depends_on) are lazy: their options are scoped to the
    -- parent's value and can't be facet-served, so we skip the (multi-second)
    -- DISTINCT scan at render time. The client fetches the whitelist on demand
    -- (dropdown open / update-query) via /chart_data, keeping the scoped query
    -- off the page's critical path.
    -- So is any list this render has no use for: it needs one only to ask for a value, or to
    -- label the picked one. A month of Product's page lists held its page back for seconds.
    _ | isJust variable.dependsOn || (not asked && all T.null variable.value) -> pure variable
    _ -> case variable._vType of
      Dashboards.VTQuery | Just sqlQuery <- variable.sql -> do
        -- SECURITY: Use secured query execution with project_id filtering
        -- Budgeted for the same reason as the facet/dependent short-circuits above:
        -- an option list is never worth blocking the shell on.
        withRenderBudget renderQueryBudgetMicros ("variable:" <> variable.key) variable
          $ LogQueries.executeSecuredQuery pid sqlQuery 1000
          <&> \case
            Right queryResults -> variable{Dashboards.options = Just $ queryRowsToText queryResults}
            Left _ -> variable -- Return unchanged on error
      _ -> pure variable


-- | Find variable that needs to be prompted (from tab.requires or variable.required,
-- the latter only once its @dependsOn@ parent has a value). Both handlers ask this before
-- the widget phase: a prompt means the picker replaces the tab, so those results are discarded.
findVarToPrompt :: Maybe Dashboards.Tab -> [Dashboards.Variable] -> Maybe Dashboards.Variable
findVarToPrompt activeTab variables =
  (activeTab >>= (.requires) >>= \reqKey -> find (\v -> v.key == reqKey && isNothing v.value) variables)
    <|> find shouldPrompt variables
  where
    setKeys = [v.key | v <- variables, isJust v.value]
    shouldPrompt v = v.required == Just True && isNothing v.value && maybe True (`elem` setKeys) v.dependsOn


-- | Render inline variable picker (command-palette style selector)
variablePickerModal_ :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> [(Text, Maybe Text)] -> Dashboards.Variable -> Html ()
variablePickerModal_ pid dashId activeTabSlug allParams var = do
  let varTitle = fromMaybe var.key var.title
      varKey = "var-" <> var.key
      baseParams = filter (\(k, _) -> k /= varKey && k /= activeTabSlugKey) allParams
      opts = fold var.options
  -- Nothing to choose from is a different answer than "search found nothing", and a
  -- search box over an empty list reads as a broken page. Say why instead.
  div_ [class_ "var-picker-page flex flex-col items-center px-4 py-12"]
    $ if null opts
      then div_ [class_ "var-picker-none w-full max-w-lg overflow-hidden rounded-xl border border-strokeWeak bg-bgOverlay shadow-2xl"] do
        div_ [class_ "border-b border-strokeWeak px-3 py-2 text-sm font-semibold text-textStrong"] $ toHtml $ "Select " <> varTitle
        div_ [class_ "px-6 py-8 text-center"]
          $ emptyState_
            def{size = ESCompact}
            ("No " <> T.toLower varTitle <> " to choose from yet")
            "This dashboard reports on one at a time, so it has nothing to show until data arrives."
      else Components.pickerCard_
        def
          { Components.cardClass = "var-picker group/picker w-full max-w-lg"
          , Components.placeholder = "Search " <> T.toLower varTitle <> "s\x2026"
          , Components.inputAttrs = [id_ $ "var-picker-search-" <> var.key, autofocus_]
          , Components.inputTrailing = do
              span_ [class_ "badge badge-ghost badge-xs shrink-0 text-2xs text-textWeak group-has-[.htmx-request]/picker:hidden"] $ toHtml $ "Select " <> varTitle
              span_ [class_ "hidden group-has-[.htmx-request]/picker:inline-flex shrink-0 text-iconNeutral", role_ "status", Aria.label_ "Loading"] reloadSpinner_
          , Components.hints = Components.pickerHints_ "Select" False
          }
        $ Components.PickerItems "max-h-80 has-[.htmx-request]:pointer-events-none has-[.htmx-request]:[&_[role=option]:not(.htmx-request)]:opacity-40" [] do
          forM_ (zip [0 :: Int ..] opts) \(idx, opt) -> do
            let optVal = maybeToMonoid (opt !!? 0)
                optLbl = fromMaybe optVal (opt !!? 1)
                isCurrent = var.value == Just optVal
                optUrl = dashboardUrl pid dashId activeTabSlug $ baseParams <> [(varKey, Just optVal)]
            -- Boosted, not a plain href: a full navigation paints nothing for the seconds
            -- this render takes. '.htmx-request' on the anchor drives the states above.
            Components.pickerItem_
              a_
              def{Components.extraClass = "var-opt", Components.active = idx == 0, Components.selected = isCurrent}
              optLbl
              ( [ href_ optUrl
                , name_ "dashboard-variable-option"
                , data_ "variable-key" var.key
                , data_ "variable-value" optVal
                , data_ "variable-label" optLbl
                , term "hx-on:htmx:before:request" "syncDashboardVariable(this, true)"
                , term "hx-on:htmx:finally:request" "syncDashboardVariable(this, false)"
                ]
                  <> maybe navTabAttrs (const $ dashboardContentNavAttrs TabPanel optUrl) activeTabSlug
              )
          Components.pickerEmpty_ "No matching results"


-- | Wall-clock budget for a single TimeFusion-backed query run *during page render*
-- (a constant, a variable's option list, an eager widget prefill). These all used to
-- be unbounded, so a slow or wedged TF held the dashboard shell hostage: on
-- 2026-08-02 every render thread parked on TF, the three replicas grew to their 24GB
-- cap and Swarm OOM-killed them in a loop while /status timed out.
--
-- The prefill is an optimisation, never a requirement — every widget kind can fetch
-- its own data client-side (see 'withRenderBudget'). So we cap the wait and ship the
-- shell; a blown budget costs a spinner, not a page.
--
-- This is per query, and render runs three sequential phases (constants, then
-- variables, then widgets), each internally concurrent — so a total TF stall bounds
-- the shell at ~2x this plus 'widgetPrefillBudgetMicros', not 1x. Healthy TF is unaffected: these queries return in
-- milliseconds and the timeout never fires.
renderQueryBudgetMicros :: Int
renderQueryBudgetMicros = 4_000_000


-- | A tile can load itself, so it gets less: on 30 days six demo dashboards stayed blank for the
-- whole four seconds, only to have the tiles fetch their own data after all.
widgetPrefillBudgetMicros :: Int
widgetPrefillBudgetMicros = 1_000_000


-- | Run a render-time query under @budget@ microseconds, falling back to
-- @fallback@ when the budget is blown.
--
-- Every caller's fallback leaves the widget/variable/constant in its *un-prefilled*
-- state, which is exactly the state the client already knows how to recover from:
-- tables render their spinner and fire @hx-trigger=\"load\"@, stats include @load@ in
-- their trigger whenever they have no data, and charts show \"Loading chart…\" and
-- fetch on intersection when @dataset.source@ is empty. So a slow TF degrades the
-- dashboard from server-rendered to client-fetched rather than from working to down.
--
-- Abandoning the query is safe: resource-pool destroys a connection whose borrower
-- died, so we drop the connection rather than return a half-read one to the pool.
withRenderBudget :: (IOE :> es, Log :> es) => Int -> Text -> a -> Eff es a -> Eff es a
withRenderBudget budget label fallback action =
  UnliftIO.timeout budget action >>= \case
    Just a -> pure a
    Nothing ->
      Log.logWarn "Dashboard render query exceeded budget; degrading to client-side fetch" label $> fallback


-- | Process a single dashboard constant by executing its SQL or KQL query and populating the result.
-- Constants are executed once and their results are made available to all widgets.
processConstant :: forall es. WidgetData es => Projects.ProjectId -> UTCTime -> (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Dashboards.Constant -> Eff es Dashboards.Constant
processConstant pid now (sinceStr, fromDStr, toDStr) allParams constantBase = do
  let (fromD, toD, _) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceStr fromDStr toDStr)
      constant = Dashboards.replaceDashboardVariables pid fromD toD allParams now constantBase
      runQuery :: forall a. Text -> Eff es (Either Text a) -> (a -> [[Text]]) -> Eff es Dashboards.Constant
      runQuery label action toResult = do
        (res, duration) <- Log.timeAction action
        either
          (\err -> Log.logWarn ("Dashboard constant " <> label <> " query failed") (constant.key, err, duration) $> constant)
          (\val -> Log.logTrace ("Dashboard constant " <> label <> " query completed") (constant.key, duration) $> constant{Dashboards.result = Just $ toResult val})
          res
  case (constant.sql, constant.query) of
    -- SECURITY: Use secured query execution with project_id filtering
    (Just sqlQuery, _) -> runQuery "SQL" (LogQueries.executeSecuredQuery pid sqlQuery 1000) queryRowsToText
    (Nothing, Just kqlQuery) ->
      runQuery
        "KQL"
        (first (\(e :: SomeException) -> show e) <$> try (Charts.queryMetrics Nothing (Just Charts.DTText) (Just pid) (Just kqlQuery) Nothing sinceStr fromDStr toDStr Nothing Nothing allParams))
        (map V.toList . V.toList . (.dataText))
    _ -> pure constant


-- | Whether a render prefills widget data server-side. An htmx swap skips it: the shell
-- reaches the browser in about a second with skeletons that fetch themselves, instead of
-- blocking on the widget phase that dominates a dashboard render.
data Prefill = PrefillWidgets | WidgetsFetchThemselves
  deriving stock (Eq)


-- | A swap already has a painted page around it, so skeletons that fill in beat a blank
-- wait. A full load has nothing to show meanwhile, so it still prefills.
prefillFor :: Maybe Text -> Prefill
prefillFor hxRequest = if isJust hxRequest then WidgetsFetchThemselves else PrefillWidgets


-- | Process a widget and its children. Keeps sql/query @{{var-*}}@ templates intact so
-- they are interpolated at fetch time with the current URL params.
-- | SQL from the browser runs only when the server signed it for this project, with the
-- verbatim placeholder values @params@ now carry, or for an editor previewing their own:
-- otherwise a viewer, or the anonymous demo guest, could hand the executor any statement (or a
-- signed one with their own @const-*@) and only a @project_id@ substring check stood in the way.
authorizeClientSql :: Projects.ProjectId -> [(Text, Maybe Text)] -> Widget.Widget -> ATAuthCtx ()
authorizeClientSql pid params w = when (isJust $ nonEmptyT w.sql <|> nonEmptyT w.rollupSql) do
  secret <- (.config.apiKeyEncryptionSecretKey) <$> ask @AuthContext
  -- ...AtLeastMember, not ...AtLeast: the anonymous demo guest holds PEdit on the demo
  -- project, so the plain PEdit fallback let it hand the executor any statement. The Member
  -- variant 403s the shared guest, keeping unsigned raw SQL to real editors.
  unless (Widget.verifySqlSignature secret pid params w) $ void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid


-- | A client-sent widget, once 'authorizeClientSql' passes it and every widget nested in it.
-- @html@, @dataset@ and @awaitingInput@ are only ever the server's own (a render, a query result,
-- 'markAwaiting'): html is emitted raw, a signed dataset reached widget.png's renderer as trusted
-- options, and a client's awaiting flag would render a picker prompt nothing resolves. All are
-- dropped at every depth.
authorizeClientWidget :: Projects.ProjectId -> [(Text, Maybe Text)] -> Widget.Widget -> ATAuthCtx Widget.Widget
authorizeClientWidget pid params w = do
  traverse_ (authorizeClientSql pid params) $ universeOf (#children . _Just . folded) w
  pure $ transformOf (#children . _Just . traverse) ((#html .~ Nothing) . (#dataset .~ Nothing) . (#awaitingInput .~ Nothing)) w


-- | Stored SQL is signed for every reader on render ('processWidget', 'processVariable'), so a
-- write that carries any needs the principal 'authorizeClientSql' asks of unsigned SQL: not
-- the demo guest, whose PEdit would otherwise let it store a statement for the server to sign.
authorizeStoredSql :: Projects.ProjectId -> [Maybe Text] -> ATAuthCtx ()
authorizeStoredSql pid sqls = unless (all (isNothing . nonEmptyT) sqls) $ void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid


widgetSqls :: Widget.Widget -> [Maybe Text]
widgetSqls w = [s | c <- universeOf (#children . _Just . folded) w, s <- [c.sql, c.rollupSql]]


processWidget :: Prefill -> Projects.ProjectId -> UTCTime -> (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Widget.Widget -> ATAuthCtx Widget.Widget
processWidget prefill pid now timeRange allParams widgetBase = do
  secret <- (.config.apiKeyEncryptionSecretKey) <$> ask @AuthContext
  let (sinceStr, fromDStr, toDStr) = timeRange
      (fromD, toD, _) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceStr fromDStr toDStr)
      -- A logs widget bakes its query into <log-list>'s fetch URL, and
      -- /log_explorer/data substitutes nothing — so a dashboard variable has to be
      -- resolved here or the list searches for the literal "{{var-endpointHash}}".
      -- Every other type reaches /chart_data, which interpolates at fetch time.
      resolveLogsQuery
        | widgetBase.wType == Widget.WTLogs = fmap (fillQueryTemplate KqlTemplate (variablePresetsKQL def pid.toText fromD toD allParams now))
        | otherwise = Relude.id
      widget = Widget.signWidgetSql secret pid allParams $ widgetBase & #html .~ Nothing & #id %~ (<|> (slugify <$> widgetBase.title)) & #_projectId %~ (<|> Just pid) & #rawQuery .~ widgetBase.query & #query %~ fmap (replacePlaceholders kqlConstants) . resolveLogsQuery

  -- The prefill is best-effort: past the budget we hand back the widget with no
  -- html/dataset and no `eager` flag, which is precisely the shape whose renderer
  -- emits a spinner plus a self-fetch.
  widget' <-
    Metrics.timed Metrics.dashboardWidgetDuration [("type", OA.toAttribute $ toText $ show widgetBase.wType), ("prefill", OA.toAttribute $ if prefill == PrefillWidgets then ("server" :: Text) else "client")]
      $ withSpan_
        "dashboard.widget.render"
        [("monoscope.dashboard.widget.type", OA.toAttribute $ toText $ show widgetBase.wType)]
        if
          -- Waiting on a picker: nothing to run until it is set ('markAwaiting').
          | isJust widget.awaitingInput -> pure widget
          -- Server-rendered widgets first, ahead of the `eager` check. They read Postgres rather
          -- than TF, and their renderer consumes `html` directly — without it there is no
          -- client-side fetch to degrade to and a blown budget would blank the card. `eager` is a free `Maybe Bool` with no
          -- type-level tie to `wType`, so a custom dashboard can set both; ordering the
          -- guard this way makes the exclusion hold for every input, not just the
          -- built-in templates.
          | widget.wType `elem` [Widget.WTAnomalies, Widget.WTServiceMap] -> processEagerWidget pid now timeRange allParams widget
          -- Label by id, not title: untitled widgets would all log the same string.
          | widget.eager == Just True
          , prefill == PrefillWidgets ->
              withRenderBudget widgetPrefillBudgetMicros ("widget:" <> maybeToMonoid widget.id) (lazyWidget widget)
                $ processEagerWidget pid now timeRange allParams widget
          | widget.eager == Just True -> pure $ lazyWidget widget
          | otherwise -> pure widget

  -- Recursively process child widgets concurrently, inheriting the parent's dashboard id
  forOf (#children . _Just) widget' \kids ->
    pooledForConcurrently kids $ processWidget prefill pid now timeRange allParams . (#_dashboardId %~ (<|> widget'._dashboardId))


-- | Strip every trace of a server-side prefill so the widget renders as if it had
-- never been eager. @eager@ must go too: 'Widget.renderStatContent' treats the flag
-- itself as \"data is present\" and drops @load@ from its HTMX trigger, so a widget
-- left flagged-but-empty would render a spinner that never resolves.
lazyWidget :: Widget.Widget -> Widget.Widget
lazyWidget w = w & #eager .~ Nothing & #html .~ Nothing & #dataset .~ Nothing


-- | Everything the data-fetching half of the dashboard pipeline needs. Spelled
-- as a constraint row rather than 'ATAuthCtx' so the same code serves the HTML
-- handlers, the PNG export and the @/api/v1@ JSON endpoint the CLI renders from
-- (none of which have a session).
type WidgetData es = (Concurrent :> es, DB es, Effectful.Labeled.Labeled "timefusion" Data.Effectful.Hasql.Hasql :> es, Effectful.Reader.Static.Reader AuthContext :> es, Error ServerError :> es, IOE :> es, Log :> es, Time.Time :> es, Tracing :> es)


-- | The window a widget reads: its own when it carries one (a run's or report's chart, pinned to
-- the range it was saved with), else the page's. The browser's chartDataUrl applies the same rule.
ownWindow :: Widget.Widget -> (Maybe Text, Maybe Text, Maybe Text) -> (Maybe Text, Maybe Text, Maybe Text)
ownWindow widget pageRange = maybe pageRange (\(f, t) -> (Nothing, Just f, Just t)) $ (,) <$> widget.timeFrom <*> widget.timeTo


-- | Resolve table sorting and run the query with its widget's decoder.
widgetMetrics :: WidgetData es => Projects.ProjectId -> (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Widget.Widget -> Eff es Charts.MetricsData
widgetMetrics pid pageRange allParams widget =
  -- Bin at the density the widget renders at, so a server-prefilled chart and the
  -- browser's later /chart_data refetch agree on bucket width (and on cache key).
  Charts.queryMetrics widget.dbSource (Just dataType) (Just pid) query sql sinceStr fromDStr toDStr Nothing (Just $ Widget.widgetBinDensity widget.wType) allParams
  where
    (sinceStr, fromDStr, toDStr) = ownWindow widget pageRange
    (shapedQuery, dataType) = Widget.chartQuery widget
    (query, sql)
      | widget.wType `elem` [Widget.WTTable, Widget.WTTopList] = Widget.tableQuery widget (join $ lookup "table-sort" allParams)
      | otherwise = (shapedQuery, widget.sql)


processEagerWidget :: Projects.ProjectId -> UTCTime -> (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Widget.Widget -> ATAuthCtx Widget.Widget
processEagerWidget pid now pageRange allParams widget = case widget.wType of
  Widget.WTAnomalies -> do
    (issues, _) <- Issues.selectIssues pid Issues.PIssueL Issues.inboxFilters{Issues.period = "24h", Issues.hideLowSeverity = True, Issues.limit = 2}
    pure
      $ widget
      & #html
        ?~ renderText
          (div_ [class_ "flex flex-col gap-3 h-full w-full overflow-hidden"] $ forM_ issues $ IssuesPage.issueCardCompact_ pid now)
  Widget.WTTable; Widget.WTTopList -> tableWidget
  Widget.WTServiceMap -> do
    let (fromM, toM, _) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceStr fromDStr toDStr)
        endpointM = join $ lookup "var-endpointHash" allParams
        mapId = fromMaybe "endpoint-dependency-map" widget.id <> "-map"
    case endpointM of
      Nothing -> pure widget
      Just endpoint -> do
        graph <- endpointDependencyGraphForRange pid endpoint (fromMaybe now fromM) (fromMaybe now toM)
        let serviceColors = getServiceColors $ V.map (.label) $ V.filter (not . (.inferred)) graph.nodes
            serviceMapUrl = (urls.traces pid).serviceMapGetH fromDStr toDStr sinceStr Nothing (Just endpoint)
        pure
          $ widget
          & #cta ?~ Widget.WidgetCta "Open Service Map" serviceMapUrl
          & #html ?~ renderText (endpointDependencyMapPanel_ pid mapId graph serviceColors)
  -- Stat and chart widgets
  _ ->
    widgetMetrics pid timeRange allParams widget <&> \md ->
      widget & #dataset ?~ if widget.wType == Widget.WTStat then def{Widget.source = AE.Null, Widget.value = md.dataFloat} else Widget.toWidgetDataset md
  where
    timeRange@(sinceStr, fromDStr, toDStr) = ownWindow widget pageRange
    tableWidget = do
      let (query, sql) = Widget.tableQuery widget (join $ lookup "table-sort" allParams)
      tableData <- Charts.queryMetrics widget.dbSource (Just Charts.DTText) (Just pid) query sql sinceStr fromDStr toDStr Nothing Nothing allParams
      pure $ widget & #html ?~ renderText (maybe (Widget.renderTableWithDataAndParams widget tableData.headers tableData.dataText allParams) (Widget.tableError_ widget) tableData.error)


-- | 'WidgetAdded' carries the dashboard it landed on (title, url), so the toast can name and open it.
data WidgetChange = WidgetAdded Text Text | WidgetUpdated | WidgetAndMonitorUpdated
  deriving stock (Eq, Show)


-- | The saved widget is the body: the editor adopts it onto the grid.
data WidgetSaved = WidgetSaved {change :: WidgetChange, widget :: Widget.Widget}
  deriving stock (Show)


instance Outcome WidgetSaved where
  outcomeBody = toHtml . (.widget)
  outcomeToast s = Just case s.change of
    WidgetAdded title url -> Toast SuccessToast ("Added to " <> title) Nothing (Just url)
    WidgetUpdated -> "Widget updated successfully"
    WidgetAndMonitorUpdated -> "Widget and monitor updated successfully"


dashboardWidgetPutH :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Maybe Text -> Widget.Widget -> ATAuthCtx (ActionResult WidgetMonitorRejection WidgetSaved)
dashboardWidgetPutH pid dashId widgetIdM tabSlugM widget = act do
  _ <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  authorizeStoredSql pid $ widgetSqls widget
  (access, dashVM, dash) <- getDashWithAccess pid dashId Nothing
  uid <- UUID.genUUID <&> UUID.toText
  let normalizedWidgetIdM = normalizeWidgetId <$> widgetIdM
      -- A newly created widget (no id yet) also drops any centered title.
      widgetUpdated = widget{Widget.standalone = Nothing, Widget.naked = Nothing, Widget.id = Just $ fromMaybe uid normalizedWidgetIdM, Widget._centerTitle = normalizedWidgetIdM *> widget._centerTitle}
  existingMonitorM <- maybe (pure Nothing) (Monitors.queryMonitorByWidgetId pid (Just dashId)) normalizedWidgetIdM
  let synced (m :: Monitors.QueryMonitor) = (m.logQuery, m.alertThreshold, m.warningThreshold, m.alertConfig.unit, m.alertConfig.title)
  -- Everything is checked before anything is written; the monitor follows the widget, so a save it cannot follow is refused.
  sequence do
    ed <- first (const ReadOnlyDashboard) access
    -- An edit keeps the sent tab only if the widget is on it (ids repeat across tabs);
    -- a missing or stale slug falls back to where the widget actually lives.
    tabSlugM' <- case normalizedWidgetIdM of
      Nothing -> Right tabSlugM
      Just nwid ->
        let onTab slug = any (any (any (widgetMatches nwid) . universeOf (#children . _Just . folded)) . (.widgets) . snd) $ findTabBySlug (fold dash.tabs) slug
         in maybeToRight WidgetNotFound $ (mfilter onTab tabSlugM <|>) . fst <$> findWidgetInDashboard nwid dash
    monitorUpdateM <-
      join <$> forM existingMonitorM \monitor -> do
        threshold <- maybeToRight MonitorNeedsThreshold widgetUpdated.alertThreshold
        let newQuery = fromMaybe monitor.logQuery widget.query
        newSqlQuery <-
          if monitor.logQuery == newQuery
            then Right monitor.logQueryAsSql
            else first MonitorQueryInvalid $ compileAlertSql pid (monitorToInput monitor & #query .~ newQuery)
        let updated =
              (monitor :: Monitors.QueryMonitor)
                { Monitors.logQuery = newQuery
                , Monitors.logQueryAsSql = newSqlQuery
                , Monitors.alertThreshold = threshold
                , Monitors.warningThreshold = widgetUpdated.warningThreshold
                , Monitors.alertConfig = monitor.alertConfig{Monitors.unit = widgetUpdated.unit, Monitors.title = widgetMonitorTitle dashVM.title widgetUpdated.title}
                }
        pure $ updated <$ guard (synced updated /= synced monitor)
    pure do
      -- A monitor runs and notifies through operator accounts, which the demo guest never drives.
      when (isJust monitorUpdateM) $ void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
      -- The render-time tab slug comes back in the posted JSON; it must not be persisted.
      _ <- updateSchema ed (updateDashboardWidgets dash tabSlugM' normalizedWidgetIdM widgetUpdated{Widget._tabSlug = Nothing}) Nothing
      syncDashboardAndQueuePush pid dashId
      traverse_ Monitors.queryMonitorUpsert monitorUpdateM
      addTriggerEvent "closeModal" ""
      pure $ flip WidgetSaved widgetUpdated case (monitorUpdateM, normalizedWidgetIdM) of
        (Just _, _) -> WidgetAndMonitorUpdated
        (Nothing, Just _) -> WidgetUpdated
        (Nothing, Nothing) -> WidgetAdded (dashTitle dashVM.title) (dashboardUrl pid dashId tabSlugM' [])


updateDashboardWidgets :: Dashboards.Dashboard -> Maybe Text -> Maybe Text -> Widget.Widget -> Dashboards.Dashboard
updateDashboardWidgets dash tabSlugM normalizedWidgetIdM widgetUpdated =
  overDashWidgets tabSlugM (\ws -> maybe (ws <> [widgetUpdated]) (\nwid -> map (transformOf (#children . _Just . traversed) (updateWidget nwid)) ws) normalizedWidgetIdM) dash
  where
    -- An update without a query keeps the original KQL rather than losing it.
    updateWidget nwid w = if widgetMatches nwid w then widgetUpdated & #query %~ (<|> w.query) & #rawQuery %~ (<|> w.rawQuery) else w


-- | A widget is addressed either by its explicit id or by its slugified title.
widgetMatches :: Text -> Widget.Widget -> Bool
widgetMatches wid w = w.id == Just wid || maybeToMonoid (slugify <$> w.title) == wid


-- | Apply @f@ to the widget list of @tabSlugM@'s tab on a tabbed dashboard, else to the root widgets.
overDashWidgets :: Maybe Text -> ([Widget.Widget] -> [Widget.Widget]) -> Dashboards.Dashboard -> Dashboards.Dashboard
overDashWidgets tabSlugM f dash = case (tabSlugM, dash.tabs) of
  (Just slug, Just _) -> dash & #tabs . _Just . traversed . filtered ((== slug) . (.slug)) . #widgets %~ f
  _ -> dash & #widgets %~ f


data WidgetReorderItem = WidgetReorderItem
  { w :: Maybe Int
  , h :: Maybe Int
  , x :: Maybe Int
  , y :: Maybe Int
  , children :: Maybe (Map Text WidgetReorderItem)
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake WidgetReorderItem


dashboardWidgetReorderPatchH
  :: Projects.ProjectId
  -> Dashboards.DashboardId
  -> Maybe Text
  -- ^ Optional tab slug for tabbed dashboards
  -> Map Text WidgetReorderItem
  -- ^ The ordered list of widget IDs
  -> ATAuthCtx (ActionResult EditRefusal LayoutSaved)
dashboardWidgetReorderPatchH pid dashId tabSlugM widgetOrder = act do
  _ <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  withEditableDash pid dashId \ed _ dash ->
    Right <$> do
      let oldWidgets = case (tabSlugM, dash.tabs) of
            (Just slug, Just tabs) -> foldMap ((.widgets) . snd) $ findTabBySlug tabs slug
            _ -> dash.widgets
          newWidgetIds = Map.keys widgetOrder
          reorderedWidgets = reorderWidgets widgetOrder oldWidgets
          deletedWidgetIds = filter (`notElem` newWidgetIds) $ mapMaybe (.id) oldWidgets
      -- Safety: if patch has IDs but none match existing widgets, it's a stale/race request — skip
      when (null oldWidgets || Map.null widgetOrder || not (null reorderedWidgets)) do
        -- Delete alerts for removed widgets first (before updating dashboard to avoid orphaned monitors)
        unless (null deletedWidgetIds) do
          void $ monitorsNeedingMember pid \m -> m.dashboardId == Just dashId && any (`elem` deletedWidgetIds) m.widgetId
          void $ Monitors.deleteMonitorsByWidgetIds pid (Just dashId) deletedWidgetIds
        _ <- updateSchema ed (overDashWidgets tabSlugM (const reorderedWidgets) dash) Nothing
        syncDashboardAndQueuePush pid dashId
      pure LayoutSaved


-- | The project's monitors an edit would change or delete. Any at all takes a real member: the demo
-- guest edits dashboards, never the monitors on them.
monitorsNeedingMember :: Projects.ProjectId -> (Monitors.QueryMonitor -> Bool) -> ATAuthCtx [Monitors.QueryMonitor]
monitorsNeedingMember pid affected = do
  monitors <- filter affected <$> Monitors.queryMonitorsAll pid
  unless (null monitors) $ void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
  pure monitors


data LayoutSaved = LayoutSaved


instance Outcome LayoutSaved


-- | Rebuild the widget tree based solely on the reorder patch.
-- Widgets not mentioned in the patch are dropped.
reorderWidgets :: Map Text WidgetReorderItem -> [Widget.Widget] -> [Widget.Widget]
reorderWidgets patch ws = mapMaybe findAndUpdate (Map.toList patch)
  where
    widgetMap = mkWidgetMap ws

    findAndUpdate (wid, item) = do
      orig <- Map.lookup wid widgetMap
      let newLayout =
            Just
              $ fromMaybe def orig.layout
              & #x .~ (item.x <|> (orig.layout >>= (.x)))
              & #y .~ (item.y <|> (orig.layout >>= (.y)))
              & #w .~ (item.w <|> (orig.layout >>= (.w)))
              & #h .~ (item.h <|> (orig.layout >>= (.h)))
      pure
        orig
          { Widget.layout = newLayout
          , Widget.children = item.children <&> (`reorderWidgets` fold orig.children)
          }

    mkWidgetMap = Map.fromList . concatMap flatten
    flatten w = (widgetId w, w) : foldMap (concatMap flatten) w.children
    widgetId w = fromMaybe (maybeToMonoid $ slugify <$> w.title) w.id


getDashAndVM :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, Error ServerError :> es, IOE :> es, Wreq.HTTP :> es) => Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Eff es (Dashboards.DashboardVM, Dashboards.Dashboard)
getDashAndVM pid dashId fileM = (\(_, vm, dash) -> (vm, dash)) <$> getDashWithAccess pid dashId fileM


-- | The row, the dashboard it renders and whether it may be written, from one template load.
getDashWithAccess :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, Error ServerError :> es, IOE :> es, Wreq.HTTP :> es) => Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Eff es (Either ReadOnly Editable, Dashboards.DashboardVM, Dashboards.Dashboard)
getDashWithAccess pid dashId fileM =
  loadDashWithAccess pid dashId fileM `whenNothingM` throwError err404{errBody = "Dashboard with ID not found. ID:" <> encodeUtf8 dashId.toText}


loadDashWithAccess :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, Error ServerError :> es, IOE :> es, Wreq.HTTP :> es) => Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Eff es (Maybe (Either ReadOnly Editable, Dashboards.DashboardVM, Dashboards.Dashboard))
loadDashWithAccess pid dashId fileM = do
  templates <- askTemplates
  manager <- (.scrapeManager) <$> ask @AuthContext
  Dashboards.getDashboardByProjectId pid dashId >>= traverse \dashVM -> do
    dash <- maybe (pure $ fromMaybe def (loadDashboardFromVM (templateList templates) dashVM)) (Dashboards.readDashboardEndpoint manager) fileM
    pure (editableIn templates dashVM, withCurrentTags (templateList templates) dashVM, dash)


-- | Every way a dashboard edit is refused; the edit routes declare it in their types.
data EditRefusal = EditReadOnly | DashboardGone | TabGone Text | WidgetGone Text | AlertOverLimit Monitors.MonitorLimit
  deriving stock (Eq, Show)


instance Refusal EditRefusal where
  refusalMessage = \case
    EditReadOnly -> refusalMessage ReadOnly
    DashboardGone -> "This dashboard no longer exists. Reload to see the current list."
    TabGone _ -> "This tab no longer exists. Reload to see the current version."
    WidgetGone _ -> "This widget is no longer on the dashboard. Reload to see the current version."
    AlertOverLimit l -> "The alert on this widget can't be copied. " <> Monitors.monitorLimitMessage l


-- | Run a content edit; a missing or built-in read-only dashboard is refused.
withEditableDash :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, Error ServerError :> es, IOE :> es, Wreq.HTTP :> es) => Projects.ProjectId -> Dashboards.DashboardId -> (Editable -> Dashboards.DashboardVM -> Dashboards.Dashboard -> Eff es (Either EditRefusal a)) -> Eff es (Either EditRefusal a)
withEditableDash pid dashId k =
  loadDashWithAccess pid dashId Nothing >>= \case
    Nothing -> pure $ Left DashboardGone
    Just (access, vm, dash) -> whenRight (Left EditReadOnly) access \ed -> k ed vm dash


-- | Page shell shared by the dashboard and dashboard-tab handlers.
-- @tabM@ is @Just (slug, name)@ on tab pages, enabling the tab breadcrumb + rename modal.
-- A read-only dashboard offers a copy in place of every edit.
dashboardBWConf :: BWConfig -> Projects.ProjectId -> Dashboards.DashboardVM -> Dashboards.Dashboard -> Maybe (Text, Maybe Text) -> Maybe (Text, Text) -> FreeTierStatus -> BWConfig
dashboardBWConf bw pid dashVM dash tabM currentRange freeTierStatus =
  bw
    { prePageTitle = Just "Dashboards"
    , menuItem = dashboardSection $ V.toList dashVM.tags
    , pageTitle = dashTitle dashVM.title
    , -- The title switches dashboards; renames live in the ⋯ menu, and the tab strip names the tab.
      pageTitleSwitcherUrl = Just $ urls.dashboardSwitcherGet pid dashId
    , freeTierStatus = freeTierStatus
    , serviceOptions = V.empty
    , pageActions = Just $ div_ [class_ "flex gap-3 max-md:gap-1 items-center"] do
        TimePicker.liveDataControls_ Nothing currentRange Nothing TimePicker.RefreshOnly
        dashboardActions_
    , docsLink = Just "https://monoscopehq.com/docs/dashboard/dashboard-pages/dashboard/"
    }
  where
    dashId = dashVM.id
    readOnly = dash.readOnly == Just True
    tabSlugM = fst <$> tabM
    duplicate_ cls = button_ [class_ cls, hxPost_ (urls.dashboardDuplicatePost pid dashId), hxSwap_ "none", data_ "tippy-content" "Creates a copy of this dashboard"]
    dashboardActions_ = bool editActions_ readOnlyActions_ readOnly
    readOnlyActions_ = div_ [class_ "flex items-center gap-2"] do
      span_ [class_ "text-fillDisabled max-md:hidden"] "|"
      span_ [class_ "inline-flex items-center gap-1.5 text-sm text-textWeak max-md:hidden", data_ "tippy-content" "Built-in dashboards always show the latest version we ship"] do
        faSprite_ "lock" "regular" "w-3 h-3"
        "Read-only"
      duplicate_ "btn btn-sm btn-primary max-md:min-h-11" do
        faSprite_ "copy" "regular" "w-3 h-3"
        "Duplicate to edit"
    editActions_ = div_ [class_ "flex items-center"] do
      span_ [class_ "text-fillDisabled mr-2 max-md:hidden"] "|"
      let editorUrl = urls.dashboardWidgetNewGet pid dashId tabSlugM (fst <$> currentRange) (snd <$> currentRange)
      Components.drawer_ "page-data-drawer" False (Just editorUrl) Nothing $ span_ [class_ "inline-flex items-center gap-1.5 text-iconNeutral cursor-pointer p-2 hover:bg-fillWeak rounded-lg tap-target max-md:min-h-11 max-md:min-w-11", Aria.label_ "Add a new widget", data_ "tippy-content" "Add a new widget"] do
        faSprite_ "plus" "regular" "w-3 h-3"
        span_ [class_ "hidden max-md:inline text-sm"] "Add widget"
      div_ [class_ "max-md:hidden"] yamlEditorDrawer_
      let dashActionsPop = "dash-actions-" <> dashId.toText
      div_ [class_ "inline-block"]
        $ Components.actionMenu_
          dashActionsPop
          False
          [class_ "text-iconNeutral cursor-pointer p-2 hover:bg-fillWeak rounded-lg tap-target", Aria.label_ "Open context menu", data_ "tippy-content" "Context Menu"]
          (faSprite_ "ellipsis" "regular" "w-4 h-4")
          [class_ "menu-md rounded-box p-2 w-52 leading-none"]
        $ do
          li_ $ Components.dialogTrigger_ "pageTitleModalId" [class_ "p-2 w-full text-left"] "Edit details"
          when (isJust tabSlugM) $ li_ $ Components.dialogTrigger_ "tabRenameModalId" [class_ "p-2 w-full text-left"] "Rename tab"
          li_ $ duplicate_ "p-2 w-full text-left" "Duplicate dashboard"
          li_ $ label_ [Lucid.for_ "yaml-editor-drawer", class_ "p-2", data_ "tippy-content" "View and edit the dashboard schema as YAML"] "Edit YAML"
          li_ $ a_ [href_ (urls.dashboardRepositoryGet pid dashId), class_ "p-2"] "Repository sync"
          li_ $ button_ [class_ "p-2 w-full text-left text-textError", hxDelete_ (urls.dashboardDelete pid dashId), hxSwap_ "none", hxConfirm_ "Are you sure you want to delete this dashboard? This action cannot be undone.", data_ "tippy-content" "Permanently deletes this dashboard"] "Delete dashboard"
      where
        yamlEditorDrawer_ =
          let drawerId = "yaml-editor-drawer"
           in Components.drawerShell_
                drawerId
                False
                mempty
                [style_ "width: min(90vw, 1000px)", class_ "pointer-events-auto bg-bgRaised h-full overflow-hidden flex flex-col", Aria.label_ "Edit Dashboard Schema"]
                do
                  div_ [class_ "flex justify-between items-center p-4 border-b border-strokeWeak shrink-0"] do
                    h2_ [class_ "text-lg font-semibold"] "Edit Dashboard Schema"
                    div_ [class_ "flex items-center gap-2"] do
                      label_ [class_ "btn btn-sm cursor-pointer", Lucid.for_ "yaml-import-input"] do
                        faSprite_ "upload" "regular" "w-3 h-3 mr-1"
                        "Import"
                      input_ [id_ "yaml-import-input", type_ "file", accept_ ".yaml,.yml", class_ "hidden", term "hx-on:change" "yamlEditorImport(this.files[0]); this.value = ''"]
                      button_ [class_ "btn btn-sm", term "hx-on:click" "yamlEditorExport()"] do
                        faSprite_ "download" "regular" "w-3 h-3 mr-1"
                        "Export"
                      label_ [class_ "btn btn-ghost btn-sm", Aria.label_ "Close YAML editor", Lucid.for_ drawerId] $ faSprite_ "xmark" "regular" "w-3 h-3"
                  div_ [class_ "flex-1 overflow-hidden", id_ "yaml-editor-wrapper", hxGet_ (urls.dashboardYamlGet pid dashId), hxTrigger_ "intersect once", hxTarget_ "#yaml-editor-content"] do
                    div_ [id_ "yaml-editor-content", class_ "h-full flex items-center justify-center"] $ loadingIndicator_ LdMD LdDots
                  div_ [class_ "p-4 border-t border-strokeWeak flex justify-between items-center shrink-0"] do
                    div_ [id_ "yaml-status", class_ "text-sm"] ""
                    button_ [class_ "btn btn-primary", hxPut_ (urls.dashboardYamlPut pid dashId), hxTarget_ "#yaml-status", hxVals_ "js:{yaml: window.yamlEditor?.getValue() || ''}"] "Save Changes"


dashboardGetH :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> ATAuthCtx (RespHeaders (PageCtx DashboardGet))
dashboardGetH pid dashId fileM fromDStr toDStr sinceStr hxRequest allParams = do
  Metrics.timed Metrics.dashboardShellDuration [("navigation", OA.toAttribute ("initial" :: Text))]
    $ withSpan_ "dashboard.render" [("monoscope.dashboard.navigation", OA.toAttribute ("initial" :: Text))]
    $ do
      let prefill = prefillFor hxRequest
      (session, project, bw) <- mkPageCtx pid
      now <- Time.currentTime
      let (_fromD, _toD, currentRange) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceStr fromDStr toDStr)
          scopedParams = dashboardScopedParams session.environment allParams

      -- A remote ?file= dashboard is rendered (and its SQL signed and run) as if the server wrote
      -- it, so loading one is an editor's preview, not a viewer's: a viewer, or the anonymous
      -- demo guest (PEdit on the demo, hence ...AtLeastMember), could otherwise run any SQL through it.
      whenJust fileM \_ -> void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
      (dashVM, dash) <- getDashAndVM pid dashId fileM
      Projects.recordView session.user.id pid Projects.VKDashboard dashId.toText dashVM.title (dashboardUrl pid dashId Nothing [])

      -- Deep links to a widget must open its tab, rather than the default tab.
      case (join (lookup "expand" allParams) >>= \wid -> fst =<< findWidgetInDashboard wid dash) <|> (join (lookup "tab" allParams) >>= \slug -> slug <$ findTabBySlug (fold dash.tabs) slug) <|> (slugify . (.name) <$> (dash.tabs >>= viaNonEmpty head)) of
        Just tabSlug -> do
          let redirectUrl = dashboardUrl pid dashId (Just tabSlug) allParams
          throwError $ err302{errHeaders = [("Location", encodeUtf8 redirectUrl)]}
        Nothing -> do
          -- No tabs - render the dashboard normally (existing behavior for non-tabbed dashboards)
          let timeParams = (sinceStr, fromDStr, toDStr)
          (dash', allParamsWithConstants) <- resolveDashboardParams Nothing pid now timeParams scopedParams dash
          dash'' <-
            if isJust $ findVarToPrompt Nothing (fold dash'.variables)
              then pure dash'
              else forOf #widgets dash' $ processDashWidgets prefill pid dashId now timeParams (fold dash'.variables) allParamsWithConstants

          bwconf <- dashboardBWConf bw pid dashVM dash Nothing currentRange <$> checkFreeTierStatus pid project.paymentPlan
          addRespHeaders $ PageCtx bwconf $ DashboardGet pid dashId dash'' dashVM allParamsWithConstants


-- | The resolved @const-*@ params a swapped panel's widgets substitute into their queries.
constantsJson :: [(Text, Maybe Text)] -> Text
constantsJson params = encodeText $ HM.fromList [(k, fromMaybe "" v) | (k, v) <- params, "const-" `T.isPrefixOf` k]


-- | The variable values a render ran with, defaults included. The browser adds any the URL lacks,
-- because every refetch, picker and shared link reads the URL.
varValuesJson :: [(Text, Maybe Text)] -> Text
varValuesJson params = encodeText $ HM.fromList [(k, v) | (k, Just v) <- params, "var-" `T.isPrefixOf` k, not (T.null v)]


widgetMonitorTitle :: Text -> Maybe Text -> Text
widgetMonitorTitle dashboardTitle widgetTitle = fromMaybe "Widget" (mfilter (not . T.null) $ T.strip <$> widgetTitle) <> " · " <> dashboardTitle


widgetMonitorStatus_ :: Projects.ProjectId -> Text -> Text -> Maybe Dashboards.DashboardId -> Maybe Monitors.QueryMonitor -> Html ()
widgetMonitorStatus_ pid statusId widgetId dashboardIdM monitorM = div_ [id_ statusId, class_ "flex items-center justify-between gap-3 rounded-xl border border-strokeWeak bg-fillWeaker p-4"] do
  div_ [] do
    h4_ [class_ "font-medium text-textStrong"] $ case monitorM of
      Nothing -> "No monitor"
      Just monitor -> if isJust monitor.deactivatedAt then "Paused monitor" else "Active monitor"
    p_ [class_ "text-xs text-textWeak"] "Check this query and alert when a chart threshold is crossed."
  whenJust monitorM \monitor ->
    button_
      [ type_ "button"
      , class_ "btn btn-ghost btn-sm shrink-0"
      , hxPost_ $ urls.widgetAlertToggle pid widgetId dashboardIdM
      , hxTarget_ $ "#" <> statusId
      , hxSwap_ "outerHTML"
      ]
      $ if isJust monitor.deactivatedAt then "Resume monitor" else "Pause monitor"


instance ToHtml WidgetEditor where
  toHtmlRaw = toHtml
  toHtml (WidgetEditor pid paymentPlan dashId tabSlugM currentRange existingWidgetM monitorM teams activeTab readOnly) = toHtml @(Html ()) $ with (makeElement "widget-editor") [class_ "widget-editor block group/wgtexp min-h-full pb-6"] do
    let isNewWidget = isNothing existingWidgetM
        effectiveActiveTab = if isNewWidget then EditTab else activeTab
        defaultWidget =
          (def :: Widget.Widget)
            { Widget.wType = Widget.WTTimeseries
            , Widget.id = Just "newWidget"
            , Widget.standalone = Just True
            , Widget.naked = Just True
            , Widget.title = Just "New Widget"
            , Widget.hideSubtitle = Just True
            , Widget.query = Nothing
            , Widget.unit = Just "ms"
            , Widget._projectId = Just pid
            , Widget._dashboardId = Just dashId.toText
            , Widget.layout = Just $ def{Widget.w = Just 3, Widget.h = Just 3}
            }
        widgetBase = fromMaybe defaultWidget existingWidgetM
        widgetToUse = widgetBase{Widget.id = Just $ maybeToMonoid widgetBase.id <> "Expanded", Widget.standalone = Just True, Widget.naked = Just True}
        isThresholdChart = widgetToUse.wType `elem` [Widget.WTTimeseries, Widget.WTTimeseriesLine, Widget.WTTimeseriesStat]
        -- Element ids are derived from the widget id to prevent conflicts
        wid = maybeToMonoid widgetToUse.id
        sourceWid = normalizeWidgetId wid
        sourceWidJson = scriptJson sourceWid
        -- Spliced into the JS and hyperscript strings below, so only identifier characters.
        widPrefix = "id" <> T.take 8 (T.filter (\c -> isAlphaNum c || c `elem` ['_', '-']) wid)
        widgetFormId = widPrefix <> "-widget-form"
        monitorToggleId = widPrefix <> "-monitor-toggle"
        monitorSectionId = widPrefix <> "-monitor-settings"
        widgetPreviewId = widPrefix <> "-widget-preview"
        widgetTitleInputId = widPrefix <> "-widget-title-input"
        drawerStateCheckbox = if isJust existingWidgetM then "global-data-drawer" else "page-data-drawer"
        alertFormId = widPrefix <> "-alert-form"
        alertEndpoint = urls.widgetAlertUpsert pid sourceWid (Just dashId)
        widgetJSON = scriptJson widgetToUse
        thresholdField_ key label inputName value color required =
          Components.formField_
            Components.FieldSm
            def
              { Components.inputType = "number"
              , Components.value = maybe "" show value
              , Components.dot = Just color
              , Components.extraAttrs =
                  [ step_ "any"
                  , term "hx-on:input" $ "widgetJSON." <> key <> " = this.value || null"
                  , term "hx-on:change" $ "widgetJSON." <> key <> " = this.value === '' ? null : Number(this.value); htmx.trigger(document.getElementById('" <> widgetPreviewId <> "'), 'update-widget')"
                  ]
                    <> [term "hx-live:value" $ "widgetJSON." <> key <> " ?? ''" | not isNewWidget]
              }
            label
            inputName
            required
            Nothing
        widgetTitleValue = "document.getElementById('" <> widgetTitleInputId <> "').value"
        numberedStep_ :: Int -> Text -> Html () -> Html ()
        numberedStep_ n title content = section_ [class_ "space-y-2.5"] do
          div_ [class_ "flex items-center gap-3"] do
            span_ [class_ "inline-flex size-6 shrink-0 items-center justify-center rounded-full bg-fillWeak text-xs font-semibold tabular-nums text-textStrong"] $ toHtml (show n)
            strong_ [class_ "text-sm font-semibold text-textStrong"] $ toHtml title
          content

    form_
      [ class_ "hidden"
      , id_ widgetFormId
      , hxPut_ $ urls.dashboardWidgetPut pid dashId (fold . (.id) <$> existingWidgetM) tabSlugM
      , hxVals_ $ "js:{...widgetJSON, title: " <> widgetTitleValue <> ", query: document.querySelector('#filterElement').getValue()" <> if isThresholdChart then ", unit: document.getElementById('widgetUnit').value || null, warning_threshold: document.getElementById('widgetWarningThreshold').value === '' ? null : Number(document.getElementById('widgetWarningThreshold').value), alert_threshold: document.getElementById('widgetAlertThreshold').value === '' ? null : Number(document.getElementById('widgetAlertThreshold').value), show_threshold_lines: document.getElementById('widgetShowThresholdLines').value}" else "}"
      , hxExt_ "json-enc"
      , data_ "form-mode" $ if isNewWidget then "new" else "edit"
      , hxTarget_ ("#" <> widgetFormId)
      , hxTrigger_ "submit"
      , term
          "_"
          [text| on htmx:before:request 
              set widgetJSON.title to #{'${widgetTitleInputId}'}.value then 
              if not widgetJSON.id
                gridStackInstance.removeWidget('#add_a_widget_label', true, false)
              end
          |]
      , term
          "hx-on:htmx:before:swap"
          [text|
          if (event.detail.ctx.response.status >= 400) return;
          event.preventDefault();
          window.adoptDashboardWidget(event.detail.ctx.text, this.dataset.formMode === 'new' ? null : document.getElementById(${sourceWidJson} + '_widgetEl'));
        |]
      ]
      ""

    -- Keep the task controls available while the editor scrolls. The preview belongs to
    -- the workspace below rather than this toolbar, so its height is independent of the
    -- drawer width.
    let widgetTypeAttr = case widgetToUse.wType of
          Widget.WTTable -> "table"
          Widget.WTStat; Widget.WTTimeseriesStat -> "stat"
          _ -> "chart"
    div_
      [class_ "widget-editor-header sticky top-0 z-20 -mx-8 border-b border-strokeWeak bg-bgRaised px-8 py-2.5 shadow-xs max-lg:-mx-6 max-lg:px-6 max-md:-mx-4 max-md:px-4 [@media(max-height:48rem)]:py-2"]
      do
        div_ [class_ "flex min-h-8 items-center justify-between gap-4 max-md:flex-wrap max-md:gap-2"] do
          if isNewWidget
            then h2_ [class_ "text-base font-semibold text-textStrong max-md:order-1 max-md:w-full"] "Add a widget"
            else div_ [class_ "min-w-0 max-md:order-1 max-md:w-full"] do
              div_ [class_ "tabs tabs-box tabs-outline"] do
                let mkTab tabName clsAttr label isActive = label_ [role_ "tab", class_ "tab has-[:checked]:tab-active focus-within:outline-2 focus-within:outline-offset-2 focus-within:outline-strokeFocus"] do
                      input_
                        $ [ type_ "radio"
                          , value_ tabName
                          , clsAttr
                          , id_ $ widPrefix <> "-tab-" <> T.toLower tabName
                          , name_ $ wid <> "-drawer-tab"
                          ]
                        <> [checked_ | isActive]
                      toHtml @Text label
                -- A built-in dashboard's widget can be read, not changed or monitored in place.
                mkTab "Edit" (class_ "sr-only page-drawer-tab-edit") (bool "Edit" "Query" readOnly) (readOnly || effectiveActiveTab == EditTab)
                unless readOnly $ mkTab "Monitors" (class_ "sr-only page-drawer-tab-monitors") "Monitors" (effectiveActiveTab == AlertsTab)

          div_ [class_ "ml-auto flex shrink-0 items-center gap-3 max-md:contents"] do
            div_ [class_ "flex shrink-0 items-center gap-3 max-md:order-3 max-md:w-full max-md:overflow-x-auto"] do
              TimePicker.liveDataControls_ Nothing currentRange (Just "widget") TimePicker.RefreshOnly
              div_ [class_ "h-5 w-px bg-strokeWeak max-md:hidden"] ""
            div_ [class_ "flex shrink-0 items-center gap-2 max-md:order-2 max-md:w-full max-md:justify-between"] do
              if isNewWidget
                then do
                  button_ [class_ "btn btn-primary btn-sm max-md:min-h-11 group-has-[.new-widget-monitor:checked]/wgtexp:hidden", type_ "submit", form_ widgetFormId] "Add widget"
                  button_
                    [ id_ $ widPrefix <> "-add-monitor-button"
                    , class_ "btn btn-primary btn-sm max-md:min-h-11 hidden group-has-[.new-widget-monitor:checked]/wgtexp:inline-flex"
                    , type_ "submit"
                    , form_ alertFormId
                    , onclick_ [text|if (!document.querySelector('#filterElement').getValue().trim()) { document.getElementById('${widPrefix}-monitor-query-hint').hidden = false; document.querySelector('#filterElement .cm-content').focus(); event.preventDefault(); }|]
                    ]
                    "Add widget and monitor"
                else
                  if readOnly
                    then span_ [class_ "hidden group-has-[.page-drawer-tab-edit:checked]/wgtexp:inline-flex items-center gap-1.5 text-sm text-textWeak", data_ "tippy-content" "Built-in dashboards always show the latest version we ship; duplicate the dashboard to change it"] do
                      faSprite_ "lock" "regular" "w-3 h-3"
                      "Read-only"
                    else button_ [class_ "btn btn-primary btn-sm max-md:min-h-11 hidden group-has-[.page-drawer-tab-edit:checked]/wgtexp:inline-flex", type_ "submit", form_ widgetFormId] "Save widget"
              unless (isNewWidget || readOnly) $ when (maybe False (not . T.null . T.strip) widgetToUse.query) $ button_ [class_ "btn btn-primary btn-sm hidden group-has-[.page-drawer-tab-monitors:checked]/wgtexp:inline-flex max-md:min-h-11", type_ "submit", form_ $ widPrefix <> "-alert-form"] $ if isJust monitorM then "Save monitor" else "Create monitor"
              label_
                [ Lucid.for_ drawerStateCheckbox
                , role_ "button"
                , tabindex_ "0"
                , Components.keyboardActivateAttr_
                , Aria.label_ "Close drawer"
                , data_ "drawer-close-primary" ""
                , class_ "btn btn-sm btn-square btn-ghost text-iconNeutral transition-[color,background-color,scale] hover:bg-fillWeak hover:text-iconBrand active:scale-[0.96] max-md:min-h-11 max-md:min-w-11"
                ]
                $ faSprite_ "xmark" "regular" "size-3.5"

    div_ [class_ "mt-4 grid items-start gap-4 pb-4 [@media(max-height:48rem)]:mt-3 [@media(max-height:48rem)]:gap-3"] do
      section_ [class_ "widget-preview sticky z-10 min-w-0 rounded-xl border border-strokeWeak bg-bgRaised p-3 shadow-sm [@media(max-height:48rem)]:p-2"] do
        div_ [class_ "widget-preview-heading flex items-center justify-between gap-4"] do
          h3_ [class_ "text-sm font-semibold text-textStrong"] "Preview"
        -- Budget the preview from the remaining viewport height. The lower bound keeps
        -- charts legible on short screens; the panel can still scroll when logs need more.
        div_ [class_ "widget-preview-container h-[clamp(10rem,calc(100dvh-32rem),18rem)] group-has-[#viz-logs:checked]/wgtexp:h-[clamp(14rem,calc(100dvh-28rem),23rem)] w-full overflow-hidden rounded-lg border border-strokeWeak bg-fillWeaker", data_ "widget-type" widgetTypeAttr] do
          div_
            [ id_ widgetPreviewId
            , class_ "h-full w-full overflow-hidden"
            , hxPost_ (urls.widgetPost pid Nothing Nothing Nothing)
            , hxTrigger_ "intersect once, update-widget"
            , term "hx-sync" "this:replace"
            , hxTarget_ "this"
            , hxSwap_ "innerHTML"
            , hxVals_ "js:{...widgetJSON}"
            , hxExt_ "json-enc"
            , term
                "_"
                [text| on 'update-widget-query'
                     set widgetJSON.query to event.detail.value then
                     set widgetJSON.title to #{'${widgetTitleInputId}'}.value then
                     trigger 'update-widget' on me |]
            ]
            Components.chartSkeleton_
          script_
            [text| var widgetJSON = ${widgetJSON};
                   { const p = new URLSearchParams(location.search), since = p.get('since'), from = p.get('from'), to = p.get('to');
                     if (since || (from && to)) window.updateTimePicker({since, from, to}, {targetPr: 'widget', skipSetParams: true}); } |]

      div_
        [ class_
            $ "rounded-xl border border-strokeWeak bg-bgRaised p-4 [@media(max-height:48rem)]:p-3"
            <> if isNewWidget then "" else " hidden group-has-[.page-drawer-tab-edit:checked]/wgtexp:block"
        ]
        do
          div_ [class_ "space-y-5 [@media(max-height:48rem)]:space-y-4"] do
            numberedStep_ 1 "Configure query" $ div_ [class_ "flex min-w-0 flex-col gap-3"] do
              when isNewWidget $ p_ [id_ $ widPrefix <> "-monitor-query-hint", hidden_ "", class_ "text-xs text-textError"] "Enter a KQL query to create a monitor."
              logQueryBox_
                LogQueryBoxConfig
                  { pid = pid
                  , currentRange = Nothing
                  , source = Nothing
                  , targetSpan = Nothing
                  , query = widgetToUse.rawQuery <|> widgetToUse.query
                  , -- A new widget starts as a chart: a log table is the most expensive thing on a
                    -- dashboard. Types no tab offers (table, stat, …) check none, so the widget keeps
                    -- its own type instead of saving as a bar chart.
                    vizType = if isNewWidget then Just Widget.VizTimeseries else find ((== Just widgetToUse.wType) . Widget.vizWidget) [minBound ..]
                  , updateUrl = False
                  , targetWidgetPreview = Just widgetPreviewId
                  , alert = False
                  , sessionSort = LogQueries.SortLastSeen
                  , patternSelected = Nothing
                  , mobileExtra = Nothing
                  , parseError = Nothing
                  }
              Components.disclosure_ [class_ "text-xs text-textWeak"] "transition-colors hover:text-textStrong" "Show generated SQL"
                $ div_
                  [ id_ $ widPrefix <> "-sql-preview"
                  , hxGet_ $ urls.widgetSqlPreview pid Nothing (Just dashId.toText) Nothing Nothing Nothing
                  , hxVals_ "js:{query: widgetJSON.raw_query || widgetJSON.query}"
                  , hxTrigger_ "toggle from:closest details"
                  , hxSwap_ "innerHTML"
                  ]
                  (loadingIndicator_ LdXS LdSpinner)

            numberedStep_ 2 "Name your widget"
              $ div_ [class_ "max-w-xl"]
              $ Components.formField_
                Components.FieldSm
                def
                  { Components.value = fromMaybe "" widgetToUse.title
                  , Components.placeholder = "Throughput"
                  , Components.extraAttrs =
                      [ term
                          "_"
                          [text|on input set widgetJSON.title to my value
                     on change trigger 'update-widget' on #{'${widgetPreviewId}'}|]
                      ]
                  }
                "Widget name"
                widgetTitleInputId
                True
                Nothing

            when isThresholdChart
              $ section_ [class_ $ "max-w-3xl" <> if isNewWidget then " group-has-[.new-widget-monitor:checked]/wgtexp:hidden" else ""]
              $ Components.panel_
                (Components.Collapsible $ isJust widgetToUse.warningThreshold || isJust widgetToUse.alertThreshold || isJust monitorM)
                def{Components.subtitle = Just "Optional", Components.leading = Just $ span_ [class_ "inline-flex size-6 shrink-0 items-center justify-center rounded-full bg-fillWeak text-xs font-semibold tabular-nums text-textStrong"] "3"}
                "Chart thresholds"
              $ div_ [class_ "space-y-3 border-t border-strokeWeak pt-3"] do
                p_ [class_ "text-xs text-textWeak"] "Limits shown on the chart, even without a monitor."
                when (isJust monitorM) $ p_ [class_ "text-xs text-textWarning"] "This monitor uses these thresholds. Saving changes will also change when it alerts."
                div_ [class_ "max-w-xs"]
                  $ Components.formField_ Components.FieldSm def{Components.value = fromMaybe "" widgetToUse.unit, Components.placeholder = "e.g. ms, requests/s", Components.extraAttrs = [term "hx-on:input" "widgetJSON.unit = this.value || null", term "hx-on:change" [text|htmx.trigger(document.getElementById('${widgetPreviewId}'), 'update-widget')|]] <> [term "hx-live:value" "widgetJSON.unit ?? ''" | not isNewWidget]} "Measurement unit" "widgetUnit" False Nothing
                div_ [class_ "grid grid-cols-1 gap-3 sm:grid-cols-2"] do
                  thresholdField_ "warning_threshold" "Warning threshold" "widgetWarningThreshold" widgetToUse.warningThreshold "bg-fillWarning-strong" False
                  thresholdField_ "alert_threshold" "Alert threshold" "widgetAlertThreshold" widgetToUse.alertThreshold "bg-fillError-strong" False
                div_ [class_ "max-w-xs", term "hx-on:change" [text|widgetJSON.show_threshold_lines = event.target.value; htmx.trigger(document.getElementById('${widgetPreviewId}'), 'update-widget')|]]
                  $ Components.formSelectField_ Components.FieldSm "Show threshold lines" "widgetShowThresholdLines" False
                  $ Components.options_ (Just $ maybe "always" display widgetToUse.showThresholdLines) [("always", "Always"), ("on_breach", "Only when breached"), ("never", "Never")]

            when isNewWidget $ label_ [Lucid.for_ monitorToggleId, class_ "flex cursor-pointer items-center justify-between gap-4 rounded-xl border border-strokeWeak bg-fillWeaker p-4 hover:bg-fillWeak has-[:checked]:border-strokeBrand-strong has-[:checked]:bg-fillBrand-weak"] do
              div_ [class_ "space-y-1"] do
                strong_ [class_ "text-sm font-semibold text-textStrong"] "Create a monitor"
                p_ [class_ "text-xs text-textWeak"] "Get alerts when this widget crosses a threshold."
              uiToggle_ [id_ monitorToggleId, class_ "toggle toggle-sm toggle-primary new-widget-monitor", Aria.label_ "Create a monitor", onchange_ $ "for (const [widget, monitor] of [['widgetAlertThreshold', 'alertThreshold'], ['widgetWarningThreshold', 'warningThreshold'], ['widgetUnit', 'unit']]) document.getElementById(this.checked ? monitor : widget).value = document.getElementById(this.checked ? widget : monitor).value; if (this.checked) requestAnimationFrame(() => document.getElementById('" <> monitorSectionId <> "').scrollIntoView({block: 'start'}))"]

    -- Monitor settings
    do
      div_ [id_ monitorSectionId, class_ $ "group/walert hidden scroll-mt-24 max-md:scroll-mt-72 flex-col gap-4 rounded-xl border border-strokeWeak bg-bgRaised p-4 [@media(max-height:48rem)]:p-3" <> if isNewWidget then " group-has-[.new-widget-monitor:checked]/wgtexp:flex" else " group-has-[.page-drawer-tab-monitors:checked]/wgtexp:flex"] do
        let hasAlert = isJust monitorM
            canMonitor = isNewWidget || maybe False (not . T.null . T.strip) widgetToUse.query
        when (canMonitor && not isNewWidget) $ widgetMonitorStatus_ pid "widget-monitor-status" sourceWid (Just dashId) monitorM
        if not canMonitor
          then emptyState_ def{icon = Just "bell", size = ESCompact} "This widget can't be monitored" "Monitors evaluate a KQL query, and this widget is built from raw SQL."
          else do
            when isNewWidget $ div_ [class_ "max-w-2xl space-y-1"] do
              h3_ [class_ "text-base font-semibold text-textStrong"] "Set up a monitor"
              p_ [class_ "text-sm text-textWeak"] "Choose when to alert and who to notify."
            form_
              ( [ id_ alertFormId
                , hxPost_ alertEndpoint
                , hxSwap_ "none"
                , hxTrigger_ "submit"
                , class_ "flex max-w-4xl flex-col gap-4 pb-6 [&>details]:bg-fillWeaker"
                ]
                  <> if isNewWidget
                    then
                      [ onsubmit_
                          [text|const q = document.querySelector('#filterElement').getValue();
                          if (!q.trim()) { document.getElementById('${widPrefix}-monitor-query-hint').hidden = false; document.querySelector('#filterElement .cm-content').focus(); event.preventDefault(); event.stopImmediatePropagation(); return false; }
                          this.querySelector('[name="query"]').value = q;
                          this.querySelector('[name="widgetJson"]').value = JSON.stringify({...widgetJSON, title: ${widgetTitleValue}, query: q, ...(document.getElementById('widgetShowThresholdLines') ? {show_threshold_lines: document.getElementById('widgetShowThresholdLines').value} : {})});|]
                      , term
                          "hx-on:htmx:before:swap"
                          "if (event.detail.ctx.response.status >= 400) return; event.preventDefault(); window.gridStackInstance?.removeWidget('#add_a_widget_label', true, false); window.adoptDashboardWidget(event.detail.ctx.text, null);"
                      ]
                    else []
              )
              do
                input_ [type_ "hidden", name_ "widgetId", value_ sourceWid]
                input_ [type_ "hidden", name_ "query", value_ $ fromMaybe "" widgetToUse.query]
                input_ [type_ "hidden", name_ "vizType", value_ $ case widgetToUse.wType of Widget.WTTimeseriesLine -> "timeseries_line"; _ -> "timeseries"]
                when isNewWidget do
                  input_ [type_ "hidden", name_ "widgetJson", value_ ""]
                  whenJust tabSlugM \slug -> input_ [type_ "hidden", name_ "tabSlug", value_ slug]

                -- Monitor Schedule section (shared component)
                Alerts.monitorScheduleSection_ paymentPlan (maybe 5 (.checkIntervalMins) monitorM) (maybe 5 (.timeWindowMins) monitorM) Alerts.FixedThreshold
                section_ [class_ "space-y-3 rounded-xl border border-strokeWeak bg-fillWeaker p-4"] do
                  h4_ [class_ "text-sm font-semibold text-textStrong"] "Alert condition"
                  p_ [class_ "text-xs text-textWeak"] "These limits also appear on the widget chart. Saving the monitor updates both."
                  div_ [class_ "grid grid-cols-1 gap-3 sm:grid-cols-2"] do
                    thresholdField_ "alert_threshold" "Alert threshold" "alertThreshold" widgetToUse.alertThreshold "bg-fillError-strong" True
                    thresholdField_ "warning_threshold" "Warning threshold" "warningThreshold" widgetToUse.warningThreshold "bg-fillWarning-strong" False
                  div_ [class_ "grid grid-cols-1 gap-3 sm:grid-cols-2"] do
                    Components.formField_ Components.FieldSm def{Components.value = fromMaybe "" widgetToUse.unit, Components.placeholder = "e.g. requests/s", Components.extraAttrs = [term "hx-on:input" "widgetJSON.unit = this.value || null", term "hx-on:change" [text|htmx.trigger(document.getElementById('${widgetPreviewId}'), 'update-widget')|]] <> [term "hx-live:value" "widgetJSON.unit ?? ''" | not isNewWidget]} "Measurement unit" "unit" False Nothing
                    Alerts.triggerDirectionField_ "Trigger direction" (maybe False (.triggerLessThan) monitorM)
                  div_ [class_ "grid grid-cols-1 gap-3 sm:grid-cols-2"]
                    $ Alerts.recoveryThresholdFields_ Nothing (monitorM >>= (.alertRecoveryThreshold)) (monitorM >>= (.warningRecoveryThreshold))

                Alerts.notificationSettingsSection_ teams (maybe V.empty (.teams) monitorM) monitorM

                unless isNewWidget $ div_ [class_ "flex flex-wrap items-center justify-between gap-3 border-t border-strokeWeak pt-4"] do
                  when hasAlert $ button_ [type_ "button", class_ "btn btn-ghost btn-sm text-textError", hxDelete_ (urls.widgetAlertDelete pid sourceWid (Just dashId)), hxSwap_ "none"] "Remove monitor"
                  button_ [type_ "submit", class_ "btn btn-primary btn-sm ml-auto max-md:min-h-11"] $ if hasAlert then "Save monitor" else "Create monitor"


--------------------------------------------------------------------
-- Widget Alert Handlers
--

data WidgetAlertForm = WidgetAlertForm
  { widgetId :: Text
  , query :: Text
  , vizType :: Maybe Text
  , unit :: Maybe Text
  , alertThreshold :: Maybe Text
  , warningThreshold :: Maybe Text
  , direction :: Issues.ThresholdDirection
  , alertRecoveryThreshold :: Maybe Text
  , warningRecoveryThreshold :: Maybe Text
  , frequency :: Maybe Text
  , timeWindow :: Maybe Text
  , severity :: Maybe Text
  , subject :: Maybe Text
  , message :: Maybe Text
  , notifyAfterCheck :: Maybe Bool
  , notifyAfter :: Maybe Text
  , stopAfterCheck :: Maybe Bool
  , stopAfter :: Maybe Int
  , teams :: [ManageMembers.TeamId]
  , widgetJson :: Maybe Text
  , tabSlug :: Maybe Text
  }
  deriving stock (Generic, Show)
  -- 'teamPicker_' checkboxes post @teams@ once per chosen team, and none when unchecked.
  deriving (FromForm) via (FormWithOptional '["teams"] WidgetAlertForm)


-- | Refusals shared by the widget save and the widget monitor form.
data WidgetMonitorRejection = RawSqlWidget | MissingThreshold | InvalidWarningThreshold | MonitorNeedsThreshold | MonitorQueryInvalid Text | MonitorOverLimit Monitors.MonitorLimit | WidgetNotFound | ReadOnlyDashboard
  deriving stock (Eq, Show)


instance Refusal WidgetMonitorRejection where
  refusalMessage = \case
    RawSqlWidget -> "This widget can't be monitored: monitors need a KQL query, and this widget is built from raw SQL."
    MissingThreshold -> "Enter an alert threshold before creating a monitor"
    InvalidWarningThreshold -> "Warning threshold must be a number"
    MonitorNeedsThreshold -> "Set an alert threshold or remove the monitor before saving"
    MonitorQueryInvalid _ -> "Monitor query is invalid"
    MonitorOverLimit l -> Monitors.monitorLimitMessage l
    WidgetNotFound -> "This widget is no longer on the dashboard. Reload to see the current version."
    ReadOnlyDashboard -> refusalMessage ReadOnly
  refusalDetail = \case
    MonitorQueryInvalid err -> Just err
    RawSqlWidget; MissingThreshold; InvalidWarningThreshold; MonitorNeedsThreshold; MonitorOverLimit _; WidgetNotFound; ReadOnlyDashboard -> Nothing


newtype WidgetMonitorSaved = WidgetMonitorSaved (Maybe Widget.Widget)
  deriving stock (Generic, Show)


instance Outcome WidgetMonitorSaved where
  outcomeBody (WidgetMonitorSaved wM) = foldMap toHtml wM
  outcomeToast _ = Just "Widget monitor configured successfully"


widgetAlertUpsertH :: Projects.ProjectId -> Text -> Maybe Dashboards.DashboardId -> WidgetAlertForm -> ATAuthCtx (ActionResult WidgetMonitorRejection WidgetMonitorSaved)
widgetAlertUpsertH pid _widgetIdPath dashboardIdM form = act do
  (session, _) <- ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
  authorizeStoredSql pid $ foldMap widgetSqls $ rightToMaybe . AE.eitherDecodeStrict @Widget.Widget . encodeUtf8 =<< form.widgetJson
  now <- Time.currentTime
  let creatingWidget = isJust form.widgetJson
  newWid <- UUID.genUUID <&> UUID.toText
  let targetWid = if creatingWidget then newWid else form.widgetId
  -- Reuse the widget's existing monitor id when editing an existing widget's monitor
  existingMonitor <- if creatingWidget then pure Nothing else Monitors.queryMonitorByWidgetId pid dashboardIdM form.widgetId
  everyoneM <- ManageMembers.getEveryoneTeam pid
  queryMonitorId <- maybe (Monitors.QueryMonitorId <$> UUID.genUUID) (pure . (.id)) existingMonitor
  chartWidgetE <- forM dashboardIdM \dashId ->
    getDashWithAccess pid dashId Nothing <&> \(access, dashVM, dash) -> do
      ed <- first (const ReadOnlyDashboard) access
      case form.widgetJson of
        Just rawWidget -> do
          parsed <- first (const WidgetNotFound) $ AE.eitherDecodeStrict @Widget.Widget (encodeUtf8 rawWidget)
          pure ((dashId, ed), dashVM.title, dash, form.tabSlug, parsed{Widget.id = Just newWid, Widget.standalone = Nothing, Widget.naked = Nothing, Widget._centerTitle = Nothing, Widget._tabSlug = Nothing})
        Nothing ->
          maybeToRight WidgetNotFound $ (\(slug, widget) -> ((dashId, ed), dashVM.title, dash, slug, widget)) <$> findWidgetInDashboard form.widgetId dash
  let unitM = mfilter (not . T.null) $ T.strip <$> form.unit
      -- Everything is checked before anything is written, so a refusal leaves the dashboard as it was.
      planE = do
        -- An empty query compiles to a count over all traffic, not the widget's series.
        when (T.null (T.strip form.query)) $ Left RawSqlWidget
        chartThreshold <- maybeToRight MissingThreshold $ form.alertThreshold >>= readMaybe . toString
        warningThreshold <- traverse (maybeToRight InvalidWarningThreshold . readMaybe . toString) (mfilter (not . T.null) $ T.strip <$> form.warningThreshold)
        chartWidgetM <- sequence chartWidgetE
        let monitorTitle = maybe (maybe "Widget monitor" (.alertConfig.title) existingMonitor) (\(_, dashboardTitle, _, _, widget) -> widgetMonitorTitle dashboardTitle widget.title) chartWidgetM
        monitor <-
          first MonitorQueryInvalid
            $ fmap (\m -> m{Monitors.widgetId = Just targetWid, Monitors.dashboardId = dashboardIdM})
            $ monitorFromInput pid now queryMonitorId existingMonitor
            $ keepOwnEmails existingMonitor
            $ let (checkIntervalMins, timeWindowMins, notifyAfterMins, stopAfterCount) = Alerts.scheduleOf form
               in MonitorInput
                    { unit = unitM
                    , title = monitorTitle
                    , query = form.query
                    , severity = form.severity
                    , subject = form.subject
                    , message = form.message
                    , alertThreshold = chartThreshold
                    , warningThreshold
                    , triggerLessThan = form.direction == Issues.Below
                    , checkIntervalMins
                    , timeWindowMins
                    , thresholdSustainedForMins = Nothing
                    , notifyAfterMins
                    , stopAfterCount
                    , emails = []
                    , emailAll = Just $ null form.teams || maybe False (\team -> team.id `elem` form.teams) everyoneM
                    , slackChannels = []
                    , teams = form.teams
                    , visualizationType = form.vizType
                    , alertRecoveryThreshold = readMaybe . toString =<< form.alertRecoveryThreshold
                    , warningRecoveryThreshold = readMaybe . toString =<< form.warningRecoveryThreshold
                    , active = Nothing
                    , environment = session.environment
                    , -- Scoped as its chart is: a dashboard widget ignores the session's service.
                      service = session.service <* guard (isNothing dashboardIdM)
                    }
        pure $ (monitor,) do
          savedWidgetM <- case chartWidgetM of
            Just ((dashId, ed), _, dash, tabSlugM, widget) -> do
              let widgetWithThresholds = widget{Widget.query = Just form.query, Widget.alertThreshold = Just chartThreshold, Widget.warningThreshold = warningThreshold, Widget.unit = unitM}
              when (creatingWidget || (widget.alertThreshold, widget.warningThreshold, widget.unit) /= (Just chartThreshold, warningThreshold, unitM)) do
                _ <- updateSchema ed (updateDashboardWidgets dash tabSlugM (guard (not creatingWidget) $> form.widgetId) widgetWithThresholds) Nothing
                syncDashboardAndQueuePush pid dashId
              pure (widgetWithThresholds <$ guard creatingWidget)
            Nothing -> pure Nothing
          _ <- Monitors.queryMonitorUpsert monitor
          WidgetMonitorSaved savedWidgetM <$ addTriggerEvent "closeModal" ""
  case planE of
    Left refused -> pure $ Left refused
    Right (monitor, save) -> Monitors.monitorLimitBreach existingMonitor monitor >>= maybe (Right <$> save) (pure . Left . MonitorOverLimit)


data WidgetMonitorRemoved = WidgetMonitorRemoved
  deriving stock (Eq, Generic, Show)
  deriving (Outcome) via Says "Monitor removed from widget" WidgetMonitorRemoved


widgetAlertDeleteH :: Projects.ProjectId -> Text -> Maybe Dashboards.DashboardId -> ATAuthCtx (RespHeaders (Done WidgetMonitorRemoved))
widgetAlertDeleteH pid widgetId dashboardIdM = do
  _ <- ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
  _ <- Monitors.deleteMonitorsByWidgetIds pid dashboardIdM [widgetId]
  addTriggerEvent "closeModal" ""
  done WidgetMonitorRemoved


-- | A widget's monitor badge after a pause/resume.
data WidgetMonitorStatus = WidgetMonitorStatus Projects.ProjectId Text (Maybe Dashboards.DashboardId) (Maybe Monitors.QueryMonitor)


instance ToHtml WidgetMonitorStatus where
  toHtml (WidgetMonitorStatus pid widgetId dashboardIdM monitorM) = toHtml $ widgetMonitorStatus_ pid "widget-monitor-status" widgetId dashboardIdM monitorM
  toHtmlRaw = toHtml


instance Outcome WidgetMonitorStatus where
  outcomeBody = toHtml
  outcomeToast (WidgetMonitorStatus _ _ _ monitorM) = (\m -> if isJust m.deactivatedAt then "Monitor paused" else "Monitor resumed") <$> monitorM


widgetAlertToggleH :: Projects.ProjectId -> Text -> Maybe Dashboards.DashboardId -> ATAuthCtx (RespHeaders (Done WidgetMonitorStatus))
widgetAlertToggleH pid widgetId dashboardIdM = do
  (sess, _) <- ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
  monitor <- Monitors.queryMonitorByWidgetId pid dashboardIdM widgetId `whenNothingM` throwError err404{errBody = "Widget monitor not found"}
  Monitors.monitorToggleActiveById (Projects.ByUser sess.user.id) pid monitor.id
  done . WidgetMonitorStatus pid widgetId dashboardIdM =<< Monitors.queryMonitorByWidgetId pid dashboardIdM widgetId


--------------------------------------------------------------------
-- Dashboard List
--

data DashboardsGetD = DashboardsGetD
  { dashboards :: V.Vector Dashboards.DashboardVM
  , projectId :: Projects.ProjectId
  , embedded :: Bool -- Whether to render in embedded mode (for modals, no table headers)
  , hideActions :: Bool -- Whether to hide bulk actions (for team views)
  , teams :: V.Vector ManageMembers.Team
  , tableActions :: Maybe Table.TableHeaderActions
  , filters :: DashboardFilters
  , copyMode :: Maybe (Text, Maybe Dashboards.DashboardId)
  -- ^ @(widgetId, sourceDashboardId)@ when the list is opened as a widget destination
  -- picker. The source is 'Nothing' for a widget that lives on no dashboard — the log
  -- explorer's chart — which is added from its client-side definition rather than copied.
  , dashTemplates :: [Dashboards.Dashboard]
  , showNew :: Bool
  }
  deriving (Generic)
data DashboardsGet
  = DashboardsGet (PageCtx DashboardsGetD)
  | DashboardsGetSlim DashboardsGetD
  deriving (Generic)


instance ToHtml DashboardsGet where
  toHtml (DashboardsGet (PageCtx pc dg)) = toHtml $ PageCtx pc $ dashboardsGet_ dg
  toHtml (DashboardsGetSlim dash) = toHtml $ dashboardsGet_ dash
  toHtmlRaw = toHtml


starButton_ :: Projects.ProjectId -> Dashboards.DashboardId -> Bool -> Html ()
starButton_ pid dashId isStarred =
  button_
    [ id_ $ "star-btn-" <> dashId.toText
    , class_ "inline-flex h-6 w-6 items-center justify-center rounded leading-none cursor-pointer focus-visible:outline-2 focus-visible:outline-offset-2 [&:hover>svg]:text-iconWarning"
    , Aria.label_ $ if isStarred then "Remove dashboard from favorites" else "Add dashboard to favorites"
    , data_ "tippy-content" $ if isStarred then "Remove from favorites" else "Add to favorites"
    , hxPost_ $ urls.dashboardStarPost pid dashId
    , hxTarget_ $ "#star-btn-" <> dashId.toText
    , hxSwap_ "outerHTML"
    ]
    $ faSprite_ "star" (if isStarred then "solid" else "regular")
    $ "w-4 h-4 "
    <> if isStarred then "text-iconWarning" else "text-iconNeutral hover-only:opacity-0 hover-only:in-[.itemsListItem:hover]:opacity-100 in-focus-visible:opacity-100"


data DashboardNew = DashboardNew
  { projectId :: Projects.ProjectId
  , teams :: V.Vector ManageMembers.Team
  , dashTemplates :: [Dashboards.Dashboard]
  }


instance ToHtml DashboardNew where
  toHtml = toHtml . dashboardNewForm_
  toHtmlRaw = toHtml


dashboardNewForm_ :: DashboardNew -> Html ()
dashboardNewForm_ dg = form_
  [ id_ "newDashboardForm"
  , class_ "-m-1 flex flex-col gap-5 overflow-y-auto p-1 md:min-h-0 md:flex-row md:overflow-hidden group/md"
  , style_ "height:min(80vh,48rem)"
  , hxPost_ $ urls.dashboardsPost dg.projectId
  , hxVals_ "js:{ teams: window.getTagValues('#teamHandlesInput') }"
  , term "hx-live:data-template" "this.querySelector('input[name=file]:checked')?.value ?? ''"
  ]
  do
    div_ [class_ "flex max-h-48 shrink-0 flex-col gap-3 md:max-h-none md:w-72"] do
      div_ [class_ "flex flex-col gap-2 border-b pb-4"] do
        strong_ "Create dashboard"
        Components.searchInput_ "" "Find a template" [filterInputAttr_ "#dashListItemParent .dashboardListItem"]
      div_ [class_ "min-h-0 space-y-1 overflow-auto", id_ "dashListItemParent"] do
        renderDashboardListItem True "Blank dashboard" "" (Just "cards-blank")
        forM_ dg.dashTemplates \dashTmpl ->
          renderDashboardListItem False (maybeToMonoid dashTmpl.title) (maybeToMonoid dashTmpl.file) dashTmpl.icon

    div_ [class_ "flex min-w-0 shrink-0 flex-col gap-4 md:min-h-0 md:flex-1"] do
      div_ [class_ "grid shrink-0 grid-cols-1 gap-3 sm:grid-cols-3 [&_.input]:h-12 [&_.tagify]:h-12 [&_.tagify]:min-h-12 [&_.tagify]:overflow-y-auto"] do
        formField_ FieldSm def{value = "Blank dashboard", extraAttrs = [autofocus_, data_ "template-title" "Blank dashboard"]} "Dashboard name" "title" True Nothing
        let teamList = encodeText $ (\x -> AE.object ["name" AE..= ("@" <> x.handle), "value" AE..= x.id]) <$> dg.teams
        formField_ FieldSm def{placeholder = "Add teams"} "Teams" "teamHandlesInput" False $ Just $ tagInput_ "teamHandlesInput" "Add teams" [rows_ "1", data_ "tagify-text-prop" "name", data_ "tagify-whitelist" teamList, data_ "tagify-resolve" "", data_ "tagify-initial" $ encodeText $ V.map (.id) $ V.filter (.is_everyone) dg.teams]
        formField_ FieldSm def{placeholder = "reports/"} "Folder" "fileDir" False Nothing
      div_ [id_ "dashboardTemplatePreviews", class_ "h-80 shrink-0 md:min-h-0 md:h-auto md:flex-1"] do
        templatePreview_ "" (Just "Start with an empty dashboard") False $ div_ [class_ "flex min-h-80 flex-1 flex-col overflow-hidden rounded-xl border border-strokeWeak bg-bgRaised"] do
          div_ [class_ "flex items-center justify-between border-b border-strokeWeak px-4 py-3"] do
            span_ [class_ "text-sm font-medium text-textStrong"] "Empty canvas"
            span_ [class_ "text-xs text-textWeak"] "Layout preview"
          div_ [class_ "flex flex-1 items-center justify-center bg-fillWeaker p-6"]
            $ div_ [class_ "flex w-full max-w-sm flex-col items-center gap-3 rounded-xl border border-dashed border-strokeWeak bg-bgRaised px-6 py-10 text-center"] do
              span_ [class_ "rounded-lg bg-fillBrand-weak p-3 text-textBrand"] $ faSprite_ "chart-line" "regular" "h-5 w-5"
              span_ [class_ "text-sm font-medium text-textStrong"] "Your first chart goes here"
              span_ [class_ "text-xs text-textWeak"] "Start with a blank canvas and add widgets after creating it."
        forM_ dg.dashTemplates \dashTmpl -> do
          let firstTab = dashTmpl.tabs >>= listToMaybe
              widgets = filter ((/= Widget.WTGroup) . (.wType)) $ foldMap (universeOf (#children . _Just . folded)) $ maybe dashTmpl.widgets (.widgets) firstTab
          templatePreview_ (maybeToMonoid dashTmpl.file) dashTmpl.description True
            $ div_ [class_ "flex min-h-80 flex-1 flex-col overflow-hidden rounded-xl border border-strokeWeak bg-bgRaised"] do
              div_ [class_ "flex items-center justify-between gap-3 border-b border-strokeWeak px-4 py-3"] do
                span_ [class_ "truncate text-sm font-medium text-textStrong"] $ toHtml $ fromMaybe "Dashboard" dashTmpl.title
                span_ [class_ "shrink-0 text-xs text-textWeak"] "Layout preview · no live data"
              div_ [class_ "min-h-0 flex-1 overflow-y-auto bg-fillWeaker p-3"] $ div_ [class_ "grid grid-cols-12 gap-2"] do
                forM_ (take 24 widgets) \widget ->
                  div_
                    [ class_
                        $ "col-span-6 flex min-h-28 min-w-0 flex-col rounded-lg border border-strokeWeak bg-bgRaised p-3 "
                        <> ( case widget.layout >>= (.w) of
                               Just w | w <= 3 -> "sm:col-span-3"
                               Just w | w <= 4 -> "sm:col-span-4"
                               Just w | w <= 6 -> "sm:col-span-6"
                               _ -> "sm:col-span-12"
                           )
                    ]
                    do
                      p_ [class_ "truncate text-xs font-medium text-textStrong", title_ $ fromMaybe "Untitled widget" widget.title] $ toHtml $ fromMaybe "Untitled widget" widget.title
                      p_ [class_ "mt-1 text-[10px] text-textWeak"] $ toHtml $ T.toTitle $ T.replace "_" " " $ display widget.wType
                      if widget.wType `elem` [Widget.WTStat, Widget.WTTimeseriesStat]
                        then div_ [class_ "mt-auto pt-3"] do
                          div_ [class_ "h-5 w-16 rounded bg-fillBrand-weak"] ""
                          div_ [class_ "mt-2 h-1.5 w-24 max-w-full rounded bg-fillWeak"] ""
                        else div_ [class_ "mt-auto flex h-12 items-end gap-1 border-b border-strokeWeak pt-3"] do
                          forM_ [5, 7, 4, 9, 6, 8, 5] \height ->
                            div_ [class_ "max-w-4 flex-1 rounded-t bg-fillBrand-weak", style_ $ "height:" <> show (height * 10) <> "%"] ""
                when (length widgets > 24) $ p_ [class_ "col-span-12 py-2 text-center text-xs text-textWeak"] $ toHtml $ "+ " <> show (length widgets - 24) <> " more widgets"
      div_ [class_ "flex shrink-0 justify-end border-t border-strokeWeak pt-3"] $ primaryButton_ [type_ "submit"] "Create"
  where
    templatePreview_ file description hidden card =
      div_ ([data_ "template" file, class_ "flex h-full flex-col gap-4", term "hx-live:hidden" "closest('form').data.template != this.dataset.template"] <> [hidden_ "" | hidden]) do
        whenJust description $ p_ [class_ "shrink-0 text-sm text-textWeak"] . toHtml
        card
    renderDashboardListItem checked title value icon = label_
      [ class_
          [text| cursor-pointer group/it text-sm border border-transparent hover:bg-fillWeaker hover:border-strokeWeak rounded-lg flex p-1.5 gap-2 items-center has-[input:focus-visible]:outline-2 has-[input:focus-visible]:-outline-offset-2
          has-[input:checked]:bg-fillBrand-weak has-[input:checked]:border-strokeBrand-weak dashboardListItem|]
      , term "data-title" title
      ]
      do
        input_
          $ [ class_ "sr-only"
            , type_ "radio"
            , name_ "file"
            , value_ value
            , [__|
                on change
                  set :item to closest <label/>
                  set :name to #title
                  if :name.value.trim() is '' or :name.value is :name.dataset.templateTitle then
                    set :name.value to :item.dataset.title
                  end
                  set :name.dataset.templateTitle to :item.dataset.title
              |]
            ]
          <> [checked_ | checked]
        span_ [class_ "flex size-7 shrink-0 items-center justify-center bg-fillWeak rounded-md group-has-[input:checked]/it:bg-fillBrand-weak group-has-[input:checked]/it:text-textBrand"] $ faSprite_ (fromMaybe "square-dashed" icon) "regular" $ if icon == Just "cloudflare" then "w-5 h-5" else "w-4 h-4"
        span_ [class_ "grow"] $ toHtml title
        span_ [class_ "px-2 p-1 invisible text-textBrand group-has-[input:checked]/it:visible"] $ faSprite_ "chevron-right" "regular" "w-3 h-3"


dashboardsGet_ :: DashboardsGetD -> Html ()
dashboardsGet_ dg
  | Just (widgetId, sourceDashIdM) <- dg.copyMode = do
      -- The add/copy-to-dashboard picker: the modal shell (BodyWrapper) owns the heading, search
      -- and new-dashboard form; this is the list it swaps in. Favourites first, read-only last.
      let readOnly = isJust . Dashboards.readOnlyTemplate dg.dashTemplates
          verb = bool "Copy" "Add" (isNothing sourceDashIdM)
          sorted = sortOn (\d -> (readOnly d, isNothing d.starredSince)) $ V.toList dg.dashboards
          firstEditable = (.id) <$> find (not . readOnly) sorted
      -- Keyboard nav (Components.listboxNavAttr_) sits on the shell around the search, so focus
      -- stays in the search while arrows move .active between [role=option] rows.
      div_
        [ id_ "dashboard-picker"
        , role_ "listbox"
        , Aria.label_ "Dashboards"
        , class_ "max-h-80 overflow-y-auto overscroll-contain p-1 has-[.htmx-request]:pointer-events-none has-[.htmx-request]:[&_[data-dash]:not(.htmx-request)]:opacity-40"
        ]
        do
          forM_ sorted \dash -> do
            let ro = readOnly dash
                meta = T.intercalate " · " $ countNoun (getWidgetCount dash) "widget" : ["Built-in" | ro] <> [T.intercalate ", " (V.toList dash.tags) | not (V.null dash.tags)]
                body = do
                  Components.pickerIcon_ (getDashIcon dash)
                  span_ [class_ "min-w-0 flex-1 flex items-center gap-1.5"] do
                    span_ [class_ "truncate font-medium"] $ toHtml $ dashTitle dash.title
                    when (isJust dash.starredSince) $ faSprite_ "star" "solid" "size-3 shrink-0 text-iconWarning"
                    when (sourceDashIdM == Just dash.id) $ span_ [class_ "shrink-0 rounded bg-fillWeak px-1.5 py-0.5 text-2xs text-textWeak"] "This dashboard"
                  span_ [class_ "shrink-0 text-xs text-textWeak tabular-nums max-w-44 truncate"] $ toHtml meta
            -- Read-only rows are not options: nothing to pick, but the tooltip still says why.
            if ro
              then div_ [data_ "dash" "", Components.pickerFilterAttr_, Aria.disabled_ "true", data_ "tippy-content" "Built-in dashboards are read-only. Duplicate one to add widgets to it.", class_ "flex w-full cursor-not-allowed items-center gap-2 rounded-lg px-3 py-2 text-left text-sm opacity-55 [&[hidden]]:hidden"] do
                body
                faSprite_ "lock" "regular" "size-3.5 shrink-0 text-iconNeutral"
              else Components.pickerOption_
                button_
                ("group/pick" <> bool "" " active" (firstEditable == Just dash.id))
                ( [ type_ "button"
                  , data_ "dash" ""
                  , Components.pickerFilterAttr_
                  , hxSwap_ "none"
                  ]
                    <> case sourceDashIdM of
                      -- The widget already exists server-side; copy it across.
                      Just sourceDashId -> [hxPost_ $ urls.dashboardDuplicateWidget dg.projectId dash.id widgetId (Just sourceDashId)]
                      -- It does not: the only definition of it is the JSON the page is holding,
                      -- so send that to the widget upsert instead. No widget_id, which is what
                      -- makes the upsert append under a fresh id rather than overwrite the
                      -- explorer's "visualization-widget" added last time.
                      Nothing ->
                        [ term "hx-put" $ urls.dashboardWidgetPut dg.projectId dash.id Nothing Nothing
                        , hxExt_ "json-enc"
                        , hxVals_ "js:{...JSON.parse(document.getElementById('dashboards-modal-widget-json').value || '{}')}"
                        ]
                )
                do
                  body
                  span_ [class_ "shrink-0 text-xs font-medium text-textBrand hidden group-hover/pick:inline group-[.active]/pick:inline group-focus-visible/pick:inline group-[.htmx-request]/pick:hidden"] verb
                  span_ [class_ "loading loading-spinner loading-xs hidden shrink-0 text-iconNeutral group-[.htmx-request]/pick:inline-block", Aria.label_ "Adding"] ""
          div_ [class_ "[&[hidden]]:hidden", term "hx-live:hidden" "closest('#dashboard-picker').q('[data-dash]:not([hidden])').count > 0"]
            $ if V.null dg.dashboards then emptyState_ def{size = ESCompact} "No dashboards yet" "Create one below with this widget." else emptyState_ def{size = ESCompact} "No dashboards match" "Try another name, or create a dashboard below."
  | otherwise = do
      unless dg.embedded
        $ Components.nativeDialogWith_
          ( [[__|on htmx:after:swap set f to (the first <[autofocus]/> in me) or (the first <input:not([type=hidden]):not([type=checkbox]):not([type=radio])/> in me) then if f call f.focus() end|]]
              <> [[__|init call me.showModal()|] | dg.showNew]
          )
          "newDashboardMdl"
          "New Dashboard"
          "max-w-none w-[min(92vw,76rem)] overflow-clip"
        $ if not dg.showNew
          then
            div_
              [ id_ "newDashboardForm"
              , hxGet_ $ urls.dashboardNewGet dg.projectId
              , hxTrigger_ "intersect once"
              , hxSwap_ "outerHTML"
              ]
              $ p_ [class_ "py-8 text-center text-sm text-textWeak", role_ "status"] "Loading dashboard templates…"
          else dashboardNewForm_ $ DashboardNew dg.projectId dg.teams dg.dashTemplates

      div_ [id_ "itemsListPage", class_ "mx-auto gap-8 w-full flex flex-col group/pg"] do
        let getTeams x = mapMaybe (\xx -> find (\t -> t.id == xx) dg.teams) (V.toList x.teams)
            noBulkActions = dg.embedded || dg.hideActions

            renderNameCol dash = do
              let folder = folderFromPath dash.filePath
              span_ [class_ "flex items-center gap-2"] do
                span_ [class_ "p-1 px-2 bg-fillWeak rounded-md", data_ "tippy-content" "Dashboard icon"] $ faSprite_ (getDashIcon dash) "regular" "w-3 h-3"
                unless (T.null folder) $ span_ [class_ "text-xs text-textWeak font-mono", data_ "tippy-content" "Folder path for git sync"] $ toHtml folder
                a_ [href_ $ dashboardUrl dg.projectId dash.id Nothing [], class_ "font-medium text-textStrong hover:text-textBrand hover:underline underline-offset-2"] $ toHtml $ dashTitle dash.title
                starButton_ dg.projectId dash.id (isJust dash.starredSince)
              div_ [class_ "hidden max-md:flex items-center gap-2 mt-1 text-xs text-textWeak flex-wrap"] do
                span_ [class_ "tabular-nums"] $ toHtml $ fmtDate "%b %-e" dash.updatedAt
                forM_ (getTeams dash) \team -> span_ [class_ "badge badge-sm badge-neutral"] $ toHtml $ "@" <> team.handle
                forM_ (V.toList dash.tags) $ span_ [class_ "badge badge-sm badge-neutral"] . toHtml

            renderModifiedCol dash = span_ [class_ "text-xs text-textWeak tabular-nums", data_ "tippy-content" "Last modified date"] $ Components.localTimeFmt_ "MMM d, h:mm aaa" dash.updatedAt
            renderTeamsCol dash = span_ [class_ "flex flex-wrap items-center gap-1"] $ forM_ (getTeams dash) \team ->
              if team.is_everyone
                then span_ [class_ "inline-flex items-center gap-1.5 text-xs text-textWeak"] $ faSprite_ "users" "regular" "h-3 w-3 text-iconNeutral" >> toHtml ("@" <> team.handle)
                else span_ [class_ "badge badge-sm badge-neutral"] $ toHtml $ "@" <> team.handle
            -- Two tags keep every row one line; the dot is the tag's hashed series colour, so a tag reads the same in every row.
            renderTagsCol dash = span_ [class_ "flex items-center gap-1"] do
              let (shown, rest) = splitAt 2 $ V.toList dash.tags
              forM_ shown \tag ->
                a_ ([class_ "badge badge-sm badge-neutral gap-1.5 cursor-pointer hover:border-strokeStrong whitespace-nowrap"] <> Components.swapTarget_ "dashboardsTableContainer" (dashboardsListUrl dg.projectId <> "?tag=" <> toUriStr tag)) do
                  span_ [class_ $ "size-1.5 shrink-0 rounded-full " <> Utils.serviceFillColor tag, Aria.hidden_ "true"] ""
                  toHtml tag
              unless (null rest) $ span_ [class_ "text-xs text-textWeak tabular-nums", data_ "tippy-content" $ T.intercalate ", " rest] $ toHtml $ "+" <> show @Text (length rest)

            renderWidgetsCol dash = do
              let count = getWidgetCount dash
              span_ [class_ "flex items-center gap-1.5 text-textWeak", data_ "tippy-content" $ countNoun count "widget"] do
                faSprite_ "grid" "regular" "w-3.5 h-3.5 text-iconNeutral"
                span_ [class_ "leading-none tabular-nums"] $ toHtml $ fmtInt count

        let nameCol =
              Table.col "Name" renderNameCol
                & Table.withAttrs [class_ "min-w-0"]
                & Table.withColHeaderExtra
                  ( unless noBulkActions do
                      span_ [class_ "hidden group-has-[.bulkactionItemCheckbox:checked]/grid:inline text-xs font-normal normal-case text-textWeak", role_ "status", term "hx-live:text" "closest('form').q('.bulkactionItemCheckbox:checked').count + ' selected'"] ""
                      button_ ([type_ "button", class_ "btn btn-xs hidden group-has-[.bulkactionItemCheckbox:checked]/grid:inline-flex"] <> Utils.popoverTrigger_ "dashboard-teams") do
                        faSprite_ "users" "regular" "h-3 w-3"
                        "Manage teams"
                      div_ ([class_ "dropdown dropdown-start z-50 w-72 max-w-[calc(100vw-2rem)] rounded-xl border border-strokeWeak bg-bgRaised p-3 shadow-lg text-sm font-normal normal-case whitespace-normal"] <> Utils.popoverPanel_ "dashboard-teams") do
                        if V.null dg.teams
                          then do
                            p_ [class_ "text-textWeak mb-3"] "Create a team before assigning dashboards."
                            a_ [href_ $ urls.projects.teamsManageGet dg.projectId Nothing, class_ "btn btn-sm"] "Manage teams"
                          else do
                            h3_ [class_ "font-medium mb-1", term "hx-live:text" "'Teams for ' + closest('form').q('.bulkactionItemCheckbox:checked').count + (closest('form').q('.bulkactionItemCheckbox:checked').count === 1 ? ' dashboard' : ' dashboards')"] "Teams for selected dashboards"
                            p_ [class_ "text-xs text-textWeak mb-3"] "Choose teams to add or remove."
                            input_ [type_ "search", id_ "dashboard-team-search", term "aria-label" "Find a team", placeholder_ "Find a team…", class_ "input input-sm w-full mb-3 max-md:min-h-11 max-md:text-base"]
                            fieldset_ [class_ "max-h-60 overflow-y-auto"] do
                              legend_ [class_ "sr-only"] "Teams"
                              forM_ dg.teams \team -> label_ [class_ "flex items-center gap-2 rounded px-2 py-2 max-md:min-h-11 hover:bg-fillWeak cursor-pointer [&[hidden]]:hidden", term "hx-live:hidden" "!this.textContent.toLowerCase().includes(q('#dashboard-team-search').value.trim().toLowerCase())"] do
                                input_ [type_ "checkbox", name_ "teamIds", value_ team.id.toText, class_ "checkbox checkbox-sm"]
                                toHtml $ "@" <> team.handle
                              p_ [class_ "py-2 text-textWeak", term "hx-live:hidden" "q('#dashboard-teams label:not([hidden])').count > 0"] "No teams match your search."
                            p_ [class_ "text-xs text-textWeak mt-3"] "Removing all teams leaves dashboards unassigned."
                            p_
                              [ role_ "alert"
                              , hidden_ ""
                              , class_ "text-xs text-textError mt-3"
                              , [__|on htmx:before:request from #dashboard-teams set my.hidden to true
                                on htmx:response:error from #dashboard-teams set my.hidden to false
                                on htmx:error from #dashboard-teams set my.hidden to false|]
                              ]
                              "Couldn’t update teams. Your choices are still selected. Try again."
                            div_ [class_ "flex gap-2 mt-3"] do
                              forM_ ([(BARemoveTeams, "Remove teams", "Removing…"), (BAAddTeams, "Add teams", "Adding…")] :: [(DashboardBulkAction, Text, Text)]) \(action, label, pending) ->
                                button_ [type_ "button", class_ $ "btn btn-sm flex-1 max-md:min-h-11 group/team-action motion-reduce:after:animate-none" <> bool "" " btn-primary" (action == BAAddTeams), hxPost_ $ urls.dashboardBulkActionPost dg.projectId action, hxSwap_ "none", term "hx-disable" "#dashboard-teams button", term "hx-sync" "#dashboard-teams:drop"] do
                                  span_ [class_ "group-[.htmx-request]/team-action:hidden"] $ toHtml label
                                  span_ [class_ "hidden group-[.htmx-request]/team-action:inline"] $ toHtml pending
                      button_ [type_ "button", class_ "btn btn-ghost btn-xs text-textError hidden group-has-[.bulkactionItemCheckbox:checked]/grid:inline-flex", hxPost_ $ urls.dashboardBulkActionPost dg.projectId BADelete, hxSwap_ "none", hxConfirm_ "Delete the selected dashboards? This cannot be undone."] do
                        faSprite_ "trash" "regular" "h-3 w-3"
                        "Delete"
                  )
            tableCols =
              [ nameCol & Table.withSort "title"
              , Table.col "Last Modified" renderModifiedCol & Table.withAttrs [class_ "w-44 max-md:hidden"] & Table.withSort "updated_at"
              , Table.col "Teams" renderTeamsCol & Table.withAttrs [class_ "w-48 max-md:hidden"]
              , Table.col "Tags" renderTagsCol & Table.withAttrs [class_ "w-48 max-md:hidden"]
              , Table.col "Widgets" renderWidgetsCol & Table.withAttrs [class_ "w-24 max-md:hidden"]
              ]

        let table =
              Table
                { config = def{Table.elemID = "dashboardsTable", Table.showHeader = not dg.embedded, Table.addPadding = not dg.embedded && not dg.hideActions, Table.renderAsTable = not dg.embedded, Table.bulkActionsInHeader = if noBulkActions then Nothing else Just 0, Table.noSurface = dg.hideActions}
                , columns = tableCols
                , rows = dg.dashboards
                , features =
                    def
                      { Table.rowId = if noBulkActions then Nothing else Just \dash -> dash.id.toText
                      , Table.rowLabel = Just (.title)
                      , Table.rowAttrs = Just $ const [class_ "group/row"]
                      , Table.search = if noBulkActions then Nothing else Just Table.ClientSide
                      , Table.tableHeaderActions = dg.tableActions
                      , Table.header = if dg.embedded || null dg.filters.tag then Nothing else Just $ activeFilters_ dg.projectId ((.currentSort) <$> dg.tableActions) dg.filters
                      , Table.zeroState = if dg.embedded then Nothing else Just Table.ZeroState{icon = "chart-area", title = "No dashboards yet", description = "Create your first dashboard to visualize your data", action = Table.ESCustom $ Components.dialogTrigger_ "newDashboardMdl" [id_ "newDashboardMdl-empty-trigger", class_ "btn text-sm w-max mx-auto btn-primary"] "Create Dashboard"}
                      }
                }

        div_ [class_ "w-full [&_th:first-child]:table-cell! [&_td:first-child]:table-cell! [&_th>span]:flex-wrap", id_ "dashboardsTableContainer"] do
          toHtml table
  where
    getDashIcon dash = fromMaybe "square-dashed" (loadDashboardFromVM dg.dashTemplates dash >>= (.icon))
    getWidgetCount dash = maybe 0 (length . filter ((/= Widget.WTGroup) . (.wType)) . Dashboards.allWidgets) (loadDashboardFromVM dg.dashTemplates dash)


activeFilters_ :: Projects.ProjectId -> Maybe Text -> DashboardFilters -> Html ()
activeFilters_ pid sortM filters = div_ [class_ "flex items-center gap-2 mb-4"] do
  let basePath = dashboardsListUrl pid
      removeTag tag = basePath <> queryStringFrom (foldMap (\s -> [("sort", Just s)]) sortM <> [("tag", Just t) | t <- filters.tag, t /= tag])
  span_ [class_ "text-sm text-textWeak"] "Filtered by:"
  forM_ filters.tag \tag ->
    span_ [class_ "badge badge-sm badge-primary gap-1"] do
      toHtml tag
      a_
        ([class_ "cursor-pointer", Aria.label_ $ "Remove filter: " <> tag] <> Components.swapTarget_ "dashboardsTableContainer" (removeTag tag))
        $ faSprite_ "xmark" "regular" "w-3 h-3"
  a_
    ([class_ "text-xs text-textBrand hover:underline cursor-pointer"] <> Components.swapTarget_ "dashboardsTableContainer" basePath)
    "Clear all"


dashboardNewGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders DashboardNew)
dashboardNewGetH pid = do
  void $ Projects.sessionAndProject pid
  appCtx <- ask @AuthContext
  (teams, templates) <- concurrently (V.fromList <$> ManageMembers.getTeams pid) (getDashboardTemplates appCtx.config)
  addRespHeaders $ DashboardNew pid teams templates


dashboardsGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe ManageMembers.TeamId -> Maybe Text -> Maybe Dashboards.DashboardId -> Maybe Text -> DashboardFilters -> ATAuthCtx (RespHeaders DashboardsGet)
dashboardsGetH pid sortM embeddedM teamIdM copyWidgetIdM sourceDashIdM newM filters = do
  (_, project, bw) <- mkProjectPageCtx pid

  let currentSort = fromMaybe "-updated_at" sortM
      -- An unrecognised sort param reads as the default, newest first.
      (sortOrder, sortKey) = fromMaybe (Dashboards.Desc, Dashboards.DSUpdatedAt) $ listToMaybe [(f.order, k) | f <- Table.parseSortParam currentSort Nothing, Right k <- [parseUrlPiece f.fieldName]]
      -- Build URL with current state (sort + existing filters) for proper multi-select
      baseUrl = dashboardsListUrl pid <> "?sort=" <> toUriStr currentSort <> foldMap (\t -> "&tag=" <> toUriStr t) filters.tag

  templates <- getDashboardTemplates bw.config
  (rows, teams) <-
    concurrently
      ( case teamIdM of
          Just teamId -> V.fromList <$> Dashboards.selectDashboardsByTeam pid teamId
          Nothing -> V.fromList <$> Dashboards.selectDashboardsSortedBy pid sortOrder sortKey
      )
      (V.fromList <$> ManageMembers.getTeams pid)

  let dashboards' = withCurrentTags templates <$> rows
      availableTags = ordNub $ concatMap (V.toList . (.tags)) (V.toList dashboards')

  let dashboards = if null filters.tag then dashboards' else V.filter (\d -> any (`elem` filters.tag) (V.toList d.tags)) dashboards'

  let embedded = maybe False (`elem` ["true", "1", "yes"]) embeddedM
      isTeamView = isJust teamIdM
      -- Not an applicative over both: a missing source dashboard is a legitimate picker
      -- (an ad-hoc widget being added), not a reason to fall back to the plain list.
      copyMode = copyWidgetIdM <&> (,sourceDashIdM)

  if embedded || isTeamView
    then -- For embedded/team mode, use a minimal BWConfig that will still work with ToHtml instance
      addRespHeaders $ DashboardsGetSlim DashboardsGetD{dashboards, projectId = pid, embedded, hideActions = isTeamView, teams, tableActions = Nothing, filters, copyMode, dashTemplates = templates, showNew = False}
    else do
      freeTierStatus <- checkFreeTierStatus pid project.paymentPlan
      let bwconf =
            bw
              { pageTitle = "Dashboards"
              , freeTierStatus = freeTierStatus
              , pageActions = Just $ Components.dialogTrigger_ "newDashboardMdl" [class_ "btn btn-sm btn-primary gap-2"] do
                  faSprite_ "plus" "regular" "h-4 w-4"
                  "New Dashboard"
              }
          tagFilterMenu = Table.multiSelectFilter "Tags" "tag" filters.tag availableTags
          tableActions =
            Just
              Table.TableHeaderActions
                { baseUrl
                , targetId = "dashboardsTableContainer"
                , sortOptions = [("Newest", "Most recently modified", "-updated_at"), ("Oldest", "Least recently modified", "+updated_at"), ("Name (A-Z)", "Sort alphabetically", "+title"), ("Name (Z-A)", "Sort reverse alphabetically", "-title")]
                , currentSort
                , filterMenus = [tagFilterMenu | not (null availableTags)]
                , activeFilters = [("Tags", filters.tag) | not (null filters.tag)]
                }
      addRespHeaders $ DashboardsGet (PageCtx bwconf $ DashboardsGetD{dashboards, projectId = pid, embedded = False, hideActions = False, teams, tableActions, filters, copyMode, dashTemplates = templates, showNew = isJust newM})


data DashboardRes = DashboardNoContent | DashboardPostError Text
  deriving (Generic, Show)


instance ToHtml DashboardRes where
  toHtml DashboardNoContent = ""
  toHtml (DashboardPostError msg) = div_ [class_ "text-textError"] $ toHtml msg
  toHtmlRaw = toHtml


data DashboardForm = DashboardForm
  { file :: Text
  , teams :: [ManageMembers.TeamId]
  , title :: Text
  , fileDir :: Maybe Text
  , -- The add-to-dashboard picker's widget, which the new dashboard starts with: one already
    -- on a dashboard by id, or the explorer's by its JSON. Empty values read as absent (FormWithOptional).
    copyWidgetId :: Maybe Text
  , sourceDashboardId :: Maybe Dashboards.DashboardId
  , widgetJson :: Maybe Text
  }
  deriving stock (Generic, Show)
  -- An empty team picker posts @teams=@, which the plain derived decoder read as a
  -- malformed UUID and rejected the whole form over. See 'FormWithOptional'.
  deriving (FromForm) via (FormWithOptional '["teams", "copyWidgetId", "sourceDashboardId", "widgetJson"] DashboardForm)


dashboardsPostH :: Projects.ProjectId -> DashboardForm -> ATAuthCtx (RespHeaders DashboardRes)
dashboardsPostH pid form = do
  (sess, project) <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  appCtx <- ask @AuthContext
  now <- Time.currentTime
  did <- UUIDId <$> UUID.genUUID
  templates <- getDashboardTemplates appCtx.config
  -- Checked before anything is written: a widget that will not decode must not leave an empty dashboard behind.
  case traverse (AE.eitherDecodeStrict @Widget.Widget . encodeUtf8) form.widgetJson of
    _ | form.title == "" -> toastError "Dashboard title is required" (DashboardPostError "Dashboard title is required")
    Left _ -> toastError "The widget to add could not be read" (DashboardPostError "The widget to add could not be read")
    Right widgetM -> do
      let dashM = find (\dashboard -> dashboard.file == Just form.file) templates
          redirectURI = dashboardUrl pid did Nothing []
          dir = fromMaybe "" form.fileDir
          filePath = if T.null dir then Nothing else Just $ dashFilePath dir form.title
          dbd =
            (Dashboards.mkDashboardVM did pid now sess.user.id)
              { Dashboards.baseTemplate = if form.file == "" then Nothing else Just form.file
              , Dashboards.tags = V.fromList $ fold $ dashM >>= (.tags)
              , Dashboards.title = form.title
              , Dashboards.teams = V.fromList form.teams
              , Dashboards.filePath = filePath
              }
      -- A read-only template is linked only by its entrypoint; created here it is the user's own copy.
      _ <- create (Projects.ByUser sess.user.id) $ maybe dbd (const $ detach templates dbd) (Dashboards.readOnlyTemplate templates dbd)
      case (form.copyWidgetId, form.sourceDashboardId, widgetM) of
        (Just wid, Just src, _) -> void $ dashboardDuplicateWidgetPostH pid dbd.id wid (Just src)
        (_, _, Just w) -> void $ dashboardWidgetPutH pid dbd.id Nothing Nothing w
        _ -> syncDashboardAndQueuePush pid dbd.id
      redirectCS redirectURI
      addRespHeaders DashboardNoContent


-- @/p/:projectId/overview@ and the other dashboard entrypoints: redirect to the project's copy of a template, creating it on first visit.
entrypointRedirectGetH
  :: Text
  -> Projects.ProjectId
  -> [(Text, Maybe Text)]
  -> ATAuthCtx (Headers '[Header "Location" Text] NoContent)
entrypointRedirectGetH baseTemplate pid qparams = do
  (sess, project) <- Projects.sessionAndProject pid
  now <- Time.currentTime
  template <- find ((== Just baseTemplate) . (.file)) . templateList <$> askTemplates
  let shouldBeStarred = (template >>= (.starred)) == Just True
      getOrCreate = do
        did <- UUIDId <$> UUID.genUUID
        (dashId, created) <-
          Dashboards.getOrInsertByBaseTemplate
            (Dashboards.mkDashboardVM did pid now sess.user.id)
              { Dashboards.baseTemplate = Just baseTemplate
              , Dashboards.starredSince = if shouldBeStarred then Just now else Nothing
              , Dashboards.tags = V.fromList $ fold $ template >>= (.tags)
              , Dashboards.title = fromMaybe baseTemplate (template >>= (.title))
              }
        when created $ syncDashboardAndQueuePush pid dashId
        pure dashId
  redirectTo <-
    if Projects.isOnboarding project.paymentPlan
      then pure $ urls.projects.onboading pid Nothing <> queryStringFrom qparams
      else (\dashId -> dashboardUrl pid dashId Nothing qparams) <$> getOrCreate
  pure $ addHeader redirectTo NoContent


-- | @/rum@ (and the older @/rum/dashboard@) opens the RUM dashboard; @/rum/sessions@ opens the
-- Explorer sessions view over browser telemetry, keeping the window. Shared links from the old
-- page (@/rum?tab=sessions&session=…@) land on the same view, narrowed to that session.
rumRedirectH :: Projects.ProjectId -> [Text] -> [(Text, Maybe Text)] -> ATAuthCtx (Headers '[Header "Location" Text] NoContent)
rumRedirectH pid segments params = case (filter (not . T.null) segments, param "tab") of
  (["sessions"], _); ([], Just "sessions") -> sessions
  ([], _); (["dashboard"], _) -> dashboard
  _ -> throwError err404
  where
    param k = join $ lookup k params
    dashboard = entrypointRedirectGetH "rum.yaml" pid params
    query = T.intercalate " and " $ filter (not . T.null) [maybe browserKql (("attributes.session.id == " <>) . kqlQuoted) (param "session"), audienceKql $ audienceFilters params]
    sessions = pure $ addHeader ((urls.logExplorer pid).logExplorerGet (Just query) Nothing (nonEmptyT $ param "since") (nonEmptyT $ param "from") (nonEmptyT $ param "to") Nothing Nothing Nothing Nothing (Just "sessions") Nothing Nothing Nothing) NoContent


-- | Form data for renaming a dashboard
data DashboardRenameForm = DashboardRenameForm
  { title :: Text
  , fileDir :: Maybe Text
  , tags :: Maybe Text -- Comma separated; absent keeps the current ones.
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | Handler for a dashboard's details: its title and, when given, its tags and git file path.
dashboardRenamePatchH :: Projects.ProjectId -> Dashboards.DashboardId -> DashboardRenameForm -> ATAuthCtx (ActionResult EditRefusal DashboardRenamed)
dashboardRenamePatchH pid dashId form = act do
  (sess, _) <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  monitors <- monitorsNeedingMember pid $ (== Just dashId) . (.dashboardId)
  withEditableDash pid dashId \ed dashVM _ ->
    Right <$> do
      updateTitle (Projects.ByUser sess.user.id) ed form.title
      whenJust dashVM.schema \schema -> void $ updateSchema ed (schema & #title ?~ form.title) Nothing
      when (form.title /= dashVM.title) $ forM_ monitors \monitor ->
        whenJust (monitor.widgetId >>= \wid -> dashVM.schema >>= findWidgetInDashboard wid) \(_, widget) ->
          void $ Monitors.queryMonitorUpsert monitor{Monitors.alertConfig = monitor.alertConfig{Monitors.title = widgetMonitorTitle form.title widget.title}}
      let oldTags = V.toList dashVM.tags
          tags = maybe oldTags (ordNub . filter (not . T.null) . map T.strip . T.splitOn ",") form.tags
          newPath = dashFilePath (fromMaybe "" form.fileDir) form.title
      updateTags ed tags
      when (isNothing dashVM.gitSyncId && Just newPath /= dashVM.filePath) $ void $ GitSync.updateDashboardGitInfo [(dashId, newPath, "")]
      syncDashboardAndQueuePush pid dashId
      addTriggerEvent "closeModal" ""
      pure DashboardRenamed{title = form.title, reloadUrl = dashboardUrl pid dashId Nothing [] <$ guard (dashboardSection tags /= dashboardSection oldTags)}


-- | The title is swapped into the page heading; a change of product reloads the page to move the menu highlight.
data DashboardRenamed = DashboardRenamed {title :: Text, reloadUrl :: Maybe Text}


instance Outcome DashboardRenamed where
  outcomeBody renamed = toHtml $ dashTitle renamed.title
  outcomeRedirect = (.reloadUrl)
  outcomeToast _ = Just "Dashboard updated successfully"


-- | Handler for duplicating a dashboard.
-- It creates a new dashboard with the same content but with "(Copy)" appended to the title.
dashboardDuplicatePostH :: Projects.ProjectId -> Dashboards.DashboardId -> ATAuthCtx (RespHeaders DashboardRes)
dashboardDuplicatePostH pid dashId = do
  _ <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  Dashboards.getDashboardByProjectId pid dashId >>= \case
    Nothing -> toastError "Dashboard not found or does not belong to this project" (DashboardPostError "Dashboard not found or does not belong to this project")
    Just dashVM -> do
      sess <- Projects.getSession
      now <- Time.currentTime
      newDashId <- UUIDId <$> UUID.genUUID

      _ <- create (Projects.ByUser sess.user.id) =<< duplicate sess.user.id now newDashId dashVM
      syncDashboardAndQueuePush pid newDashId

      let redirectURI = dashboardUrl pid newDashId Nothing []
      redirectCS redirectURI
      addSuccessToast "Dashboard was duplicated successfully" Nothing
      addRespHeaders DashboardNoContent


data StarButton = StarButton Projects.ProjectId Dashboards.DashboardId Bool


instance ToHtml StarButton where
  toHtml (StarButton pid dashId starred) = toHtml $ starButton_ pid dashId starred
  toHtmlRaw = toHtml


instance Outcome StarButton where
  outcomeBody = toHtml
  outcomeToast (StarButton _ _ starred) = Just $ if starred then "Dashboard starred" else "Dashboard unstarred"


dashboardStarPostH :: Projects.ProjectId -> Dashboards.DashboardId -> ATAuthCtx (RespHeaders (Done StarButton))
dashboardStarPostH pid dashId = do
  _ <- ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
  now <- Time.currentTime
  dashVM <- Dashboards.getDashboardByProjectId pid dashId `whenNothingM` throwError err404{errBody = "Dashboard not found"}
  let newStarredSince = if isJust dashVM.starredSince then Nothing else Just now
  _ <- Dashboards.updateStarredSince pid dashId newStarredSince
  done $ StarButton pid dashId (isJust newStarredSince)


-- | Handler for deleting a dashboard.
-- It verifies the dashboard exists and belongs to the project before deletion.
-- After deletion, redirects to the dashboard list page.
dashboardDeleteH :: Projects.ProjectId -> Dashboards.DashboardId -> ATAuthCtx (RespHeaders DashboardRes)
dashboardDeleteH pid dashId = do
  (sess, _) <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  dashVM <- Dashboards.getDashboardByProjectId pid dashId `whenNothingM` throwError err404{errBody = "Dashboard not found or does not belong to this project"}
  void $ monitorsNeedingMember pid $ (== Just dashId) . (.dashboardId)
  _ <- Dashboards.deleteDashboardsByIds pid (V.singleton dashId)
  Projects.logAudit pid Projects.AEDashboardDeleted sess (Just $ Projects.AuditTarget Projects.ATDashboard dashId.toText dashVM.title) Nothing
  redirectCS $ dashboardsListUrl pid
  addSuccessToast "Dashboard was deleted successfully" Nothing
  addRespHeaders DashboardNoContent


data DashboardBulkActionForm = DashboardBulkActionForm
  { itemId :: [Dashboards.DashboardId]
  , teamIds :: [ManageMembers.TeamId]
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


dashboardBulkActionPostH :: Projects.ProjectId -> DashboardBulkAction -> DashboardBulkActionForm -> ATAuthCtx (RespHeaders NoContent)
dashboardBulkActionPostH pid action DashboardBulkActionForm{..} = do
  (sess, _) <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  case action of
    BADelete -> do
      void $ monitorsNeedingMember pid $ any (`elem` itemId) . (.dashboardId)
      _ <- Projects.auditedBulk (Projects.ByUser sess.user.id) pid Projects.AEDashboardDeleted itemId $ Dashboards.deleteDashboardsByIds pid $ V.fromList itemId
      addSuccessToast "Selected dashboards were deleted successfully" Nothing
      redirectCS $ dashboardsListUrl pid
    BAAddTeams -> updateTeams Dashboards.addTeamsToDashboards "Teams added to selected dashboards"
    BARemoveTeams -> updateTeams Dashboards.removeTeamsFromDashboards "Teams removed from selected dashboards"
  addRespHeaders NoContent
  where
    updateTeams update message
      | null teamIds = addErrorToast "Select at least one team" Nothing
      | otherwise = do
          teams <- V.fromList <$> ManageMembers.getTeamsById pid (V.fromList teamIds)
          if V.length teams /= length teamIds
            then addErrorToast "Some teams not found or don't belong to this project" Nothing
            else
              update pid (V.fromList itemId) (V.fromList teamIds) >>= \case
                n | n > 0 -> do
                  addSuccessToast message Nothing
                  redirectCS $ dashboardsListUrl pid
                _ -> addErrorToast "No dashboards were updated" Nothing


-- | Handler for duplicating a widget within the same dashboard.
-- It creates a copy of the widget with "(Copy)" appended to the title.
-- Returns the duplicated widget that will be converted to HTML automatically.
-- If the original widget has an alert, the alert is also duplicated with the new widget.
-- When source_dashboard_id is provided and differs from target dashboard, this copies the widget to a different dashboard.
dashboardDuplicateWidgetPostH :: Projects.ProjectId -> Dashboards.DashboardId -> Text -> Maybe Dashboards.DashboardId -> ATAuthCtx (ActionResult EditRefusal WidgetCopied)
dashboardDuplicateWidgetPostH pid targetDashId widgetId sourceDashIdM = act do
  _ <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  let sourceDashId = fromMaybe targetDashId sourceDashIdM
      isCrossDashboard = sourceDashId /= targetDashId

  source <- fmap (\(_, _, d) -> d) <$> loadDashWithAccess pid sourceDashId Nothing
  case (source, findWidgetInDashboard widgetId =<< source) of
    (Nothing, _) -> pure $ Left DashboardGone
    (_, Nothing) -> pure $ Left $ WidgetGone widgetId
    (_, Just (tabSlugM, widgetToDuplicate)) -> withEditableDash pid targetDashId \targetEd targetVM targetDash -> do
      newWidgetId <- UUID.genUUID <&> UUID.toText
      now <- Time.currentTime
      let titleSuffix = bool " (Copy)" "" isCrossDashboard
          copiedTitle = (case maybeToMonoid widgetToDuplicate.title of "" -> "Widget"; t -> t) <> titleSuffix

      -- Clone alert if original widget has one
      existingMonitorM <- Monitors.queryMonitorByWidgetId pid (Just sourceDashId) (normalizeWidgetId widgetId)
      newMonitorM <- forM existingMonitorM \monitor -> do
        -- Cloning a widget's monitor needs a real member; the demo guest may copy plain widgets.
        void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
        newMonitorId <- Monitors.QueryMonitorId <$> UUID.genUUID
        pure
          monitor
            { Monitors.id = newMonitorId
            , Monitors.createdAt = now
            , Monitors.updatedAt = now
            , Monitors.widgetId = Just newWidgetId
            , Monitors.dashboardId = Just targetDashId
            , Monitors.alertConfig = monitor.alertConfig{Monitors.title = widgetMonitorTitle targetVM.title (Just copiedTitle)}
            , Monitors.alertLastTriggered = Nothing
            , Monitors.warningLastTriggered = Nothing
            , Monitors.currentStatus = Monitors.MSNormal
            }
      overLimit <- join <$> traverse (Monitors.monitorLimitBreach Nothing) newMonitorM
      flip (`maybe` (pure . Left . AlertOverLimit)) overLimit $ Right <$> do
        traverse_ Monitors.queryMonitorUpsert newMonitorM
        -- Target dashboard (might be the source); its title names the toast on a cross-dashboard copy
        let targetDashNameM = dashTitle targetVM.title <$ guard isCrossDashboard
            widgetCopy =
              widgetToDuplicate
                { Widget.id = Just newWidgetId
                , Widget.title = Just copiedTitle
                , Widget._projectId = Just pid
                , Widget._dashboardId = Just targetDashId.toText
                , Widget.alertId = (.id.toText) <$> newMonitorM
                , Widget.alertStatus = Nothing
                }

        let targetTabs = fold targetDash.tabs
            -- The copy belongs beside the original, on the tab the user is actually looking
            -- at — this used to always land on the first tab, so duplicating a widget on any
            -- other tab made the copy appear somewhere the user was not. Falling back to the
            -- first tab still covers a cross-dashboard copy, where the source tab need not exist.
            destinationTabM = (tabSlugM >>= fmap snd . findTabBySlug targetTabs) <|> viaNonEmpty head targetTabs

        Log.logTrace "Widget duplication"
          $ AE.object
            [ "widgetId" AE..= widgetId
            , "targetDashboardId" AE..= targetDashId
            , "sourceTab" AE..= tabSlugM
            , "destinationTab" AE..= ((.slug) <$> destinationTabM)
            , "targetTabCount" AE..= length targetTabs
            ]

        _ <- updateSchema targetEd (overDashWidgets ((.slug) <$> destinationTabM) (<> [widgetCopy]) targetDash) (Just now)
        syncDashboardAndQueuePush pid targetDashId

        addWidgetJSON $ encodeText widgetCopy
        addToast "success" (maybe "Widget duplicated successfully" ("Copied to " <>) targetDashNameM) Nothing (dashboardUrl pid targetDashId ((.slug) <$> destinationTabM) [] <$ targetDashNameM)
        -- A copy to another dashboard comes from the dashboard picker, which closes on it.
        when isCrossDashboard $ addTriggerEvent "closeModal" ""
        pure $ WidgetCopied widgetCopy


newtype WidgetCopied = WidgetCopied Widget.Widget
  deriving (Outcome) via Rendered Widget.Widget


dashboardWidgetExpandGetH :: Projects.ProjectId -> Dashboards.DashboardId -> Text -> Maybe Text -> ATAuthCtx (RespHeaders WidgetEditor)
dashboardWidgetExpandGetH pid dashId widgetId editorTabM = do
  (_, project) <- Projects.sessionAndProject pid
  (_, dash) <- getDashAndVM pid dashId Nothing
  now <- Time.currentTime
  let timeParams = (Nothing, Nothing, Nothing)
  -- Through the same resolver as the page: calling the constants step directly skipped the
  -- endpoint filter, so endpoint-stats widgets sent a raw {{const-endpointFilter}} to the store.
  (_, allParamsWithConstants) <- resolveDashboardParams Nothing pid now timeParams [] dash
  (tabSlugM, widgetToExpand) <- findWidgetInDashboard widgetId dash `whenNothing` throwError err404{errBody = "Widget not found in dashboard"}
  processedWidget <- processWidget PrefillWidgets pid now timeParams allParamsWithConstants widgetToExpand
  monitorM <- Monitors.queryMonitorByWidgetId pid (Just dashId) widgetId
  teams <- V.fromList <$> ManageMembers.getTeams pid
  addRespHeaders $ WidgetEditor pid project.paymentPlan dashId tabSlugM Nothing (Just processedWidget) monitorM teams (if editorTabM == Just "alerts" then AlertsTab else EditTab) (dash.readOnly == Just True)


-- | The widget editor drawer: an existing widget to edit, or none for a new one.
data WidgetEditor = WidgetEditor
  { pid :: Projects.ProjectId
  , paymentPlan :: Text
  , dashId :: Dashboards.DashboardId
  , tabSlug :: Maybe Text
  , range :: Maybe (Text, Text)
  , widget :: Maybe Widget.Widget
  , monitor :: Maybe Monitors.QueryMonitor
  , teams :: V.Vector ManageMembers.Team
  , activeTab :: EditorTab
  , readOnly :: Bool
  }


data EditorTab = EditTab | AlertsTab
  deriving stock (Eq)


-- | Lazy content for the new-widget drawer. Keeping this out of the initial
-- dashboard response removes the editor form and its skeletons from both the
-- transferred HTML and the live DOM until the user opens the drawer.
dashboardWidgetNewGetH :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders WidgetEditor)
dashboardWidgetNewGetH pid dashId tabSlugM rangeStartM rangeEndM = do
  (_, project) <- Projects.sessionAndProject pid
  _ <- getDashAndVM pid dashId Nothing
  teams <- V.fromList <$> ManageMembers.getTeams pid
  let currentRange = (,) <$> rangeStartM <*> rangeEndM
  addRespHeaders $ WidgetEditor pid project.paymentPlan dashId tabSlugM currentRange Nothing Nothing teams EditTab False


-- | Query scope shared by SQL preview and copy: dashboards own service filtering through
-- variables, while other surfaces inherit the sticky service selection.
widgetSqlCfg :: Projects.ProjectId -> UTCTime -> TimePicker.TimePicker -> Projects.Session -> Maybe Text -> SqlQueryCfg
widgetSqlCfg pid now timePicker session dashboardIdM =
  applyScopedQuery scope $ defSqlQueryCfg pid now Nothing Nothing
  where
    (fromD, toD, _) = TimePicker.parseTimeRange now timePicker
    scope = mkScopedQuery pid (fromD, toD) session.environment (session.service <* guard (isNothing dashboardIdM))


-- | Plain-text SQL for the widget menu's "Copy SQL" action on KQL-backed widgets
-- (raw-SQL widgets already carry their SQL in @Widget.sql@ and never call this).
widgetSqlTextGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders Text)
widgetSqlTextGetH pid queryM dashboardIdM sinceStr fromDStr toDStr = do
  (session, _) <- Projects.sessionAndProject pid
  now <- Time.currentTime
  let cfg = widgetSqlCfg pid now (TimePicker.TimePicker sinceStr fromDStr toDStr) session dashboardIdM
  sqlText <- maybe (pure $ Left "No query provided") (widgetSqlComponents pid now cfg) queryM
  addRespHeaders $ either id (\qc -> fromMaybe qc.finalSqlQuery qc.finalSummarizeQuery) sqlText


-- | SQL preview endpoint for debugging KQL queries (shows generated SQL)
widgetSqlPreviewGetH :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATAuthCtx (RespHeaders SqlPreview)
widgetSqlPreviewGetH pid queryM dashboardIdM sinceStr fromDStr toDStr = do
  (session, _) <- Projects.sessionAndProject pid
  now <- Time.currentTime
  let cfg = widgetSqlCfg pid now (TimePicker.TimePicker sinceStr fromDStr toDStr) session dashboardIdM
  addRespHeaders =<< maybe (pure NoPreviewQuery) (fmap (either PreviewParseError GeneratedSql) . widgetSqlComponents pid now cfg) queryM


-- | What a widget's KQL compiles to, with its cohorts expanded to the members it will run with.
widgetSqlComponents :: (DB es, Effectful.Labeled.Labeled "timefusion" Data.Effectful.Hasql.Hasql :> es) => Projects.ProjectId -> UTCTime -> SqlQueryCfg -> Text -> Eff es (Either Text QueryComponents)
widgetSqlComponents pid now cfg = fmap (fmap (snd . queryASTToComponents cfg)) . either (pure . Left) (Cohorts.resolve pid now) . first queryErrorText . parseQueryDiagnosed cfg.source


data SqlPreview = NoPreviewQuery | PreviewParseError Text | GeneratedSql QueryComponents


instance ToHtml SqlPreview where
  toHtmlRaw = toHtml
  toHtml sqlPreview =
    toHtml @(Html ()) case sqlPreview of
      NoPreviewQuery -> emptyState_ def{size = ESCompact} "No query provided" ""
      PreviewParseError err -> div_ [class_ "p-3 space-y-2"] do
        div_ [class_ "text-textError text-xs font-medium"] "Parse Error"
        pre_ [class_ "whitespace-pre-wrap break-all bg-fillError/10 p-2 rounded text-xs overflow-x-auto"] $ toHtml err
      GeneratedSql qc -> div_ [class_ "space-y-3 p-3 bg-fillWeaker rounded-lg text-xs sql-preview-container"] do
        sqlBlock_ "Widget Query" $ fromMaybe qc.finalSqlQuery qc.finalSummarizeQuery
        sqlBlock_ "Table Query" qc.finalSqlQuery
        whenJust qc.finalAlertQuery $ sqlBlock_ "Alert Query"
        link_ [rel_ "stylesheet", href_ $ assetUrl "/public/assets/deps/highlightjs/atom-one-dark.min.css"]
        let deps = loadDeps [HighlightJs, SqlFormatter]
        script_
          [text|
          ${deps}.then(() => document.querySelectorAll('.sql-preview-container pre code:not(.hljs)').forEach(el => {
            el.textContent = sqlFormatter.format(el.textContent, { language: 'postgresql' });
            hljs.highlightElement(el);
          }));
          |]
    where
      sqlBlock_ :: Text -> Text -> Html ()
      sqlBlock_ label sql =
        div_ [class_ "space-y-1"] do
          div_ [class_ "flex justify-between items-center"] do
            span_ [class_ "text-textWeak font-sans"] $ toHtml label
            button_
              [ class_ "text-textBrand hover:underline font-sans text-xs"
              , Components.copySourceAttr_ "this.parentElement.nextElementSibling"
              ]
              "Copy"
          pre_ [class_ "bg-fillWeak p-2 rounded overflow-x-auto max-h-48"] $ code_ [class_ "language-sql text-xs !bg-transparent"] $ toHtml sql


-- | Find a tab by its slug, returns (index, tab) if found
findTabBySlug :: [Dashboards.Tab] -> Text -> Maybe (Int, Dashboards.Tab)
findTabBySlug tabs tabSlug = find (\(_, t) -> t.slug == tabSlug && isNothing t.link) (zip [0 ..] tabs)


-- | Find widget by ID in dashboard, searching tabs, root, and recursively into children. Returns (Maybe tabSlug, Widget)
findWidgetInDashboard :: Text -> Dashboards.Dashboard -> Maybe (Maybe Text, Widget.Widget)
findWidgetInDashboard wid dash =
  listToMaybe [(slug, w) | (slug, ws) <- [(Just t.slug, t.widgets) | t <- fold dash.tabs] <> [(Nothing, dash.widgets)], w <- foldMap (universeOf (#children . _Just . folded)) ws, widgetMatches wid w]


-- | Internal param key for passing active tab slug between handlers and rendering
activeTabSlugKey :: Text
activeTabSlugKey = "activeTabSlug"


-- | Fill in a dashboard's declared variables that the request did not supply.
--
-- The URL always wins, and "supplied but empty" counts as supplied — a reader who clears
-- a variable must not have the dashboard's default put straight back on the next load.
addVariableDefaults :: [(Text, Maybe Text)] -> Maybe [Dashboards.Variable] -> [(Text, Maybe Text)]
addVariableDefaults params varsM = params <> [(k, v.value) | v <- fold varsM, let k = "var-" <> v.key, k `notElem` map fst params]


-- | All query text that can reference a @{{const-…}}@ placeholder, across a
-- dashboard's widgets (incl. children), tab widgets, and variables. Lets us
-- skip constants nothing references — an unused constant otherwise runs its
-- query (e.g. a top_resources GROUP BY full-day scan) on every page load.
dashboardQueryText :: Dashboards.Dashboard -> Text
dashboardQueryText dash =
  T.concat $ concatMap (\w -> catMaybes [w.query, w.sql]) (Dashboards.allWidgets dash) <> foldMap varText (fold dash.variables)
  where
    varText v = catMaybes [(.statement) <$> v.sql, v.query]


-- | Process dashboard constants concurrently and build extended params with constant results.
-- Constants whose key is not referenced anywhere in @haystack@ skip their query entirely.
processConstantsAndExtendParams
  :: WidgetData es
  => Projects.ProjectId
  -> UTCTime
  -> (Maybe Text, Maybe Text, Maybe Text)
  -> [(Text, Maybe Text)]
  -> Text
  -> [Dashboards.Constant]
  -> Eff es ([Dashboards.Constant], [(Text, Maybe Text)])
processConstantsAndExtendParams pid now timeParams allParams haystack constants =
  pooledForConcurrently constants processOne <&> \pc ->
    let resolved =
          [("const-" <> c.key, Just $ constantToSQLList $ fold c.result) | c <- pc]
            <> [("const-" <> c.key <> "-kql", Just $ constantToKQLList $ fold c.result) | c <- pc]
        -- The incoming params may already carry a const-* pair the browser forwarded from
        -- the page URL. Appending blindly kept both copies, and each round-trip re-forwarded
        -- the doubled set — padding every widget request line for no gain.
        keys = fromList @(Set Text) (fst <$> resolved)
     in (pc, filter (not . (`S.member` keys) . fst) allParams <> resolved)
  where
    processOne c
      -- A blown budget leaves the constant result-less, which renders as the same
      -- empty-sentinel params an unreferenced constant produces.
      | ("{{const-" <> c.key) `T.isInfixOf` haystack || ("{{" <> c.key <> "}}") `T.isInfixOf` haystack =
          withRenderBudget renderQueryBudgetMicros ("constant:" <> c.key) c $ processConstant pid now timeParams allParams c
      | otherwise = pure c -- unreferenced: emit empty-sentinel params without running the query


-- | Resolve a dashboard's constants then its variables, returning the enriched
-- dashboard and the params extended with variable defaults and constant results. The active tab
-- decides which required variables this page may ask for.
resolveDashboardParams :: WidgetData es => Maybe Dashboards.Tab -> Projects.ProjectId -> UTCTime -> (Maybe Text, Maybe Text, Maybe Text) -> [(Text, Maybe Text)] -> Dashboards.Dashboard -> Eff es (Dashboards.Dashboard, [(Text, Maybe Text)])
resolveDashboardParams activeTab pid now timeParams allParams dash = withDemoSlotEff pid do
  endpointParams <- case dash.file of
    Just "endpoint-stats.yaml" -> do
      let endpointHash = fromMaybe "" $ join $ lookup "var-endpointHash" allParams
      endpoint <- if T.null endpointHash then pure Nothing else Data.Effectful.Hasql.interpOne [HI.sql| SELECT host, method, url_path FROM apis.endpoints WHERE project_id = #{pid} AND hash = #{endpointHash} |]
      let hashSql = "hashes @> ARRAY[" <> sqlStringLit endpointHash <> "]"
          hashKql = "hashes[*] in " <> constantToKQLList [[endpointHash]]
          (sqlFilter, kqlFilter) = case endpoint of
            Just (host :: Text, method :: Text, path :: Text)
              | not (any T.null [host, method, path]) ->
                  let fields = [("server.address", host), ("http.request.method", method)]
                      scopedSql = T.intercalate " AND " ["attributes___" <> T.replace "." "___" field <> " IN " <> constantToSQLList [[value]] | (field, value) <- fields]
                      scopedKql = T.intercalate " AND " ["attributes." <> field <> " in " <> constantToKQLList [[value]] | (field, value) <- fields]
                   in if "{" `T.isInfixOf` path
                        then
                          ( "(" <> scopedSql <> " AND attributes___http___route IN " <> constantToSQLList [[path]] <> " OR " <> hashSql <> ")"
                          , "(" <> scopedKql <> " AND attributes.http.route in " <> constantToKQLList [[path]] <> " or " <> hashKql <> ")"
                          )
                        else
                          ( scopedSql <> " AND (attributes___http___route IN " <> constantToSQLList [[path]] <> " OR ((attributes___http___route IS NULL OR attributes___http___route = '') AND attributes___url___path IN " <> constantToSQLList [[path]] <> "))"
                          , scopedKql <> " AND (attributes.http.route in " <> constantToKQLList [[path]] <> " or (isempty(attributes.http.route) and attributes.url.path in " <> constantToKQLList [[path]] <> "))"
                          )
            _ -> (hashSql, hashKql)
      pure [("const-endpointFilter", Just sqlFilter), ("const-endpointFilter-kql", Just kqlFilter)]
    _ -> pure []
  -- const-* values are the server's: one the page URL carried would be signed as if it resolved it.
  let paramsWithEndpoint = endpointParams <> filter (not . ("const-" `T.isPrefixOf`) . fst) allParams
  (constants, params) <- processConstantsAndExtendParams pid now timeParams (addVariableDefaults paramsWithEndpoint dash.variables) (dashboardQueryText dash) (fold dash.constants)
  dash' <- forOf (#variables . _Just) (dash & #constants ?~ constants) $ flip pooledForConcurrently \v -> processVariable (v.required == Just True || Just v.key == (activeTab >>= (.requires))) pid now timeParams params v
  pure (dash', params)


-- | Tag a widget, and each child, with the empty pickers its query uses. Such a query would compare
-- against "" and report "no data"; the widget asks for the pickers instead and runs nothing.
--
-- >>> let var k t = either (Relude.error . toText) id $ AE.eitherDecode @Dashboards.Variable ("{\"key\":\"" <> k <> "\",\"title\":\"" <> t <> "\",\"type\":\"query\"}")
-- >>> let vars = [var "step1" "Step 1", var "step2" "Step 2"]
-- >>> let funnel = (def :: Widget.Widget){Widget.query = Just "funnel steps (url.path == \"{{var-step1}}\", url.path == \"{{var-step2}}\")"}
-- >>> let group = (def :: Widget.Widget){Widget.wType = Widget.WTGroup, Widget.children = Just [funnel, def{Widget.query = Just "summarize count()"}]}
-- >>> map (.awaitingInput) . fold . (.children) $ markAwaiting vars [("var-step1", Just "/"), ("var-step2", Just " ")] group
-- [Just (Awaiting (("step2","Step 2") :| [])),Nothing]
-- >>> (markAwaiting vars [] funnel).awaitingInput
-- Just (Awaiting (("step1","Step 1") :| [("step2","Step 2")]))
-- >>> (markAwaiting vars [("var-step1", Just "/"), ("var-step2", Just "/pricing")] funnel).awaitingInput
-- Nothing
-- >>> (markAwaiting vars [] funnel{Widget.query = Just "\"{{var-step1}}\" == \"\" or name == \"{{var-step1}}\""}).awaitingInput
-- Nothing
markAwaiting :: [Dashboards.Variable] -> [(Text, Maybe Text)] -> Widget.Widget -> Widget.Widget
markAwaiting vars params w =
  w
    & #pickers .~ used
    & #awaitingInput .~ (stillAwaiting params =<< used)
    & #children . _Just . traverse %~ markAwaiting vars params
  where
    -- A variable the query tests against "" is optional: unpicked means all, so it never waits.
    used = viaNonEmpty Widget.Awaiting [(v.key, fromMaybe v.key v.title) | v <- vars, let var = "{{var-" <> v.key <> "}}", var `T.isInfixOf` queryText, not $ ("\"" <> var <> "\" == \"\"") `T.isInfixOf` queryText]
    queryText = T.concat $ catMaybes $ [w.query, w.sql] <> concatMap (\q -> [q ^. #query, q ^. #sql]) (fold w.queries)


-- | The pickers among these that @params@ leaves unpicked ('pickedVar'): a page render and a widget's own
-- refetch ask the same question.
stillAwaiting :: [(Text, Maybe Text)] -> Widget.Awaiting -> Maybe Widget.Awaiting
stillAwaiting params (Widget.Awaiting ks) = viaNonEmpty Widget.Awaiting [kt | kt@(k, _) <- toList ks, isNothing (pickedVar params k)]


-- | Full render pipeline for a set of widgets: concurrent processing (tagged with
-- the dashboard id), then alert statuses and PNG URLs.
processDashWidgets
  :: Prefill
  -> Projects.ProjectId
  -> Dashboards.DashboardId
  -> UTCTime
  -> (Maybe Text, Maybe Text, Maybe Text)
  -> [Dashboards.Variable]
  -> [(Text, Maybe Text)]
  -> [Widget.Widget]
  -> ATAuthCtx [Widget.Widget]
processDashWidgets prefill pid dashId now timeParams vars paramsWithConstants widgets = do
  appCtx <- ask @AuthContext
  pooledForConcurrently widgets (processWidget prefill pid now timeParams paramsWithConstants . markAwaiting vars paramsWithConstants . (#_dashboardId ?~ dashId.toText))
    >>= populateWidgetAlertStatuses
    >>= mapM (Widget.stampPngUrl appCtx.config.apiKeyEncryptionSecretKey appCtx.config.hostUrl pid sinceStr fromDStr toDStr)
  where
    (sinceStr, fromDStr, toDStr) = timeParams
    populateWidgetAlertStatuses renderedWidgets
      | V.null widgetIds = pure renderedWidgets
      | otherwise = do
          statusMap <- foldMap (\s -> one (s.widgetId, s)) <$> Monitors.getWidgetAlertStatuses pid dashId widgetIds
          pure $ map (applyAlertStatus statusMap) renderedWidgets
      where
        widgetIds = V.fromList $ mapMaybe (.id) renderedWidgets
        applyAlertStatus statusMap w = fromMaybe w do
          status <- w.id >>= (`Map.lookup` statusMap)
          pure
            w
              { Widget.alertId = Just $ Monitors.unQueryMonitorId status.monitorId & UUID.toText
              , Widget.alertThreshold = Just status.alertThreshold
              , Widget.warningThreshold = status.warningThreshold
              , Widget.alertStatus = Just status.alertStatus
              }


-- | Handler for dashboard with tab in path: /p/{pid}/dashboards/{dash_id}/tab/{tab_slug}
-- This renders the full page with the specified tab active
dashboardTabGetH :: Projects.ProjectId -> Dashboards.DashboardId -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> ATAuthCtx (RespHeaders (NavigationResponse DashboardGet))
dashboardTabGetH pid dashId tabSlug fileM fromDStr toDStr sinceStr hxTarget allParams =
  Metrics.timed Metrics.dashboardShellDuration [("navigation", navigation)]
    $ withSpan_ "dashboard.tab.render" [("monoscope.dashboard.navigation", navigation)]
    $ do
      let prefill = prefillFor hxTarget
      (session, project, bw) <- mkPageCtx pid
      now <- Time.currentTime
      let (_fromD, _toD, currentRange) = TimePicker.parseTimeRange now (TimePicker.TimePicker sinceStr fromDStr toDStr)
          scopedParams = dashboardScopedParams session.environment allParams

      whenJust fileM \_ -> void $ ManageMembers.sessionAndProjectAtLeastMember ManageMembers.PEdit pid
      (dashVM, dash) <- getDashAndVM pid dashId fileM

      -- Find the active tab by slug
      let activeTabInfo = dash.tabs >>= (`findTabBySlug` tabSlug)
          activeTabIdx = maybe 0 fst activeTabInfo
          activeTabName = fmap ((.name) . snd) activeTabInfo
          timeParams = (sinceStr, fromDStr, toDStr)

      (dash', allParamsWithConstants) <- resolveDashboardParams (snd <$> activeTabInfo) pid now timeParams scopedParams dash

      -- Only process widgets for the ACTIVE tab (lazy loading - other tabs load via htmx).
      -- Note: We don't process dash.widgets here since this is a tab-based dashboard
      let promptM = findVarToPrompt (snd <$> activeTabInfo) (fold dash'.variables)
      dash'' <-
        if isJust promptM
          then pure dash'
          else forOf (#tabs . _Just . ix activeTabIdx) dash' \tab ->
            forOf #widgets tab $ processDashWidgets prefill pid dashId now timeParams (fold dash'.variables) allParamsWithConstants . map (#_tabSlug ?~ tab.slug)

      bwconf <- dashboardBWConf bw pid dashVM dash (Just (tabSlug, activeTabName)) currentRange <$> checkFreeTierStatus pid project.paymentPlan
      -- Pass the active tab slug and computed constants in params for rendering
      -- Including constants allows HTMX tab switches to skip re-executing constant queries
      let paramsWithTab = (activeTabSlugKey, Just tabSlug) : allParamsWithConstants
      let page = PageCtx bwconf $ DashboardGet pid dashId dash'' dashVM paramsWithTab
          fragment = do
            dashboardTabStrip_ pid dashId activeTabIdx (fold dash''.variables) (fold dash''.tabs) paramsWithTab [hxSwapOob_ "outerMorph"]
            whenJust dash''.variables \_ -> dashboardVariables_ pid dashId (Dashboards.variablesForTab dash'' (snd <$> activeTabInfo)) [hxSwapOob_ "true"]
            unless (null $ fold dash''.variables) $ dashboardViews_ pid dashId dash'' dashVM paramsWithTab [hxSwapOob_ "true"]
            div_ [class_ "dashboard-tabs-container", id_ "dashboard-tabs-content", data_ "constants" $ constantsJson paramsWithTab, data_ "var-values" $ varValuesJson paramsWithTab]
              $ case promptM of
                Just v -> variablePickerModal_ pid dashId (Just tabSlug) paramsWithTab v
                Nothing -> whenJust (dash''.tabs >>= (!!? activeTabIdx)) \activeTab ->
                  widgetCanvas_ pid dashId (Just (activeTabIdx, tabSlug)) activeTab.widgets
      addRespHeaders $ navigationResponse tabTarget page fragment
  where
    tabTarget = mfilter ("#dashboard-tabs-content" `T.isSuffixOf`) hxTarget -- htmx 4 sends `tag#id`
    navigation = OA.toAttribute @Text $ bool "initial" "tab" $ isJust tabTarget


-- | Dashboard URLs carry variables and time, not a second global scope authority. Internal
-- prefill reads keep the sticky environment but deliberately omit the sticky service: a
-- dashboard that needs service filtering declares a dashboard variable for it.
dashboardScopedParams :: Maybe Text -> [(Text, Maybe Text)] -> [(Text, Maybe Text)]
dashboardScopedParams environment params = [("environment", environment)] <> filter (\(k, _) -> k /= "environment" && k /= "service") params


-- | The tab strip is rendered both in the full page and as an OOB replacement in a
-- partial navigation response.  Its URL is always the canonical document URL; htmx
-- merely asks for the shared fragment contract and preserves browser history/preload.
dashboardTabStrip_ :: Projects.ProjectId -> Dashboards.DashboardId -> Int -> [Dashboards.Variable] -> [Dashboards.Tab] -> [(Text, Maybe Text)] -> [Attribute] -> Html ()
dashboardTabStrip_ pid dashId activeTabIdx vars tabs params extraAttrs =
  div_
    ( [ role_ "tablist"
      , class_ "tabs tabs-box tabs-outline flex-nowrap overflow-x-auto scrollbar-none min-w-0 max-md:[mask-image:linear-gradient(to_right,black_85%,transparent)]"
      , id_ "dashboard-tabs-container"
      , term "hx-preload:inherited" "mouseover delay:80ms"
      ]
        <> extraAttrs
    )
    $ forM_ [(idx, tab) | (idx, tab) <- zip [0 ..] tabs, idx == activeTabIdx || all (isJust . picked) tab.shownWhen] \(idx, tab) -> case tab.link of
      Just link -> a_ [href_ $ Widget.safeHref $ T.replace "{{project_id}}" pid.toText link, class_ "tab flex items-center gap-2 whitespace-nowrap text-textWeak"] do
        whenJust tab.icon \icon -> faSprite_ icon "regular" "w-4 h-4"
        toHtml tab.name
        faSprite_ "arrow-up-right" "regular" "w-3 h-3"
      Nothing -> do
        let tabUrl = dashboardUrl pid dashId (Just tab.slug) tabParams
        a_
          ( [ role_ "tab"
            , href_ tabUrl
            , class_ $ "tab group/tab flex items-center gap-2 whitespace-nowrap" <> memptyIfFalse (idx == activeTabIdx) " tab-active"
            ]
              <> dashboardContentNavAttrs TabPanel tabUrl
          )
          do
            -- The icon becomes the spinner in place, so the strip doesn't reflow mid-swap.
            whenJust tab.icon \icon -> faSprite_ icon "regular" "w-4 h-4 group-[.htmx-request]/tab:hidden"
            span_ [class_ "hidden group-[.htmx-request]/tab:inline-flex", role_ "status", Aria.label_ "Loading"] reloadSpinner_
            let title = maybe tab.name ((tab.name <> " · ") <>) $ labelOf =<< tab.shownWhen
            span_ [class_ "max-w-64 truncate", title_ title] $ toHtml title
  where
    tabParams = filter (\(k, _) -> k `notElem` [activeTabSlugKey, "expand"]) params
    picked = pickedVar params
    -- The picked value's option label (a person's name, not their id), else the value itself.
    labelOf k = picked k <&> \v -> fromMaybe v $ find ((== k) . (.key)) vars >>= (.options) >>= find ((== Just v) . (!!? 0)) >>= (!!? 1)


-- | A dashboard (or tab) canvas: its widgets on a grid, or an "Add a widget" tile when empty.
-- The widget editor removes @#add_a_widget_label@ once the first widget lands. Each tab needs
-- its own canvas id: a tab switch morphs by id, and a reused grid keeps its stale gridstack.
-- A picker sets its variable without a request, so once the pickers its widgets wait on
-- ('markAwaiting') differ from the URL's unpicked ones (the trigger's JS mirrors 'pickedVar'),
-- the canvas re-renders as a reload would;
-- any other change is the widgets' own refetch.
widgetCanvas_ :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe (Int, Text) -> [Widget.Widget] -> Html ()
widgetCanvas_ pid dashId tabM widgets = div_ ([class_ "grid-stack grid-stack-preloaded -m-2", id_ canvasId] <> Widget.gridStackAttrs ws <> rerender) do
  forM_ ws \w -> toHtml w{Widget._projectId = Just pid}
  when (null ws) $ label_ [id_ "add_a_widget_label", class_ "grid-stack-item pb-8 cursor-pointer bg-fillBrand-weak border-2 border-strokeBrand-strong border-dashed text-strokeSelected rounded-sm rounded-lg flex flex-col gap-3 items-center justify-center *:right-0! *:bottom-0!", term "gs-w" "3", term "gs-h" "2", style_ "--grid-preload-left:0%;--grid-preload-top:0rem;--grid-preload-width:25%;--grid-preload-height:10rem", Lucid.for_ "page-data-drawer"] do
    faSprite_ "plus" "regular" "h-8 w-8"
    span_ "Add a widget"
  where
    ws = Widget.normalizeWidgetLayouts widgets
    canvasId = maybe "dashboard-canvas" (\(i, _) -> "tab-panel-" <> dashId.toText <> "-" <> show i) tabM
    tree = universeOf (#children . _Just . folded) =<< ws
    pickers = ordNub [k | Widget.Awaiting ks <- mapMaybe (.pickers) tree, (k, _) <- toList ks]
    awaited = filter (`elem` [k | Widget.Awaiting ks <- mapMaybe (.awaitingInput) tree, (k, _) <- toList ks]) pickers
    rerender =
      guard (not $ null pickers)
        *> [ data_ "pickers" $ encodeText pickers
           , data_ "awaited" $ encodeText awaited
           , hxGet_ $ dashboardUrl pid dashId (snd <$> tabM) []
           , hxVals_ "js:{...Object.fromEntries(new URLSearchParams(location.search)), ...window.getTimeRange?.()}"
           , hxTrigger_ "update-query[!event.detail?.source && JSON.stringify(JSON.parse(this.dataset.awaited)) !== JSON.stringify(JSON.parse(this.dataset.pickers).filter(k => !new URLSearchParams(location.search).get('var-' + k)?.trim()))] from:window"
           , hxSwap_ "outerMorph"
           ]
        <> dashboardSwapTarget (maybe WholePage (const TabPanel) tabM)


-- | Form for renaming a tab
newtype TabRenameForm = TabRenameForm
  { newName :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | The renamed tab's URL: the client redirect re-renders the tab strip under the new name.
newtype TabRenamed = TabRenamed Text


instance Outcome TabRenamed where
  outcomeRedirect (TabRenamed url) = Just url
  outcomeToast _ = Just "Tab renamed successfully"


-- | Handler for renaming a tab
dashboardTabRenamePatchH :: Projects.ProjectId -> Dashboards.DashboardId -> Text -> TabRenameForm -> ATAuthCtx (ActionResult EditRefusal TabRenamed)
dashboardTabRenamePatchH pid dashId tabSlug form = act do
  _ <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  withEditableDash pid dashId \ed _ dash -> case dash.tabs >>= (`findTabBySlug` tabSlug) of
    Nothing -> pure $ Left $ TabGone tabSlug
    Just (idx, _) ->
      Right <$> do
        now <- Time.currentTime
        _ <- updateSchema ed (dash & #tabs . _Just . ix idx . #name .~ form.newName) (Just now)
        syncDashboardAndQueuePush pid dashId
        pure $ TabRenamed $ dashboardUrl pid dashId (Just $ slugify form.newName) []


-- | Form for YAML schema editing
newtype YamlForm = YamlForm {yaml :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | Get dashboard schema as YAML (returns HTML with yaml-editor component)
dashboardYamlGetH :: Projects.ProjectId -> Dashboards.DashboardId -> ATAuthCtx (RespHeaders DashboardYaml)
dashboardYamlGetH pid dashId = do
  _ <- Projects.sessionAndProject pid
  (dashVM, dash) <- getDashAndVM pid dashId Nothing
  teams <- ManageMembers.getTeamsById pid (coerce dashVM.teams)
  let schema = GitSync.buildSchemaWithMeta (Just dash) dashVM.title (V.toList dashVM.tags) (map (.handle) teams)
  addRespHeaders $ DashboardYaml schema


newtype DashboardYaml = DashboardYaml Dashboards.Dashboard


-- | The breadcrumb's dashboard switcher: starred first, then by title, filtered as you type.
data DashboardSwitcher = DashboardSwitcher
  { pid :: Projects.ProjectId
  , current :: Dashboards.DashboardId
  , dashboards :: [Dashboards.NavDashboard]
  }


instance ToHtml DashboardSwitcher where
  toHtmlRaw = toHtml
  toHtml s =
    toHtml @(Html ())
      $ Components.pickerCard_
        def
          { Components.cardClass = "w-full"
          , Components.placeholder = "Search dashboards\x2026"
          , Components.inputAttrs = [autofocus_]
          , Components.hints = Components.pickerHints_ "Open" True
          }
      $ Components.PickerItems "max-h-72" [id_ "dashboard-switcher-list"] do
        forM_ (zip [0 :: Int ..] s.dashboards) \(idx, d) -> do
          let isCurrent = d.id == s.current
              title = dashTitle d.title
          Components.pickerItem_
            a_
            def
              { Components.active = idx == 0
              , Components.selected = isCurrent
              , Components.leading = if d.starred then faSprite_ "star" "solid" "w-3.5 h-3.5 shrink-0 text-iconWarning" else Components.pickerIcon_ "dashboard"
              }
            title
            ([href_ $ urls.dashboardsGet s.pid d.id Nothing Nothing Nothing Nothing [], data_ "search" (T.toLower title)] <> [term "aria-current" "page" | isCurrent])
        unless (null s.dashboards) Components.pickerSeparator_
        Components.pickerItem_
          a_
          def{Components.active = null s.dashboards, Components.leading = Components.pickerIcon_ "grid"}
          "Browse all dashboards"
          [href_ $ urls.dashboardsGetList s.pid Nothing Nothing Nothing Nothing Nothing Nothing def, data_ "search" "browse all dashboards"]
        Components.pickerEmpty_ "No matching dashboards"


dashboardSwitcherGetH :: Projects.ProjectId -> Dashboards.DashboardId -> ATAuthCtx (RespHeaders DashboardSwitcher)
dashboardSwitcherGetH pid dashId = do
  _ <- Projects.sessionAndProject pid
  addRespHeaders . DashboardSwitcher pid dashId =<< Dashboards.selectNavDashboards pid


instance ToHtml DashboardYaml where
  toHtmlRaw = toHtml
  toHtml (DashboardYaml schema) = term "yaml-editor" [class_ "h-full w-full block", id_ "yaml-editor-instance", data_ "initial-value" $ decodeUtf8 $ GitSync.dashboardToYaml schema] ""


-- | Save dashboard schema from YAML (validates and saves)
dashboardYamlPutH :: Projects.ProjectId -> Dashboards.DashboardId -> YamlForm -> ATAuthCtx (RespHeaders (Done YamlSave))
dashboardYamlPutH pid dashId form = do
  (sess, _) <- ManageMembers.sessionAndProjectAtLeast ManageMembers.PEdit pid
  (access, _, _) <- getDashWithAccess pid dashId Nothing
  done =<< case (access, GitSync.yamlToDashboard (encodeUtf8 form.yaml)) of
    (Left ReadOnly, _) -> pure YamlReadOnly
    (_, Left err) -> pure $ YamlRejected err
    (Right ed, Right dashboard) -> do
      authorizeStoredSql pid $ foldMap (\w -> [w.sql, w.rollupSql]) (Dashboards.allWidgets dashboard) <> [(.statement) <$> v.sql | v <- fold dashboard.variables] <> [(.statement) <$> c.sql | c <- fold dashboard.constants]
      now <- Time.currentTime
      _ <- updateSchema ed dashboard (Just now)
      whenJust dashboard.title $ updateTitle (Projects.ByUser sess.user.id) ed
      whenJust dashboard.tags $ updateTags ed
      syncDashboardAndQueuePush pid dashId
      addTriggerEvent "closeModal" ""
      pure $ YamlSaved pid dashId dashboard


-- | All answer 200: a rejection is shown in the drawer's status area, beside the editor.
data YamlSave = YamlSaved Projects.ProjectId Dashboards.DashboardId Dashboards.Dashboard | YamlRejected GitSync.DashboardYamlError | YamlReadOnly
  deriving stock (Show)


instance Outcome YamlSave where
  outcomeBody = \case
    YamlReadOnly -> div_ [id_ "yaml-status", class_ "text-textError"] $ toHtml $ refusalMessage ReadOnly
    YamlRejected err -> div_ [id_ "yaml-status", class_ "text-textError"] do
      div_ [class_ "flex items-center gap-2 font-semibold mb-2"] do
        faSprite_ "circle-exclamation" "solid" "w-4 h-4"
        "Invalid YAML"
      pre_ [class_ "text-xs bg-fillError-weak p-3 rounded overflow-x-auto whitespace-pre-wrap"] $ toHtml case err of
        GitSync.YamlUnparseable msg -> msg
        GitSync.DashboardInvalid msg -> msg
    YamlSaved _ _ dashboard -> div_ [id_ "yaml-status", class_ "text-textBrand"] do
      div_ [class_ "flex items-center gap-2"] do
        faSprite_ "circle-check" "solid" "w-4 h-4"
        "Schema saved successfully"
      ul_ [class_ "text-xs text-textWeak mt-2 list-disc pl-5"] do
        li_ $ toHtml $ countNoun (length dashboard.widgets) "widget"
        whenJust dashboard.variables \vs -> li_ $ toHtml $ countNoun (length vs) "variable"
        whenJust dashboard.tabs \ts -> li_ $ toHtml $ countNoun (length ts) "tab"
        whenJust dashboard.constants \cs -> li_ $ toHtml $ countNoun (length cs) "constant"
  outcomeRedirect = \case
    YamlSaved pid dashId _ -> Just $ dashboardUrl pid dashId Nothing []
    YamlRejected _; YamlReadOnly -> Nothing
  outcomeToast = \case
    YamlSaved{} -> Just "Dashboard schema updated"
    YamlRejected _; YamlReadOnly -> Nothing


dashboardUrl :: Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> [(Text, Maybe Text)] -> Text
dashboardUrl pid dashId = maybe (urls.dashboardsGet pid dashId Nothing Nothing Nothing Nothing) \tab -> urls.dashboardTabGet pid dashId tab Nothing Nothing Nothing Nothing


dashboardsListUrl :: Projects.ProjectId -> Text
dashboardsListUrl pid = urls.dashboardsGetList pid Nothing Nothing Nothing Nothing Nothing Nothing def
