{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | JSON REST handlers for the public API (Plan A).
--
-- Runs in 'ATBaseCtx' because API-key auth supplies the 'ProjectId' directly
-- (no session). Thin adapters over the existing 'Models.*' domain functions
-- so the HTML handlers (which still own toast/redirect/HTML-rendering concerns)
-- stay untouched.
module Web.ApiHandlers (
  ApiV1Routes (..),
  apiV1OpenApiSpec,
  apiV1Server,
  apiAuditActor,
  -- Monitors
  apiMonitorsList,
  apiMonitorGet,
  apiMonitorCreate,
  apiMonitorApply,
  apiMonitorYaml,
  apiMonitorUpdate,
  apiMonitorPatch,
  apiMonitorDelete,
  apiMonitorToggleActive,
  apiMonitorMute,
  apiMonitorUnmute,
  apiMonitorResolve,
  apiMonitorBulk,
  -- Dashboards
  apiDashboardsList,
  apiDashboardGet,
  apiDashboardCreate,
  apiDashboardApply,
  apiDashboardUpdate,
  apiDashboardPatch,
  apiDashboardDelete,
  apiDashboardDuplicate,
  apiDashboardStar,
  apiDashboardUnstar,
  apiDashboardYaml,
  apiDashboardWidgetUpsert,
  apiDashboardWidgetDelete,
  apiDashboardWidgetsReorder,
  apiDashboardBulk,
  -- API keys
  apiKeysList,
  apiKeyGet,
  apiKeyCreate,
  apiKeyActivate,
  apiKeyDeactivate,
  apiKeyDelete,
  -- Events query (body variant)
  apiEventsQuery,
  -- Share links
  apiShareLinkCreate,
  ShareLinkCreate (..),
  ShareLinkCreated (..),
  -- Plan B
  apiMe,
  apiProjectGet,
  apiIngestionKey,
  apiProjectPatch,
  apiEndpointsList,
  apiEndpointGet,
  apiLogPatternsList,
  apiLogPatternGet,
  apiLogPatternAck,
  apiLogPatternsBulk,
  apiIssuesList,
  apiIssueGet,
  apiIssueAck,
  apiIssueUnack,
  apiIssueArchive,
  apiIssueUnarchive,
  apiIssuesBulk,
  apiIncidentsList,
  apiIncidentGet,
  -- Teams (B3)
  apiTeamsList,
  apiTeamGet,
  apiTeamCreate,
  apiTeamUpdate,
  apiTeamPatch,
  apiTeamDelete,
  apiTeamsBulk,
  -- Members (B4)
  apiMembersList,
  apiMemberGet,
  apiMemberAdd,
  apiMemberPatch,
  apiMemberRemove,
  -- Facets
  apiFacets,
  apiMetricsCatalog,
  -- Direct event lookup by (id, timestamp)
  apiEventGet,
  -- Internals exposed for testing
  synthStackFromSpans,
) where

import BackgroundJobs.Types qualified as Jobs
import Control.Lens ((%~), (.~), (?~))
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as AEKM
import Data.Aeson.Types qualified as AET
import Data.Cache qualified as Cache
import Data.CaseInsensitive qualified as CI
import Data.Default (def)
import Data.Effectful.Notify qualified as Notify
import Data.Effectful.UUID qualified as UUID
import Data.Generics.Labels ()
import Data.Generics.Product.Subtype (upcast)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.OpenApi (OpenApi, SecurityDefinitions (..), SecurityScheme (..), SecuritySchemeType (..), ToSchema (..))
import Data.OpenApi qualified as OA
import Data.Text qualified as T
import Data.Text.Display (display)
import Data.Time (UTCTime, addUTCTime, nominalDay, zonedTimeToUTC)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Deriving.Aeson.Stock qualified as DAE
import Effectful.Reader.Static (ask)
import Effectful.Time qualified as Time
import GHC.Records (HasField)
import Models.Apis.Endpoints qualified as Endpoints
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Apis.Incidents qualified as Incidents
import Models.Apis.Integrations (foreignDiscordChannels)
import Models.Apis.Investigations qualified as Investigations
import Models.Apis.Issues qualified as Issues
import Models.Apis.LogPatterns qualified as LogPatterns
import Models.Apis.MonitorDefinitions (monitorConfig, monitorFromInput, monitorToInput)
import Models.Apis.Monitors qualified as Monitors
import Models.Apis.SchemaCatalog qualified as SchemaCatalog
import Models.Apis.ShareEvents qualified as ShareEvents
import Models.Projects.ApiKeyScope (ApiKeyScope (..))
import Models.Projects.DashboardTemplates (duplicate, requireEditable, updateSchema, updateTitle)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.ProjectMembers qualified as PM
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Schema qualified as Schema
import Models.Telemetry.Telemetry qualified as Telemetry
import Pages.Charts.Charts qualified as ChartsPage
import Pages.Charts.Types qualified as Charts
import Pages.Replay qualified as Replay
import Pkg.Components.TimePicker qualified as TP
import Pkg.Components.Widget qualified as Widget
import Pkg.DeriveUtils (SnakeSchema (..), UUIDId (..))
import Pkg.MonitorConfig (MonitorConfig)
import Pkg.Parser.Expr qualified as ParserExpr
import Pkg.SchemaLearning qualified as SchemaLearning
import Relude hiding (ask, id)
import Servant (Capture, Delete, Description, Get, HasServer (..), Header, Headers, JSON, NamedRoutes, NoContent (..), Optional, Patch, Post, Put, QueryParam, QueryParam', ReqBody, ServerT, Strict, addHeader, (:-), (:>))
import Servant.OpenApi (HasOpenApi (..), toOpenApi)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (ATBaseCtx, ApiPrincipal (..))
import Utils (hostPath)
import Web.ApiTypes hiding (count)
import Web.FacetsFallback (facetsFallback)
import Web.Links (AllQueryParams, QPT, QPage)
import Web.Wire qualified as Wire


-- | Declares an 'ApiProblem' status a route refuses with (stack one per status), for the OpenAPI spec (and the
-- MCP/CLI clients built from it). It documents; the handler's 'refuse' calls are not checked against it.
data Refuses (status :: Nat)


-- =============================================================================
-- Public API v1 Routes
-- =============================================================================

type ApiV1Routes :: Type -> Type
data ApiV1Routes mode = ApiV1Routes
  { ingestionKey :: mode :- Refuses 401 :> Refuses 403 :> Refuses 404 :> "ingestion-key" :> Get '[JSON] (Headers '[Header "Cache-Control" Text] Wire.IngestionKey)
  , eventsSearch
      :: mode
        :- Refuses 400
          :> "events"
          :> QPT "query"
          :> QPT "since"
          :> QPT "from"
          :> QPT "to"
          :> QPT "source"
          :> QueryParam "limit" Int
          :> QueryParam "with_children" Bool
          :> QueryParam "include_attributes" Bool
          :> QPT "environment"
          :> QPT "service"
          :> Get '[JSON] LogResult
  , eventGet
      :: mode
        :- Refuses 404
          :> "events"
          :> Capture "event_id" UUID.UUID
          :> "time"
          :> Capture "timestamp" UTCTime
          :> Get '[JSON] AE.Value
  , metricsQuery
      :: mode
        :- "metrics"
          :> QueryParam' '[Optional, Strict, Description "KQL over the metrics source, e.g. metrics | where metric_name == \"http.server.requests\" | summarize rate(value) by bin_auto(timestamp). Use rate(value) (per second) or increase(value) (per bin) for counters, last(value) for gauges; they are computed per series and reset-aware. rateif/increaseif/lastif(value, predicate) aggregate only the matching series, for ratios."] "query" Text
          :> QueryParam "data_type" Charts.DataType
          :> QPT "since"
          :> QPT "from"
          :> QPT "to"
          :> QPT "source"
          :> QPT "environment"
          :> QPT "service"
          :> Get '[JSON] Charts.MetricsData
  , metricsCatalog
      :: mode
        :- "metrics"
          :> "catalog"
          :> QPT "service"
          :> QPT "search"
          :> QueryParam "limit" Int
          :> QueryParam "offset" Int
          :> QueryParam "active" Bool
          :> Get '[JSON] Telemetry.MetricCatalogResponse
  , schemaGet :: mode :- "schema" :> Get '[JSON] Schema.Schema
  , facetsGet
      :: mode
        :- "facets"
          :> QPT "since"
          :> QPT "from"
          :> QPT "to"
          :> QPT "field"
          :> Get '[JSON] AE.Value
  , rrwebPost :: mode :- "rrweb" :> ReqBody '[JSON] Replay.ReplayPost :> Post '[JSON] AE.Value
  , -- Monitors (CRUD + lifecycle)
    monitorsList :: mode :- "monitors" :> Get '[JSON] [Monitors.QueryMonitor]
  , monitorGet :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> Get '[JSON] Monitors.QueryMonitor
  , monitorCreate :: mode :- Refuses 400 :> "monitors" :> ReqBody '[JSON] MonitorInput :> Post '[JSON] Monitors.QueryMonitor
  , monitorApply :: mode :- Refuses 400 :> Refuses 404 :> "monitors" :> "apply" :> ReqBody '[JSON] MonitorInput :> Post '[JSON] Monitors.QueryMonitor
  , monitorYaml :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> "yaml" :> Get '[JSON] MonitorConfig
  -- ^ /yaml returns the applyable configuration as JSON (same for dashboards);
  -- the CLI renders it as YAML client-side via runYamlDump.
  , monitorUpdate :: mode :- Refuses 400 :> Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> ReqBody '[JSON] MonitorInput :> Put '[JSON] Monitors.QueryMonitor
  , monitorPatch :: mode :- Refuses 400 :> Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> ReqBody '[JSON] MonitorPatch :> Patch '[JSON] Monitors.QueryMonitor
  , monitorDelete :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> Delete '[JSON] NoContent
  , monitorToggleActive :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> "toggle_active" :> Post '[JSON] Monitors.QueryMonitor
  , monitorMute :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> "mute" :> QueryParam "duration_minutes" Int :> Post '[JSON] Monitors.QueryMonitor
  , monitorUnmute :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> "unmute" :> Post '[JSON] Monitors.QueryMonitor
  , monitorResolve :: mode :- Refuses 404 :> "monitors" :> Capture "monitor_id" Monitors.QueryMonitorId :> "resolve" :> Post '[JSON] Monitors.QueryMonitor
  , monitorBulk :: mode :- Refuses 400 :> "monitors" :> "bulk" :> ReqBody '[JSON] (BulkAction UUID.UUID) :> Post '[JSON] (BulkResult UUID.UUID)
  , -- Events body variant (avoids URL length limits)
    eventsQuery :: mode :- Refuses 400 :> "events" :> "query" :> ReqBody '[JSON] EventsQuery :> Post '[JSON] LogResult
  , -- Share links
    shareLinkCreate :: mode :- Refuses 404 :> "share" :> ReqBody '[JSON] ShareLinkCreate :> Post '[JSON] ShareLinkCreated
  , -- Dashboards (CRUD + IaC apply + widgets)
    dashboardsList
      :: mode
        :- "dashboards"
          :> QueryParam "sort" Dashboards.DashboardSort
          :> QPT "team_id"
          :> Get '[JSON] [DashboardSummary]
  , dashboardGet :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> Get '[JSON] DashboardFull
  , -- Widget data resolved server-side, for clients that can't run the widget JS
    -- (the CLI renders these straight into the terminal).
    dashboardData
      :: mode
        :- Refuses 404
          :> "dashboards"
          :> Capture "dashboard_id" Dashboards.DashboardId
          :> "data"
          :> QPT "tab"
          :> QPT "widget"
          :> QPT "since"
          :> QPT "from"
          :> QPT "to"
          :> AllQueryParams
          :> Get '[JSON] DashboardData
  , dashboardCreate :: mode :- Refuses 400 :> "dashboards" :> ReqBody '[JSON] DashboardInput :> Post '[JSON] DashboardFull
  , dashboardApply :: mode :- Refuses 404 :> "dashboards" :> "apply" :> ReqBody '[JSON] DashboardYAMLDoc :> Post '[JSON] DashboardFull
  , dashboardUpdate :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> ReqBody '[JSON] DashboardInput :> Put '[JSON] DashboardFull
  , dashboardPatch :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> ReqBody '[JSON] DashboardPatch :> Patch '[JSON] DashboardFull
  , dashboardDelete :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> Delete '[JSON] NoContent
  , dashboardDuplicate :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "duplicate" :> Post '[JSON] DashboardFull
  , dashboardStar :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "star" :> Post '[JSON] DashboardFull
  , dashboardUnstar :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "star" :> Delete '[JSON] NoContent
  , dashboardYaml :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "yaml" :> Get '[JSON] DashboardYAMLDoc
  , dashboardWidgetUpsert :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "widgets" :> ReqBody '[JSON] Widget.Widget :> Put '[JSON] Widget.Widget
  , dashboardWidgetDelete :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "widgets" :> Capture "widget_id" Text :> Delete '[JSON] NoContent
  , dashboardWidgetsReorder :: mode :- Refuses 404 :> "dashboards" :> Capture "dashboard_id" Dashboards.DashboardId :> "widgets" :> "order" :> ReqBody '[JSON] (Map Text WidgetPosition) :> Patch '[JSON] NoContent
  , dashboardBulk :: mode :- Refuses 400 :> "dashboards" :> "bulk" :> ReqBody '[JSON] (BulkAction UUID.UUID) :> Post '[JSON] (BulkResult UUID.UUID)
  , -- API keys
    apiKeysList :: mode :- "api_keys" :> Get '[JSON] [ApiKeySummary]
  , apiKeyGet :: mode :- Refuses 404 :> "api_keys" :> Capture "key_id" ProjectApiKeys.ProjectApiKeyId :> Get '[JSON] ApiKeySummary
  , apiKeyCreate :: mode :- "api_keys" :> ReqBody '[JSON] ApiKeyCreate :> Post '[JSON] ApiKeyCreated
  , apiKeyActivate :: mode :- Refuses 404 :> "api_keys" :> Capture "key_id" ProjectApiKeys.ProjectApiKeyId :> "activate" :> Post '[JSON] ApiKeySummary
  , apiKeyDeactivate :: mode :- Refuses 404 :> "api_keys" :> Capture "key_id" ProjectApiKeys.ProjectApiKeyId :> "deactivate" :> Post '[JSON] ApiKeySummary
  , apiKeyDelete :: mode :- Refuses 404 :> "api_keys" :> Capture "key_id" ProjectApiKeys.ProjectApiKeyId :> Delete '[JSON] NoContent
  , -- /me + /project (singular) + /issues + /endpoints + /log_patterns
    meGet :: mode :- Refuses 404 :> "me" :> Get '[JSON] MeResponse
  , projectGet :: mode :- Refuses 404 :> "project" :> Get '[JSON] ProjectFull
  , projectPatch :: mode :- Refuses 404 :> "project" :> ReqBody '[JSON] Projects.ProjectPatch :> Patch '[JSON] ProjectFull
  , endpointsList
      :: mode
        :- "endpoints"
          :> QPT "search"
          :> QueryParam "outgoing" Bool
          :> QPage
          :> QueryParam "per_page" Int
          :> Get '[JSON] (Paged EndpointSummary)
  , endpointGet :: mode :- Refuses 404 :> "endpoints" :> Capture "endpoint_id" Endpoints.EndpointId :> Get '[JSON] EndpointFull
  , logPatternsList
      :: mode
        :- "log_patterns"
          :> QPage
          :> QueryParam "per_page" Int
          :> Get '[JSON] (Paged LogPatternSummary)
  , logPatternGet :: mode :- Refuses 404 :> "log_patterns" :> Capture "pattern_id" Int64 :> Get '[JSON] LogPatternFull
  , logPatternAck :: mode :- Refuses 404 :> "log_patterns" :> Capture "pattern_id" Int64 :> "ack" :> Post '[JSON] LogPatternFull
  , logPatternsBulk :: mode :- Refuses 400 :> "log_patterns" :> "bulk" :> ReqBody '[JSON] (BulkAction Int64) :> Post '[JSON] (BulkResult Int64)
  , -- Issues
    issuesList
      :: mode
        :- "issues"
          :> QueryParam "status" IssueStatus
          :> QPT "type"
          :> QPT "service"
          :> QPage
          :> QueryParam "per_page" Int
          :> Get '[JSON] (Paged IssueApiSummary)
  , issueGet :: mode :- Refuses 404 :> "issues" :> Capture "issue_id" Issues.IssueId :> Get '[JSON] IssueApiFull
  , issueAck :: mode :- Refuses 404 :> "issues" :> Capture "issue_id" Issues.IssueId :> "ack" :> QueryParam "duration_minutes" Int :> Post '[JSON] IssueApiFull
  , issueUnack :: mode :- Refuses 404 :> "issues" :> Capture "issue_id" Issues.IssueId :> "unack" :> Post '[JSON] IssueApiFull
  , issueArchive :: mode :- Refuses 404 :> "issues" :> Capture "issue_id" Issues.IssueId :> "archive" :> Post '[JSON] IssueApiFull
  , issueUnarchive :: mode :- Refuses 404 :> "issues" :> Capture "issue_id" Issues.IssueId :> "unarchive" :> Post '[JSON] IssueApiFull
  , issuesBulk :: mode :- Refuses 400 :> "issues" :> "bulk" :> ReqBody '[JSON] (BulkAction Issues.IssueId) :> Post '[JSON] (BulkResult Issues.IssueId)
  , incidentsList :: mode :- "incidents" :> QueryParam "phase" Incidents.EpisodePhase :> QueryParam "limit" Int :> Get '[JSON] [IncidentSummary]
  , incidentGet :: mode :- Refuses 404 :> "incidents" :> Capture "incident_id" Incidents.EpisodeId :> Get '[JSON] IncidentSummary
  , auditEventsList :: mode :- "audit_events" :> QueryParam "source" Projects.ActivitySource :> QueryParam "actor" Text :> QueryParam "before" UTCTime :> QueryParam "limit" Int :> Get '[JSON] [Projects.ActivityEntry]
  , -- Teams + Members
    teamsList :: mode :- "teams" :> Get '[JSON] [TeamSummary]
  , teamGet :: mode :- Refuses 404 :> "teams" :> Capture "team_id" TeamId :> Get '[JSON] TeamFull
  , teamCreate :: mode :- Refuses 400 :> "teams" :> ReqBody '[JSON] TeamInput :> Post '[JSON] TeamFull
  , teamUpdate :: mode :- Refuses 400 :> Refuses 404 :> "teams" :> Capture "team_id" TeamId :> ReqBody '[JSON] TeamInput :> Put '[JSON] TeamFull
  , teamPatch :: mode :- Refuses 400 :> Refuses 404 :> "teams" :> Capture "team_id" TeamId :> ReqBody '[JSON] TeamPatch :> Patch '[JSON] TeamFull
  , teamDelete :: mode :- Refuses 400 :> Refuses 404 :> "teams" :> Capture "team_id" TeamId :> Delete '[JSON] NoContent
  , teamsBulk :: mode :- Refuses 400 :> "teams" :> "bulk" :> ReqBody '[JSON] (BulkAction TeamId) :> Post '[JSON] (BulkResult TeamId)
  , membersList :: mode :- "members" :> Get '[JSON] [MemberSummary]
  , memberGet :: mode :- Refuses 404 :> "members" :> Capture "user_id" Projects.UserId :> Get '[JSON] MemberSummary
  , memberAdd :: mode :- Refuses 400 :> Refuses 404 :> "members" :> ReqBody '[JSON] MemberAdd :> Post '[JSON] MemberSummary
  , memberPatch :: mode :- Refuses 404 :> "members" :> Capture "user_id" Projects.UserId :> ReqBody '[JSON] MemberPatch :> Patch '[JSON] MemberSummary
  , memberRemove :: mode :- Refuses 404 :> "members" :> Capture "user_id" Projects.UserId :> Delete '[JSON] NoContent
  , -- Model Context Protocol endpoint (JSON-RPC; tools derived from this OpenAPI spec)
    mcp :: mode :- "mcp" :> ReqBody '[JSON] AE.Value :> Post '[JSON] AE.Value
  }
  deriving stock (Generic)


apiV1OpenApiSpec :: OpenApi
apiV1OpenApiSpec =
  toOpenApi (Proxy @(Refuses 400 :> Refuses 401 :> NamedRoutes ApiV1Routes))
    & OA.info
    .~ (mempty & OA.title .~ "Monoscope API" & OA.version .~ "1.0" & OA.description ?~ "Observability API for querying logs, traces, and metrics. Requires a Bearer API key and X-Project-Id header.")
      & OA.servers
    .~ [OA.Server "/api/v1" Nothing mempty]
      & OA.components
      . OA.securitySchemes
    .~ SecurityDefinitions (fromList [("BearerAuth", SecurityScheme (SecuritySchemeApiKey (OA.ApiKeyParams "Authorization" OA.ApiKeyHeader)) Nothing)])
      & OA.security
    .~ [OA.SecurityRequirement (fromList [("BearerAuth", [])])]


instance HasServer api ctx => HasServer (Refuses s :> api) ctx where
  type ServerT (Refuses s :> api) m = ServerT api m
  route _ = route (Proxy @api)
  hoistServerWithContext _ = hoistServerWithContext (Proxy @api)


instance (HasOpenApi api, KnownNat s) => HasOpenApi (Refuses s :> api) where
  toOpenApi _ = OA.setResponse (fromIntegral $ natVal $ Proxy @s) (OA.declareResponse "application/json" (Proxy @ApiProblemBody) <&> OA.description .~ "Refused; error.code says why") (toOpenApi (Proxy @api))


type EventsSearchHandler = Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Text -> ATBaseCtx LogResult


type DashboardDataHandler = Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> ATBaseCtx DashboardData


-- API v1 server
apiV1Server :: ApiActor -> ApiPrincipal -> EventsSearchHandler -> DashboardDataHandler -> (AE.Value -> ATBaseCtx AE.Value) -> ServerT (NamedRoutes ApiV1Routes) ATBaseCtx
apiV1Server actor principal queryEvents dashboardRenderer mcpHandler =
  ApiV1Routes
    { ingestionKey = apiIngestionKey principal
    , eventsSearch = queryEvents pid
    , eventGet = apiEventGet pid
    , -- API clients have no browser scope cookie. Omitting either boundary is the
      -- intentional cross-environment/service default; callers that need a scope
      -- state it explicitly and receive the same generated predicate as a chart.
      metricsQuery = \queryM dataTypeM sinceM fromM toM sourceM environmentM serviceM ->
        ChartsPage.queryMetrics Nothing dataTypeM (Just pid) queryM Nothing sinceM fromM toM sourceM Nothing [("environment", environmentM), ("service", serviceM)]
    , metricsCatalog = apiMetricsCatalog pid
    , -- Derive schema from the live introspected column set (seeded at
      -- startup) and decorate with the hand-coded descriptions / examples in
      -- 'Schema.telemetrySchema'. Live entries without a decoration get a
      -- bare {type:"text", description:"", examples:null} entry — so a new
      -- column added to otel_logs_and_spans is queryable + visible in the
      -- schema response without a code edit.
      schemaGet = pure (Schema.deriveSchema ParserExpr.flattenedOtelAttributes)
    , facetsGet = apiFacets pid
    , rrwebPost = Replay.replayPostH pid
    , -- Monitors
      monitorsList = apiMonitorsList pid
    , monitorGet = apiMonitorGet pid
    , monitorCreate = apiMonitorCreate pid
    , monitorApply = apiMonitorApply pid
    , monitorYaml = apiMonitorYaml pid
    , monitorUpdate = apiMonitorUpdate pid
    , monitorPatch = apiMonitorPatch pid
    , monitorDelete = apiMonitorDelete who pid
    , monitorToggleActive = apiMonitorToggleActive pid
    , monitorMute = apiMonitorMute pid
    , monitorUnmute = apiMonitorUnmute pid
    , monitorResolve = apiMonitorResolve pid
    , monitorBulk = apiMonitorBulk who pid
    , eventsQuery = apiEventsQuery queryEvents pid
    , shareLinkCreate = apiShareLinkCreate pid
    , -- Dashboards
      dashboardsList = apiDashboardsList pid
    , dashboardGet = apiDashboardGet pid
    , dashboardData = dashboardRenderer pid
    , dashboardCreate = apiDashboardCreate actor pid
    , dashboardApply = apiDashboardApply actor pid
    , dashboardUpdate = apiDashboardUpdate pid
    , dashboardPatch = apiDashboardPatch pid
    , dashboardDelete = apiDashboardDelete who pid
    , dashboardDuplicate = apiDashboardDuplicate actor pid
    , dashboardStar = apiDashboardStar pid
    , dashboardUnstar = apiDashboardUnstar pid
    , dashboardYaml = apiDashboardYaml pid
    , dashboardWidgetUpsert = apiDashboardWidgetUpsert pid
    , dashboardWidgetDelete = apiDashboardWidgetDelete pid
    , dashboardWidgetsReorder = apiDashboardWidgetsReorder pid
    , dashboardBulk = apiDashboardBulk who pid
    , -- API keys
      apiKeysList = apiKeysList pid
    , apiKeyGet = apiKeyGet pid
    , apiKeyCreate = apiKeyCreate who pid
    , apiKeyActivate = apiKeyActivate who pid
    , apiKeyDeactivate = apiKeyDeactivate who pid
    , apiKeyDelete = apiKeyDelete who pid
    , -- Project, endpoints, log patterns
      meGet = apiMe pid
    , projectGet = apiProjectGet pid
    , projectPatch = apiProjectPatch who pid
    , endpointsList = apiEndpointsList pid
    , endpointGet = apiEndpointGet pid
    , logPatternsList = apiLogPatternsList pid
    , logPatternGet = apiLogPatternGet pid
    , logPatternAck = apiLogPatternAck actor pid
    , logPatternsBulk = apiLogPatternsBulk actor pid
    , -- Issues
      issuesList = apiIssuesList pid
    , issueGet = apiIssueGet pid
    , issueAck = apiIssueAck actor pid
    , issueUnack = apiIssueUnack actor pid
    , issueArchive = apiIssueArchive actor pid
    , issueUnarchive = apiIssueUnarchive actor pid
    , issuesBulk = apiIssuesBulk actor pid
    , incidentsList = apiIncidentsList pid
    , incidentGet = apiIncidentGet pid
    , auditEventsList = \source actorM before limit -> do
        let role = case principal of Authenticated{} -> PM.PAdmin; Editor{} -> PM.PEdit; APIKey{} -> PM.PView; Viewer{} -> PM.PView; DemoReader{} -> PM.PView
        visible <- Investigations.visibleConversationIds pid role $ maybe Investigations.ProjectViewer Investigations.MemberViewer (principalUser actor)
        Projects.projectActivity pid visible source actorM before (maybe 100 (max 1 . min 500) limit)
    , -- Teams + Members
      teamsList = apiTeamsList pid
    , teamGet = apiTeamGet pid
    , teamCreate = apiTeamCreate pid
    , teamUpdate = apiTeamUpdate pid
    , teamPatch = apiTeamPatch pid
    , teamDelete = apiTeamDelete pid
    , teamsBulk = apiTeamsBulk pid
    , membersList = apiMembersList pid
    , memberGet = apiMemberGet pid
    , memberAdd = apiMemberAdd who pid
    , memberPatch = apiMemberPatch who pid
    , memberRemove = apiMemberRemove who pid
    , mcp = mcpHandler
    }
  where
    pid = principal.projectId
    who = apiAuditActor actor principal


-- | The audit log's actor for an @/api/v1@ or MCP write. A session bearer reaches here as
-- 'ApiKeyPrincipal' with only its role, so it is named by that role.
apiAuditActor :: ApiActor -> ApiPrincipal -> Projects.AuditActor
apiAuditActor actor principal = case actor of
  MemberPrincipal uid -> Projects.AuditActor Projects.AKUser (Just uid) Nothing
  ApiKeyPrincipal -> Projects.AuditActor Projects.AKApi Nothing $ Just case principal of
    APIKey _ scope -> "API key (" <> display scope <> ")"
    Authenticated _ -> "API session (admin)"
    Editor _ -> "API session (editor)"
    Viewer _ -> "API session (viewer)"
    DemoReader _ -> "Demo visitor"


-- | Return the value or refuse with a 404 for @r@.
notFoundOr :: Resource -> Maybe a -> ATBaseCtx a
notFoundOr r = maybe (refuse $ NotFound r) pure


-- | 404 unless the row exists /and/ belongs to @pid@.
ownedOr :: HasField "projectId" a Projects.ProjectId => Resource -> Projects.ProjectId -> Maybe a -> ATBaseCtx a
ownedOr r pid = notFoundOr r . (>>= guarded ((pid ==) . (.projectId)))


-- | Result an op reports back to 'bulkExec': an affected-row count
-- (all-or-nothing across @ba.ids@), the explicit list of succeeded ids (the
-- complement of @ba.ids@ is reported as "not applied"), or a full split when
-- the op knows a per-id failure reason.
data BulkOpResult a = BulkCount Int64 | BulkSucceeded [a] | BulkPartial [a] [BulkFailure a]


-- | Lift a count-returning op into a 'BulkOpResult'.
count :: Functor f => f Int64 -> f (BulkOpResult a)
count = fmap BulkCount


-- | Dispatch a 'BulkAction' against a table of named operations. A 'BulkCount'
-- op marks every id succeeded when the count is @>0@, else all "not applied";
-- a 'BulkSucceeded' op reports per-id partial success and a 'BulkPartial' op
-- carries its own failure reasons.
-- Ops that cannot report a count can @pure (BulkCount (length ba.ids))@.
-- @ack@/@unack@ alias @acknowledge@/@unacknowledge@ on every resource.
bulkExec :: Eq a => BulkAction a -> [(Text, ATBaseCtx (BulkOpResult a))] -> ATBaseCtx (BulkResult a)
bulkExec ba ops = do
  let action = T.toLower ba.action
  r <- fromMaybe (refuse $ UnknownBulkAction ba.action) $ List.lookup (fromMaybe action $ List.lookup action [("ack", "acknowledge"), ("unack", "unacknowledge")]) ops
  let mkResult ok = BulkResult{succeeded = ok, failed = [BulkFailure{id = i, error = "not applied"} | i <- ba.ids, i `notElem` ok]}
  pure $ case r of
    BulkCount n -> mkResult $ bool [] ba.ids (n > 0)
    BulkSucceeded ok -> mkResult ok
    BulkPartial ok failed -> BulkResult{succeeded = ok, failed}


-- | Paginated list helper: normalises page/per_page with caps, runs the
-- @(perPage -> offset -> (items, total))@ fetch and builds the envelope.
paged :: Maybe Int -> Maybe Int -> Int -> (Int -> Int -> ATBaseCtx ([a], Int)) -> ATBaseCtx (Paged a)
paged pageM perPageM capPerPage fetch = do
  let page = max 0 (fromMaybe 0 pageM)
      perPage = min capPerPage $ max 1 (fromMaybe 50 perPageM)
      offset = page * perPage
  (items, total) <- fetch perPage offset
  pure Paged{items, totalCount = total, page, perPage, hasMore = offset + length items < total}


apiMonitorsList :: Projects.ProjectId -> ATBaseCtx [Monitors.QueryMonitor]
apiMonitorsList = Monitors.queryMonitorsAll


apiMonitorGet :: Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorGet pid mid = ownedOr RMonitor pid =<< Monitors.queryMonitorById mid


-- | Persist a monitor built from @inp@; @existingM@ carries over the fields an
-- input can't supply (createdAt, trigger history, status).
saveMonitor :: Projects.ProjectId -> Monitors.QueryMonitorId -> Maybe Monitors.QueryMonitor -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
saveMonitor pid mid existingM inp = do
  when (inp.timeWindowMins <= 0) $ refuse NonPositiveTimeWindow
  now <- Time.currentTime
  mon <- either (refuse . InvalidMonitorQuery) pure $ monitorFromInput pid now mid existingM inp
  limits <- Projects.planLimits . maybe "" (.paymentPlan) <$> Projects.projectById pid
  whenJustM (Monitors.monitorLimitBreach limits (isNothing existingM) mon) (refuse . MonitorOverLimit)
  void $ Monitors.queryMonitorUpsert mon
  apiMonitorGet pid mid


apiMonitorCreate :: Projects.ProjectId -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
apiMonitorCreate pid inp = UUID.genUUID >>= \uuid -> saveMonitor pid (Monitors.QueryMonitorId uuid) Nothing inp


apiMonitorUpdate :: Projects.ProjectId -> Monitors.QueryMonitorId -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
apiMonitorUpdate pid mid inp = apiMonitorGet pid mid >>= \existing -> saveMonitor pid mid (Just existing) inp


-- | Upsert keyed by alert title — the monitors-as-code analogue of
-- 'apiDashboardApply' (dashboards key on file_path; monitors on title).
-- Lookup+insert is racy under concurrent same-title applies (no unique index
-- on title to hang ON CONFLICT off); accepted for this human/CI-driven path —
-- the loser just creates a duplicate to clean up.
apiMonitorApply :: Projects.ProjectId -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
apiMonitorApply pid inp =
  Monitors.queryMonitorByTitle pid inp.title >>= \case
    Just existing -> apiMonitorUpdate pid existing.id inp
    Nothing -> apiMonitorCreate pid inp


-- | Inverse of 'monitorFromInput': dump a monitor as the applyable input
-- shape, so `monitors yaml ID > m.yaml && monitors apply m.yaml` round-trips.
apiMonitorYaml :: Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx MonitorConfig
apiMonitorYaml pid mid = do
  m <- apiMonitorGet pid mid
  pure $ monitorConfig $ monitorToInput m


-- | PATCH — merge fields into existing monitor.
apiMonitorPatch :: Projects.ProjectId -> Monitors.QueryMonitorId -> MonitorPatch -> ATBaseCtx Monitors.QueryMonitor
apiMonitorPatch pid mid patch = do
  existing <- apiMonitorGet pid mid
  let i = monitorToInput existing
      (<?) :: Maybe a -> a -> a
      (<?) = flip fromMaybe
  saveMonitor pid mid (Just existing)
    $ MonitorInput
      { unit = patch.unit <|> i.unit
      , title = patch.title <? i.title
      , query = patch.query <? i.query
      , severity = patch.severity <|> i.severity
      , subject = patch.subject <|> i.subject
      , message = patch.message <|> i.message
      , emails = patch.emails <? i.emails
      , emailAll = patch.emailAll <|> i.emailAll
      , slackChannels = patch.slackChannels <? i.slackChannels
      , alertThreshold = patch.alertThreshold <? i.alertThreshold
      , warningThreshold = patch.warningThreshold <|> i.warningThreshold
      , triggerLessThan = patch.triggerLessThan <? i.triggerLessThan
      , checkIntervalMins = patch.checkIntervalMins <? i.checkIntervalMins
      , timeWindowMins = patch.timeWindowMins <? i.timeWindowMins
      , thresholdSustainedForMins = patch.thresholdSustainedForMins <|> i.thresholdSustainedForMins
      , notifyAfterMins = patch.notifyAfterMins <|> i.notifyAfterMins
      , stopAfterCount = patch.stopAfterCount <|> i.stopAfterCount
      , teams = patch.teams <? i.teams
      , visualizationType = patch.visualizationType <|> i.visualizationType
      , alertRecoveryThreshold = patch.alertRecoveryThreshold <|> i.alertRecoveryThreshold
      , warningRecoveryThreshold = patch.warningRecoveryThreshold <|> i.warningRecoveryThreshold
      , active = patch.active
      , environment = patch.environment <|> i.environment
      , service = patch.service <|> i.service
      }


apiMonitorDelete :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx NoContent
apiMonitorDelete who pid mid = do
  m <- apiMonitorGet pid mid
  NoContent <$ Monitors.monitorsBulkUpdate pid Monitors.BADelete Nothing [mid] <* Projects.logAuditAs who pid Projects.AEMonitorDeleted (Just $ Projects.AuditTarget Projects.ATMonitor mid.toText m.alertConfig.title) Nothing


-- | Verify a resource belongs to the project via @fetch@, run a mutation,
-- then re-fetch the post-mutation value. Used by mute/unmute/resolve/toggle
-- style lifecycle endpoints.
withRefetch :: Monad m => m a -> m b -> m a
withRefetch fetch mutate = fetch *> mutate *> fetch


-- | @fetch@ (ownership/validation) then @mutate@, returning 'NoContent'. The
-- delete/unstar/remove lifecycle counterpart of 'withRefetch'.
withRefetchNoContent :: Applicative m => m a -> m b -> m NoContent
withRefetchNoContent fetch mutate = fetch *> mutate $> NoContent


apiMonitorToggleActive :: Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorToggleActive pid mid = withRefetch (apiMonitorGet pid mid) (Monitors.monitorToggleActiveById pid mid)


apiMonitorMute :: Projects.ProjectId -> Monitors.QueryMonitorId -> Maybe Int -> ATBaseCtx Monitors.QueryMonitor
apiMonitorMute pid mid durationM = withRefetch (apiMonitorGet pid mid) (Monitors.monitorsBulkUpdate pid Monitors.BAMute durationM [mid])


apiMonitorUnmute :: Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorUnmute pid mid = withRefetch (apiMonitorGet pid mid) (Monitors.monitorsBulkUpdate pid Monitors.BAUnmute Nothing [mid])


apiMonitorResolve :: Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorResolve pid mid = withRefetch (apiMonitorGet pid mid) (Monitors.monitorsBulkUpdate pid Monitors.BAResolve Nothing [mid])


apiMonitorBulk :: Projects.AuditActor -> Projects.ProjectId -> BulkAction UUID.UUID -> ATBaseCtx (BulkResult UUID.UUID)
apiMonitorBulk who pid ba =
  bulkExec
    ba
    [ (slug, count $ auditedBulk who pid (Monitors.monitorAuditEvent act) ba $ Monitors.monitorsBulkUpdate pid act ba.durationMinutes qIds)
    | (slug, act) <- [("delete", Monitors.BADelete), ("activate", Monitors.BAReactivate), ("deactivate", Monitors.BADeactivate), ("mute", Monitors.BAMute), ("unmute", Monitors.BAUnmute), ("resolve", Monitors.BAResolve)]
    ]
  where
    qIds = Monitors.QueryMonitorId <$> ba.ids


toSummary :: Dashboards.DashboardVM -> DashboardSummary
toSummary d =
  DashboardSummary
    { id = d.id
    , title = d.title
    , tags = d.tags
    , teams = d.teams
    , starred = isJust d.starredSince
    , createdAt = d.createdAt
    , updatedAt = d.updatedAt
    , filePath = d.filePath
    }


toFull :: Dashboards.DashboardVM -> DashboardFull
toFull d = DashboardFull{summary = toSummary d, fileSha = d.fileSha, schema = d.schema}


apiDashboardsList :: Projects.ProjectId -> Maybe Dashboards.DashboardSort -> Maybe Text -> ATBaseCtx [DashboardSummary]
apiDashboardsList pid sortM teamIdM = do
  ds <- case UUIDId <$> (teamIdM >>= UUID.fromText) of
    Just teamId -> Dashboards.selectDashboardsByTeam pid teamId
    -- Titles read A-Z; dates newest first.
    Nothing -> Dashboards.selectDashboardsSortedBy pid (bool Dashboards.Desc Dashboards.Asc (sortM == Just Dashboards.DSTitle)) (fromMaybe Dashboards.DSUpdatedAt sortM)
  pure $ toSummary <$> ds


apiDashboardGet :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx DashboardFull
apiDashboardGet pid did = toFull <$> dashboardVM pid did


dashboardVM :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx Dashboards.DashboardVM
dashboardVM pid did = notFoundOr RDashboard =<< Dashboards.getDashboardByProjectId pid did


-- | Insert a new dashboard row from an input.
insertDashboard :: Projects.ProjectId -> Projects.UserId -> UTCTime -> Dashboards.DashboardId -> Text -> Maybe [Text] -> Maybe [PM.TeamId] -> Maybe Text -> Maybe Dashboards.Dashboard -> ATBaseCtx DashboardFull
insertDashboard pid uid now did title tags teams filePath schema = do
  let d =
        (Dashboards.mkDashboardVM did pid now uid)
          { Dashboards.schema = schema
          , Dashboards.tags = V.fromList (fromMaybe [] tags)
          , Dashboards.title = title
          , Dashboards.teams = V.fromList (fromMaybe [] teams)
          , Dashboards.filePath = filePath
          }
  toFull <$> Dashboards.insert d


apiDashboardCreate :: ApiActor -> Projects.ProjectId -> DashboardInput -> ATBaseCtx DashboardFull
apiDashboardCreate principal pid inp = do
  when (T.null inp.title) $ refuse $ Required "title"
  now <- Time.currentTime
  did <- UUIDId <$> UUID.genUUID
  insertDashboard pid (fromMaybe Projects.systemUserId $ principalUser principal) now did inp.title inp.tags inp.teams inp.filePath inp.schema


-- | Upsert keyed by file_path.
apiDashboardApply :: ApiActor -> Projects.ProjectId -> DashboardYAMLDoc -> ATBaseCtx DashboardFull
apiDashboardApply principal pid doc = do
  now <- Time.currentTime
  existingM <- Dashboards.getDashboardByFilePath pid doc.filePath
  let newTitle = fromMaybe (T.takeWhileEnd (/= '/') doc.filePath) doc.title
  case existingM of
    Just existing -> do
      ed <- requireEditable existing
      _ <- updateSchema ed doc.schema (Just now)
      _ <- updateTitle ed newTitle
      whenJust doc.tags (void . Dashboards.updateTags pid existing.id . V.fromList)
      apiDashboardGet pid existing.id
    Nothing -> do
      did <- UUIDId <$> UUID.genUUID
      insertDashboard pid (fromMaybe Projects.systemUserId $ principalUser principal) now did newTitle doc.tags doc.teams (Just doc.filePath) (Just doc.schema)


apiDashboardUpdate :: Projects.ProjectId -> Dashboards.DashboardId -> DashboardInput -> ATBaseCtx DashboardFull
apiDashboardUpdate pid did inp =
  apiDashboardPatch pid did DashboardPatch{title = Just inp.title, tags = inp.tags, teams = inp.teams, filePath = inp.filePath, schema = inp.schema}


apiDashboardPatch :: Projects.ProjectId -> Dashboards.DashboardId -> DashboardPatch -> ATBaseCtx DashboardFull
apiDashboardPatch pid did patch = do
  vm <- dashboardVM pid did
  now <- Time.currentTime
  when (isJust patch.title || isJust patch.schema) do
    ed <- requireEditable vm
    whenJust patch.title $ void . updateTitle ed
    whenJust patch.schema $ \s -> void $ updateSchema ed s (Just now)
  whenJust patch.tags $ void . Dashboards.updateTags pid did . V.fromList
  apiDashboardGet pid did


apiDashboardDelete :: Projects.AuditActor -> Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx NoContent
apiDashboardDelete who pid did = do
  d <- apiDashboardGet pid did
  NoContent <$ Dashboards.deleteDashboardsByIds pid (V.singleton did) <* Projects.logAuditAs who pid Projects.AEDashboardDeleted (Just $ Projects.AuditTarget Projects.ATDashboard did.toText d.summary.title) Nothing


apiDashboardDuplicate :: ApiActor -> Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx DashboardFull
apiDashboardDuplicate principal pid did = do
  existing <- dashboardVM pid did
  now <- Time.currentTime
  newId <- UUIDId <$> UUID.genUUID
  toFull <$> (Dashboards.insert =<< duplicate (fromMaybe Projects.systemUserId $ principalUser principal) now newId existing)


apiDashboardStar :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx DashboardFull
apiDashboardStar pid did =
  withRefetch (apiDashboardGet pid did) (Time.currentTime >>= Dashboards.updateStarredSince pid did . Just)


apiDashboardUnstar :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx NoContent
apiDashboardUnstar pid did = withRefetchNoContent (apiDashboardGet pid did) (Dashboards.updateStarredSince pid did Nothing)


apiDashboardYaml :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx DashboardYAMLDoc
apiDashboardYaml pid did = do
  d <- apiDashboardGet pid did
  pure
    DashboardYAMLDoc
      { filePath = fromMaybe "" d.summary.filePath
      , title = Just d.summary.title
      , tags = Just (V.toList d.summary.tags)
      , teams = Just (V.toList d.summary.teams)
      , schema = fromMaybe def d.schema
      }


-- | Ownership-check the dashboard, rewrite its widget list with @f@ and persist.
withWidgets :: Projects.ProjectId -> Dashboards.DashboardId -> ([Widget.Widget] -> [Widget.Widget]) -> ATBaseCtx ()
withWidgets pid did f = do
  vm <- dashboardVM pid did
  ed <- requireEditable vm
  now <- Time.currentTime
  void $ updateSchema ed (fromMaybe def vm.schema & #widgets %~ f) (Just now)


-- | Widget upsert: replace the widget (by id) within the dashboard schema.
apiDashboardWidgetUpsert :: Projects.ProjectId -> Dashboards.DashboardId -> Widget.Widget -> ATBaseCtx Widget.Widget
apiDashboardWidgetUpsert pid did widget =
  widget <$ withWidgets pid did \ws -> case break ((== Just (fromMaybe "" widget.id)) . (.id)) ws of
    (pre, _ : post) -> pre ++ [widget] ++ post
    _ -> ws ++ [widget]


apiDashboardWidgetDelete :: Projects.ProjectId -> Dashboards.DashboardId -> Text -> ATBaseCtx NoContent
apiDashboardWidgetDelete pid did wId = NoContent <$ withWidgets pid did (filter ((/= Just wId) . (.id)))


apiDashboardWidgetsReorder :: Projects.ProjectId -> Dashboards.DashboardId -> Map Text WidgetPosition -> ATBaseCtx NoContent
apiDashboardWidgetsReorder pid did positions = NoContent <$ withWidgets pid did (fmap applyPos)
  where
    applyPos w = maybe w update (w.id >>= (`Map.lookup` positions))
      where
        update p =
          let l = fromMaybe def w.layout
           in w{Widget.layout = Just l{Widget.x = Just p.x, Widget.y = Just p.y, Widget.w = Just p.w, Widget.h = Just p.h}}


toApiKeySummary :: ProjectApiKeys.ProjectApiKey -> ApiKeySummary
toApiKeySummary k =
  ApiKeySummary
    { id = k.id
    , title = k.title
    , keyPrefix = T.take 12 k.keyPrefix
    , active = k.active
    , createdAt = k.createdAt
    , scope = k.keyScope
    }


apiKeysList :: Projects.ProjectId -> ATBaseCtx [ApiKeySummary]
apiKeysList pid = fmap toApiKeySummary <$> ProjectApiKeys.projectApiKeysByProjectId pid


apiKeyGet :: Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx ApiKeySummary
apiKeyGet pid kid = toApiKeySummary <$> (ownedOr RApiKey pid =<< ProjectApiKeys.getProjectApiKey kid)


apiKeyCreate :: Projects.AuditActor -> Projects.ProjectId -> ApiKeyCreate -> ATBaseCtx ApiKeyCreated
apiKeyCreate who pid inp = do
  authCtx <- ask @AuthContext
  keyUUID <- UUID.genUUID
  encryptedKeyB64 <- ProjectApiKeys.encodeApiKeyB64 authCtx.config.apiKeyEncryptionSecretKey keyUUID
  k <- ProjectApiKeys.newProjectApiKeys pid keyUUID inp.title (fromMaybe ScopeFull inp.scope) encryptedKeyB64
  ProjectApiKeys.insertProjectApiKey k
  Projects.logAuditAs who pid Projects.AEApiKeyCreated Nothing (Just $ AE.object ["title" AE..= inp.title, "scope" AE..= k.keyScope])
  pure ApiKeyCreated{summary = toApiKeySummary k, key = encryptedKeyB64}


apiKeyActivate :: Projects.AuditActor -> Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx ApiKeySummary
apiKeyActivate who pid kid = withRefetch (apiKeyGet pid kid) (ProjectApiKeys.activateApiKey kid <* auditKey who pid Projects.AEApiKeyActivated kid)


apiKeyDeactivate :: Projects.AuditActor -> Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx ApiKeySummary
apiKeyDeactivate who pid kid = do
  s <- apiKeyGet pid kid
  _ <- revokeKey kid <* auditKey who pid Projects.AEApiKeyRevoked kid
  -- getProjectApiKey filters to active keys, so return pre-fetched summary with active=False
  pure $ s & #active .~ False


apiKeyDelete :: Projects.AuditActor -> Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx NoContent
apiKeyDelete who pid kid = withRefetchNoContent (apiKeyGet pid kid) (revokeKey kid <* auditKey who pid Projects.AEApiKeyRevoked kid)


auditKey :: Projects.AuditActor -> Projects.ProjectId -> Projects.AuditEvent -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx ()
auditKey who pid event kid = Projects.logAuditAs who pid event Nothing (Just $ AE.object ["key_id" AE..= kid])


-- | Revoking in the database alone left the key authenticating from 'projectKeyCache' for up
-- to its 30-minute TTL, so a leaked key revoked from the CLI kept working.
revokeKey :: ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx Int64
revokeKey kid = do
  key <- ProjectApiKeys.getProjectApiKey kid
  cache <- (.projectKeyCache) <$> ask @AuthContext
  ProjectApiKeys.revokeApiKey kid <* whenJust key \k -> liftIO (Cache.insert cache k.keyPrefix Nothing)


apiEventsQuery :: EventsSearchHandler -> Projects.ProjectId -> EventsQuery -> ATBaseCtx LogResult
apiEventsQuery queryEvents pid q = queryEvents pid q.query q.since q.from q.to q.source q.limit q.withChildren q.includeAttributes q.environment q.service


-- | Bulk action: currently supports "delete".
apiDashboardBulk :: Projects.AuditActor -> Projects.ProjectId -> BulkAction UUID.UUID -> ATBaseCtx (BulkResult UUID.UUID)
apiDashboardBulk who pid ba =
  bulkExec ba [("delete", count $ auditedBulk who pid Projects.AEDashboardDeleted ba $ Dashboards.deleteDashboardsByIds pid (V.fromList $ UUIDId <$> ba.ids))]


-- | A bulk write, audited once with the ids it was asked for when it changed anything.
auditedBulk :: Projects.AuditActor -> Projects.ProjectId -> Projects.AuditEvent -> BulkAction UUID.UUID -> ATBaseCtx Int64 -> ATBaseCtx Int64
auditedBulk who pid event ba act = act >>= \n -> n <$ when (n > 0) (Projects.logAuditAs who pid event Nothing (Just $ AE.object ["ids" AE..= ba.ids]))


-- | Payload for POST /share. event_type defaults to "request" (log/span also accepted).
data ShareLinkCreate = ShareLinkCreate
  { eventId :: UUID.UUID
  , eventCreatedAt :: UTCTime
  , eventType :: Maybe ShareEvents.ShareKind
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ShareLinkCreate
  deriving (ToSchema) via SnakeSchema ShareLinkCreate


-- | Response: `{ id: UUID, url: Text }`. URL lasts 48 hours.
-- Keep in sync with the SQL interval in 'Pages.Share.getShareLink' and
-- the user-facing copy in 'Pages.Share'.
data ShareLinkCreated = ShareLinkCreated
  { id :: UUID.UUID
  , url :: Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ShareLinkCreated
  deriving (ToSchema) via SnakeSchema ShareLinkCreated


apiShareLinkCreate :: Projects.ProjectId -> ShareLinkCreate -> ATBaseCtx ShareLinkCreated
apiShareLinkCreate pid req = do
  authCtx <- ask @AuthContext
  _ <- notFoundOr REvent =<< Telemetry.otelRecordByProjectAndId pid req.eventCreatedAt req.eventId
  shareId <- UUID.genUUID
  ShareEvents.createShareLink shareId pid req.eventId (fromMaybe ShareEvents.ShareRequest req.eventType) req.eventCreatedAt
  let url = hostPath authCtx.config.hostUrl $ "share/r/" <> UUID.toText shareId
  pure ShareLinkCreated{id = shareId, url}


toProjectFull :: Projects.Project -> [Text] -> ProjectFull
toProjectFull p emails =
  ProjectFull
    { summary = upcast p
    , dailyNotif = p.dailyNotif
    , weeklyNotif = p.weeklyNotif
    , notifyEmails = emails
    , endpointAlerts = p.endpointAlerts
    , errorAlerts = p.errorAlerts
    }


apiMe :: Projects.ProjectId -> ATBaseCtx MeResponse
apiMe pid = do
  p <- notFoundOr RProject =<< Projects.projectById pid
  ctx <- ask @AuthContext
  pure MeResponse{projectId = pid, project = upcast p, hostUrl = ctx.config.hostUrl}


apiIngestionKey :: ApiPrincipal -> ATBaseCtx (Headers '[Header "Cache-Control" Text] Wire.IngestionKey)
apiIngestionKey = \case
  DemoReader _ -> refuse AuthenticationRequired
  Viewer _ -> refuse InsufficientRole
  -- A key already is a credential: handing it a sibling key let it outlive its own revocation.
  APIKey _ _ -> refuse InsufficientRole
  Authenticated pid -> ingestionKey pid
  -- Settings already shows editors the project's keys.
  Editor pid -> ingestionKey pid
  where
    -- An ingest-only key is preferred: it is what an SDK needs, and the least a leak exposes.
    ingestionKey pid = do
      whenNothingM_ (Projects.activeProjectById pid) $ refuse ProjectInactive
      keys <- ProjectApiKeys.projectApiKeysByProjectId pid
      k <- maybe (refuse NoActiveIngestionKey) pure $ viaNonEmpty head $ sortOn ((/= ScopeIngest) . (.keyScope)) [key | key <- keys, key.active, isNothing key.deletedAt, key.keyScope /= ScopeRead]
      pure $ addHeader ("no-store" :: Text) (Wire.IngestionKey k.keyPrefix)


apiProjectGet :: Projects.ProjectId -> ATBaseCtx ProjectFull
apiProjectGet pid = do
  p <- notFoundOr RProject =<< Projects.projectById pid
  emails <- maybe [] (V.toList . (.notify_emails)) <$> PM.getEveryoneTeam pid
  pure $ toProjectFull p emails


-- | Partial update: only provided fields change. 0 rows affected ⇒ 404.
apiProjectPatch :: Projects.AuditActor -> Projects.ProjectId -> Projects.ProjectPatch -> ATBaseCtx ProjectFull
apiProjectPatch who pid patch = do
  now <- Time.currentTime
  n <- Projects.patchProjectSettings pid patch now
  when (n == 0) $ refuse $ NotFound RProject
  Projects.logAuditAs who pid Projects.AEProjectUpdated Nothing Nothing
  apiProjectGet pid


endpointToSummary :: Endpoints.Endpoint -> EndpointSummary
endpointToSummary e =
  EndpointSummary
    { id = e.id
    , projectId = e.projectId
    , urlPath = e.urlPath
    , method = e.method
    , host = e.host
    , hash = e.hash
    , outgoing = e.outgoing
    , description = e.description
    , serviceName = e.serviceName
    , environment = e.environment
    , totalRequests = Nothing
    , lastSeen = Nothing
    }


apiEndpointsList :: Projects.ProjectId -> Maybe Text -> Maybe Bool -> Maybe Int -> Maybe Int -> ATBaseCtx (Paged EndpointSummary)
apiEndpointsList pid searchM outgoingM pageM perPageM = paged pageM perPageM 100 $ \perPage offset ->
  first (fmap endpointToSummary) <$> Endpoints.listEndpointsPaged pid (fromMaybe False outgoingM) searchM perPage offset


apiEndpointGet :: Projects.ProjectId -> Endpoints.EndpointId -> ATBaseCtx EndpointFull
apiEndpointGet pid eid = do
  e <- notFoundOr REndpoint =<< Endpoints.getEndpointById pid eid
  pure EndpointFull{summary = endpointToSummary e, urlParams = e.urlParams, createdAt = e.createdAt, updatedAt = e.updatedAt}


logPatternToSummary :: LogPatterns.LogPattern -> LogPatternSummary
logPatternToSummary lp =
  LogPatternSummary
    { id = LogPatterns.unLogPatternId lp.id
    , projectId = lp.projectId
    , patternHash = lp.patternHash
    , sourceField = lp.sourceField
    , serviceName = lp.serviceName
    , logLevel = lp.logLevel
    , state = lp.state
    , occurrenceCount = lp.occurrenceCount
    , firstSeenAt = zonedTimeToUTC lp.firstSeenAt
    , lastSeenAt = zonedTimeToUTC lp.lastSeenAt
    , isError = lp.isError
    }


apiLogPatternsList :: Projects.ProjectId -> Maybe Int -> Maybe Int -> ATBaseCtx (Paged LogPatternSummary)
apiLogPatternsList pid pageM perPageM = paged pageM perPageM 200 $ \perPage offset ->
  (,)
    . fmap logPatternToSummary
    <$> LogPatterns.getLogPatterns pid perPage offset
    <*> LogPatterns.countLogPatterns pid


fetchLogPattern :: Projects.ProjectId -> Int64 -> ATBaseCtx LogPatterns.LogPattern
fetchLogPattern pid lpid = notFoundOr RLogPattern =<< LogPatterns.getLogPatternByIdScoped pid lpid


apiLogPatternGet :: Projects.ProjectId -> Int64 -> ATBaseCtx LogPatternFull
apiLogPatternGet pid lpid = do
  lp <- fetchLogPattern pid lpid
  pure LogPatternFull{summary = logPatternToSummary lp, logPattern = lp.logPattern, sampleMessage = lp.sampleMessage}


apiLogPatternAck :: ApiActor -> Projects.ProjectId -> Int64 -> ATBaseCtx LogPatternFull
apiLogPatternAck principal pid lpid =
  fetchLogPattern pid lpid
    *> LogPatterns.setLogPatternStatesByIds pid (principalUser principal) (V.singleton lpid) LogPatterns.LPSAcknowledged
    *> apiLogPatternGet pid lpid


apiLogPatternsBulk :: ApiActor -> Projects.ProjectId -> BulkAction Int64 -> ATBaseCtx (BulkResult Int64)
apiLogPatternsBulk principal pid ba =
  bulkExec
    ba
    [ ("acknowledge", setState LogPatterns.LPSAcknowledged)
    , ("ignore", setState LogPatterns.LPSIgnored)
    ]
  where
    setState st = BulkSucceeded <$> LogPatterns.setLogPatternStatesByIds pid (principalUser principal) (V.fromList ba.ids) st


issueToSummary :: Issues.Issue -> IssueApiSummary
issueToSummary i =
  IssueApiSummary
    { id = i.id
    , projectId = i.projectId
    , issueType = i.issueType
    , title = i.title
    , severity = display i.severity
    , critical = i.critical
    , service = i.service
    , affectedRequests = i.affectedRequests
    , affectedClients = i.affectedClients
    , acknowledged = isJust i.acknowledgedAt
    , acknowledgedUntil = zonedTimeToUTC <$> i.acknowledgedUntil
    , archived = isJust i.archivedAt
    , createdAt = zonedTimeToUTC i.createdAt
    , updatedAt = zonedTimeToUTC i.updatedAt
    }


apiIssuesList
  :: Projects.ProjectId
  -> Maybe IssueStatus -- status: open|acknowledged|archived|all
  -> Maybe Text -- issue_type filter
  -> Maybe Text -- service filter
  -> Maybe Int -- page
  -> Maybe Int -- per_page
  -> ATBaseCtx (Paged IssueApiSummary)
apiIssuesList pid statusM typeM svcM pageM perPageM = paged pageM perPageM 200 $ \perPage offset ->
  let baseFilters = case fromMaybe ISOpen statusM of
        ISOpen -> Issues.issueQueueFilters Issues.QInbox
        ISAcknowledged -> Issues.issueQueueFilters Issues.QAcknowledged
        ISArchived -> Issues.issueQueueFilters Issues.QArchived
        ISAll -> Issues.defIssueFilters{Issues.spam = Issues.IsNull}
      -- An empty query param means "no filter", not "match the empty string".
      oneOf = filter (not . T.null) . maybeToList
   in first (fmap issueToSummary)
        <$> Issues.selectIssues
          pid
          Issues.PIssue
          baseFilters
            { Issues.types = oneOf typeM
            , Issues.services = oneOf svcM
            , Issues.order = Just "-last_seen"
            , Issues.limit = perPage
            , Issues.offset = offset
            }


incidentToSummary :: Incidents.Episode -> IncidentSummary
incidentToSummary incident =
  IncidentSummary
    { id = incident.id
    , projectId = incident.projectId
    , issueId = incident.issueId
    , phase = incident.phase
    , startedAt = incident.startedAt
    , lastEventAt = incident.lastEventAt
    , closedAt = incident.closedAt
    }


apiIncidentsList :: Projects.ProjectId -> Maybe Incidents.EpisodePhase -> Maybe Int -> ATBaseCtx [IncidentSummary]
apiIncidentsList pid phase limit = map incidentToSummary <$> Incidents.listEpisodes pid phase (fromMaybe 20 limit)


apiIncidentGet :: Projects.ProjectId -> Incidents.EpisodeId -> ATBaseCtx IncidentSummary
apiIncidentGet pid eid = incidentToSummary <$> (notFoundOr RIncident =<< Incidents.getEpisode pid eid)


fetchIssue :: Projects.ProjectId -> Issues.IssueId -> ATBaseCtx Issues.Issue
fetchIssue pid iid = notFoundOr RIssue =<< Issues.selectIssueById pid iid


apiIssueGet :: Projects.ProjectId -> Issues.IssueId -> ATBaseCtx IssueApiFull
apiIssueGet pid iid = do
  i <- fetchIssue pid iid >>= enrichIssue pid
  activity <- map (\entry -> IssueApiActivity (show entry.event) entry.createdBy entry.createdAt) <$> Issues.selectIssueActivity pid iid
  pure IssueApiFull{summary = issueToSummary i, recommendedAction = i.recommendedAction, migrationComplexity = i.migrationComplexity, issueData = coerce i.issueData, activity}


-- | Fill an empty @stack_trace@ on a runtime-exception issue with a synthesised
-- one derived from the trace's span hierarchy. GHC doesn't capture a backtrace
-- by default, so without this fallback the API/CLI surfaces an empty string.
-- TODO(perf): store the synth stack at ingestion to avoid these 2 extra queries.
enrichIssue :: Projects.ProjectId -> Issues.Issue -> ATBaseCtx Issues.Issue
enrichIssue pid issue = case Issues.issuePayload issue of
  Just (Issues.RuntimeExceptionP rd) -> do
    lastEvent <- ErrorPatterns.selectErrorLastEventAt pid issue.targetHash issue.isFramework
    let rd' :: Issues.RuntimeExceptionData
        rd' = rd{Issues.lastSeen = maybe rd.lastSeen (max rd.lastSeen) lastEvent}
        withData d = issue{Issues.issueData = Aeson (Issues.payloadJson (Issues.RuntimeExceptionP d))}
    if not (T.null rd.stackTrace)
      then pure (withData rd')
      else do
        epM <- ErrorPatterns.getErrorPatternByHash pid issue.targetHash
        case epM >>= \ep -> (,zonedTimeToUTC ep.updatedAt) <$> ep.recentTraceId of
          Nothing -> pure (withData rd')
          Just (trId, ts) -> do
            now <- Time.currentTime
            synth <- synthStackFromSpans trId <$> Telemetry.getSpanRecordsByTraceId pid trId (Just ts) now Nothing
            pure $ withData rd'{Issues.stackTrace = synth}
  _ -> pure issue


-- | Build a pseudo-stacktrace from a trace's spans, ordered by start time and
-- annotated with service + span id. Errored span is marked with @!!@.
synthStackFromSpans :: Text -> [Telemetry.OtelLogsAndSpans] -> Text
synthStackFromSpans _ [] = ""
synthStackFromSpans trId spans =
  "(synthesized from trace "
    <> trId
    <> " — GHC backtrace unavailable; spans ordered by start time, !! marks the errored span)\n"
    <> T.intercalate "\n" (map formatOne (sortOn (.start_time) spans))
  where
    formatOne s =
      bool "   " "!! " (s.status_code == Just "ERROR")
        <> "at "
        <> fromMaybe "<unnamed>" s.name
        <> foldMap (\v -> " [" <> v <> "]") (Telemetry.spanServiceName s)
        <> " (span="
        <> fromMaybe "?" (s.context >>= (.span_id))
        <> ")"


-- | Apply one lifecycle change and record it, as the UI does, so its timeline
-- and its Slack threads hear about API actions too.
issueMutate :: ApiActor -> Projects.ProjectId -> Issues.IssueId -> Issues.IssueEvent -> Maybe AE.Value -> ([Issues.IssueId] -> ATBaseCtx Int64) -> ATBaseCtx IssueApiFull
issueMutate principal pid iid event meta op = do
  void $ fetchIssue pid iid
  changed <- op [iid]
  when (changed > 0) $ Issues.logIssueActivity pid iid event (principalUser principal) meta
  apiIssueGet pid iid


-- | Acknowledge, silencing notifications for @duration_minutes@ — or
-- indefinitely (until the issue regresses or is un-acked) when omitted.
apiIssueAck :: ApiActor -> Projects.ProjectId -> Issues.IssueId -> Maybe Int -> ATBaseCtx IssueApiFull
apiIssueAck principal pid iid durationM =
  mkAckSet principal durationM >>= \ack -> issueMutate principal pid iid Issues.IEAcknowledged (ackMeta ack) \ids -> Issues.setAckState pid ids (Just ack)


ackMeta :: Issues.AckSet -> Maybe AE.Value
ackMeta ack = Just $ AE.object ["until" AE..= Issues.ackUntil ack.at ack.window]


-- | Build an 'Issues.AckSet' for @now@ from an optional duration in minutes.
-- API-key callers have no member attribution.
mkAckSet :: ApiActor -> Maybe Int -> ATBaseCtx Issues.AckSet
mkAckSet principal durationM = do
  now <- Time.currentTime
  pure Issues.AckSet{at = now, by = principalUser principal, window = maybe Issues.AckIndefinite Issues.AckFor durationM}


apiIssueUnack :: ApiActor -> Projects.ProjectId -> Issues.IssueId -> ATBaseCtx IssueApiFull
apiIssueUnack principal pid iid = issueMutate principal pid iid Issues.IEUnacknowledged Nothing \ids -> Issues.setAckState pid ids Nothing


apiIssueArchive :: ApiActor -> Projects.ProjectId -> Issues.IssueId -> ATBaseCtx IssueApiFull
apiIssueArchive principal pid iid = do
  now <- Time.currentTime
  issueMutate principal pid iid Issues.IEArchived Nothing \ids -> Issues.setArchiveState pid ids (Just (now, Issues.ArchiveIndefinite))


apiIssueUnarchive :: ApiActor -> Projects.ProjectId -> Issues.IssueId -> ATBaseCtx IssueApiFull
apiIssueUnarchive principal pid iid = issueMutate principal pid iid Issues.IEUnarchived Nothing \ids -> Issues.setArchiveState pid ids Nothing


apiIssuesBulk :: ApiActor -> Projects.ProjectId -> BulkAction Issues.IssueId -> ATBaseCtx (BulkResult Issues.IssueId)
apiIssuesBulk principal pid ba = do
  now <- Time.currentTime
  ackSet <- mkAckSet principal ba.durationMinutes
  let logged event meta op = count op <* forM_ ba.ids \i -> Issues.logIssueActivity pid i event (principalUser principal) meta
  bulkExec
    ba
    [ ("acknowledge", logged Issues.IEAcknowledged (ackMeta ackSet) $ Issues.setAckState pid ba.ids (Just ackSet))
    , ("unacknowledge", logged Issues.IEUnacknowledged Nothing $ Issues.setAckState pid ba.ids Nothing)
    , ("archive", logged Issues.IEArchived Nothing $ Issues.setArchiveState pid ba.ids (Just (now, Issues.ArchiveIndefinite)))
    , ("unarchive", logged Issues.IEUnarchived Nothing $ Issues.setArchiveState pid ba.ids Nothing)
    , ("merge", selected >>= Issues.withoutUnmerged pid >>= Issues.mergeIssues pid (principalUser principal) ba.reason <&> BulkSucceeded . maybe [] (\(canon, merged) -> canon.id : merged))
    , ("unmerge", BulkSucceeded <$> (selected >>= Issues.unmergeIssues pid (principalUser principal)))
    ]
  where
    selected = catMaybes <$> traverse (Issues.selectIssueById pid) ba.ids


toTeamSummary :: PM.Team -> TeamSummary
toTeamSummary t =
  TeamSummary
    { id = t.id
    , name = t.name
    , handle = t.handle
    , description = t.description
    , isEveryone = t.is_everyone
    , memberCount = V.length t.members
    , createdAt = t.created_at
    , updatedAt = t.updated_at
    }


apiTeamGet :: Projects.ProjectId -> TeamId -> ATBaseCtx TeamFull
apiTeamGet pid tid = do
  t <- fetchTeam pid tid
  -- One users lookup for every member ('Projects.usersByIds' short-circuits on an empty vector).
  members <- Projects.usersByIds t.members <&> fmap \u -> UserRef{id = u.id.unwrap, email = CI.original u.email, name = Projects.userDisplayName u}
  pure
    TeamFull
      { summary = toTeamSummary t
      , members
      , notifyEmails = V.toList t.notify_emails
      , slackChannels = V.toList t.slack_channels
      , discordChannels = V.toList t.discord_channels
      , phoneNumbers = V.toList t.phone_numbers
      , pagerdutyServices = V.toList t.pagerduty_services
      }


-- | Fetch a single team by id (scoped to project). 404s if missing.
fetchTeam :: Projects.ProjectId -> TeamId -> ATBaseCtx PM.Team
fetchTeam pid tid = notFoundOr RTeam =<< PM.getTeamById pid tid


-- | 'fetchTeam' that also rejects the everyone team, which is not editable here.
fetchEditableTeam :: Projects.ProjectId -> TeamId -> ATBaseCtx PM.Team
fetchEditableTeam pid tid = do
  t <- fetchTeam pid tid
  t <$ when t.is_everyone (refuse EveryoneTeamNotUpdatable)


apiTeamsList :: Projects.ProjectId -> ATBaseCtx [TeamSummary]
apiTeamsList pid = fmap toTeamSummary <$> PM.getTeams pid


-- | Validate an input and build 'PM.TeamDetails', resolving optional collections to empty.
teamDetailsFromInput :: Projects.ProjectId -> TeamInput -> ATBaseCtx PM.TeamDetails
teamDetailsFromInput pid inp = do
  when (T.null inp.name) $ refuse $ Required "name"
  assertHandleAllowed inp.handle
  assertDiscordChannelsOwned pid (fold inp.discordChannels)
  phoneNumbers <- phonesE164 (fold inp.phoneNumbers)
  pure
    PM.TeamDetails
      { name = inp.name
      , description = fromMaybe "" inp.description
      , handle = inp.handle
      , members = vml (fmap Projects.UserId <$> inp.members)
      , notifyEmails = vml inp.notifyEmails
      , slackChannels = vml inp.slackChannels
      , discordChannels = vml inp.discordChannels
      , phoneNumbers
      , pagerdutyServices = vml inp.pagerdutyServices
      , disabledChannels = V.empty
      }
  where
    vml :: Maybe [a] -> V.Vector a
    vml = V.fromList . fromMaybe []


-- | Rejects the reserved "everyone" handle.
assertHandleAllowed :: Text -> ATBaseCtx ()
assertHandleAllowed h
  | T.toLower h == "everyone" =
      refuse ReservedHandle
  | T.null h = refuse $ Required "handle"
  | otherwise = pass


-- | Twilio only delivers to E.164 numbers; refuse the rest at the boundary instead of failing every alert.
phonesE164 :: [Text] -> ATBaseCtx (V.Vector Text)
phonesE164 ns = case Notify.partitionPhones ns of
  ([], ok) -> pure $ V.fromList ok
  (bad, _) -> refuse $ InvalidRequest $ "Phone numbers must be E.164, e.g. +2348012345678: " <> T.intercalate ", " bad


assertDiscordChannelsOwned :: Projects.ProjectId -> [Text] -> ATBaseCtx ()
assertDiscordChannelsOwned pid ids = ask @AuthContext >>= \ctx -> foreignDiscordChannels ctx.config.discordBotToken pid ids >>= \unbound -> unless (null unbound) $ refuse $ InvalidRequest $ "Not a channel of this project's Discord server: " <> T.intercalate ", " unbound


apiTeamCreate :: Projects.ProjectId -> TeamInput -> ATBaseCtx TeamFull
apiTeamCreate pid inp = do
  createdM <- PM.createTeam pid Nothing =<< teamDetailsFromInput pid inp
  maybe (refuse $ HandleInUse inp.handle) (apiTeamGet pid) createdM


apiTeamUpdate :: Projects.ProjectId -> TeamId -> TeamInput -> ATBaseCtx TeamFull
apiTeamUpdate pid tid inp = do
  _ <- fetchEditableTeam pid tid
  _ <- PM.updateTeam pid tid =<< teamDetailsFromInput pid inp
  apiTeamGet pid tid


apiTeamPatch :: Projects.ProjectId -> TeamId -> TeamPatch -> ATBaseCtx TeamFull
apiTeamPatch pid tid p = do
  t <- fetchEditableTeam pid tid
  whenJust p.handle assertHandleAllowed
  assertDiscordChannelsOwned pid (fold p.discordChannels)
  phonesM <- traverse phonesE164 p.phoneNumbers
  let merged =
        (PM.teamToDetails t)
          { PM.name = fromMaybe t.name p.name
          , PM.description = fromMaybe t.description p.description
          , PM.handle = fromMaybe t.handle p.handle
          , PM.members = maybe t.members (V.fromList . fmap Projects.UserId) p.members
          , PM.notifyEmails = maybe t.notify_emails V.fromList p.notifyEmails
          , PM.slackChannels = maybe t.slack_channels V.fromList p.slackChannels
          , PM.discordChannels = maybe t.discord_channels V.fromList p.discordChannels
          , PM.phoneNumbers = fromMaybe t.phone_numbers phonesM
          , PM.pagerdutyServices = maybe t.pagerduty_services V.fromList p.pagerdutyServices
          }
  _ <- PM.updateTeam pid tid merged
  apiTeamGet pid tid


apiTeamDelete :: Projects.ProjectId -> TeamId -> ATBaseCtx NoContent
apiTeamDelete pid tid = do
  t <- fetchTeam pid tid
  when t.is_everyone $ refuse EveryoneTeamNotDeletable
  NoContent <$ PM.deleteTeams pid (V.singleton tid)


apiTeamsBulk :: Projects.ProjectId -> BulkAction TeamId -> ATBaseCtx (BulkResult TeamId)
apiTeamsBulk pid ba = bulkExec ba [("delete", del)]
  where
    del = do
      byId <- Map.fromList . fmap (\t -> (t.id, t)) <$> PM.getTeamsById pid (V.fromList ba.ids)
      let classify tid = case Map.lookup tid byId of
            Nothing -> Left BulkFailure{id = tid, error = "not found"}
            Just t | t.is_everyone -> Left BulkFailure{id = tid, error = "the everyone team cannot be deleted"}
            Just _ -> Right tid
          (failed, succeeded) = partitionEithers (classify <$> ba.ids)
      PM.deleteTeams pid (V.fromList succeeded)
      pure $ BulkPartial succeeded failed


toMemberSummary :: PM.ProjectMemberVM -> MemberSummary
toMemberSummary m =
  MemberSummary
    { id = m.id
    , userId = m.userId
    , email = CI.original m.email
    , firstName = m.first_name
    , lastName = m.last_name
    , permission = m.permission
    }


apiMembersList :: Projects.ProjectId -> ATBaseCtx [MemberSummary]
apiMembersList pid = fmap toMemberSummary <$> PM.selectActiveProjectMembers pid


-- | Locate a single member row via its user_id (project-scoped).
fetchMemberByUserId :: Projects.ProjectId -> Projects.UserId -> ATBaseCtx PM.ProjectMemberVM
fetchMemberByUserId pid uid = notFoundOr RMember =<< PM.getActiveProjectMemberByUserId pid uid


apiMemberGet :: Projects.ProjectId -> Projects.UserId -> ATBaseCtx MemberSummary
apiMemberGet pid uid = toMemberSummary <$> fetchMemberByUserId pid uid


-- | Add a member by email or user_id. Email lookup creates a stub user if no
-- matching row exists (mirrors the HTML manage-members flow).
apiMemberAdd :: Projects.AuditActor -> Projects.ProjectId -> MemberAdd -> ATBaseCtx MemberSummary
apiMemberAdd who pid req = do
  uid <- case (req.userId, req.email) of
    (Just u, _) -> u <$ (notFoundOr RUser =<< Projects.userById u)
    (Nothing, Just e) ->
      maybe (maybe (refuse UserNotCreated) pure =<< Projects.createEmptyUser e) pure =<< Projects.userIdByEmail e
    (Nothing, Nothing) ->
      refuse MemberIdentityMissing
  _ <- PM.insertProjectMembers [PM.CreateProjectMembers{projectId = pid, userId = uid, permission = fromMaybe PM.PView req.permission}]
  Jobs.insertJob $ Jobs.SlackConnectSync pid False
  auditMember who pid Projects.AEMemberAdded uid ["permission" AE..= fromMaybe PM.PView req.permission]
  apiMemberGet pid uid


apiMemberPatch :: Projects.AuditActor -> Projects.ProjectId -> Projects.UserId -> MemberPatch -> ATBaseCtx MemberSummary
apiMemberPatch who pid uid p = do
  m <- fetchMemberByUserId pid uid
  PM.updateProjectMembersPermissons [(m.id, p.permission)]
  auditMember who pid Projects.AEMemberPermissionChanged uid ["permission" AE..= p.permission]
  apiMemberGet pid uid


apiMemberRemove :: Projects.AuditActor -> Projects.ProjectId -> Projects.UserId -> ATBaseCtx NoContent
apiMemberRemove who pid uid = do
  m <- fetchMemberByUserId pid uid
  NoContent <$ PM.softDeleteProjectMembers (m.id :| []) <* auditMember who pid Projects.AEMemberRemoved uid []


auditMember :: Projects.AuditActor -> Projects.ProjectId -> Projects.AuditEvent -> Projects.UserId -> [AET.Pair] -> ATBaseCtx ()
auditMember who pid event uid = Projects.logAuditAs who pid event Nothing . Just . AE.object . (("user_id" AE..= uid) :)


-- | GET /api/v1/facets — return the precomputed facet summary for a project.
--
-- Facets are top-N values per field, generated by the OTLP facets background
-- job and stored in @apis.facet_summaries@. They tell an agent (or human)
-- what queries are likely to /work/ — "service X has 1.2k events; status
-- code 500 has 47" — without needing to poke at the data first.
--
-- Optional query params:
--
-- * @since@ — relative window (default 24h), feeds 'parseTimeRange'.
-- * @from@/@to@ — absolute ISO timestamps; override @since@.
-- * @field@ — return only the named field's values (e.g. @resource.service.name@).
--
-- The response is always a JSON object keyed by field path, each value a
-- @[{value, count}]@ list sorted by count descending. Missing/expired
-- facets return @{}@ (not 404) — agents can rely on the shape regardless.
apiMetricsCatalog :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe Bool -> ATBaseCtx Telemetry.MetricCatalogResponse
apiMetricsCatalog pid service search limit offset active = do
  now <- Time.currentTime
  Telemetry.getMetricCatalogResponse pid service search now (fromMaybe 20 limit) (fromMaybe 0 offset) (fromMaybe True active)


apiFacets :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ATBaseCtx AE.Value
apiFacets pid sinceM fromM toM fieldM = do
  now <- Time.currentTime
  let (fromT, toT, _) = TP.parseTimeRangeWith now "24H" (TP.TimePicker sinceM fromM toM)
      defaultFrom = fromMaybe (addUTCTime (negate nominalDay) now) fromT
      defaultTo = fromMaybe now toT
  summaryM <- SchemaCatalog.getFacetSummary Nothing pid "otel_logs_and_spans" defaultFrom defaultTo
  let SchemaLearning.FacetData facetMap = maybe (SchemaLearning.FacetData mempty) (.facetJson) summaryM
      -- Storage uses `___` as the path separator (raw column names like
      -- `resource___service___name`); the public API contract is dotted.
      dotKey = AEK.fromText . T.replace "___" "." . AEK.toText
      asAeson = case AE.toJSON facetMap of
        AE.Object o -> AE.Object (AEKM.mapKeyVal dotKey identity o)
        v -> v
      filtered = case (fieldM, asAeson) of
        (Just f, AE.Object o) ->
          let k = AEK.fromText f
           in AE.Object (maybe mempty (AEKM.singleton k) (AEKM.lookup k o))
        _ -> asAeson
  -- C2: when a specific @field@ was requested and the cache had nothing,
  -- compute the top values on-the-fly. Only fields confirmed by C1's
  -- introspection are admissible (prevents SQL injection via @field=...@).
  -- Tag the response so the CLI can surface "computed live."
  case (fieldM, filtered) of
    (Just f, AE.Object o) | AEKM.null o -> facetsFallback pid f defaultFrom defaultTo
    _ -> pure filtered


-- | GET /api/v1/events/{id}/time/{ts} — O(1) lookup using the timeseries
-- partition key. Both id and timestamp must be supplied; the DB resolves the
-- row via @timestamp = ts AND id = ?@ (the caller holds the exact stored
-- timestamp). Returns 404 when the event is not found.
apiEventGet :: Projects.ProjectId -> UUID.UUID -> UTCTime -> ATBaseCtx AE.Value
apiEventGet pid eid ts = do
  AE.toJSON <$> (notFoundOr REvent =<< Telemetry.otelRecordByProjectAndId pid ts eid)
