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
  apiReviewRequest,
  ReviewAsk (..),
  ReviewAsked (..),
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
  apiDatasetsList,
  apiDatasetGet,
  apiAnswerJudge,
  apiPromptsList,
  apiPromptGet,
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
import Data.Char (isAlphaNum)
import Data.Data.Lens qualified as DataLens
import Data.Default (def)
import Data.Effectful.Notify qualified as Notify
import Data.Effectful.UUID qualified as UUID
import Data.Generics.Labels ()
import Data.Generics.Product.Subtype (upcast)
import Data.HashMap.Strict.InsOrd.Compat qualified as IOH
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
import Models.Apis.LLMLibrary qualified as Library
import Models.Apis.LogPatterns qualified as LogPatterns
import Models.Apis.MonitorDefinitions (monitorConfig, monitorFromInput, monitorToInput)
import Models.Apis.Monitors qualified as Monitors
import Models.Apis.SchemaCatalog qualified as SchemaCatalog
import Models.Apis.ShareEvents qualified as ShareEvents
import Models.Projects.ApiKeyScope (ApiKeyScope (..))
import Models.Projects.DashboardTemplates (askTemplates, create, duplicate, requireEditable, templateList, updateSchema, updateTags, updateTitle, withCurrentTags)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.ImpactReviews qualified as ImpactReviews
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
import Pkg.Decisions qualified as Decisions
import Pkg.DeriveUtils (SnakeSchema (..), UUIDId (..))
import Pkg.MonitorConfig (MonitorConfig)
import Pkg.Parser.Expr qualified as ParserExpr
import Pkg.SchemaLearning qualified as SchemaLearning
import Relude hiding (ask, id)
import Servant (Capture', Delete, Description, Get, HasServer (..), Header, Headers, JSON, NamedRoutes, NoContent (..), Optional, Patch, Post, Put, QueryParam', ReqBody, ReqBody', Required, ServerT, StdMethod (POST), Strict, UVerb, Union, addHeader, (:-), (:>))
import Servant.OpenApi (HasOpenApi (..), toOpenApi)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (ATBaseCtx, ApiPrincipal (..), Refusal (..))
import Utils (hostPath)
import Web.ApiTypes hiding (count)
import Web.FacetsFallback (facetsFallback)
import Web.Links (AllQueryParams, CookieProtectedRoutes (..), QPage, urls)
import Web.Wire qualified as Wire


-- | Declares an 'ApiProblem' status a route refuses with (stack one per status), for the OpenAPI spec (and the
-- MCP/CLI clients built from it). It documents; the handler's 'refuse' calls are not checked against it.
data Refuses (status :: Nat)


-- =============================================================================
-- Public API v1 Routes
-- =============================================================================

type ApiV1Routes :: Type -> Type
data ApiV1Routes mode = ApiV1Routes
  { ingestionKey :: mode :- Description "Get the project's telemetry ingestion key (prefers an ingest-only key) for configuring an OpenTelemetry SDK or collector. Returns {key}. Only admin or editor sessions may call it; API-key callers are refused. Use list_api_keys to see or manage all keys." :> Refuses 401 :> Refuses 403 :> Refuses 404 :> "ingestion-key" :> Get '[JSON] (Headers '[Header "Cache-Control" Text] Wire.IngestionKey)
  , eventsSearch
      :: mode
        :- Description "Search logs and spans with a KQL query over a time window, newest first. Returns a table: cols (column names), logsData (rows), hasMore, and traces (span trees). The main tool for investigating errors and requests. Use search_events for very long queries, get_event_context for one full record, get_schema for field names."
          :> Refuses 400
          :> "events"
          :> QueryParam' '[Optional, Strict, Description "KQL filter or pipeline over logs and spans, e.g. `level == \"ERROR\" and resource.service.name == \"checkout\"` or `kind == \"server\" | summarize count() by bin_auto(timestamp)`. Omit to return the newest events. get_schema lists field names; list_facets lists common values."] "query" Text
          :> QueryParam' '[Optional, Strict, Description "Relative time window ending now: a number plus unit s, m, h or d, e.g. 15m, 1h, 24h, 7d. Defaults to 1h. Takes precedence over from/to."] "since" Text
          :> QueryParam' '[Optional, Strict, Description "Start of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T00:00:00Z. Used with to when since is not set."] "from" Text
          :> QueryParam' '[Optional, Strict, Description "End of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T06:00:00Z. Used with from when since is not set."] "to" Text
          :> QueryParam' '[Optional, Strict, Description "Data source: spans (default; logs and spans) or metrics."] "source" Text
          :> QueryParam' '[Optional, Strict, Description "Maximum rows to return. Default 100, capped at 500. Ignored when the KQL has its own take/limit."] "limit" Int
          :> QueryParam' '[Optional, Strict, Description "When true, also return the descendant spans of each matched span (its sub-tree). Default false returns only matching rows."] "with_children" Bool
          :> QueryParam' '[Optional, Strict, Description "When true, include each row's full attributes map. Default false keeps responses small."] "include_attributes" Bool
          :> QueryParam' '[Optional, Strict, Description "Only include telemetry from this deployment environment, e.g. production. Omit for all environments."] "environment" Text
          :> QueryParam' '[Optional, Strict, Description "Only include telemetry from this service (resource.service.name), e.g. checkout-api. Omit for all services."] "service" Text
          :> Get '[JSON] LogResult
  , eventGet
      :: mode
        :- Description "Fetch one log or span record in full (body, attributes, resource, trace and span ids) by its id and exact timestamp, both taken from a list_events or search_events row. Use after a search to inspect a single event. Returns 404 when no record matches."
          :> Refuses 404
          :> "events"
          :> Capture' '[Description "Which event: copy the id field of a list_events or search_events row."] "event_id" UUID.UUID
          :> "time"
          :> Capture' '[Description "The event's exact stored timestamp as ISO-8601 UTC, e.g. 2026-12-01T10:15:30.123456Z, from the same row's timestamp column."] "timestamp" UTCTime
          :> Get '[JSON] AE.Value
  , metricsQuery
      :: mode
        :- Description "Run a KQL query over OpenTelemetry metrics (or spans) and return chart-ready results: headers, dataset rows of [timestamp, values...], rowsCount and stats. Use list_metrics first to find exact metric names and types; use list_events for raw log/span rows."
          :> "metrics"
          :> QueryParam' '[Optional, Strict, Description "KQL over the metrics source, e.g. metrics | where metric_name == \"http.server.requests\" | summarize rate(value) by bin_auto(timestamp). Use rate(value) (per second) or increase(value) (per bin) for counters, last(value) for gauges; they are computed per series and reset-aware. rateif/increaseif/lastif(value, predicate) aggregate only the matching series, for ratios."] "query" Text
          :> QueryParam' '[Optional, Strict, Description "Result shape: metric (default) for time series; float for a single number; text or json for tabular results."] "data_type" Charts.DataType
          :> QueryParam' '[Optional, Strict, Description "Relative time window ending now: a number plus unit s, m, h or d, e.g. 15m, 1h, 24h, 7d. Defaults to 1h. Takes precedence over from/to."] "since" Text
          :> QueryParam' '[Optional, Strict, Description "Start of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T00:00:00Z. Used with to when since is not set."] "from" Text
          :> QueryParam' '[Optional, Strict, Description "End of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T06:00:00Z. Used with from when since is not set."] "to" Text
          :> QueryParam' '[Optional, Strict, Description "Default data source when the query does not name one: metrics or spans."] "source" Text
          :> QueryParam' '[Optional, Strict, Description "Only include series from this deployment environment, e.g. production. Omit for all environments."] "environment" Text
          :> QueryParam' '[Optional, Strict, Description "Only include series from this service (resource.service.name), e.g. checkout-api. Omit for all services."] "service" Text
          :> Get '[JSON] Charts.MetricsData
  , metricsCatalog
      :: mode
        :- Description "List the metrics this project reports, with metricName, metricType (gauge, sum, histogram...), metricUnit, metricDescription, metricLabels and lastSeen. Paginated with limit/offset; returns {metrics, total, hasMore}. Use before query_metrics to get exact metric names."
          :> "metrics"
          :> "catalog"
          :> QueryParam' '[Optional, Strict, Description "Only list metrics emitted by this service (resource.service.name), e.g. checkout-api."] "service" Text
          :> QueryParam' '[Optional, Strict, Description "Substring to match against metric names, e.g. http.server or memory."] "search" Text
          :> QueryParam' '[Optional, Strict, Description "Page size. Default 20."] "limit" Int
          :> QueryParam' '[Optional, Strict, Description "Number of metrics to skip, for paging; add limit to it while hasMore is true. Default 0."] "offset" Int
          :> QueryParam' '[Optional, Strict, Description "true (default) lists metrics that reported recently; false lists metrics that have stopped reporting."] "active" Bool
          :> Get '[JSON] Telemetry.MetricCatalogResponse
  , schemaGet :: mode :- Description "Return the telemetry field schema: every queryable field path on logs and spans (e.g. level, resource.service.name, attributes.http.response.status_code) with its type, description and example values. Call before writing KQL for list_events, query_metrics or create_monitor." :> "schema" :> Get '[JSON] Schema.Schema
  , facetsGet
      :: mode
        :- Description "Return the most frequent values of faceted log/span fields (services, levels, status codes, hosts...) over a time window, as {field: [{value, count}]} sorted by count. Use to discover valid filter values before writing KQL. Returns {} when nothing is known."
          :> "facets"
          :> QueryParam' '[Optional, Strict, Description "Relative time window ending now: a number plus unit s, m, h or d, e.g. 1h, 24h, 7d. Defaults to 24h. Takes precedence over from/to."] "since" Text
          :> QueryParam' '[Optional, Strict, Description "Start of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T00:00:00Z. Used with to when since is not set."] "from" Text
          :> QueryParam' '[Optional, Strict, Description "End of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T06:00:00Z. Used with from when since is not set."] "to" Text
          :> QueryParam' '[Optional, Strict, Description "Return only this field's values, as a dotted path, e.g. resource.service.name or level. Omit for all faceted fields."] "field" Text
          :> Get '[JSON] AE.Value
  , rrwebPost :: mode :- Description "Upload a batch of browser session-replay (rrweb) events for one session. Meant for the browser SDK, not for investigation; it does not read data." :> "rrweb" :> ReqBody' '[Required, Strict, Description "{events: [rrweb event objects], sessionId: UUID, timestamp: ISO-8601, user: {id, email, name} (optional)}."] '[JSON] Replay.ReplayPost :> Post '[JSON] AE.Value
  , -- Monitors (CRUD + lifecycle)
    monitorsList :: mode :- Description "List all alert monitors in the project with their KQL query, thresholds, schedule, alert config (title, severity, recipients) and current state (last triggered, muted, active). Not paginated. Use get_monitor for one monitor or get_monitor_yaml for its applyable config." :> "monitors" :> Get '[JSON] [Monitors.QueryMonitor]
  , monitorGet :: mode :- Description "Get one monitor's full configuration and current alert state. Use list_monitors to find ids, get_monitor_yaml for an editable copy, and patch_monitor or mute_monitor to change it. An unknown id returns not found." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> Get '[JSON] Monitors.QueryMonitor
  , monitorCreate :: mode :- Description "Create a new alert monitor that runs a KQL query on a schedule and notifies when the result crosses a threshold. Returns the created monitor. Use apply_monitor instead to create-or-update by title." :> Refuses 400 :> "monitors" :> ReqBody' '[Required, Strict, Description "Monitor definition. Required: title, query (KQL, e.g. `level == \"ERROR\" | summarize count()`), alert_threshold, trigger_less_than (false fires above the threshold), check_interval_mins, time_window_mins (>0), emails, slack_channels, teams (team UUIDs, may be []). Optional: warning_threshold, severity, subject, message, service, environment, active. Also accepts the get_monitor_yaml shape."] '[JSON] MonitorInput :> Post '[JSON] Monitors.QueryMonitor
  , monitorApply :: mode :- Description "Create or update a monitor keyed by its title (monitors-as-code upsert): updates the monitor with the same title, otherwise creates one. Returns the resulting monitor. Pairs with get_monitor_yaml for round-tripping." :> Refuses 400 :> Refuses 404 :> "monitors" :> "apply" :> ReqBody' '[Required, Strict, Description "Monitor definition, same as create_monitor: flat {title, query, alert_threshold, trigger_less_than, check_interval_mins, time_window_mins, emails, slack_channels, teams, ...} or the get_monitor_yaml shape {title, condition, evaluation, notify}."] '[JSON] MonitorInput :> Post '[JSON] Monitors.QueryMonitor
  , monitorYaml :: mode :- Description "Export a monitor as its applyable configuration {title, severity, condition: {query, thresholds}, evaluation: {intervals}, notify: {recipients}}. Edit and send it back through apply_monitor or update_monitor." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> "yaml" :> Get '[JSON] MonitorConfig
  -- ^ /yaml returns the applyable configuration as JSON (same for dashboards);
  -- the CLI renders it as YAML client-side via runYamlDump.
  , monitorUpdate :: mode :- Description "Replace a monitor's whole definition (PUT); omitted optional fields are cleared. Use patch_monitor to change only some fields. Returns the updated monitor." :> Refuses 400 :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> ReqBody' '[Required, Strict, Description "Full monitor definition, same fields as create_monitor: title, query, alert_threshold, trigger_less_than, check_interval_mins, time_window_mins, emails, slack_channels, teams, plus optional fields."] '[JSON] MonitorInput :> Put '[JSON] Monitors.QueryMonitor
  , monitorPatch :: mode :- Description "Change selected fields of a monitor; fields left out keep their current values. Returns the updated monitor. Use mute_monitor/toggle_monitor_active for silencing instead of editing." :> Refuses 400 :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> ReqBody' '[Required, Strict, Description "Any subset of monitor fields, e.g. {alert_threshold: 50, time_window_mins: 10, emails: [\"oncall@example.com\"]}. Same names as create_monitor."] '[JSON] MonitorPatch :> Patch '[JSON] Monitors.QueryMonitor
  , monitorDelete :: mode :- Description "Delete a monitor; it stops evaluating and notifying. This cannot be undone through the API. To pause it instead, use toggle_monitor_active or mute_monitor." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor to delete: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> Delete '[JSON] NoContent
  , monitorToggleActive :: mode :- Description "Flip a monitor between active and deactivated. A deactivated monitor is not evaluated at all; call again to reactivate. Returns the monitor with its new state. To keep evaluating but silence notifications, use mute_monitor." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> "toggle_active" :> Post '[JSON] Monitors.QueryMonitor
  , monitorMute :: mode :- Description "Silence a monitor's notifications for a number of minutes, or indefinitely; it keeps evaluating. Reverse with unmute_monitor. Returns the updated monitor." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> "mute" :> QueryParam' '[Optional, Strict, Description "Mute for this many minutes, e.g. 60. Omit to mute until unmute_monitor is called."] "duration_minutes" Int :> Post '[JSON] Monitors.QueryMonitor
  , monitorUnmute :: mode :- Description "Resume notifications for a muted monitor (reverses mute_monitor). Returns the updated monitor." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> "unmute" :> Post '[JSON] Monitors.QueryMonitor
  , monitorResolve :: mode :- Description "Mark a triggered monitor's current alert as resolved, so it is normal again until it next crosses its threshold. To silence it for a while instead, use mute_monitor. An unknown id returns not found." :> Refuses 404 :> "monitors" :> Capture' '[Description "Which monitor: copy the id field of a list_monitors result."] "monitor_id" Monitors.QueryMonitorId :> "resolve" :> Post '[JSON] Monitors.QueryMonitor
  , monitorBulk :: mode :- Description "Apply one action to many monitors in one call; for a single monitor use the matching tool (delete_monitor, mute_monitor, ...). Each id succeeds or fails on its own. delete is permanent; mute is undone by unmute and deactivate by activate." :> Refuses 400 :> "monitors" :> "bulk" :> ReqBody' '[Required, Strict, Description "{action, ids: [monitor UUIDs from list_monitors], duration_minutes (optional, mute only)}. action is one of delete, activate, deactivate, mute, unmute, resolve."] '[JSON] (BulkAction UUID.UUID) :> Post '[JSON] (BulkResult UUID.UUID)
  , -- Events body variant (avoids URL length limits)
    eventsQuery :: mode :- Description "Search logs and spans with KQL, with the query in a JSON body so long queries fit. Same results as list_events, which suits short queries; use search_events_nl to turn a plain-English question into KQL first." :> Refuses 400 :> "events" :> "query" :> ReqBody' '[Required, Strict, Description "{query (KQL, e.g. `level == \"ERROR\"`), since (e.g. 1h, default 1h), from, to (ISO-8601, used when since is absent), source (spans or metrics), limit (default 100, max 500), with_children, include_attributes, environment, service}. All optional."] '[JSON] EventsQuery :> Post '[JSON] LogResult
  , -- Share links
    shareLinkCreate :: mode :- Description "Create a public, read-only link to one stored event that expires after 48 hours, for sharing with people without an account. Returns {id, url}." :> Refuses 404 :> "share" :> ReqBody' '[Required, Strict, Description "{event_id: UUID, event_created_at: the event's ISO-8601 timestamp, event_type: request, log or span (default request)}. Take id and timestamp from a list_events row."] '[JSON] ShareLinkCreate :> Post '[JSON] ShareLinkCreated
  , -- Dashboards (CRUD + IaC apply + widgets)
    dashboardsList
      :: mode
        :- Description "List the project's dashboards with id, title, tags, teams, starred and timestamps. Not paginated. Use get_dashboard for widgets and get_dashboard_data for rendered values."
          :> "dashboards"
          :> QueryParam' '[Optional, Strict, Description "Sort order: title (A-Z), created_at or updated_at (default; newest first). Ignored when team_id is set."] "sort" Dashboards.DashboardSort
          :> QueryParam' '[Optional, Strict, Description "Only list dashboards assigned to this team, by team UUID from list_teams."] "team_id" Text
          :> Get '[JSON] [DashboardSummary]
  , dashboardGet :: mode :- Description "Get one dashboard's definition: title, tags, teams and schema (variables, tabs and widgets with their KQL queries and layout). Does not run the queries; use get_dashboard_data for values." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> Get '[JSON] DashboardFull
  , -- Widget data resolved server-side, for clients that can't run the widget JS
    -- (the CLI renders these straight into the terminal).
    dashboardData
      :: mode
        :- Description "Run a dashboard's widget queries server-side and return their values for a time window: per widget its title, type, query, value, headers, rows and any error. Use to read what a dashboard shows; use get_dashboard for its definition."
          :> Refuses 404
          :> "dashboards"
          :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId
          :> "data"
          :> QueryParam' '[Optional, Strict, Description "Tab to render, by slug of its name, for dashboards with tabs. Defaults to the first tab."] "tab" Text
          :> QueryParam' '[Optional, Strict, Description "Render only this widget, by widget id or slugified title, e.g. p95-latency. Omit for all widgets."] "widget" Text
          :> QueryParam' '[Optional, Strict, Description "Relative time window ending now: a number plus unit s, m, h or d, e.g. 15m, 1h, 24h, 7d. Defaults to 1h. Takes precedence over from/to."] "since" Text
          :> QueryParam' '[Optional, Strict, Description "Start of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T00:00:00Z. Used with to when since is not set."] "from" Text
          :> QueryParam' '[Optional, Strict, Description "End of an absolute window as an ISO-8601 UTC timestamp, e.g. 2026-12-01T06:00:00Z. Used with from when since is not set."] "to" Text
          :> AllQueryParams
          :> Get '[JSON] DashboardData
  , dashboardCreate :: mode :- Description "Create a new dashboard. Returns the created dashboard with its id. Use apply_dashboard instead to create-or-update by file_path." :> Refuses 400 :> "dashboards" :> ReqBody' '[Required, Strict, Description "{title (required), tags: [text], teams: [team UUIDs], file_path, schema: {widgets: [{type, title, query, layout: {x, y, w, h}}]}}. type is e.g. timeseries, timeseries_line, stat, table, logs or top_list; query is KQL."] '[JSON] DashboardInput :> Post '[JSON] DashboardFull
  , dashboardApply :: mode :- Description "Create or update a dashboard keyed by file_path (dashboards-as-code upsert): overwrites the title, schema and tags of the dashboard with that file_path, otherwise creates one. The previous definition is not kept, so call get_dashboard_yaml first if you may need it. Pairs with get_dashboard_yaml." :> Refuses 404 :> "dashboards" :> "apply" :> ReqBody' '[Required, Strict, Description "{file_path (required, the upsert key, e.g. dashboards/api.yaml), title (defaults to the file name), tags, teams, schema: {widgets: [{type, title, query}]}} - the get_dashboard_yaml shape."] '[JSON] DashboardYAMLDoc :> Post '[JSON] DashboardFull
  , dashboardUpdate :: mode :- Description "Replace a dashboard's title and schema (PUT), and its tags when given (omitted tags are kept). The whole widget list is replaced; use upsert_dashboard_widget to change one widget or patch_dashboard for some fields. Returns the updated dashboard." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> ReqBody' '[Required, Strict, Description "{title (required), tags, schema: {widgets: [{type, title, query, layout}]}} - same shape as create_dashboard."] '[JSON] DashboardInput :> Put '[JSON] DashboardFull
  , dashboardPatch :: mode :- Description "Change some of a dashboard's fields; omitted fields keep their values. Prefer upsert_dashboard_widget to change one widget: a schema given here replaces the whole definition (widgets, tabs and variables), as update_dashboard does. Returns the updated dashboard; an unknown id returns not found." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> ReqBody' '[Required, Strict, Description "Any of {title, tags: [text], schema: {widgets: [...]}}; schema, when given, replaces the whole schema."] '[JSON] DashboardPatch :> Patch '[JSON] DashboardFull
  , dashboardDelete :: mode :- Description "Permanently delete a dashboard and its widgets. This cannot be undone; get_dashboard_yaml first if you may need to recreate it." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard to delete: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> Delete '[JSON] NoContent
  , dashboardDuplicate :: mode :- Description "Copy a dashboard, with all its widgets, into a new dashboard. Returns the new dashboard and its id; the original is unchanged." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard to duplicate: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "duplicate" :> Post '[JSON] DashboardFull
  , dashboardStar :: mode :- Description "Star (favorite) a dashboard; starred shows as true in list_dashboards. Reverse with unstar_dashboard. Returns the dashboard." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "star" :> Post '[JSON] DashboardFull
  , dashboardUnstar :: mode :- Description "Remove the star from a dashboard, undoing star_dashboard. Unstarring a dashboard that is not starred changes nothing. An unknown id returns not found." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "star" :> Delete '[JSON] NoContent
  , dashboardYaml :: mode :- Description "Export a dashboard as the document apply_dashboard accepts, for editing or keeping in Git. Use get_dashboard to read it as JSON. An unknown id returns not found." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "yaml" :> Get '[JSON] DashboardYAMLDoc
  , dashboardWidgetUpsert :: mode :- Description "Add a widget to a dashboard, or replace the existing widget with the same id. Other widgets are unchanged. Returns the widget." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "widgets" :> ReqBody' '[Required, Strict, Description "One widget: {id (set it to replace an existing widget), type (e.g. timeseries, stat, table, logs, top_list), title, query (KQL, e.g. `level == \"ERROR\" | summarize count() by bin_auto(timestamp)`), unit, layout: {x, y, w, h}}."] '[JSON] Widget.Widget :> Put '[JSON] Widget.Widget
  , dashboardWidgetDelete :: mode :- Description "Remove one widget from a dashboard; the rest are unchanged. This cannot be undone, so copy it first with get_dashboard if you may need it back. An unknown dashboard or widget returns not found." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "widgets" :> Capture' '[Description "The widget's id, from the widgets in get_dashboard."] "widget_id" Text :> Delete '[JSON] NoContent
  , dashboardWidgetsReorder :: mode :- Description "Move and resize widgets on a dashboard's grid without touching their queries. Only the widgets named in the body change; to edit a widget's content use upsert_dashboard_widget. An unknown dashboard returns not found." :> Refuses 404 :> "dashboards" :> Capture' '[Description "Which dashboard: copy the id field of a list_dashboards result."] "dashboard_id" Dashboards.DashboardId :> "widgets" :> "order" :> ReqBody' '[Required, Strict, Description "Map of widget id to grid position: {\"<widget id>\": {x, y, w, h}}, integers in grid units, e.g. {\"errors\": {\"x\": 0, \"y\": 0, \"w\": 6, \"h\": 4}}."] '[JSON] (Map Text WidgetPosition) :> Patch '[JSON] NoContent
  , dashboardBulk :: mode :- Description "Apply one action to many dashboards at once. The only action is delete, which is permanent. Returns {succeeded: [ids], failed: [{id, error}]}." :> Refuses 400 :> "dashboards" :> "bulk" :> ReqBody' '[Required, Strict, Description "{action: \"delete\", ids: [dashboard UUIDs from list_dashboards]}."] '[JSON] (BulkAction UUID.UUID) :> Post '[JSON] (BulkResult UUID.UUID)
  , -- API keys
    apiKeysList :: mode :- Description "List the project's API keys with id, title, key_prefix (first characters only), active, scope (full, read or ingest) and created_at. Secrets are never returned." :> "api_keys" :> Get '[JSON] [ApiKeySummary]
  , apiKeyGet :: mode :- Description "Get one API key's metadata, such as its scope and whether it is active; the secret itself is never returned. Use list_api_keys to find ids. An unknown id returns not found." :> Refuses 404 :> "api_keys" :> Capture' '[Description "Which API key: copy the id field of a list_api_keys result."] "key_id" ProjectApiKeys.ProjectApiKeyId :> Get '[JSON] ApiKeySummary
  , apiKeyCreate :: mode :- Description "Create a new API key. Returns its metadata and the plaintext key, which is shown only in this response; store it securely. Revoke with deactivate_api_key." :> "api_keys" :> ReqBody' '[Required, Strict, Description "{title (required, e.g. \"ci-pipeline\"), scope: full (default), read or ingest}."] '[JSON] ApiKeyCreate :> Post '[JSON] ApiKeyCreated
  , apiKeyActivate :: mode :- Description "Re-enable a deactivated API key so it authenticates again (reverses deactivate_api_key). Returns the key's metadata." :> Refuses 404 :> "api_keys" :> Capture' '[Description "Which API key: copy the id field of a list_api_keys result."] "key_id" ProjectApiKeys.ProjectApiKeyId :> "activate" :> Post '[JSON] ApiKeySummary
  , apiKeyDeactivate :: mode :- Description "Revoke an API key immediately; requests using it are rejected. Reversible with activate_api_key. Returns the key with active=false." :> Refuses 404 :> "api_keys" :> Capture' '[Description "Which API key: copy the id field of a list_api_keys result."] "key_id" ProjectApiKeys.ProjectApiKeyId :> "deactivate" :> Post '[JSON] ApiKeySummary
  , apiKeyDelete :: mode :- Description "Permanently delete an API key; any client using it stops authenticating at once. To pause a key reversibly, use deactivate_api_key instead. An unknown id returns not found." :> Refuses 404 :> "api_keys" :> Capture' '[Description "Which API key: copy the id field of a list_api_keys result."] "key_id" ProjectApiKeys.ProjectApiKeyId :> Delete '[JSON] NoContent
  , -- /me + /project (singular) + /issues + /endpoints + /log_patterns
    meGet :: mode :- Description "Identify the current caller's project: returns projectId, a project summary (title, plan, time zone) and the Monoscope host URL. Call first to confirm which project the credentials act on." :> Refuses 404 :> "me" :> Get '[JSON] MeResponse
  , projectGet :: mode :- Description "Get the current project's settings: title, description, plan, time zone, notification emails and daily/weekly report and alert toggles. Change them with patch_project." :> Refuses 404 :> "project" :> Get '[JSON] ProjectFull
  , projectPatch :: mode :- Description "Change some project settings, such as its name or time zone; omitted fields keep their values. Use get_project to see the current settings. Returns the updated project." :> Refuses 404 :> "project" :> ReqBody' '[Required, Strict, Description "Any of {title, description, time_zone (IANA name, e.g. Europe/Berlin), daily_notif, weekly_notif, endpoint_alerts, error_alerts (booleans)}."] '[JSON] Projects.ProjectPatch :> Patch '[JSON] ProjectFull
  , endpointsList
      :: mode
        :- Description "List API endpoints discovered from traffic (method, host, url_path, service and environment). Paginated; returns {items, total_count, page, per_page, has_more}. Use get_endpoint for details."
          :> "endpoints"
          :> QueryParam' '[Optional, Strict, Description "Substring filter on the endpoint, e.g. /users or api.example.com."] "search" Text
          :> QueryParam' '[Optional, Strict, Description "true lists outgoing calls this project makes to other services; false (default) lists incoming endpoints it serves."] "outgoing" Bool
          :> QPage
          :> QueryParam' '[Optional, Strict, Description "Items per page. Default 50, max 100."] "per_page" Int
          :> Get '[JSON] (Paged EndpointSummary)
  , endpointGet :: mode :- Description "Get one API endpoint Monoscope discovered from traffic, including the path parameters detected in its URL. Use list_endpoints to find ids, then search_events with its url_path to see the requests behind it. An unknown id returns not found." :> Refuses 404 :> "endpoints" :> Capture' '[Description "Which endpoint: copy the id field of a list_endpoints result."] "endpoint_id" Endpoints.EndpointId :> Get '[JSON] EndpointFull
  , datasetsList :: mode :- Description "List the datasets of LLM test cases the team saved from production conversations, most recently added to first. Open one with get_llm_dataset." :> "llm_datasets" :> Get '[JSON] [DatasetSummary]
  , datasetGet :: mode :- Description "Get a dataset's test cases, to run through your agent: each case's inputs, expected output and source conversation. An unknown name returns not found." :> Refuses 404 :> "llm_datasets" :> Capture' '[Description "Which dataset: copy the name field of a list_llm_datasets result."] "dataset" Text :> Get '[JSON] DatasetExport
  , answerJudge :: mode :- Description "Have a model judge whether an agent's answer to a test case is right, given the expected answer or a description of one. Uses the project's AI allowance. Returns {passed, likelihood}; passed is missing when the model could not tell. Read the cases with get_llm_dataset." :> Refuses 400 :> Refuses 429 :> Refuses 503 :> "llm_datasets" :> "judge" :> ReqBody '[JSON] Wire.AnswerToJudge :> Post '[JSON] Wire.AnswerVerdict
  , promptsList :: mode :- Description "List the project's managed LLM prompts with their live and latest versions, most recently changed first. Read a template with get_llm_prompt." :> "llm_prompts" :> Get '[JSON] [PromptSummary]
  , promptGet :: mode :- Description "Get a prompt's template: the live version, or the one named by version. Fill in its {{variables}} yourself, and record the returned name and version on the model call as gen_ai.prompt.name and gen_ai.prompt.version so its usage is counted. An unknown name or version returns not found." :> Refuses 404 :> "llm_prompts" :> Capture' '[Description "Which prompt: copy the name field of a list_llm_prompts result."] "prompt" Text :> QueryParam' '[Optional, Strict, Description "Version number to read. Omit for the live version."] "version" Int32 :> Get '[JSON] PromptTemplate
  , logPatternsList
      :: mode
        :- Description "List log patterns (log lines grouped by template), paginated, to spot noisy or new messages. For what is spiking right now use find_error_patterns; open one with get_log_pattern."
          :> "log_patterns"
          :> QPage
          :> QueryParam' '[Optional, Strict, Description "Items per page. Default 50, max 200."] "per_page" Int
          :> Get '[JSON] (Paged LogPatternSummary)
  , logPatternGet :: mode :- Description "Get one log pattern by id, with a sample message and its counts. Use list_log_patterns or find_error_patterns to find ids; use ack_log_pattern or bulk_log_patterns to act on it. An unknown id returns not found." :> Refuses 404 :> "log_patterns" :> Capture' '[Description "Which log pattern: copy the id field of a list_log_patterns result."] "pattern_id" Int64 :> Get '[JSON] LogPatternFull
  , logPatternAck :: mode :- Description "Acknowledge a log pattern, marking it as reviewed so it no longer shows as new. Returns the updated pattern. Use bulk_log_patterns for many patterns or to ignore one." :> Refuses 404 :> "log_patterns" :> Capture' '[Description "Which log pattern: copy the id field of a list_log_patterns result."] "pattern_id" Int64 :> "ack" :> Post '[JSON] LogPatternFull
  , logPatternsBulk :: mode :- Description "Acknowledge or ignore many log patterns in one call; for a single pattern use ack_log_pattern. Each id succeeds or fails on its own, so one bad id does not stop the rest." :> Refuses 400 :> "log_patterns" :> "bulk" :> ReqBody' '[Required, Strict, Description "{action: acknowledge (or ack) or ignore, ids: [numeric pattern ids from list_log_patterns]}."] '[JSON] (BulkAction Int64) :> Post '[JSON] (BulkResult Int64)
  , -- Issues
    issuesList
      :: mode
        :- Description "List issues (grouped errors, exceptions, API changes and alerts) with title, type, severity, service, affected requests and ack/archive state, most recently seen first. Paginated; returns {items, total_count, page, per_page, has_more}. Use get_issue for stack traces and details."
          :> "issues"
          :> QueryParam' '[Optional, Strict, Description "Which issues: open (default; unacknowledged and unarchived), acknowledged, archived or all."] "status" IssueStatus
          :> QueryParam' '[Optional, Strict, Description "Only this issue type, e.g. runtime_exception, api_change, query_alert."] "type" Text
          :> QueryParam' '[Optional, Strict, Description "Only issues from this service (resource.service.name), e.g. checkout-api."] "service" Text
          :> QPage
          :> QueryParam' '[Optional, Strict, Description "Items per page. Default 50, max 200."] "per_page" Int
          :> Get '[JSON] (Paged IssueApiSummary)
  , issueGet :: mode :- Description "Get one issue in full, including the stack trace, a sample request and its activity history. Use list_issues to find ids; use analyze_issue for an AI diagnosis, or ack_issue and archive_issue to act on it. An unknown id returns not found." :> Refuses 404 :> "issues" :> Capture' '[Description "Which issue: copy the id field of a list_issues result."] "issue_id" Issues.IssueId :> Get '[JSON] IssueApiFull
  , issueAck :: mode :- Description "Acknowledge an issue, pausing its notifications for a time or until it regresses. Reverse with unack_issue. Returns the updated issue." :> Refuses 404 :> "issues" :> Capture' '[Description "Which issue: copy the id field of a list_issues result."] "issue_id" Issues.IssueId :> "ack" :> QueryParam' '[Optional, Strict, Description "Pause notifications for this many minutes, e.g. 120. Omit to stay acknowledged until the issue regresses."] "duration_minutes" Int :> Post '[JSON] IssueApiFull
  , issueUnack :: mode :- Description "Remove an issue's acknowledgement so it is open and notifies again (reverses ack_issue). Returns the updated issue." :> Refuses 404 :> "issues" :> Capture' '[Description "Which issue: copy the id field of a list_issues result."] "issue_id" Issues.IssueId :> "unack" :> Post '[JSON] IssueApiFull
  , issueArchive :: mode :- Description "Archive an issue, hiding it from the open list. Reverse with unarchive_issue. Returns the updated issue." :> Refuses 404 :> "issues" :> Capture' '[Description "Which issue: copy the id field of a list_issues result."] "issue_id" Issues.IssueId :> "archive" :> Post '[JSON] IssueApiFull
  , issueUnarchive :: mode :- Description "Restore an archived issue to the open list (reverses archive_issue). Returns the updated issue." :> Refuses 404 :> "issues" :> Capture' '[Description "Which issue: copy the id field of a list_issues result."] "issue_id" Issues.IssueId :> "unarchive" :> Post '[JSON] IssueApiFull
  , issuesBulk :: mode :- Description "Apply one action to many issues: acknowledge, unacknowledge, archive, unarchive, merge (fold duplicates into the earliest-seen issue, which stays open) or unmerge (restore merged issues). Returns {succeeded: [ids], failed: [{id, error}]}." :> Refuses 400 :> "issues" :> "bulk" :> ReqBody' '[Required, Strict, Description "{action, ids: [issue UUIDs from list_issues], duration_minutes (acknowledge only, optional), reason (merge only: the shared root cause)}. action is acknowledge (ack), unacknowledge (unack), archive, unarchive, merge or unmerge."] '[JSON] (BulkAction Issues.IssueId) :> Post '[JSON] (BulkResult Issues.IssueId)
  , incidentsList :: mode :- Description "List recent incidents (episodes of an issue or alert firing), newest first. Use it to answer what is or was on fire; follow issue_id with get_issue for the cause." :> "incidents" :> QueryParam' '[Optional, Strict, Description "Only incidents in this phase: active while firing, recovered once quiet but not yet closed, resolved when closed. Omit for all."] "phase" Incidents.EpisodePhase :> QueryParam' '[Optional, Strict, Description "Maximum incidents to return. Default 20, max 100."] "limit" Int :> Get '[JSON] [IncidentSummary]
  , incidentGet :: mode :- Description "Get one incident: when an issue or alert started firing, its phase and when it closed. Use list_incidents to find ids and get_issue on its issue_id for the cause. An unknown id returns not found." :> Refuses 404 :> "incidents" :> Capture' '[Description "Which incident: copy the id field of a list_incidents result."] "incident_id" Incidents.EpisodeId :> Get '[JSON] IncidentSummary
  , reviewRequest :: mode :- Description "Ask Monoscope to review a GitHub pull request now, whatever the repository's review trigger is. The result is posted on the pull request. The repository must be connected to this project. Asking again reviews the same commit again. Returns {status: queued or already_queued, url}, where url lists the project's reviews." :> Refuses 400 :> "reviews" :> ReqBody' '[Required, Strict, Description "{pull_request: the pull request's GitHub URL, or owner/repo#number}"] '[JSON] ReviewAsk :> Post '[JSON] ReviewAsked
  , auditEventsList :: mode :- Description "List who changed what in the project, newest first: people's edits to monitors, dashboards, keys and members, issue status changes and AI agent operations. Page backwards with before; filter with source or actor." :> "audit_events" :> QueryParam' '[Optional, Strict, Description "Which ledger to read: audit holds people's changes to monitors, dashboards, keys and members; issue holds issue state changes; agent holds the AI agent's operations. Omit for all three."] "source" Projects.ActivitySource :> QueryParam' '[Optional, Strict, Description "Only entries whose actor email contains this text, e.g. alice@."] "actor" Text :> QueryParam' '[Optional, Strict, Description "Only entries before this ISO-8601 UTC time; pass the oldest entry's time to get the next page."] "before" UTCTime :> QueryParam' '[Optional, Strict, Description "Maximum entries. Default 100, max 500."] "limit" Int :> Get '[JSON] [Projects.ActivityEntry]
  , -- Teams + Members
    teamsList :: mode :- Description "List the project's teams, including the built-in everyone team. Teams group members and notification channels that monitors and dashboards alert. Open one with get_team; create one with create_team." :> "teams" :> Get '[JSON] [TeamSummary]
  , teamGet :: mode :- Description "Get one team with its members and notification channels. Use list_teams to find ids; change it with patch_team or update_team. An unknown id returns not found." :> Refuses 404 :> "teams" :> Capture' '[Description "Which team: copy the id field of a list_teams result."] "team_id" TeamId :> Get '[JSON] TeamFull
  , teamCreate :: mode :- Description "Create a team so monitors and dashboards can notify a group of members through shared channels. Use update_team or patch_team to change an existing one. A handle already in use is refused, so nothing is overwritten. Returns the new team." :> Refuses 400 :> "teams" :> ReqBody' '[Required, Strict, Description "{name, handle (required, e.g. backend), description, members: [user UUIDs from list_members], notify_emails, slack_channels, discord_channels, phone_numbers, pagerduty_services}."] '[JSON] TeamInput :> Post '[JSON] TeamFull
  , teamUpdate :: mode :- Description "Replace a team's whole definition (PUT); omitted lists are cleared. Use patch_team to change only some fields. Returns the updated team." :> Refuses 400 :> Refuses 404 :> "teams" :> Capture' '[Description "Which team: copy the id field of a list_teams result."] "team_id" TeamId :> ReqBody' '[Required, Strict, Description "Full team: {name, handle (required), description, members: [user UUIDs], notify_emails, slack_channels, discord_channels, phone_numbers, pagerduty_services}."] '[JSON] TeamInput :> Put '[JSON] TeamFull
  , teamPatch :: mode :- Description "Change some of a team's fields; omitted fields keep their values, and a list given replaces the whole list. Use update_team to replace the team entirely. An unknown id returns not found." :> Refuses 400 :> Refuses 404 :> "teams" :> Capture' '[Description "Which team: copy the id field of a list_teams result."] "team_id" TeamId :> ReqBody' '[Required, Strict, Description "Any of {name, handle, description, members: [user UUIDs from list_members], notify_emails, slack_channels, discord_channels, phone_numbers, pagerduty_services}."] '[JSON] TeamPatch :> Patch '[JSON] TeamFull
  , teamDelete :: mode :- Description "Permanently delete one team; monitors and dashboards stop notifying it. For many at once use bulk_teams. The built-in everyone team cannot be deleted, and an unknown id returns not found." :> Refuses 400 :> Refuses 404 :> "teams" :> Capture' '[Description "Which team to delete: copy the id field of a list_teams result."] "team_id" TeamId :> Delete '[JSON] NoContent
  , teamsBulk :: mode :- Description "Permanently delete many teams in one call; for one team use delete_team. The built-in everyone team is always skipped, and each id succeeds or fails on its own." :> Refuses 400 :> "teams" :> "bulk" :> ReqBody' '[Required, Strict, Description "{action: \"delete\", ids: [team UUIDs from list_teams]}."] '[JSON] (BulkAction TeamId) :> Post '[JSON] (BulkResult TeamId)
  , membersList :: mode :- Description "List everyone with access to this project and their role. Use it to find a user_id for get_member, patch_member, remove_member or a team's members; use add_member to invite someone." :> "members" :> Get '[JSON] [MemberSummary]
  , memberGet :: mode :- Description "Get one project member's role and profile. Use list_members to find user ids and patch_member to change the role. A user who is not a member returns not found." :> Refuses 404 :> "members" :> Capture' '[Description "Which member: copy the user_id field of a list_members result."] "user_id" Projects.UserId :> Get '[JSON] MemberSummary
  , memberAdd :: mode :- Description "Add a user to the project by email or user id; an unknown email creates the user. Returns the new member. Undo with remove_member." :> Refuses 400 :> Refuses 404 :> "members" :> ReqBody' '[Required, Strict, Description "{email or user_id (one is required), permission: view (default), edit or admin}."] '[JSON] MemberAdd :> Post '[JSON] MemberSummary
  , memberPatch :: mode :- Description "Change a project member's role, which takes effect on their next request. Returns the member (user_id, email, name) with the new permission." :> Refuses 404 :> "members" :> Capture' '[Description "Which member: copy the user_id field of a list_members result."] "user_id" Projects.UserId :> ReqBody' '[Required, Strict, Description "{permission: view, edit or admin}."] '[JSON] MemberPatch :> Patch '[JSON] MemberSummary
  , memberRemove :: mode :- Description "Remove a member from the project; they lose access immediately. Re-add with add_member." :> Refuses 404 :> "members" :> Capture' '[Description "Which member: copy the user_id field of a list_members result."] "user_id" Projects.UserId :> Delete '[JSON] NoContent
  , -- Model Context Protocol endpoint (JSON-RPC; tools derived from this OpenAPI spec)
    mcp :: mode :- "mcp" :> Header "Authorization" Text :> Header "Origin" Text :> Header "MCP-Protocol-Version" Text :> Header "Mcp-Method" Text :> Header "Mcp-Name" Text :> ReqBody '[RawJSON] McpBody :> UVerb 'POST '[JSON] McpResponses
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
      & (OA.components . OA.schemas %~ IOH.fromList . map (first componentName) . IOH.toList)
      & (DataLens.template %~ \(OA.Reference r) -> OA.Reference (componentName r))
  where
    -- openapi3 names a parameterised schema after its type, e.g. BulkAction_(UUIDId_"issue"); component
    -- names must match [A-Za-z0-9._-]+, and OpenAI rejects the whole MCP tool list over one that doesn't.
    componentName = T.filter \c -> isAlphaNum c || c `elem` ("._-" :: String)


instance HasServer api ctx => HasServer (Refuses s :> api) ctx where
  type ServerT (Refuses s :> api) m = ServerT api m
  route _ = route (Proxy @api)
  hoistServerWithContext _ = hoistServerWithContext (Proxy @api)


instance (HasOpenApi api, KnownNat s) => HasOpenApi (Refuses s :> api) where
  toOpenApi _ = OA.setResponse (fromIntegral $ natVal $ Proxy @s) (OA.declareResponse "application/json" (Proxy @ApiProblemBody) <&> OA.description .~ "Refused; error.code says why") (toOpenApi (Proxy @api))


type EventsSearchHandler = Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Text -> ATBaseCtx LogResult


type DashboardDataHandler = Projects.ProjectId -> Dashboards.DashboardId -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> ATBaseCtx DashboardData


-- | Injected: the review agent's module depends on this one.
type ReviewHandler = Projects.ProjectId -> (Text, Text, Int) -> ATBaseCtx (Either Text ImpactReviews.Reception)


-- API v1 server
apiV1Server :: ApiActor -> ApiPrincipal -> EventsSearchHandler -> DashboardDataHandler -> ReviewHandler -> (Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> McpBody -> ATBaseCtx (Union McpResponses)) -> ServerT (NamedRoutes ApiV1Routes) ATBaseCtx
apiV1Server actor principal queryEvents dashboardRenderer askReview mcpHandler =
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
    , monitorCreate = apiMonitorCreate who pid
    , monitorApply = apiMonitorApply who pid
    , monitorYaml = apiMonitorYaml pid
    , monitorUpdate = apiMonitorUpdate who pid
    , monitorPatch = apiMonitorPatch who pid
    , monitorDelete = apiMonitorDelete who pid
    , monitorToggleActive = apiMonitorToggleActive who pid
    , monitorMute = apiMonitorMute who pid
    , monitorUnmute = apiMonitorUnmute who pid
    , monitorResolve = apiMonitorResolve who pid
    , monitorBulk = apiMonitorBulk who pid
    , eventsQuery = apiEventsQuery queryEvents pid
    , shareLinkCreate = apiShareLinkCreate who pid
    , -- Dashboards
      dashboardsList = apiDashboardsList pid
    , dashboardGet = apiDashboardGet pid
    , dashboardData = dashboardRenderer pid
    , dashboardCreate = apiDashboardCreate who pid
    , dashboardApply = apiDashboardApply who pid
    , dashboardUpdate = apiDashboardUpdate who pid
    , dashboardPatch = apiDashboardPatch who pid
    , dashboardDelete = apiDashboardDelete who pid
    , dashboardDuplicate = apiDashboardDuplicate who pid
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
    , datasetsList = apiDatasetsList pid
    , datasetGet = apiDatasetGet pid
    , answerJudge = apiAnswerJudge pid
    , promptsList = apiPromptsList pid
    , promptGet = apiPromptGet pid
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
    , reviewRequest = apiReviewRequest askReview pid
    , auditEventsList = \source actorM before limit -> do
        let role = case actor of
              AgentPrincipal _ audience -> audience
              ApiKeyPrincipal -> case principal of Authenticated{} -> PM.PAdmin; Editor{} -> PM.PEdit; APIKey{} -> PM.PView; Viewer{} -> PM.PView; DemoReader{} -> PM.PView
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
apiAuditActor actor principal = maybe (Projects.ByApi viaApi) Projects.ByUser $ principalUser actor
  where
    viaApi = case principal of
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
saveMonitor :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> Maybe Monitors.QueryMonitor -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
saveMonitor who pid mid existingM inp = do
  when (inp.timeWindowMins <= 0) $ refuse NonPositiveTimeWindow
  now <- Time.currentTime
  mon <- either (refuse . InvalidMonitorQuery) pure $ monitorFromInput pid now mid existingM inp
  whenJustM (Monitors.monitorLimitBreach existingM mon) (refuse . MonitorOverLimit)
  void $ Monitors.queryMonitorUpsert mon
  Projects.logAuditAs who pid Projects.AEMonitorSaved (Just $ Projects.AuditTarget Projects.ATMonitor mid.toText mon.alertConfig.title) (Just $ AE.object ["created" AE..= isNothing existingM])
  apiMonitorGet pid mid


apiMonitorCreate :: Projects.AuditActor -> Projects.ProjectId -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
apiMonitorCreate who pid inp = UUID.genUUID >>= \uuid -> saveMonitor who pid (Monitors.QueryMonitorId uuid) Nothing inp


apiMonitorUpdate :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
apiMonitorUpdate who pid mid inp = apiMonitorGet pid mid >>= \existing -> saveMonitor who pid mid (Just existing) inp


-- | Upsert keyed by alert title — the monitors-as-code analogue of
-- 'apiDashboardApply' (dashboards key on file_path; monitors on title).
-- Lookup+insert is racy under concurrent same-title applies (no unique index
-- on title to hang ON CONFLICT off); accepted for this human/CI-driven path —
-- the loser just creates a duplicate to clean up.
apiMonitorApply :: Projects.AuditActor -> Projects.ProjectId -> MonitorInput -> ATBaseCtx Monitors.QueryMonitor
apiMonitorApply who pid inp =
  Monitors.queryMonitorByTitle pid inp.title >>= \case
    Just existing -> apiMonitorUpdate who pid existing.id inp
    Nothing -> apiMonitorCreate who pid inp


-- | Inverse of 'monitorFromInput': dump a monitor as the applyable input
-- shape, so `monitors yaml ID > m.yaml && monitors apply m.yaml` round-trips.
apiMonitorYaml :: Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx MonitorConfig
apiMonitorYaml pid mid = do
  m <- apiMonitorGet pid mid
  pure $ monitorConfig $ monitorToInput m


-- | PATCH — merge fields into existing monitor.
apiMonitorPatch :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> MonitorPatch -> ATBaseCtx Monitors.QueryMonitor
apiMonitorPatch who pid mid patch = do
  existing <- apiMonitorGet pid mid
  let i = monitorToInput existing
      (<?) :: Maybe a -> a -> a
      (<?) = flip fromMaybe
  saveMonitor who pid mid (Just existing)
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
apiMonitorDelete who pid mid = withRefetchNoContent (apiMonitorGet pid mid) (Monitors.monitorAct who pid Monitors.BADelete Nothing mid)


-- | Verify a resource belongs to the project via @fetch@, run a mutation,
-- then re-fetch the post-mutation value. Used by mute/unmute/resolve/toggle
-- style lifecycle endpoints.
withRefetch :: Monad m => m a -> m b -> m a
withRefetch fetch mutate = fetch *> mutate *> fetch


-- | @fetch@ (ownership/validation) then @mutate@, returning 'NoContent'. The
-- delete/unstar/remove lifecycle counterpart of 'withRefetch'.
withRefetchNoContent :: Applicative m => m a -> m b -> m NoContent
withRefetchNoContent fetch mutate = fetch *> mutate $> NoContent


apiMonitorToggleActive :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorToggleActive who pid mid = withRefetch (apiMonitorGet pid mid) (Monitors.monitorToggleActiveById who pid mid)


apiMonitorMute :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> Maybe Int -> ATBaseCtx Monitors.QueryMonitor
apiMonitorMute who pid mid durationM = withRefetch (apiMonitorGet pid mid) (Monitors.monitorAct who pid Monitors.BAMute durationM mid)


apiMonitorUnmute :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorUnmute who pid mid = withRefetch (apiMonitorGet pid mid) (Monitors.monitorAct who pid Monitors.BAUnmute Nothing mid)


apiMonitorResolve :: Projects.AuditActor -> Projects.ProjectId -> Monitors.QueryMonitorId -> ATBaseCtx Monitors.QueryMonitor
apiMonitorResolve who pid mid = withRefetch (apiMonitorGet pid mid) (Monitors.monitorAct who pid Monitors.BAResolve Nothing mid)


apiMonitorBulk :: Projects.AuditActor -> Projects.ProjectId -> BulkAction UUID.UUID -> ATBaseCtx (BulkResult UUID.UUID)
apiMonitorBulk who pid ba =
  bulkExec
    ba
    [ (slug, count $ Projects.auditedBulk who pid (Monitors.monitorAuditEvent act) ba.ids $ Monitors.monitorsBulkUpdate pid act ba.durationMinutes qIds)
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
  askTemplates <&> \templates -> toSummary . withCurrentTags (templateList templates) <$> ds


apiDashboardGet :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx DashboardFull
apiDashboardGet pid did = toFull <$> dashboardVM pid did


dashboardVM :: Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx Dashboards.DashboardVM
dashboardVM pid did = withCurrentTags . templateList <$> askTemplates <*> (notFoundOr RDashboard =<< Dashboards.getDashboardByProjectId pid did)


-- | Insert a new dashboard row from an input.
insertDashboard :: Projects.AuditActor -> Projects.ProjectId -> UTCTime -> Dashboards.DashboardId -> Text -> Maybe [Text] -> Maybe [PM.TeamId] -> Maybe Text -> Maybe Dashboards.Dashboard -> ATBaseCtx DashboardFull
insertDashboard who pid now did title tags teams filePath schema = do
  let d =
        (Dashboards.mkDashboardVM did pid now (creatorOf who))
          { Dashboards.schema = schema
          , Dashboards.tags = V.fromList (fromMaybe [] tags)
          , Dashboards.title = title
          , Dashboards.teams = V.fromList (fromMaybe [] teams)
          , Dashboards.filePath = filePath
          }
  toFull <$> create who d


-- | A dashboard's creator: the caller when it is a person.
creatorOf :: Projects.AuditActor -> Projects.UserId
creatorOf = \case
  Projects.ByUser uid -> uid
  Projects.ByApi _ -> Projects.systemUserId


apiDashboardCreate :: Projects.AuditActor -> Projects.ProjectId -> DashboardInput -> ATBaseCtx DashboardFull
apiDashboardCreate who pid inp = do
  when (T.null inp.title) $ refuse $ Required "title"
  now <- Time.currentTime
  did <- UUIDId <$> UUID.genUUID
  insertDashboard who pid now did inp.title inp.tags inp.teams inp.filePath inp.schema


-- | Upsert keyed by file_path.
apiDashboardApply :: Projects.AuditActor -> Projects.ProjectId -> DashboardYAMLDoc -> ATBaseCtx DashboardFull
apiDashboardApply who pid doc = do
  now <- Time.currentTime
  existingM <- Dashboards.getDashboardByFilePath pid doc.filePath
  let newTitle = fromMaybe (T.takeWhileEnd (/= '/') doc.filePath) doc.title
  case existingM of
    Just existing -> do
      ed <- requireEditable existing
      _ <- updateSchema ed doc.schema (Just now)
      updateTitle who ed newTitle
      whenJust doc.tags $ updateTags ed
      apiDashboardGet pid existing.id
    Nothing -> do
      did <- UUIDId <$> UUID.genUUID
      insertDashboard who pid now did newTitle doc.tags doc.teams (Just doc.filePath) (Just doc.schema)


apiDashboardUpdate :: Projects.AuditActor -> Projects.ProjectId -> Dashboards.DashboardId -> DashboardInput -> ATBaseCtx DashboardFull
apiDashboardUpdate who pid did inp =
  apiDashboardPatch who pid did DashboardPatch{title = Just inp.title, tags = inp.tags, teams = inp.teams, filePath = inp.filePath, schema = inp.schema}


apiDashboardPatch :: Projects.AuditActor -> Projects.ProjectId -> Dashboards.DashboardId -> DashboardPatch -> ATBaseCtx DashboardFull
apiDashboardPatch who pid did patch = do
  vm <- dashboardVM pid did
  now <- Time.currentTime
  when (isJust patch.title || isJust patch.schema || isJust patch.tags) do
    ed <- requireEditable vm
    whenJust patch.title $ updateTitle who ed
    whenJust patch.schema $ \s -> void $ updateSchema ed s (Just now)
    whenJust patch.tags $ updateTags ed
  apiDashboardGet pid did


apiDashboardDelete :: Projects.AuditActor -> Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx NoContent
apiDashboardDelete who pid did = do
  d <- apiDashboardGet pid did
  NoContent <$ Dashboards.deleteDashboardsByIds pid (V.singleton did) <* Projects.logAuditAs who pid Projects.AEDashboardDeleted (Just $ Projects.AuditTarget Projects.ATDashboard did.toText d.summary.title) Nothing


apiDashboardDuplicate :: Projects.AuditActor -> Projects.ProjectId -> Dashboards.DashboardId -> ATBaseCtx DashboardFull
apiDashboardDuplicate who pid did = do
  existing <- dashboardVM pid did
  now <- Time.currentTime
  newId <- UUIDId <$> UUID.genUUID
  toFull <$> (create who =<< duplicate (creatorOf who) now newId existing)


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
  Projects.logAuditAs who pid Projects.AEApiKeyCreated Nothing (Just $ AE.object ["key_title" AE..= inp.title, "scope" AE..= k.keyScope])
  pure ApiKeyCreated{summary = toApiKeySummary k, key = encryptedKeyB64}


apiKeyActivate :: Projects.AuditActor -> Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx ApiKeySummary
apiKeyActivate who pid kid = withRefetch (apiKeyGet pid kid) (ProjectApiKeys.activateApiKey kid <* auditKey who pid Projects.AEApiKeyActivated kid)


apiKeyDeactivate :: Projects.AuditActor -> Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATBaseCtx ApiKeySummary
apiKeyDeactivate who pid kid = withRefetch (apiKeyGet pid kid) (revokeKey kid <* auditKey who pid Projects.AEApiKeyRevoked kid)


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
  bulkExec ba [("delete", count $ Projects.auditedBulk who pid Projects.AEDashboardDeleted ba.ids $ Dashboards.deleteDashboardsByIds pid (V.fromList $ UUIDId <$> ba.ids))]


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


apiShareLinkCreate :: Projects.AuditActor -> Projects.ProjectId -> ShareLinkCreate -> ATBaseCtx ShareLinkCreated
apiShareLinkCreate who pid req = do
  authCtx <- ask @AuthContext
  _ <- notFoundOr REvent =<< Telemetry.otelRecordByProjectAndId pid req.eventCreatedAt req.eventId
  shareId <- UUID.genUUID
  ShareEvents.createShareLink shareId pid req.eventId (fromMaybe ShareEvents.ShareRequest req.eventType) req.eventCreatedAt
  Projects.logAuditAs who pid Projects.AEShareLinkCreated (Just $ Projects.AuditTarget Projects.ATShareLink (UUID.toText shareId) (UUID.toText req.eventId)) Nothing
  let url = hostPath authCtx.config.hostUrl $ "share/r/" <> UUID.toText shareId
  pure ShareLinkCreated{id = shareId, url}


newtype ReviewAsk = ReviewAsk {pullRequest :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ReviewAsk
  deriving (ToSchema) via SnakeSchema ReviewAsk


data ReviewAsked = ReviewAsked {status :: Text, url :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ReviewAsked
  deriving (ToSchema) via SnakeSchema ReviewAsked


apiReviewRequest :: ReviewHandler -> Projects.ProjectId -> ReviewAsk -> ATBaseCtx ReviewAsked
apiReviewRequest askReview pid req = do
  authCtx <- ask @AuthContext
  target <- maybe (refuse $ InvalidRequest "pull_request must be a GitHub pull request URL or owner/repo#number") pure $ ImpactReviews.parsePullRequest req.pullRequest
  status <-
    askReview pid target >>= \case
      Left err -> refuse $ InvalidRequest err
      Right ImpactReviews.RunQueued -> pure "queued"
      Right ImpactReviews.JoinedRun -> pure "already_queued"
      Right ImpactReviews.NotReviewable -> refuse $ InvalidRequest "Only an open pull request can be reviewed"
      Right ImpactReviews.Unmapped -> refuse $ InvalidRequest "Connect this repository to a service in Monoscope first"
  pure ReviewAsked{status, url = hostPath authCtx.config.hostUrl $ urls.codeMappingsSettings pid Nothing}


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


apiDatasetsList :: Projects.ProjectId -> ATBaseCtx [DatasetSummary]
apiDatasetsList pid = map (\d -> DatasetSummary{name = d.name, cases = d.cases, updatedAt = d.updatedAt}) <$> Library.datasets pid Nothing


apiDatasetGet :: Projects.ProjectId -> Text -> ATBaseCtx DatasetExport
apiDatasetGet pid name = do
  dataset <- notFoundOr RDataset =<< Library.datasetByName pid name
  exportDataset name <$> Library.datasetCases Nothing dataset.id


apiAnswerJudge :: Projects.ProjectId -> Wire.AnswerToJudge -> ATBaseCtx Wire.AnswerVerdict
apiAnswerJudge pid a = do
  ctx <- ask @AuthContext
  for_ ([("question", a.question), ("answer", a.answer), ("expected", a.expected)] :: [(Text, Text)]) \(field, t) -> do
    when (T.null $ T.strip t) $ refuse $ Required field
    when (T.length t > 100_000) $ refuse $ InvalidRequest $ field <> " can hold up to 100,000 characters"
  let facts = AE.object ["question" AE..= a.question, "answer" AE..= a.answer, "expected_answer" AE..= a.expected]
  Decisions.decide ctx.config pid Projects.UsageSignal facts Decisions.rightAnswer >>= \case
    Right p -> pure $ Wire.AnswerVerdict (case Decisions.settle p of Decisions.Yes -> Just True; Decisions.No -> Just False; Decisions.Unsettled -> Nothing) p
    Left failure ->
      Decisions.logFailure "LLM answer not judged" failure >> refuse case failure of
        Decisions.Refused _ -> AIAllowanceSpent
        Decisions.NotConfigured; Decisions.MissingAnswers; Decisions.RequestFailed _ -> ModelUnavailable


apiPromptsList :: Projects.ProjectId -> ATBaseCtx [PromptSummary]
apiPromptsList pid = map (\p -> PromptSummary{name = p.name, liveVersion = p.live, latestVersion = p.latest, updatedAt = p.updatedAt}) <$> Library.prompts pid Nothing


apiPromptGet :: Projects.ProjectId -> Text -> Maybe Int32 -> ATBaseCtx PromptTemplate
apiPromptGet pid name versionM = do
  prompt <- notFoundOr RPrompt =<< Library.promptByName pid name
  v <- notFoundOr RPrompt . listToMaybe =<< Library.promptVersions prompt.id (Just $ fromMaybe prompt.live versionM)
  pure PromptTemplate{name, version = v.version, live = v.version == prompt.live, template = v.template, variables = Library.templateVariables v.template, note = v.note, createdAt = v.createdAt}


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
  activity <- map (\entry -> IssueApiActivity (case entry.event of Issues.Lifecycle e -> display e; Issues.Episode k -> "episode:" <> display k) entry.createdBy entry.createdAt) <$> Issues.selectIssueActivity pid iid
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
assertDiscordChannelsOwned pid ids = ask @AuthContext >>= \ctx -> foreignDiscordChannels ctx.config.discordBotToken pid ids >>= traverse_ (refuse . InvalidRequest . refusalMessage)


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
