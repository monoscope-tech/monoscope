module Web.ApiV1Spec (spec) where

import Control.Lens (cosmos, ix, (^.), (^..), (^?), _Just)
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as AEKM
import Data.Aeson.Lens (key, nth, _Array, _Bool, _Integer, _Number, _Object, _String)
import Data.Aeson.Types qualified as AET
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Wreq (HTTP (..), runHTTPGolden, runHTTPRecord, runHTTPRecordWith, runHTTPWreq, withGoldenCache)
import Data.List qualified as List
import Data.Map qualified as Map
import Data.OpenApi (OpenApi, info, title, version)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDV4
import Data.Vector qualified as V
import Effectful (Eff, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (throwIO)
import Hasql.Interpolate qualified as HI
import Models.Apis.Endpoints qualified as Endpoints
import Models.Apis.Monitors qualified as Monitors
import Models.Projects.ApiKeyScope (ApiKeyScope (..))
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.ProjectMembers qualified as PM
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Schema qualified as Schema
import Network.GRPC.Common.Protobuf (Proto (..))
import Network.HTTP.Types qualified as H
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Test qualified as WT
import Network.Wreq qualified as Wreq
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.Charts.Charts qualified as Charts
import Pages.Charts.Types (MetricsData (..))
import Pages.Dashboards qualified as DashPage
import Pages.LogExplorer.Log qualified as Log
import Pages.Monitors qualified as MonitorsPage
import Pages.Projects (TBulkActionForm (..))
import Pages.Settings qualified as Settings
import Pkg.AI qualified as AI
import Pkg.AgentCatalog qualified as Catalog
import Pkg.Components.Widget qualified as Widget
import Pkg.Git qualified as Git
import Pkg.MonitorConfig (MonitorCondition (unit), MonitorConfig (condition, environment, service))
import Pkg.Parser.Expr qualified as ParserExpr
import Pkg.TestUtils
import Pkg.UsageTelemetry qualified as UsageTelemetry
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Servant (NoContent (..), ResponseHeader (..), getResponse, lookupResponseHeader)
import Servant qualified
import Servant.Server.Generic (genericServeTWithContext)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Config qualified as Config
import System.Environment (setEnv, unsetEnv)
import System.IO.Error (IOError, userError)
import System.IO.Temp (withSystemTempDirectory)
import System.Server qualified as Server
import System.Types (ATBaseCtx, ApiPrincipal (..), Done (..), Refusal (..), effToServantHandlerTestHTTP)
import UnliftIO.Exception (bracket_)
import UnliftIO.Exception qualified as UnliftIO
import Web.ApiHandlers qualified as ApiH
import Web.ApiTypes qualified as ApiT
import Web.Auth (resolveApiPrincipal)
import Web.Auth qualified as Auth
import Web.FormUrlEncoded qualified as Form
import Web.MCP qualified as MCP
import Web.OAuth qualified as OAuth
import Web.Operations qualified as Operations (Cli (..), Operation (..), listingOf, operations, pathParams)
import Web.Routes (apiV1OpenApiSpec, apiV1Server)
import Web.Routes qualified as Routes
import Web.Wire qualified as Wire


-- | The whole server minus production's WAI middleware stack.
topAppWithHTTP :: (forall x es. IOE :> es => Eff (HTTP ': es) x -> Eff es x) -> TestResources -> Wai.Application
topAppWithHTTP http tr =
  genericServeTWithContext
    (effToServantHandlerTestHTTP http tr.trTestClock tr.trUUIDRef tr.trATCtx tr.trLogger tr.trTracerProvider)
    (Routes.server [] (OtlpServer.httpTracesExport tr.trLogger tr.trATCtx tr.trTracerProvider) (OtlpServer.httpLogsExport tr.trLogger tr.trATCtx tr.trTracerProvider) OtlpServer.collectUsageReport \_ _ -> pass)
    (Routes.genAuthServerContext tr.trLogger tr.trATCtx)


request :: Wai.Application -> H.Method -> ByteString -> H.RequestHeaders -> LByteString -> IO WT.SResponse
request app method path headers body = WT.runSession (WT.srequest (WT.SRequest (WT.setPath Wai.defaultRequest{Wai.requestMethod = method, Wai.requestHeaders = headers} path) body)) app


getPath :: TestResources -> ByteString -> H.RequestHeaders -> IO WT.SResponse
getPath tr path headers = request (topAppWithHTTP (runHTTPGolden "./test/golden/") tr) H.methodGet path headers ""


status :: WT.SResponse -> Int
status = H.statusCode . WT.simpleStatus


demo, json :: H.Header
demo = ("X-Project-Id", "00000000-0000-0000-0000-000000000000")
json = (H.hContentType, "application/json")


-- | The audit actor of a full-access key on the test project.
keyActor :: Projects.AuditActor
keyActor = ApiH.apiAuditActor ApiT.ApiKeyPrincipal (APIKey testPid ScopeFull)


bearer :: Text -> H.Header
bearer k = ("Authorization", encodeUtf8 $ "Bearer " <> k)


rpc :: Text -> [AET.Pair] -> AE.Value
rpc method params = AE.object $ ["jsonrpc" AE..= ("2.0" :: Text), "id" AE..= (1 :: Int), "method" AE..= method] <> ["params" AE..= AE.object params | not (null params)]


toolCall :: Text -> [AET.Pair] -> AE.Value
toolCall name args = rpc "tools/call" ["name" AE..= name, "arguments" AE..= AE.object args]


team :: Text -> Text -> ApiT.TeamInput
team name handle = ApiT.TeamInput name handle Nothing Nothing Nothing Nothing Nothing Nothing Nothing


-- | A tool host that refuses nothing, for calls made as an admin.
open :: Servant.Application -> MCP.ToolHost
open = MCP.ToolHost (const Nothing)


-- | One JSON-RPC exchange as a client sending no MCP headers, i.e. in the legacy session era.
handleJsonRpc :: Map Text (MCP.Tool MCP.Dispatch) -> MCP.ToolHost -> Projects.ProjectId -> AE.Value -> ATBaseCtx AE.Value
handleJsonRpc reg host pid =
  fmap (\case MCP.Ok v -> v; MCP.Accepted -> AE.Null; MCP.BadRequest v -> v; MCP.Forbidden v -> v; MCP.NotFound v -> v) . MCP.serve reg host pid Nothing . MCP.Envelope Nothing Nothing Nothing Nothing . toStrict . AE.encode


liveSchemaFields :: Maybe AE.Value -> Either String [Text]
liveSchemaFields = maybe (Left "structuredContent missing") (fmap (Map.keys . (.fields)) . AET.parseEither (AE.parseJSON @Schema.Schema))


spec :: Spec
spec = describe "API v1" do
  -- Only UPDATE_GOLDEN=true records; "false" used to re-record (and overwrite) every golden.
  it "updateGoldenFalse_readsGoldenInsteadOfRecordingLive" do
    withSystemTempDirectory "golden" \dir -> bracket_ (setEnv "UPDATE_GOLDEN" "false") (unsetEnv "UPDATE_GOLDEN") do
      writeFileLBS (dir <> "/x.json") (AE.encode ("cached" :: Text))
      withGoldenCache dir "x.json" (const "undecodable") (id @Text) (pure ("live", "live")) `shouldReturn` "cached"
  it "OpenAPI spec, telemetry schema and MCP registry form the CLI/agent contract" do
    let specJson = AE.toJSON apiV1OpenApiSpec
        at p = foldlM (\v k -> v ^? key (AEK.fromText k)) specJson (T.splitOn "." p)
        filled = maybe False (not . null)
        params p = at ("paths." <> p <> ".get.parameters") ^.. _Just . _Array . traverse . key "name" . _String
        reg = MCP.allTools apiV1OpenApiSpec (\pid tz input -> pure $ Right $ AE.object ["query" AE..= input, "project_id" AE..= pid, "timezone" AE..= tz])
    AE.eitherDecode @OpenApi (AE.encode apiV1OpenApiSpec) `shouldSatisfy` isRight
    (apiV1OpenApiSpec ^. info . title, apiV1OpenApiSpec ^. info . version) `shouldBe` ("Monoscope API", "1.0")
    (filled (at "servers" ^? _Just . _Array), filled (at "security" ^? _Just . _Array), isJust (at "components.securitySchemes.BearerAuth")) `shouldBe` (True, True, True)
    [(p, n) | p <- ["/metrics", "/events"], n <- ["environment", "service"], n `notElem` params p] `shouldBe` []
    (at "components.schemas.EventsQuery.properties" ^? _Just . _Object) `shouldSatisfy` maybe False (\o -> all (`AEKM.member` o) ["environment", "service"])
    (at "components.schemas.LogResult.properties" ^? _Just . _Object) `shouldSatisfy` maybe False (not . null)
    -- Every path the CLI constructs (minus the /api/v1 base): a renamed Servant route fails here first.
    [p | p <- words "/events /metrics /metrics/catalog /schema /monitors /monitors/{monitor_id} /monitors/{monitor_id}/mute /monitors/{monitor_id}/unmute /monitors/{monitor_id}/resolve /monitors/{monitor_id}/toggle_active /monitors/{monitor_id}/yaml /monitors/apply /monitors/bulk /dashboards /dashboards/{dashboard_id} /dashboards/apply /dashboards/{dashboard_id}/duplicate /dashboards/{dashboard_id}/star /dashboards/{dashboard_id}/yaml /dashboards/{dashboard_id}/widgets /dashboards/{dashboard_id}/widgets/{widget_id} /dashboards/{dashboard_id}/widgets/order /dashboards/bulk /api_keys /api_keys/{key_id} /api_keys/{key_id}/activate /api_keys/{key_id}/deactivate /events/query /share /me /project /issues /issues/{issue_id} /issues/{issue_id}/ack /issues/{issue_id}/unack /issues/{issue_id}/archive /issues/{issue_id}/unarchive /issues/bulk /incidents /incidents/{incident_id} /endpoints /endpoints/{endpoint_id} /log_patterns /log_patterns/{pattern_id} /log_patterns/{pattern_id}/ack /log_patterns/bulk /teams /teams/{team_id} /teams/bulk /members /members/{user_id}", isNothing (specJson ^? key "paths" . key (AEK.fromText p))]
      `shouldBe` []
    [s | s <- words "LogResult TraceTreeEntry MetricsData Schema QueryMonitor", isNothing (at ("components.schemas." <> s))] `shouldBe` []
    -- componentNames_areValidSchemaKeys: openapi3 named BulkAction (UUIDId "issue") as BulkAction_(UUIDId_"issue");
    -- OpenAI rejects a $defs key like that, failing the whole MCP tool list for ChatGPT and the Responses API.
    [n | Just o <- [at "components.schemas" ^? _Just . _Object], n <- AEK.toText <$> AEKM.keys o, T.any (\c -> not (isAlphaNum c || c `elem` ("._-" :: String))) n] `shouldBe` []
    -- Refusals are declared per route (Refuses), 400 and 401 once for the whole API, all with the ApiProblem body.
    let refusal p m c = at ("paths." <> p <> "." <> m <> ".responses." <> c <> ".content.application/json.schema.$ref") ^? _Just . _String
    [refusal p m c | (p, m, c) <- [("/monitors/{monitor_id}", "get", "404"), ("/teams", "post", "400"), ("/schema", "get", "401")]] `shouldBe` replicate 3 (Just "#/components/schemas/ApiProblemBody")
    refusal "/schema" "get" "404" `shouldBe` Nothing
    let schema = Schema.telemetrySchema
    [f | f <- ["timestamp", "status_code", "body"], not (Map.member f schema.fields)] `shouldBe` []
    AE.eitherDecode @Schema.Schema (AE.encode schema) `shouldBe` Right schema
    -- Verb-first canonical toolCall names; the MCP endpoint itself is never a tool.
    [n | n <- words "search_events list_events list_monitors get_monitor mute_monitor apply_dashboard get_dashboard_yaml get_schema whoami list_incidents get_incident list_metrics", not (Map.member n reg)] `shouldBe` []
    filter (`Map.member` reg) ["post_mcp", "mcp_post"] `shouldBe` []

  around withTestResources do
    it "usage telemetry: one report a day unless opted out, collected into the telemetry project without the IP" \tr -> do
      let withCfg f = tr{trATCtx = tr.trATCtx{config = f tr.trATCtx.config}}
          send r = fst <$> runTestBgRecordingHTTP frozenTime r UsageTelemetry.reportUsage
      runHasqlEffect tr $ Hasql.interpExecute_ [HI.sql| UPDATE apis.instance_telemetry SET last_sent_at = NULL, last_payload = NULL |]
      send (withCfg \c -> c{doNotTrack = Just "1"}) `shouldReturn` []
      -- Debug mode keeps the report for inspection without sending it or claiming the day.
      send (withCfg \c -> c{monoscopeTelemetryDebug = Just "1"}) `shouldReturn` []
      runHasqlEffect tr (Hasql.interpScalar [HI.sql| SELECT last_payload IS NOT NULL AND last_sent_at IS NULL FROM apis.instance_telemetry |]) `shouldReturn` True
      -- The collecting deployment never reports about itself.
      send (withCfg \c -> c{telemetryProjectId = Just testPid}) `shouldReturn` []
      [(url, body)] <- send tr
      url `shouldBe` tr.trATCtx.config.telemetryEndpoint
      report <- either fail pure $ AE.eitherDecode @UsageTelemetry.Report body
      instanceId <- runHasqlEffect tr $ Hasql.interpOne [HI.sql| SELECT instance_id FROM apis.instance_telemetry |]
      (report.schema, Just report.instanceId) `shouldBe` (UsageTelemetry.schemaVersion, instanceId)
      send tr `shouldReturn` []
      pid <- createTestProject tr "Usage reports"
      let post r sent = status <$> request (topAppWithHTTP (runHTTPGolden "./test/golden/") r) H.methodPost "/telemetry/v1/report" [json, ("X-Real-IP", "203.0.113.7")] (AE.encode sent)
      post tr report `shouldReturn` 404
      let collecting = withCfg \c -> c{telemetryProjectId = Just pid}
      post collecting report{UsageTelemetry.schema = 99} `shouldReturn` 400
      post collecting report{UsageTelemetry.version = T.replicate 4096 "x"} `shouldReturn` 400
      post collecting report `shouldReturn` 202
      stored <- runQueryEffect tr $ Hasql.withHasqlTimefusion $ Hasql.interpOneJson @AE.Value [HI.sql| SELECT attributes FROM otel_logs_and_spans WHERE project_id = #{pid.toText} AND name = 'monoscope.usage_report' |]
      let attrs = fromMaybe AE.Null stored
      (attrs ^? key "monoscope" . key "usage_report", "203.0.113.7" `T.isInfixOf` decodeUtf8 (AE.encode attrs)) `shouldBe` (Just (AE.toJSON report), False)
    -- mcpToolReads_endInsideTheToolTimeout (2026-12: agents' MCP calls timed out while the CLI, waiting longer, got
    -- answers): a tool's TimeFusion reads carry a deadline TimeFusion enforces, and the pooled connection is back at its
    -- default afterwards, also after a read that failed.
    it "mcpToolReads_endInsideTheToolTimeout" \tr -> do
      let shown :: Hasql.Hasql :> es => Eff es (Maybe Text)
          shown = fmap HI.getOneColumn <$> Hasql.interpOne @(HI.OneColumn Text) [HI.sql| SHOW statement_timeout |]
      runQueryEffect tr (MCP.boundToolReads $ Hasql.withHasqlTimefusion shown) `shouldReturn` Just "25000ms"
      failed <- UnliftIO.tryAny $ runQueryEffect tr $ MCP.boundToolReads $ Hasql.withHasqlTimefusion $ Hasql.interpOne @(HI.OneColumn Int) [HI.sql| SELECT no_such_column FROM otel_logs_and_spans |]
      isLeft failed `shouldBe` True
      replicateM 4 (runQueryEffect tr $ Hasql.withHasqlTimefusion shown) `shouldReturn` replicate 4 (Just "90000ms")

    it "HTTP auth: API keys gate /api/v1 and MCP, the demo project is open, secrets are never echoed or cached" \tr -> do
      apiKey <- createTestAPIKey tr testPid "ingestion-key-auth"
      map (fmap (.projectId)) <$> runQueryEffect tr (traverse (`resolveApiPrincipal` Nothing) ([apiKey, "invalid-key", ""] :: [Text])) `shouldReturn` [Just testPid, Nothing, Nothing]
      let app = topAppWithHTTP (runHTTPGolden "./test/golden/") tr
          widgetBody extra = AE.encode $ case AE.toJSON ((def :: Widget.Widget){Widget.warningThreshold = Just 7}) of
            AE.Object fields -> AE.Object $ fields <> foldMap (\field -> AEKM.singleton field (AE.toJSON (7 :: Double))) extra
            value -> value
          cases :: [(String, H.Method, ByteString, H.RequestHeaders, LByteString, Int)]
          cases =
            [ ("no auth", H.methodGet, "/api/v1/schema", [], "", 401)
            , ("demo project", H.methodGet, "/api/v1/schema", [demo], "", 200)
            , -- GHSA-m455-776j-f464: the credential-less demo principal minted keys and renamed the demo project.
              ("demo, create key", H.methodPost, "/api/v1/api_keys", [demo, json], AE.encode (AE.object ["title" AE..= ("anon" :: Text)]), 401)
            , ("demo, patch project", H.methodPatch, "/api/v1/project", [demo, json], AE.encode (AE.object ["title" AE..= ("pwned" :: Text)]), 401)
            , ("ingestion key, no key", H.methodGet, "/api/v1/ingestion-key", [demo], "", 401)
            , ("ingestion key, invalid key", H.methodGet, "/api/v1/ingestion-key", [demo, bearer "invalid-key"], "", 401)
            , ("mcp, no key", H.methodPost, "/api/v1/mcp", [json], AE.encode (rpc "tools/list" []), 401)
            , -- /chart_data_shot predated signed PNG export and ran the caller's KQL/SQL against any pid, unauthenticated.
              ("chart_data_shot", H.methodGet, "/chart_data_shot?data_type=text&pid=" <> encodeUtf8 testPid.toText <> "&query=summarize%20count()", [], "", 404)
            , ("widget JSON", H.methodPost, "/p/00000000-0000-0000-0000-000000000000/widget", [json], widgetBody Nothing, 200)
            , ("widget JSON, legacy field", H.methodPost, "/p/00000000-0000-0000-0000-000000000000/widget", [json], widgetBody (Just "arning_threshold"), 400)
            , ("widget JSON, unknown field", H.methodPost, "/p/00000000-0000-0000-0000-000000000000/widget", [json], widgetBody (Just "unexpected_field"), 400)
            ]
      responses <- forM cases \(_, m, p, h, b, _) -> request app m p h b
      [(l, status r) | ((l, _, _, _, _, _), r) <- zip cases responses] `shouldBe` [(l, s) | (l, _, _, _, _, s) <- cases]
      [l | ((l, _, _, _, _, s), r) <- zip cases responses, s == 401, apiKey `T.isInfixOf` decodeUtf8 (WT.simpleBody r)] `shouldBe` []
      missing <- request app H.methodGet "/api/v1/monitors/00000000-0000-0000-0000-000000000000" [demo] ""
      badKql <- request app H.methodGet "/api/v1/events?since=1h&query=%7C%7C%20invalid%20%7B%7B" [demo] ""
      -- Servant's own rejections (unparseable query param, no such route) answer with the envelope too.
      badSort <- request app H.methodGet "/api/v1/dashboards?sort=bogus" [demo] ""
      noRoute <- request app H.methodGet "/api/v1/no-such-route" [demo] ""
      [(status r, (\p -> (p.error.code, p.error.field)) <$> AE.decode @ApiT.ApiProblemBody (WT.simpleBody r)) | r <- take 1 responses <> [missing, badKql, badSort, noRoute]]
        `shouldBe` [(401, Just (ApiT.PUnauthorized, Nothing)), (404, Just (ApiT.PNotFound, Nothing)), (400, Just (ApiT.PInvalidQuery, Nothing)), (400, Just (ApiT.PInvalidRequest, Nothing)), (404, Just (ApiT.PNotFound, Nothing))]
      -- ingestionKey_apiKey_isRefused: a full key was handed a sibling key that outlived its own revocation.
      let member = bearer $ UUID.toText (Servant.getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId
      accepted <- getPath tr "/api/v1/ingestion-key" [demo, member]
      status accepted `shouldBe` 200
      List.lookup "Cache-Control" (WT.simpleHeaders accepted) `shouldBe` Just "no-store"
      returned <- either fail pure $ AE.eitherDecode @Wire.IngestionKey (WT.simpleBody accepted)
      fmap (.projectId) <$> runQueryEffect tr (resolveApiPrincipal returned.key Nothing) `shouldReturn` Just testPid
      -- A member is handed an ingest-only key first; no API key gets one.
      let scoped scope name =
            call tr (Settings.apiPostH testPid Settings.GenerateAPIKeyForm{title = name, from = Nothing, scope = Just scope}) >>= \case
              Done (Settings.ApiPost _ _ (Just (_, k))) -> pure k
              _ -> fail "scoped key not created"
      readKey <- scoped ScopeRead "read-only"
      ingestKey <- scoped ScopeIngest "ingest-only"
      traverse (\k -> status <$> getPath tr "/api/v1/ingestion-key" [demo, bearer k]) [readKey, ingestKey, apiKey] `shouldReturn` [403, 403, 403]
      preferred <- either fail pure . AE.eitherDecode @Wire.IngestionKey . WT.simpleBody =<< getPath tr "/api/v1/ingestion-key" [demo, member]
      preferred.key `shouldBe` ingestKey
      -- MCP through the real route with a key: the registry and a live toolCall call.
      mcpKey <- createTestAPIKey tr testPid "mcp-e2e"
      let mcp body = request app H.methodPost "/api/v1/mcp" [json, bearer mcpKey] (AE.encode body) <&> \r -> (status r, AE.decode @AE.Value (WT.simpleBody r))
      (listStatus, listed) <- mcp (rpc "tools/list" [])
      (callStatus, called) <- mcp (toolCall "get_schema" [])
      (listStatus, callStatus) `shouldBe` (200, 200)
      let names = listed ^.. _Just . key "result" . key "tools" . _Array . traverse . key "name" . _String
      filter (`notElem` names) ["get_schema", "list_monitors", "find_error_patterns"] `shouldBe` []
      called ^? _Just . key "result" . key "isError" `shouldBe` Just (AE.Bool False)
      liveSchemaFields (called ^? _Just . key "result" . key "structuredContent") `shouldBe` Right (Map.keys (Schema.deriveSchema ParserExpr.flattenedOtelAttributes).fields)
      -- An editor's session token reached admin tools through MCP: the API app re-checks the role.
      let sid = UUID.toText (Servant.getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId
          createKeyAs role = setRole tr testPid role >> request app H.methodPost "/api/v1/mcp" [json, bearer sid, ("X-Project-Id", encodeUtf8 testPid.toText)] (AE.encode $ toolCall "create_api_key" ["body" AE..= AE.object ["title" AE..= ("mcp-" <> show role :: Text)]]) <&> \r -> AE.decode @AE.Value (WT.simpleBody r) ^? _Just . key "result" . key "isError"
      traverse createKeyAs [PM.PEdit, PM.PAdmin] `shouldReturn` [Just (AE.Bool True), Just (AE.Bool False)]
      -- mcpComposite_skippedRefusal: composite tools ran outside the REST app's role check, so an
      -- anonymous demo caller got paid LLM completions from analyze_issue that REST would refuse.
      -- The arguments fail inside each tool, so a permitted call shows it ran without an LLM.
      let composites hs = forM [toolCall "find_error_patterns" [], toolCall "search_events_nl" ["input" AE..= ("" :: Text)], toolCall "analyze_issue" ["issue_id" AE..= UUID.nil]] \body ->
            request app H.methodPost "/api/v1/mcp" (json : hs) (AE.encode body) <&> \r -> case AE.decode @AE.Value (WT.simpleBody r) ^? _Just . key "result" of
              Just res | res ^? key "isError" == Just (AE.Bool False) -> "ok"
              res -> fromMaybe "no result" $ res ^? _Just . key "content" . _Array . traverse . key "text" . _String
          asRole role = setRole tr testPid role >> composites [bearer sid, ("X-Project-Id", encodeUtf8 testPid.toText)]
          demoMsg = "The demo project is read-only without credentials"
          roleMsg = "Your role on this project does not allow this"
      composites [demo] `shouldReturn` ["ok", demoMsg, demoMsg]
      traverse (composites . one . bearer) [readKey, apiKey] `shouldReturn` [["ok", roleMsg, roleMsg], ["ok", "input must be non-empty", "Issue not found"]]
      traverse asRole [PM.PView, PM.PEdit, PM.PAdmin] `shouldReturn` [["ok", roleMsg, roleMsg], ["ok", "input must be non-empty", "Issue not found"], ["ok", "input must be non-empty", "Issue not found"]]
      -- principalRefusalReadsConsumedPathInfo: the editor guard read Servant's routed pathInfo, which is
      -- empty at the auth check, so a direct REST editor could mint keys and PATCH itself to admin.
      let uid = (Servant.getResponse tr.trSessAndHeader).persistentSession.user.getUser.id
          asEditor m p b = status <$> request app m p [json, bearer sid, ("X-Project-Id", encodeUtf8 testPid.toText)] (AE.encode b)
      setRole tr testPid PM.PEdit
      sequence [asEditor H.methodPost "/api/v1/api_keys" (AE.object ["title" AE..= ("direct" :: Text)]), asEditor H.methodPatch ("/api/v1/members/" <> encodeUtf8 uid.toText) (AE.object ["permission" AE..= ("admin" :: Text)])] `shouldReturn` [403, 403]
      runQueryEffect tr (PM.getSessionPermission testPid uid) `shouldReturn` Just PM.PEdit

    it "HTTP pages: dashboard form fragment, onboarding fallback, avatars, proxied docs" \tr -> do
      newForm <- getPath tr "/p/00000000-0000-0000-0000-000000000000/dashboards/new" []
      status newForm `shouldBe` 200
      let formBody = decodeUtf8 @Text (WT.simpleBody newForm)
      formBody `shouldContainAll` ["id=\"newDashboardForm\"", "data-template=\"nginx.yaml\""]
      filter (`T.isInfixOf` formBody) ["<!DOCTYPE", "id=\"main-sidenav\"", "id=\"dashboardsTableContainer\""] `shouldBe` []
      -- statusPublic_disclosesDbVersion: the unauthenticated health check printed Postgres' version().
      health <- getPath tr "/status" []
      (status health, AE.decode @AE.Value (WT.simpleBody health) <&> \v -> (isJust (v ^? key "git_hash"), isJust (v ^? key "db_version"))) `shouldBe` (200, Just (True, False))
      -- Old onboarding links carry free-text steps: unknown ones fall back to QuickStart.
      onboarding <- getPath tr "/p/00000000-0000-0000-0000-000000000000/onboarding?step=bogus" [demo]
      (status onboarding, "projectName" `T.isInfixOf` decodeUtf8 (WT.simpleBody onboarding)) `shouldBe` (200, True)
      -- No display image: one Gravatar probe with d=404, then local initials, cached a week.
      let uid = (Servant.getResponse tr.trSessAndHeader).persistentSession.user.getUser.id
      runHasqlEffect tr $ Hasql.interpExecute_ [HI.sql| UPDATE users.users SET display_image_url = '' WHERE id = #{uid} |]
      requests <- newIORef []
      avatar <- request (topAppWithHTTP (runHTTPRecord requests) tr) H.methodGet (encodeUtf8 $ "/api/avatar/" <> uid.toText) [] ""
      status avatar `shouldBe` 200
      (map fst <$> readIORef requests) >>= (`shouldSatisfy` \case [url] -> "https://www.gravatar.com/avatar/" `T.isPrefixOf` url && "?d=404" `T.isSuffixOf` url; _ -> False)
      List.lookup H.hCacheControl (WT.simpleHeaders avatar) `shouldBe` Just "public, max-age=604800"
      -- 2026-11 audit: this anonymous route fetched the IdP picture URL with no address policy and
      -- returned the body, so a picture claim naming an internal host read it.
      Warp.testWithApplication (pure \_ respond -> respond $ Wai.responseLBS H.status200 [] "internal-secret") \port -> do
        let internalUrl = "http://127.0.0.1:" <> show port <> "/secret" :: Text
        runHasqlEffect tr $ Hasql.interpExecute_ [HI.sql| UPDATE users.users SET display_image_url = #{internalUrl} WHERE id = #{uid} |]
        internal <- request (topAppWithHTTP runHTTPWreq tr) H.methodGet (encodeUtf8 $ "/api/avatar/" <> uid.toText) [] ""
        (status internal, WT.simpleBody internal == "internal-secret", List.lookup "X-Content-Type-Options" (WT.simpleHeaders internal)) `shouldBe` (200, False, Just "nosniff")
        runHasqlEffect tr $ Hasql.interpExecute_ [HI.sql| UPDATE users.users SET display_image_url = '' WHERE id = #{uid} |]
      -- nginx keeps the first of duplicate Content-Types, which served the SVG fallback as octet-stream.
      unknown <- getPath tr "/api/avatar/00000000-0000-0000-0000-00000000dead" []
      status unknown `shouldBe` 200
      filter ((== H.hContentType) . fst) (WT.simpleHeaders unknown) `shouldBe` [(H.hContentType, "image/svg+xml")]
      decodeUtf8 @Text (WT.simpleBody unknown) `shouldSatisfy` T.isInfixOf "?</text>"
      docs <- getPath tr "/proxy/docs/sdks/nodejs/expressjs" [(H.hAccept, "text/html"), ("HX-Request", "true")]
      status docs `shouldBe` 200
      filter ((== H.hContentType) . fst) (WT.simpleHeaders docs) `shouldBe` [(H.hContentType, "text/html;charset=utf-8")]
      decodeUtf8 @Text (WT.simpleBody docs) `shouldContainAll` ["<article id=\"mainArticle\">", "<h1>ExpressJS integration</h1>", "href=\"https://monoscopehq.com/docs/sdks/\""]
      -- proxyAnyPath: any marketing-site path (a query smuggled in as %3F too) was fetched and served unsanitized.
      fetched <- newIORef []
      let proxied path = request (topAppWithHTTP (runHTTPRecordWith (const "<article id=\"mainArticle\"><script>alert(1)</script><a href=\"/docs\" onclick=\"x()\">Docs</a></article>") fetched) tr) H.methodGet path [] ""
      traverse (fmap status . proxied) ["/proxy/x%3Fq%3D1", "/proxy/docs/sdks/nodejs/unknown"] `shouldReturn` [404, 404]
      guide <- decodeUtf8 @Text . WT.simpleBody <$> proxied "/proxy/docs/sdks/nodejs/expressjs"
      guide `shouldContainAll` ["<article id=\"mainArticle\">", "<a href=\"https://monoscopehq.com/docs\">Docs</a>"]
      map (`T.isInfixOf` guide) ["<script", "onclick"] `shouldBe` [False, False]
      -- proxyLandingH_slashlessGuide_isNot500: the site 308s slashless guides, which unfollowed surfaced as a 500.
      map fst <$> readIORef fetched `shouldReturn` ["https://monoscopehq.com/docs/sdks/nodejs/expressjs/"]
      status <$> request (topAppWithHTTP (interpret \_ _ -> throwIO $ userError "upstream 308") tr) H.methodGet "/proxy/docs/sdks/nodejs/expressjs" [] "" `shouldReturn` 502

    it "monitors: CRUD, persisted active/scope/compiled SQL, notification fields, bulk results and 404" \tr -> do
      let runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
          stored mid = runQueryEffect tr (Monitors.queryMonitorById mid) >>= maybe (fail "monitor not stored") pure
          input t q = (def :: ApiT.MonitorInput){ApiT.title = t, ApiT.query = q, ApiT.alertThreshold = 5, ApiT.checkIntervalMins = 5, ApiT.timeWindowMins = 15}
      created <- runB $ ApiH.apiMonitorCreate keyActor testPid (input "t1" "status_code == 200 | summarize count()" :: ApiT.MonitorInput){ApiT.unit = Just " s ", ApiT.environment = Just "production", ApiT.service = Just "checkout"}
      (created.alertConfig.title, created.logQuery, created.environment, created.service) `shouldBe` ("t1", "status_code == 200 | summarize count()", Just "production", Just "checkout")
      -- Scope lives outside the customer's KQL, in the compiled SQL alert evaluation runs.
      (.logQueryAsSql) <$> stored created.id >>= (`shouldContainAll` ["resource___deployment___environment___name = 'production'", "resource___service___name = 'checkout'", "200"])
      runQueryEffect tr (Monitors.queryMonitorsAll testPid) >>= \all' -> do
        AE.eitherDecode @[Monitors.QueryMonitor] (AE.encode all') `shouldSatisfy` isRight
        map (.id) all' `shouldBe` [created.id]
      got <- runB $ ApiH.apiMonitorGet testPid created.id
      (got.id, got.alertConfig.unit) `shouldBe` (created.id, Just "s")
      (.alertConfig.title) <$> runB (ApiH.apiMonitorPatch keyActor testPid created.id (def :: ApiT.MonitorPatch){ApiT.title = Just "t2"}) `shouldReturn` "t2"
      (.alertConfig.unit) <$> runB (ApiH.apiMonitorGet testPid created.id) `shouldReturn` Just "s"
      void $ runB $ ApiH.apiMonitorPatch keyActor testPid created.id (def :: ApiT.MonitorPatch){ApiT.unit = Just "ms"}
      exported <- runB $ ApiH.apiMonitorYaml testPid created.id
      (exported.condition.unit, exported.environment, exported.service) `shouldBe` (Just "ms", Just "production", Just "checkout")
      apiKey <- createTestAPIKey tr testPid "nested-monitor-config"
      Just document <- pure $ AE.toJSON exported ^? _Object
      Just flat <- pure $ AE.toJSON (input "t2" "count(*)") ^? _Object
      let applyDocument obj = request (topAppWithHTTP (runHTTPGolden "./test/golden/") tr) H.methodPost "/api/v1/monitors/apply" [demo, json, bearer apiKey] (AE.encode $ AE.Object obj)
          invalidDocuments =
            [ AEKM.union document flat
            , AEKM.delete "evaluation" document
            , AEKM.insert "condition" (AE.object ["query" AE..= ("count(*)" :: Text), "alert_threshold" AE..= ("bad" :: Text), "trigger_less_than" AE..= False]) document
            , AEKM.insert "notify" (AE.object ["email_al" AE..= True]) document
            ]
      for_ invalidDocuments \invalid -> status <$> applyDocument invalid `shouldReturn` 400
      status <$> applyDocument document `shouldReturn` 200
      -- PATCH used to keep the OLD compiled SQL, so the monitor kept alerting on its previous query.
      void $ runB $ ApiH.apiMonitorPatch keyActor testPid created.id (def :: ApiT.MonitorPatch){ApiT.query = Just "status_code == 500"}
      recompiled <- stored created.id
      recompiled.logQuery `shouldBe` "status_code == 500"
      recompiled.logQueryAsSql `shouldSatisfy` T.isInfixOf "500"
      -- A query that doesn't compile is refused rather than stored beside the previous SQL.
      (runB (ApiH.apiMonitorPatch keyActor testPid created.id (def :: ApiT.MonitorPatch){ApiT.query = Just "status_code == (("}) >>= evaluateWHNF_) `shouldThrow` anyException
      (.logQuery) <$> stored created.id `shouldReturn` "status_code == 500"
      notify <- runB $ ApiH.apiMonitorPatch keyActor testPid created.id (def :: ApiT.MonitorPatch){ApiT.emails = Just ["a@b.com"], ApiT.emailAll = Just True, ApiT.slackChannels = Just ["#alerts"], ApiT.severity = Just "critical"}
      (length notify.alertConfig.emails, notify.alertConfig.emailAll, toList notify.alertConfig.slackChannels, notify.alertConfig.severity) `shouldBe` (1, True, ["#alerts"], "critical")
      (.mutedUntil) <$> runB (ApiH.apiMonitorMute keyActor testPid created.id (Just 60)) >>= (`shouldSatisfy` isJust)
      (.mutedUntil) <$> runB (ApiH.apiMonitorUnmute keyActor testPid created.id) `shouldReturn` Nothing
      -- deactivated_at was DB-inert on upsert: assert against a re-read, never the handler's return.
      void $ runB $ ApiH.apiMonitorUpdate keyActor testPid created.id (input "toggle" "summarize count()" :: ApiT.MonitorInput){ApiT.active = Just False}
      paused <- stored created.id
      paused.deactivatedAt `shouldSatisfy` isJust
      -- An edit that omits `active` keeps the monitor paused, and keeps when it paused.
      void $ runB $ ApiH.apiMonitorUpdate keyActor testPid created.id (input "toggle" "summarize count()")
      (.deactivatedAt) <$> stored created.id `shouldReturn` paused.deactivatedAt
      void $ runB $ ApiH.apiMonitorUpdate keyActor testPid created.id (input "toggle" "summarize count()" :: ApiT.MonitorInput){ApiT.active = Just True}
      (.deactivatedAt) <$> stored created.id `shouldReturn` Nothing
      inactive <- runB $ ApiH.apiMonitorCreate keyActor testPid (input "inactive-on-create" "summarize count()" :: ApiT.MonitorInput){ApiT.active = Just False}
      inactive.deactivatedAt `shouldSatisfy` isJust
      (.deactivatedAt) <$> stored inactive.id >>= (`shouldSatisfy` isJust)
      spare <- runB $ ApiH.apiMonitorCreate keyActor testPid (input "bulk-b" "summarize count()")
      deleted <- runB $ ApiH.apiMonitorBulk keyActor testPid ApiT.BulkAction{ApiT.action = "delete", ApiT.ids = [inactive.id.unwrap, spare.id.unwrap], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}
      (length deleted.succeeded, deleted.failed) `shouldBe` (2, [])
      bogus <- replicateM 2 UUIDV4.nextRandom
      missing <- runB $ ApiH.apiMonitorBulk keyActor testPid ApiT.BulkAction{ApiT.action = "delete", ApiT.ids = bogus, ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}
      -- SDK wire shape: each failure is {id, error}, not a tuple.
      missing.succeeded `shouldBe` []
      map (\f -> (f.id, f.error)) missing.failed `shouldMatchList` map (,"not applied") bogus
      runB (ApiH.apiMonitorBulk keyActor testPid ApiT.BulkAction{ApiT.action = "nuke", ApiT.ids = [], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}) `shouldThrow` anyException
      runB (ApiH.apiMonitorGet testPid (Monitors.QueryMonitorId UUID.nil)) `shouldThrow` anyException
      NoContent <- runB $ ApiH.apiMonitorDelete keyActor testPid created.id
      dbQuery @_ @(Text, Maybe Text) tr [sql|SELECT event, target_title FROM projects.audit_log WHERE project_id = ? AND event = 'monitor_deleted' ORDER BY id|] (Only testPid)
        `shouldReturn` [("monitor_deleted", Nothing), ("monitor_deleted", Just "toggle")]

    -- monitors_queryMonitorLoop_unboundedCountIntervalWindow: one project's monitors (any count, due
    -- every tick, any window) held up every other project's evaluation in the one fleet-wide loop.
    it "monitors_planLimits_andFairEvaluation" \tr -> do
      free <- createTestProject tr "monitors-free"
      dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Free' WHERE id = ?|] (Only free)
      let runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
          input i w = (def :: ApiT.MonitorInput){ApiT.title = "m", ApiT.query = "summarize count()", ApiT.alertThreshold = 5, ApiT.checkIntervalMins = i, ApiT.timeWindowMins = w}
          count pid = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM monitors.query_monitors WHERE project_id = ?|] (Only pid)
          clone pid n mid = dbExec tr [sql|INSERT INTO monitors.query_monitors SELECT (jsonb_populate_record(NULL::monitors.query_monitors, to_jsonb(m) || jsonb_build_object('id', gen_random_uuid(), 'project_id', ?::uuid))).* FROM monitors.query_monitors m, generate_series(1, ?) WHERE m.id = ?|] (pid, n :: Int, mid)
      for_ @[] [input 0 15, input 1 15, input 60 50000] \i -> runB (ApiH.apiMonitorCreate keyActor free i) `shouldThrow` anyException
      count free `shouldReturn` 0
      hourly <- runB $ ApiH.apiMonitorCreate keyActor free (input 60 15)
      clone free (Projects.planLimits "Free").queryMonitors hourly.id
      runB (ApiH.apiMonitorCreate keyActor free (input 60 15)) `shouldThrow` anyException
      -- Past the cap, existing monitors still save.
      void $ runB $ ApiH.apiMonitorUpdate keyActor free hourly.id (input 120 15)
      -- monitorLimits_holdOnEveryWritePath: the widget alert form and a widget copy saved past the plan.
      let widgetAlert schedule = fmap (bimap refusalMessage (const ())) $ call tr $ DashPage.widgetAlertUpsertH free "w" Nothing $ fromRightShow $ Form.urlDecodeAsForm $ "widgetId=w&query=summarize%20count()&alertThreshold=1&direction=above" <> schedule
      kept <- count free
      widgetAlert "&frequency=60m&timeWindow=15m" `shouldReturn` Left "This plan allows 20 monitors per project"
      board <- runB $ ApiH.apiDashboardApply keyActor free ApiT.DashboardYAMLDoc{ApiT.filePath = "limits.yaml", ApiT.title = Just "Limits", ApiT.tags = Nothing, ApiT.teams = Nothing, ApiT.schema = def{Dashboards.widgets = [def{Widget.id = Just "w1", Widget.wType = Widget.WTTimeseries, Widget.title = Just "Calls", Widget.query = Just "summarize count()"}]}}
      dbExec tr [sql|UPDATE monitors.query_monitors SET widget_id = 'w1', dashboard_id = ? WHERE id = ?|] (board.summary.id, hourly.id)
      let copyWidget = bimap refusalMessage (const ()) <$> call tr (DashPage.dashboardDuplicateWidgetPostH free board.summary.id "w1" Nothing)
      copyWidget `shouldReturn` Left "The alert on this widget can't be copied. This plan allows 20 monitors per project"
      count free `shouldReturn` kept
      dbExec tr [sql|DELETE FROM monitors.query_monitors WHERE project_id = ? AND id <> ?|] (free, hourly.id)
      copyWidget `shouldReturn` Right ()
      widgetAlert "&frequency=5m&timeWindow=15m" `shouldReturn` Left "This plan checks a monitor at most every 60 minutes"
      widgetAlert "&frequency=60m&timeWindow=50000m" `shouldReturn` Left "A monitor's time window is at most 43200 minutes"
      widgetAlert "&frequency=60m&timeWindow=15m" `shouldReturn` Right ()
      -- A schedule saved before the limit still takes other edits, but not another one past it.
      dbExec tr [sql|UPDATE monitors.query_monitors SET time_window_mins = 50000 WHERE id = ?|] (Only hourly.id)
      void $ runB $ ApiH.apiMonitorUpdate keyActor free hourly.id (input 60 50000)
      runB (ApiH.apiMonitorUpdate keyActor free hourly.id (input 60 50001)) `shouldThrow` anyException
      runB (ApiH.apiMonitorUpdate keyActor free hourly.id (input 5 50000)) `shouldThrow` anyException
      -- 40 due monitors in one project don't push another project's one due monitor behind them.
      busy <- createTestProject tr "monitors-busy"
      quiet <- createTestProject tr "monitors-quiet"
      noisy <- runB $ ApiH.apiMonitorCreate keyActor busy (input 1 15)
      clone busy 40 noisy.id
      lone <- runB $ ApiH.apiMonitorCreate keyActor quiet (input 1 15)
      now <- getTestTime tr.trTestClock
      -- A row written below its plan's minimum (before the limit, or by another writer) waits it out.
      dbExec tr [sql|UPDATE monitors.query_monitors SET check_interval_mins = 1, last_evaluated = ? WHERE id = ?|] (addUTCTime (-600) now, hourly.id)
      due <- map (.id) <$> runTestBg now tr (Monitors.getActiveQueryMonitors now)
      take 3 due `shouldContain` [lone.id]
      due `shouldNotContain` [hourly.id]

    it "dashboards: create into everyone, star, apply idempotently without taking over repository-owned paths, bulk and single delete" \tr -> do
      let runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
          input t = ApiT.DashboardInput{ApiT.title = t, ApiT.tags = Just ["a"], ApiT.teams = Nothing, ApiT.filePath = Nothing, ApiT.schema = Nothing}
          doc p t = ApiT.DashboardYAMLDoc{ApiT.filePath = p, ApiT.title = Just t, ApiT.tags = Nothing, ApiT.teams = Nothing, ApiT.schema = def}
      created <- runB $ ApiH.apiDashboardCreate keyActor testPid (input "d1")
      everyone <- runB $ PM.getEveryoneTeam testPid
      (created.summary.title, created.summary.teams) `shouldBe` ("d1", V.fromList (map (.id) $ maybeToList everyone))
      V.length created.summary.teams `shouldBe` 1
      (.summary.id) <$> runB (ApiH.apiDashboardGet testPid created.summary.id) `shouldReturn` created.summary.id
      (.summary.starred) <$> runB (ApiH.apiDashboardStar testPid created.summary.id) `shouldReturn` True
      NoContent <- runB $ ApiH.apiDashboardUnstar testPid created.summary.id
      applied <- runB $ ApiH.apiDashboardApply keyActor testPid (doc "dashes/foo.yaml" "foo")
      (.summary.id) <$> runB (ApiH.apiDashboardApply keyActor testPid (doc "dashes/foo.yaml" "foo")) `shouldReturn` applied.summary.id
      Just sync <- runQueryEffect tr $ GitSync.insertGitHubSync (encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey) testPid Git.GitHub Nothing "team" "dashboards" "main" (GitSync.AppInstallation 42) Nothing ""
      remote <- runB $ ApiH.apiDashboardApply keyActor testPid (doc "overview.yaml" "Repository overview")
      void <$> runQueryEffect tr (GitSync.assignDashboardRepository testPid remote.summary.id sync.id) `shouldReturn` Right ()
      localDash <- runB $ ApiH.apiDashboardApply keyActor testPid (doc "overview.yaml" "Local overview")
      localDash.summary.id `shouldNotBe` remote.summary.id
      fmap (.title) <$> runQueryEffect tr (Dashboards.getDashboardByProjectId testPid remote.summary.id) `shouldReturn` Just "Repository overview"
      bulk <- runB $ ApiH.apiDashboardBulk keyActor testPid ApiT.BulkAction{ApiT.action = "delete", ApiT.ids = [applied.summary.id.unwrap, localDash.summary.id.unwrap], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}
      length bulk.succeeded `shouldBe` 2
      NoContent <- runB $ ApiH.apiDashboardDelete keyActor testPid created.summary.id
      dbQuery @_ @(Text, Maybe Text) tr [sql|SELECT event, target_title FROM projects.audit_log WHERE project_id = ? AND event = 'dashboard_deleted' ORDER BY id|] (Only testPid)
        `shouldReturn` [("dashboard_deleted", Nothing), ("dashboard_deleted", Just "d1")]

    -- apiWrites_missingFromTheActivityLog: a monitor muted or saved, a dashboard created or renamed and a share
    -- link made through /api/v1 or MCP left no entry, and neither did a bulk change made in the browser.
    it "monitor, dashboard and share link writes appear in the activity log, from the API and from bulk actions" \tr -> do
      pid <- createTestProject tr "api-activity"
      apiKey <- createTestAPIKey tr pid "api-activity"
      ingestTrace tr apiKey "shared-event" frozenTime
      [(eventId, eventTime)] <- first (fromMaybe UUID.nil . UUID.fromText) <<$>> telemetryDbQuery @_ @(Text, UTCTime) tr [sql|SELECT id::text, timestamp FROM otel_logs_and_spans WHERE project_id = ? AND name = 'shared-event' LIMIT 1|] (Only pid)
      let api = apiV1Server (Authenticated pid)
          runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
          input = (def :: ApiT.MonitorInput){ApiT.title = "m1", ApiT.query = "summarize count()", ApiT.alertThreshold = 5, ApiT.checkIntervalMins = 60, ApiT.timeWindowMins = 15}
          dash t = ApiT.DashboardInput{ApiT.title = t, ApiT.tags = Nothing, ApiT.teams = Nothing, ApiT.filePath = Nothing, ApiT.schema = Nothing}
          doc t = ApiT.DashboardYAMLDoc{ApiT.filePath = "dashes/a.yaml", ApiT.title = Just t, ApiT.tags = Nothing, ApiT.teams = Nothing, ApiT.schema = def}
          entries :: Projects.ProjectId -> Text -> IO [(Text, Text, Text, Text)]
          entries p kind = dbQuery tr [sql|SELECT event, COALESCE(target_id, ''), COALESCE(target_title, ''), COALESCE(metadata::text, '') FROM projects.audit_log WHERE project_id = ? AND actor_kind = ? ORDER BY id|] (p, kind)
      m <- runB $ api.monitorCreate input
      void $ runB $ api.monitorApply input
      void $ runB $ api.monitorPatch m.id (def :: ApiT.MonitorPatch){ApiT.title = Just "m2"}
      void $ runB $ api.monitorMute m.id (Just 60)
      void $ runB $ api.monitorUnmute m.id
      void $ runB $ api.monitorResolve m.id
      void $ runB $ api.monitorToggleActive m.id
      void $ runB $ api.monitorToggleActive m.id
      d <- runB $ api.dashboardCreate (dash "d1")
      -- Saving under the same title is not a rename.
      for_ @[] ["d1", "d2"] $ void . runB . api.dashboardUpdate d.summary.id . dash
      copy <- runB $ api.dashboardDuplicate d.summary.id
      applied <- runB $ api.dashboardApply (doc "a1")
      void $ runB $ api.dashboardApply (doc "a2")
      link <- runB $ api.shareLinkCreate ApiH.ShareLinkCreate{ApiH.eventId = eventId, ApiH.eventCreatedAt = eventTime, ApiH.eventType = Nothing}
      -- A refused write leaves nothing.
      runB (api.monitorCreate (input :: ApiT.MonitorInput){ApiT.timeWindowMins = 0}) `shouldThrow` anyException
      let mid = m.id.toText
          did = d.summary.id.toText
      entries pid "api"
        `shouldReturn` [ ("monitor_saved", mid, "m1", "{\"created\": true}")
                       , ("monitor_saved", mid, "m1", "{\"created\": false}")
                       , ("monitor_saved", mid, "m2", "{\"created\": false}")
                       , ("monitor_muted", mid, "m2", "{\"duration_mins\": 60}")
                       , ("monitor_unmuted", mid, "m2", "")
                       , ("monitor_resolved", mid, "m2", "")
                       , ("monitor_deactivated", mid, "m2", "")
                       , ("monitor_reactivated", mid, "m2", "")
                       , ("dashboard_created", did, "d1", "")
                       , ("dashboard_renamed", did, "d2", "{\"from\": \"d1\"}")
                       , ("dashboard_created", copy.summary.id.toText, "d2 (Copy)", "")
                       , ("dashboard_created", applied.summary.id.toText, "a1", "")
                       , ("dashboard_renamed", applied.summary.id.toText, "a2", "{\"from\": \"a1\"}")
                       , ("share_link_created", UUID.toText link.id, UUID.toText eventId, "")
                       ]
      browserMonitor <- runB $ (apiV1Server (Authenticated testPid)).monitorCreate input
      browserDash <- runB $ (apiV1Server (Authenticated testPid)).dashboardCreate (dash "browser")
      void $ testServant tr $ MonitorsPage.alertSingleToggleActiveH testPid browserMonitor.id
      void $ testServant tr $ MonitorsPage.alertBulkActionH testPid Monitors.BADelete $ TBulkActionForm [browserMonitor.id.unwrap]
      void $ testServant tr $ DashPage.dashboardBulkActionPostH testPid DashPage.BADelete $ DashPage.DashboardBulkActionForm [browserDash.summary.id] []
      let ids i = "{\"ids\": [\"" <> i <> "\"]}"
      entries testPid "user"
        `shouldReturn` [ ("monitor_deactivated", browserMonitor.id.toText, "m1", "")
                       , ("monitor_deleted", "", "", ids (browserMonitor.id.toText))
                       , ("dashboard_deleted", "", "", ids browserDash.summary.id.toText)
                       ]

    it "teams, members, API keys, project and /me round-trip" \tr -> do
      let runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
      created <- runB $ ApiH.apiTeamCreate testPid $ ApiT.TeamInput "ops" "ops-team" (Just "Ops oncall") Nothing (Just ["ops@example.com"]) Nothing Nothing Nothing Nothing
      (created.summary.name, created.summary.handle, created.summary.isEveryone) `shouldBe` ("ops", "ops-team", False)
      (.summary.id) <$> runB (ApiH.apiTeamGet testPid created.summary.id) `shouldReturn` created.summary.id
      (.summary.name) <$> runB (ApiH.apiTeamPatch testPid created.summary.id (ApiT.TeamPatch (Just "ops-v2") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)) `shouldReturn` "ops-v2"
      (runB (ApiH.apiTeamCreate testPid (team "everyone" "everyone")) >>= evaluateWHNF_) `shouldThrow` anyException
      -- Twilio only delivers to E.164: a local-format number is refused, a formatted one stored normalised.
      (runB (ApiH.apiTeamCreate testPid (ApiT.TeamInput "wa" "wa" Nothing Nothing Nothing Nothing Nothing (Just ["01786322266"]) Nothing)) >>= evaluateWHNF_) `shouldThrow` anyException
      (.phoneNumbers) <$> runB (ApiH.apiTeamPatch testPid created.summary.id (ApiT.TeamPatch Nothing Nothing Nothing Nothing Nothing Nothing Nothing (Just ["+234 816-111-5653"]) Nothing)) `shouldReturn` ["+2348161115653"]
      runB (ApiH.apiTeamsList testPid) >>= (`shouldSatisfy` any (.isEveryone))
      NoContent <- runB $ ApiH.apiTeamDelete testPid created.summary.id
      t1 <- runB $ ApiH.apiTeamCreate testPid (team "t-a" "t-a")
      t2 <- runB $ ApiH.apiTeamCreate testPid (team "t-b" "t-b")
      (length . (.succeeded)) <$> runB (ApiH.apiTeamsBulk testPid ApiT.BulkAction{ApiT.action = "delete", ApiT.ids = [t1.summary.id, t2.summary.id], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}) `shouldReturn` 2

      added <- runB $ ApiH.apiMemberAdd keyActor testPid ApiT.MemberAdd{ApiT.email = Just "member@example.com", ApiT.userId = Nothing, ApiT.permission = Just PM.PView}
      (added.email, added.permission) `shouldBe` ("member@example.com", PM.PView)
      (.permission) <$> runB (ApiH.apiMemberPatch keyActor testPid added.userId (ApiT.MemberPatch PM.PAdmin)) `shouldReturn` PM.PAdmin
      NoContent <- runB $ ApiH.apiMemberRemove keyActor testPid added.userId
      (runB (ApiH.apiMemberAdd keyActor testPid ApiT.MemberAdd{ApiT.email = Nothing, ApiT.userId = Nothing, ApiT.permission = Nothing}) >>= evaluateWHNF_) `shouldThrow` anyException

      key' <- runB $ ApiH.apiKeyCreate keyActor testPid ApiT.ApiKeyCreate{ApiT.title = "k1", ApiT.scope = Nothing}
      (key'.summary.title, T.null key'.key) `shouldBe` ("k1", False)
      runB (ApiH.apiKeysList testPid) >>= (`shouldSatisfy` elem key'.summary.id . fmap (.id))
      (.id) <$> runB (ApiH.apiKeyGet testPid key'.summary.id) `shouldReturn` key'.summary.id
      (.active) <$> runB (ApiH.apiKeyDeactivate keyActor testPid key'.summary.id) `shouldReturn` False
      -- apiKeyActivate_deactivatedKey_isNotFound: activation looked the key up among ACTIVE keys only, so it
      -- 404'd on every key it could reactivate (2026-12-12, a revoked self-telemetry key had to be restored in SQL).
      (.active) <$> runB (ApiH.apiKeyActivate keyActor testPid key'.summary.id) `shouldReturn` True

      me <- runB $ ApiH.apiMe testPid
      (me.projectId, me.project.id) `shouldBe` (testPid, testPid)
      let emptyPatch = Projects.ProjectPatch Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (.summary.title) <$> runB (ApiH.apiProjectPatch keyActor testPid emptyPatch{Projects.title = Just "Plan B Patched"}) `shouldReturn` "Plan B Patched"
      (.summary.title) <$> runB (ApiH.apiProjectGet testPid) `shouldReturn` "Plan B Patched"
      -- apiv1Writes_skipAuditLog: /api/v1 and MCP writes to members, keys, the project, monitors and dashboards
      -- left no audit entry, so a leaked key or an unexpected admin showed nothing on the audit page.
      map (\e -> (e.event, e.actorKind, e.actor))
        <$> runQueryEffect tr (Projects.projectActivity testPid [] (Just Projects.ASAudit) Nothing Nothing 100)
        `shouldReturn` map (,Projects.AKApi,Just "API key (full)") ["project_updated", "api_key_activated", "api_key_revoked", "api_key_created", "member_removed", "member_permission_changed", "member_added"]

    it "tenant scoping: another project's resources are 404 by id and absent from listings" \tr -> do
      let runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
          denied :: IO () -> IO ()
          denied = (`shouldThrow` anyException)
      otherPid <- createTestProject tr "Other API project"
      monitor <- runB $ ApiH.apiMonitorCreate keyActor otherPid (def :: ApiT.MonitorInput){ApiT.title = "foreign", ApiT.query = "summarize count()", ApiT.alertThreshold = 1, ApiT.checkIntervalMins = 5, ApiT.timeWindowMins = 15}
      dash <- runB $ ApiH.apiDashboardCreate keyActor otherPid ApiT.DashboardInput{ApiT.title = "foreign", ApiT.tags = Nothing, ApiT.teams = Nothing, ApiT.filePath = Nothing, ApiT.schema = Nothing}
      foreignTeam <- runB $ ApiH.apiTeamCreate otherPid (team "foreign" "foreign")
      foreignKey <- runB $ ApiH.apiKeyCreate (ApiH.apiAuditActor ApiT.ApiKeyPrincipal (APIKey otherPid ScopeFull)) otherPid ApiT.ApiKeyCreate{ApiT.title = "foreign", ApiT.scope = Nothing}
      [ownId, foreignId] <- replicateM 2 (UUIDId <$> UUIDV4.nextRandom)
      sourceId <- UUIDV4.nextRandom
      runB
        $ Hasql.interpExecute_
          [HI.sql|INSERT INTO apis.incident_episodes (id, project_id, source_kind, source_id, phase, started_at, last_event_at)
            VALUES (#{ownId}, #{testPid}, 'issue', #{sourceId}, 'active', #{frozenTime}, #{frozenTime}),
                   (#{foreignId}, #{otherPid}, 'issue', #{sourceId}, 'active', #{frozenTime}, #{frozenTime})|]
      map (.id) <$> runB (ApiH.apiIncidentsList testPid Nothing Nothing) `shouldReturn` [ownId]
      (.id) <$> runB (ApiH.apiIncidentGet testPid ownId) `shouldReturn` ownId
      sequence_
        [ denied $ void $ runB (ApiH.apiIncidentGet testPid foreignId)
        , denied $ void $ runB (ApiH.apiMonitorGet testPid monitor.id)
        , denied $ void $ runB (ApiH.apiDashboardGet testPid dash.summary.id)
        , denied $ void $ runB (ApiH.apiTeamGet testPid foreignTeam.summary.id)
        , denied $ void $ runB (ApiH.apiKeyGet testPid foreignKey.summary.id)
        ]

    it "events, metrics and listings: envelopes, malformed KQL, opt-in attributes and with_children descendants" \tr -> do
      let runB :: ATBaseCtx a -> IO a
          runB = toBaseServantResponse tr
      events <- AE.toJSON <$> runB (Log.queryEvents testPid (Just "") (Just "1h") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
      [k | (k, present) <- [("logsData", isJust (events ^? key "logsData" . _Array)), ("cols", isJust (events ^? key "cols" . _Array)), ("colIdxMap", isJust (events ^? key "colIdxMap" . _Object)), ("count", isJust (events ^? key "count" . _Number)), ("traces", isJust (events ^? key "traces" . _Array)), ("hasMore", isJust (events ^? key "hasMore"))], not present] `shouldBe` ([] :: [Text])
      (runB (Log.queryEvents testPid (Just "|| invalid {{") (Just "1h") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing) >>= evaluateWHNF_) `shouldThrow` anyException
      metrics <- runB $ Charts.queryMetrics Nothing (Just Charts.DTMetric) (Just testPid) (Just "summarize count(*) by bin_auto(timestamp)") Nothing (Just "1h") Nothing Nothing (Just "spans") Nothing []
      metrics.rowsCount `shouldSatisfy` (>= 0)
      AE.eitherDecode @MetricsData (AE.encode metrics) `shouldSatisfy` isRight
      let body = (def :: ApiT.EventsQuery){ApiT.query = Just "", ApiT.since = Just "1h"}
      bodyJson <- AE.toJSON <$> runB (ApiH.apiEventsQuery Log.queryEvents testPid body)
      (isJust (bodyJson ^? key "logsData" . _Array), isJust (bodyJson ^? key "count" . _Number)) `shouldBe` (True, True)
      (.cols) <$> runB (ApiH.apiEventsQuery Log.queryEvents testPid (body :: ApiT.EventsQuery){ApiT.includeAttributes = Just True}) >>= (`shouldContain` ["attributes"])

      -- Search used to return every span in a matching trace; now exact match, and
      -- with_children adds only the descendants of each match (C under B under A, not D under E).
      apiKey <- createTestAPIKey tr testPid "with-children-key"
      trId <- show <$> UUIDV4.nextRandom
      [spanA, spanB, spanC, spanE, spanD] <- replicateM 5 (show <$> UUIDV4.nextRandom)
      marker <- ("wc-" <>) . UUID.toText <$> UUIDV4.nextRandom
      let ingest sid pidM name extras = void $ OtlpServer.traceServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider $ Proto (mkSpanRequest trId sid pidM name [] Nothing extras (mkResource apiKey []) (addUTCTime (-30) frozenTime))
      ingest spanA Nothing "tree.root" [mkAttr "wc.marker" marker]
      ingest spanB (Just spanA) "tree.child" []
      ingest spanC (Just spanB) "tree.grandchild" []
      ingest spanE Nothing "tree.unrelated.root" []
      ingest spanD (Just spanE) "tree.unrelated.child" []
      let tree = (body :: ApiT.EventsQuery){ApiT.query = Just $ "attributes.wc.marker == \"" <> marker <> "\""}
      V.length . (.logsData) <$> runB (ApiH.apiEventsQuery Log.queryEvents testPid tree) `shouldReturn` 1
      V.length . (.logsData) <$> runB (ApiH.apiEventsQuery Log.queryEvents testPid (tree :: ApiT.EventsQuery){ApiT.withChildren = Just True}) `shouldReturn` 3
      -- body holds JSON, so `body == "x"` compared it with the bare text: no match on TimeFusion
      -- (a full-window scan that timed out in prod) and an invalid-json error on Postgres.
      ingestLog tr apiKey marker (addUTCTime (-30) frozenTime)
      let bodyIs q = V.length . (.logsData) <$> runB (ApiH.apiEventsQuery Log.queryEvents testPid (body :: ApiT.EventsQuery){ApiT.query = Just q})
      (,) <$> bodyIs ("body == \"" <> marker <> "\"") <*> bodyIs ("body in (\"" <> marker <> "\", \"other\")") `shouldReturn` (1, 1)
      -- A query the store refused answered "! AnnotatedException !", the first line of the
      -- annotated exception's display, so API and MCP callers never learned why.
      runB (ApiH.apiEventsQuery Log.queryEvents testPid (body :: ApiT.EventsQuery){ApiT.query = Just "duration > \"abc\""}) `shouldThrow` \(e :: IOError) ->
        let shown = show @Text e in not ("AnnotatedException" `T.isInfixOf` shown) && "abc" `T.isInfixOf` shown

      issues <- runB $ ApiH.apiIssuesList testPid Nothing Nothing Nothing Nothing Nothing
      (issues.perPage > 0, issues.totalCount >= 0) `shouldBe` (True, True)
      (.succeeded) <$> runB (ApiH.apiIssuesBulk ApiT.ApiKeyPrincipal testPid ApiT.BulkAction{ApiT.action = "acknowledge", ApiT.ids = [], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}) `shouldReturn` []
      (.perPage) <$> runB (ApiH.apiLogPatternsList testPid Nothing Nothing) >>= (`shouldSatisfy` (> 0))
      (.succeeded) <$> runB (ApiH.apiLogPatternsBulk ApiT.ApiKeyPrincipal testPid ApiT.BulkAction{ApiT.action = "acknowledge", ApiT.ids = [], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}) `shouldReturn` []
      runQueryEffect tr $ Endpoints.bulkInsertEndpoints $ fromList [(def :: Endpoints.Endpoint){Endpoints.projectId = testPid, Endpoints.urlPath = "/api-v1-probe", Endpoints.urlParams = AE.object [], Endpoints.method = "GET", Endpoints.host = "probe.test", Endpoints.hash = "api-v1-probe", Endpoints.serviceName = Just "probe"}]
      endpoints <- runB $ ApiH.apiEndpointsList testPid (Just "api-v1-probe") Nothing Nothing Nothing
      map (\e -> (e.urlPath, e.host, e.serviceName)) endpoints.items `shouldBe` [("/api-v1-probe", "probe.test", Just "probe")]
      ep <- maybe (fail "probe endpoint not listed") pure (viaNonEmpty head endpoints.items)
      (.summary.hash) <$> runB (ApiH.apiEndpointGet testPid ep.id) `shouldReturn` "api-v1-probe"

    it "provider metrics return both counts over REST and MCP" \tr -> do
      pid <- createTestProject tr "Provider metrics fixture"
      apiKey <- createTestAPIKey tr pid "provider-metrics"
      let query = "kind == \"client\" and attributes.server.address in (\"provider.example\")" :: Text
          summarize = " | summarize calls=count(), errors=countif(status_code==\"ERROR\") by bin_auto(timestamp)"
          binned = query <> summarize
          scalar = query <> " | summarize count()"
          params = [("from", "2024-12-31T23:58:00Z"), ("to", "2025-01-01T00:00:00Z")] :: [(Text, Text)]
          rest q extra = do
            response <- getPath tr ("/api/v1/metrics" <> H.renderQuery True [(encodeUtf8 k, Just $ encodeUtf8 v) | (k, v) <- ("query", q) : extra <> params]) [bearer apiKey]
            status response `shouldBe` 200
            either fail pure $ AE.eitherDecode @MetricsData (WT.simpleBody response)
          chart :: Text -> MetricsData -> (Text, Maybe Text, [Text], [[Maybe Double]])
          chart label md = (label, md.error, V.toList md.headers, V.toList $ V.map (V.toList . V.drop 1) md.dataset)
          check label md =
            chart label md `shouldBe` (label, Nothing, ["timestamp", "calls", "errors"], [[Just 2, Just 1], [Just 1, Just 0]])
          host = "provider.example" :: Text
          client = PT.Span'SPAN_KIND_CLIENT
          server = PT.Span'SPAN_KIND_SERVER
          ok = PT.Status'STATUS_CODE_OK
          err = PT.Status'STATUS_CODE_ERROR
      for_ @[] [(90, host, client, ok), (90, host, client, err), (30, host, client, ok), (30, "other.example", client, err), (30, host, server, err)] \(before, provider, kind, code) -> do
        traceIdText <- UUID.toText <$> UUIDV4.nextRandom
        spanIdText <- UUID.toText <$> UUIDV4.nextRandom
        ingestSpanReq tr $ withSpanKind kind $ withSpanStatus code $ mkSpanRequest traceIdText spanIdText Nothing "provider request" [] Nothing [mkAttr "server.address" provider] (mkResource apiKey []) (addUTCTime (negate before) frozenTime)
      check "REST binned" =<< rest binned []
      check "REST float and integer" =<< rest (query <> " | summarize calls=count(), errors=toint(countif(status_code==\"ERROR\")) by bin_auto(timestamp)") []
      grouped <- rest ("kind == \"client\" and attributes.server.address in (\"provider.example\", \"other.example\")" <> summarize <> ", attributes.server.address") []
      chart "REST grouped" grouped
        `shouldBe` ("REST grouped", Nothing, ["timestamp", "other.example / calls", "other.example / errors", "provider.example / calls", "provider.example / errors"], [[Nothing, Nothing, Just 2, Just 1], [Just 1, Just 1, Just 1, Just 0]])
      absentGroup <- rest (binned <> ", attributes.server.port | take 1") []
      chart "REST missing group and take" absentGroup
        `shouldBe` ("REST missing group and take", Nothing, ["timestamp", "null / calls", "null / errors"], [[Just 1, Just 0]])
      derived <- rest (binned <> " | extend ok=calls - errors, error_pct=100.0 * errors / calls") []
      chart "REST derived measures" derived `shouldBe` ("REST derived measures", Nothing, ["timestamp", "error_pct", "ok"], [[Just 50, Just 1], [Just 0, Just 1]])
      invalid <- rest (query <> " | summarize calls=count(), label=tostring(countif(status_code==\"ERROR\")) by bin_auto(timestamp)") []
      invalid.error `shouldBe` Just "Time-series measures must be numeric. Remove the text measure or use an unbinned table query."
      metric <- rest scalar [("data_type", "json")]
      ("REST scalar JSON" :: Text, metric.error, metric.dataJSON) `shouldBe` ("REST scalar JSON", Nothing, V.singleton $ V.singleton $ AE.Number 3)
      response <- request (topAppWithHTTP (runHTTPGolden "./test/golden/") tr) H.methodPost "/api/v1/mcp" [json, bearer apiKey] $ AE.encode $ toolCall "query_metrics" (("query" AE..= binned) : [AEK.fromText k AE..= v | (k, v) <- params])
      status response `shouldBe` 200
      envelope <- either fail pure $ AE.eitherDecode @AE.Value (WT.simpleBody response)
      envelope ^? key "result" . key "isError" `shouldBe` Just (AE.Bool False)
      case envelope ^? key "result" . key "structuredContent" of
        Just result -> either fail (check "MCP binned") $ AET.parseEither AE.parseJSON result
        Nothing -> expectationFailure "MCP did not return a structured metrics result"

    it "MCP transport: both protocol eras, header validation, statuses, tool metadata, discovery documents" \tr -> do
      apiKey <- createTestAPIKey tr testPid "mcp-transport"
      let app = topAppWithHTTP (runHTTPGolden "./test/golden/") tr
          host = tr.trATCtx.config.hostUrl
          send hs body = request app H.methodPost "/api/v1/mcp" (json : bearer apiKey : hs) body <&> \r -> (status r, WT.simpleBody r, fromMaybe AE.Null $ AE.decode @AE.Value (WT.simpleBody r))
          req m ps = AE.encode $ AE.object ["jsonrpc" AE..= ("2.0" :: Text), "id" AE..= (7 :: Int), "method" AE..= (m :: Text), "params" AE..= AE.object ps]
          metaAt ver = "_meta" AE..= AE.object ["io.modelcontextprotocol/protocolVersion" AE..= (ver :: Text), "io.modelcontextprotocol/clientCapabilities" AE..= AE.object []]
          meta = metaAt "2026-07-28"
          v = ("MCP-Protocol-Version", "2026-07-28")
          mh m = ("Mcp-Method", m)
          cases :: [(String, H.RequestHeaders, LByteString, Int, Maybe Integer)]
          cases =
            [ ("modern discover", [v, mh "server/discover"], req "server/discover" [meta], 200, Nothing)
            , ("legacy initialize", [], req "initialize" ["protocolVersion" AE..= ("2025-06-18" :: Text)], 200, Nothing)
            , ("legacy ping", [], req "ping" [], 200, Nothing)
            , ("malformed JSON", [v, mh "server/discover"], "{\"jsonrpc\":", 400, Just (-32700))
            , ("not JSON-RPC", [], "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":24}", 400, Just (-32600))
            , ("foreign Origin", [("Origin", "https://evil.test")], req "tools/list" [], 403, Just (-32600))
            , ("local Origin", [("Origin", "http://localhost:6274")], req "tools/list" [], 200, Nothing)
            , ("no Mcp-Method", [v], req "tools/list" [meta], 400, Just (-32020))
            , ("Mcp-Method mismatch", [v, mh "prompts/list"], req "tools/list" [meta], 400, Just (-32020))
            , ("version header mismatch", [("MCP-Protocol-Version", "2025-11-25"), mh "server/discover"], req "server/discover" [meta], 400, Just (-32020))
            , ("Mcp-Name mismatch", [v, mh "tools/call", ("Mcp-Name", "get_project")], req "tools/call" [meta, "name" AE..= ("get_schema" :: Text)], 400, Just (-32020))
            , ("no clientCapabilities", [v, mh "tools/list"], req "tools/list" ["_meta" AE..= AE.object ["io.modelcontextprotocol/protocolVersion" AE..= ("2026-07-28" :: Text)]], 400, Just (-32602))
            , ("unsupported version", [("MCP-Protocol-Version", "2099-01-01"), mh "tools/list"], req "tools/list" [metaAt "2099-01-01"], 400, Just (-32022))
            , ("modern ping is removed", [v, mh "ping"], req "ping" [meta], 404, Just (-32601))
            , ("invalid cursor", [], req "tools/list" ["cursor" AE..= ("x" :: Text)], 200, Just (-32602))
            ]
      results <- forM cases \(l, hs, body, _, _) -> (l,) <$> send hs body
      [(l, s, r ^? key "error" . key "code" . _Integer) | (l, (s, _, r)) <- results] `shouldBe` [(l, s, c) | (l, _, _, s, c) <- cases]
      let result label = maybe AE.Null (\(_, _, r) -> r) $ List.lookup label results
      result "legacy initialize" ^? key "result" . key "protocolVersion" `shouldBe` Just "2025-06-18"
      result "modern discover" ^.. key "result" . cosmos . key "resultType" `shouldBe` ["complete"]
      result "unsupported version" ^? key "error" . key "data" . key "requested" `shouldBe` Just "2099-01-01"
      (notified, notifiedBody, _) <- send [] "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"
      (notified, notifiedBody) `shouldBe` (202, "")
      -- Every advertised tool is listing-ready: a title, all four behavior hints, and documented inputs.
      (_, _, listed) <- send [v, mh "tools/list"] (req "tools/list" [meta])
      let tools = listed ^.. key "result" . key "tools" . _Array . traverse
          gaps t =
            [k | k <- ["title", "description"], isNothing (t ^? key k . _String)]
              <> [h | h <- ["readOnlyHint", "destructiveHint", "idempotentHint", "openWorldHint"], isNothing (t ^? key "annotations" . key h . _Bool)]
              -- At any depth, body definitions included: reviewers score undocumented nested fields as missing inputs.
              <> [p | schema <- ["inputSchema", "outputSchema"], (p, s) <- concatMap AEKM.toList (t ^.. key schema . cosmos . key "properties" . _Object), isNothing (s ^? key "description" . _String)]
              <> ["outputSchema not an object" | Just root <- [t ^? key "outputSchema"], root ^? key "type" /= Just "object"]
              -- Claude's directory review flags an untyped body and a tool without annotations.title.
              <> ["body has no type" | Just body <- [t ^? key "inputSchema" . key "properties" . key "body"], isNothing (body ^? key "type")]
              <> ["no annotations.title" | isNothing (t ^? key "annotations" . key "title" . _String)]
              <> [AEK.fromText f | f <- t ^.. key "inputSchema" . cosmos . key "format" . _String, f `elem` ["int64", "double", "yyyy-mm-ddThh:MM:ssZ"]]
      filter (not . null . snd) [(t ^. key "name" . _String, gaps t) | t <- tools] `shouldBe` []
      -- Every tool documents its result, and no integer argument advertises the Int64 range in place
      -- of its documented one.
      [t ^. key "name" . _String | t <- tools, isNothing (t ^? key "outputSchema")] `shouldBe` []
      [t ^. key "name" . _String | t <- tools, n <- t ^.. key "inputSchema" . cosmos . (key "minimum" <> key "maximum") . _Number, abs n >= 2147483647] `shouldBe` []
      (length tools > 70, "submit_rrweb_event" `elem` (tools ^.. traverse . key "name" . _String)) `shouldBe` (True, False)
      -- Timestamps keep a format clients understand; a dashboard's widgets are typed, not opaque.
      let tool n = fromMaybe AE.Null $ find (\t -> t ^? key "name" . _String == Just n) tools
      tool "list_audit_events" ^? key "inputSchema" . key "properties" . key "before" . key "format" . _String `shouldBe` Just "date-time"
      -- Composite tools get the same schema treatment as OpenAPI ones.
      tool "find_error_patterns" ^? key "inputSchema" . key "properties" . key "limit" . key "default" . _Integer `shouldBe` Just 20
      tool "get_dashboard_data" ^? key "outputSchema" . cosmos . key "RenderedWidget" . key "properties" . key "rows" . key "description" . _String `shouldSatisfy` maybe False ("epoch seconds" `T.isInfixOf`)
      [name | t <- tools, let name = t ^. key "name" . _String, t ^? key "annotations" . key "destructiveHint" == Just (AE.Bool True), null (T.splitOn "_" name `List.intersect` ["delete", "remove"])]
        `shouldBe` ["apply_dashboard", "apply_monitor", "bulk_dashboards", "bulk_monitors", "bulk_teams", "deactivate_api_key", "patch_dashboard", "patch_member", "patch_monitor", "patch_project", "patch_team", "reorder_dashboard_widgets", "update_dashboard", "update_monitor", "update_team", "upsert_dashboard_widget"]
      -- OpenAI's tool review flags writes that reach outside Monoscope unless openWorldHint says so.
      [t ^. key "name" . _String | t <- tools, t ^? key "annotations" . key "openWorldHint" == Just (AE.Bool True)]
        `shouldBe` ["apply_monitor", "create_monitor", "create_share_link", "patch_monitor", "request_review", "update_monitor"]
      -- Discovery: any GET but a client's event-stream probe gets setup steps (directory crawlers send no
      -- text/html: setupPage_crawlerWithoutAccept_got405); the card and catalog point at the endpoint.
      forM_ @[] [[("Accept", "text/html")], [], [("Accept", "*/*")]] \accept -> do
        setup <- request app H.methodGet "/api/v1/mcp" accept ""
        (status setup, Auth.mcpResource host Nothing `T.isInfixOf` decodeUtf8 (WT.simpleBody setup)) `shouldBe` (200, True)
      status <$> request app H.methodGet "/api/v1/mcp" [("Accept", "text/event-stream"), bearer apiKey] "" `shouldReturn` 405
      card <- AE.decode @AE.Value . WT.simpleBody <$> request app H.methodGet "/api/v1/mcp/server-card" [] ""
      (card ^? _Just . key "name" . _String, card ^? _Just . key "remotes" . nth 0 . key "url" . _String) `shouldBe` (Just "com.monoscopehq/mcp", Just (Auth.mcpResource host Nothing))
      catalog <- AE.decode @AE.Value . WT.simpleBody <$> request app H.methodGet "/.well-known/ai-catalog.json" [] ""
      catalog ^? _Just . key "entries" . nth 0 . key "url" . _String `shouldBe` Just (Auth.mcpResource host Nothing <> "/server-card")

    it "MCP OAuth: discovery, registration, consent, PKCE exchange, audience, refresh rotation, revocation" \tr -> do
      let app = topAppWithHTTP (runHTTPGolden "./test/golden/") tr
          host = tr.trATCtx.config.hostUrl
          issuer = T.dropWhileEnd (== '/') host
          getJson p = AE.decode @AE.Value . WT.simpleBody <$> request app H.methodGet p [] ""
          mcpList hs = status <$> request app H.methodPost "/api/v1/mcp" (json : hs) (AE.encode $ rpc "tools/list" [])
          formPost p fields = request app H.methodPost p [(H.hContentType, "application/x-www-form-urlencoded")] (toLazy $ H.renderSimpleQuery False fields) <&> \r -> (status r, fromMaybe AE.Null $ AE.decode @AE.Value (WT.simpleBody r))
      -- The 401 names the resource metadata, which names this host as the issuer whose metadata promises PKCE and iss.
      unauth <- request app H.methodPost "/api/v1/mcp" [json] (AE.encode $ rpc "tools/list" [])
      List.lookup "WWW-Authenticate" (WT.simpleHeaders unauth) `shouldBe` Just (encodeUtf8 $ "Bearer resource_metadata=\"" <> Auth.mcpResourceMetadata host Nothing <> "\", scope=\"mcp\"")
      prm <- getJson "/.well-known/oauth-protected-resource/api/v1/mcp"
      (prm ^? _Just . key "resource" . _String, prm ^.. _Just . key "authorization_servers" . _Array . traverse . _String) `shouldBe` (Just (Auth.mcpResource host Nothing), [issuer])
      asm <- getJson "/.well-known/oauth-authorization-server"
      (asm ^? _Just . key "issuer" . _String, asm ^.. _Just . key "code_challenge_methods_supported" . _Array . traverse . _String, asm ^? _Just . key "authorization_response_iss_parameter_supported") `shouldBe` (Just issuer, ["S256"], Just (AE.Bool True))
      -- Dynamic registration refuses redirects a browser could be bounced through.
      let register uris = request app H.methodPost "/oauth/register" [json] (AE.encode $ AE.object ["client_name" AE..= ("Claude" :: Text), "redirect_uris" AE..= (uris :: [Text])])
      for_ @[] ["http://evil.test/cb", "HTTP://evil.test/cb", "JavaScript:alert(1)"] \uri -> status <$> register [uri] `shouldReturn` 400
      registered <- register ["https://claude.ai/api/mcp/auth_callback"]
      status registered `shouldBe` 201
      cid <- maybe (fail "no client_id") pure $ AE.decode @AE.Value (WT.simpleBody registered) ^? _Just . key "client_id" . _String
      let callback = "https://claude.ai/api/mcp/auth_callback"
          verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"
          challenge = Just "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
          authReq = authReqOf cid
          authReqOf client redirect pkce = OAuth.AuthorizeRequest (Just "code") (Just client) (Just redirect) (Just "st8") pkce (Just "S256") (Just "mcp") (Just $ Auth.mcpResource host Nothing)
          consentPage redirect = authorizePage $ authReq redirect challenge
          authorizePage req = renderT . getResponse <$> runAuthHandler tr (OAuth.authorizeH req)
          decide pkce d =
            runAuthHandler tr (OAuth.authorizePostH $ Form.toForm (authReq callback pkce) <> Form.toForm ([("project_id", testPid.toText), ("decision", d)] :: [(Text, Text)])) <&> \h -> case lookupResponseHeader @"Location" h of
              Header l -> l
              _ -> ""
          param k url = join $ List.lookup k $ H.parseQueryText $ encodeUtf8 $ T.drop 1 $ T.dropWhile (/= '?') url
      consentPage callback >>= (`shouldContainAll` ["Claude", "https://claude.ai.", "name=\"project_id\"", testPid.toText, "All my projects", "Use self-hosted", "name=\"instance_url\""])
      -- An unregistered redirect is an error page, never a redirect: no open redirect.
      consentPage "https://evil.test/cb" >>= (`shouldContainAll` ["does not match"])
      -- consentDestination_namesTheScheme: an app's own scheme read like a website's host.
      app' <- register ["cursor://anysphere.cursor-mcp/oauth/callback"]
      appCid <- maybe (fail "no client_id") pure $ AE.decode @AE.Value (WT.simpleBody app') ^? _Just . key "client_id" . _String
      authorizePage (authReqOf appCid "cursor://anysphere.cursor-mcp/oauth/callback" challenge) >>= (`shouldContainAll` ["cursor://anysphere.cursor-mcp", "app on this device"])
      -- A redirect stored before its scheme was refused is refused when used.
      dbExec tr [sql|UPDATE users.oauth_clients SET redirect_uris = '{JavaScript:alert(1)}' WHERE client_id = ?::uuid|] (Only appCid)
      authorizePage (authReqOf appCid "JavaScript:alert(1)" challenge) >>= (`shouldContainAll` ["does not match"])
      -- Anyone may register a client, so opening a malformed request stays here; the member may follow the link back.
      malformed <- authorizePage $ authReq callback Nothing
      malformed `shouldContainAll` ["PKCE is required", "href=\"https://claude.ai/api/mcp/auth_callback?error=invalid_request&amp;", "Return to https://claude.ai"]
      denied <- decide challenge "deny"
      map (`param` denied) ["error", "state", "iss"] `shouldBe` [Just "access_denied", Just "st8", Just issuer]
      noPkce <- decide Nothing "allow"
      param "error" noPkce `shouldBe` Just "invalid_request"
      allowed <- decide challenge "allow"
      code <- maybe (fail $ "no code in " <> toString allowed) pure $ param "code" allowed
      (param "iss" allowed, callback `T.isPrefixOf` allowed) `shouldBe` (Just issuer, True)
      let exchange v = formPost "/oauth/token" [("grant_type", "authorization_code"), ("code", encodeUtf8 code), ("redirect_uri", encodeUtf8 callback), ("client_id", encodeUtf8 cid), ("code_verifier", v), ("resource", encodeUtf8 $ Auth.mcpResource host Nothing)]
          mcpConnected = dbOne @_ @Bool tr [sql|SELECT EXISTS (SELECT 1 FROM projects.activation_milestones WHERE project_id = ? AND milestone = 'mcp_connected')|] (Only testPid)
      fst <$> exchange "a-wrong-verifier-a-wrong-verifier-a-wrong-verifier" `shouldReturn` 400
      mcpConnected `shouldReturn` False
      (exchanged, tokens) <- exchange verifier
      exchanged `shouldBe` 200
      mcpConnected `shouldReturn` True
      fst <$> exchange verifier `shouldReturn` 400
      let tokenField k r = fromMaybe "" $ r ^? key k . _String
          access = tokenField "access_token" tokens
          refresh r = formPost "/oauth/token" [("grant_type", "refresh_token"), ("refresh_token", encodeUtf8 r), ("client_id", encodeUtf8 cid)]
      -- The token speaks MCP as the member, and is no credential anywhere else (RFC 8707 audience).
      mcpList [bearer access] `shouldReturn` 200
      -- bearerScheme_caseInsensitive: ChatGPT sends "bearer"; RFC 6750 makes the scheme case-insensitive.
      mcpList [("Authorization", encodeUtf8 $ "bearer " <> access)] `shouldReturn` 200
      status <$> request app H.methodGet "/api/v1/schema" [bearer access] "" `shouldReturn` 401
      -- Refresh rotates both secrets. A client that lost the answer asks again and hears the same one.
      (refreshed, rotated) <- refresh (tokenField "refresh_token" tokens)
      refreshed `shouldBe` 200
      let secretsOf r = (tokenField "access_token" r, tokenField "refresh_token" r)
      second secretsOf <$> refresh (tokenField "refresh_token" tokens) `shouldReturn` (200, secretsOf rotated)
      let rotatedAccess = tokenField "access_token" rotated
      mcpList [bearer rotatedAccess] `shouldReturn` 200
      mcpList [bearer access] `shouldReturn` 401
      -- refreshReuse_keepsGrant: past that minute, or once its successor is spent too, a spent token means two
      -- holders, so the grant ends for both. Anything else presented as a refresh token ends nothing.
      let connect = do
            c <- decide challenge "allow" >>= maybe (fail "no code") pure . param "code"
            snd <$> formPost "/oauth/token" [("grant_type", "authorization_code"), ("code", encodeUtf8 c), ("redirect_uri", encodeUtf8 callback), ("client_id", encodeUtf8 cid), ("code_verifier", verifier)]
          next r = refresh (tokenField "refresh_token" r)
          aged = dbExec tr [sql|UPDATE users.oauth_grants SET rotated_at = rotated_at - interval '2 minutes'|] ()
          ended first' latest = do
            next first' >>= (`shouldBe` 400) . fst
            mcpList [bearer $ tokenField "access_token" latest] `shouldReturn` 401
            fst <$> next latest `shouldReturn` 400
      late <- connect
      (_, lateNext) <- next late
      aged
      ended late lateNext
      older <- connect
      newest <- snd <$> (next older >>= next . snd)
      for_ @[] ["msr_unknown", "msr_" <> T.replicate 64 "0", tokenField "access_token" newest] \stranger -> fst <$> refresh stranger `shouldReturn` 400
      mcpList [bearer $ tokenField "access_token" newest] `shouldReturn` 200
      ended older newest
      mcpList [bearer rotatedAccess] `shouldReturn` 200
      -- Revoking either token ends the grant's session.
      fst <$> formPost "/oauth/revoke" [("token", encodeUtf8 $ tokenField "refresh_token" rotated)] `shouldReturn` 200
      mcpList [bearer rotatedAccess] `shouldReturn` 401

      -- One connection, many projects and accounts: past3 and talstack belong to different logins, and a
      -- connection reached only the project picked at consent.
      let otherEmail = "other-account@example.test" :: Text
      (coUser, stranger) <- (,) <$> UUIDV4.nextRandom <*> UUIDV4.nextRandom
      own <- createTestProject tr "Past-3"
      theirs <- createTestProject tr "Talstack"
      dbExec tr [sql|INSERT INTO users.users (id, first_name, last_name, active, email) VALUES (?, 'O', 'A', true, ?), (?, 'S', 'T', true, 'stranger@example.test')|] (coUser, otherEmail, stranger)
      dbExec tr [sql|UPDATE projects.project_members SET user_id = ?, permission = 'view' WHERE project_id = ?|] (coUser, theirs)
      otherSession <- do
        sid <- Projects.PersistentSessionId <$> UUIDV4.nextRandom
        runQueryEffect tr (Projects.insertSession sid (Projects.UserId coUser) (Projects.SessionData mempty) >> Projects.getPersistentSession sid) >>= maybe (fail "no session") pure
      allCode <-
        runAuthHandler tr (OAuth.authorizePostH $ Form.toForm (authReq callback challenge) <> Form.toForm ([("project_id", "all"), ("decision", "allow")] :: [(Text, Text)])) >>= \h -> case lookupResponseHeader @"Location" h of
          Header l | Just c <- param "code" l -> pure c
          _ -> fail "no code for all projects"
      (_, allTokens) <- formPost "/oauth/token" [("grant_type", "authorization_code"), ("code", encodeUtf8 allCode), ("redirect_uri", encodeUtf8 callback), ("client_id", encodeUtf8 cid), ("code_verifier", verifier)]
      let allAccess = tokenField "access_token" allTokens
          mcpAs token body = fromMaybe AE.Null . AE.decode @AE.Value . WT.simpleBody <$> request app H.methodPost "/api/v1/mcp" [json, bearer token] (AE.encode body)
          callAs token name args = mcpAs token (toolCall name args) <&> \v -> (v ^? key "result" . key "isError" == Just (AE.Bool True), v ^. key "result" . key "content" . nth 0 . key "text" . _String, v ^? key "result" . key "structuredContent")
          named p = ["project" AE..= (p :: Text)]
          whoami p = callAs allAccess "whoami" (named p) <&> \(failed, message, v) -> if failed then Left message else Right (v ^? _Just . key "project_id" . _String)
          reached = callAs allAccess "list_projects" [] <&> \(_, _, v) -> v ^.. _Just . key "projects" . _Array . traverse . key "name" . _String
      -- Every tool requires the project, and none already used that argument for something else.
      tools <- mcpAs allAccess (rpc "tools/list" []) <&> (^.. key "result" . key "tools" . _Array . traverse)
      [n | t <- tools, let { n = t ^. key "name" . _String }, n `notElem` ["list_projects", "add_account"], AE.String "project" `notElem` (t ^.. key "inputSchema" . key "required" . _Array . traverse)] `shouldBe` []
      [t.name | t <- Map.elems $ MCP.allTools apiV1OpenApiSpec (\_ _ _ -> pure $ Left ""), isJust $ t.inputSchema ^? key "properties" . key "project"] `shouldBe` []
      -- Its audience is the MCP endpoint (RFC 8707), so it is no CLI login.
      WT.simpleStatus <$> request app H.methodGet "/api/device/account" [bearer allAccess] "" `shouldReturn` H.status401
      whoami "past3" `shouldReturn` Right (Just own.toText)
      whoami own.toText `shouldReturn` Right (Just own.toText)
      (\(failed, message, _) -> (failed, "project is required" `T.isInfixOf` message)) <$> callAs allAccess "whoami" [] `shouldReturn` (True, True)
      whoami "talstack" >>= (`shouldSatisfy` either ("add_account" `T.isInfixOf`) (const False))
      -- A connection to one project refuses to be pointed at another rather than answering for its own.
      pinned <- connect <&> tokenField "access_token"
      (\(failed, message, _) -> (failed, "one project only" `T.isInfixOf` message)) <$> callAs pinned "whoami" (named "past3") `shouldReturn` (True, True)
      -- Adding the other account: refused for the one it has, shown to and approved by the other, then reached with that account's role.
      (_, _, offered) <- callAs allAccess "add_account" []
      let userCode = offered ^. _Just . key "code" . _String
          approveAs sess confirm = renderT . getResponse <$> runAuthHandler sess (Auth.deviceApproveH $ Just $ Auth.DeviceCodeForm userCode confirm)
          asUser sess = tr{trSessAndHeader = (\s -> (s :: Projects.Session){Projects.persistentSession = sess, Projects.sessionId = sess.id, Projects.user = sess.user.getUser}) <$> tr.trSessAndHeader}
      approveAs tr (Just True) >>= (`shouldContainAll` ["already has", "Use a different account"])
      approveAs (asUser otherSession) Nothing >>= (`shouldContainAll` ["Claude", otherEmail, "Connected by"])
      reached >>= (`shouldNotContain` ["Talstack"])
      approveAs (asUser otherSession) (Just True) >>= (`shouldContainAll` ["Approved"])
      reached >>= (`shouldSatisfy` \ps -> all (`elem` ps) ["Past-3", "Talstack"])
      whoami "talstack" `shouldReturn` Right (Just theirs.toText)
      whoami "past3" `shouldReturn` Right (Just own.toText)
      let mute p = callAs allAccess "create_api_key" (named p <> ["body" AE..= AE.object ["title" AE..= ("k" :: Text)]]) <&> \(failed, _, _) -> failed
      traverse mute ["talstack", "past3"] `shouldReturn` [True, False]
      -- The added account's owner sees the link and ends it alone; no one else can, and the rest of the connection stays.
      grantId <- dbOne @_ @UUID.UUID tr [sql|SELECT grant_id FROM users.oauth_grant_accounts LIMIT 1|] ()
      let linksOf sess = renderT . getResponse <$> runAuthHandler sess (Auth.deviceApproveH Nothing)
          unlink sess = renderT . getResponse <$> runAuthHandler sess (Auth.deviceUnlinkH grantId)
      linksOf (asUser otherSession) >>= (`shouldContainAll` ["Linked assistants", "Claude", "/device/connections/" <> UUID.toText grantId <> "/remove"])
      unlink tr >>= (`shouldContainAll` ["has not been added"])
      whoami "talstack" `shouldReturn` Right (Just theirs.toText)
      unlink (asUser otherSession) >>= (`shouldContainAll` ["has not been added"])
      reached >>= (`shouldSatisfy` \ps -> "Past-3" `elem` ps && "Talstack" `notElem` ps)
      (_, _, again) <- callAs allAccess "add_account" []
      _ <- runAuthHandler (asUser otherSession) $ Auth.deviceApproveH $ Just $ Auth.DeviceCodeForm (again ^. _Just . key "code" . _String) (Just True)
      -- Leaving a project ends its reach at once; ending the connection ends every session minted for it.
      dbExec tr [sql|UPDATE projects.project_members SET user_id = ? WHERE project_id = ?|] (stranger, theirs)
      whoami "talstack" >>= (`shouldSatisfy` isLeft)
      let linked = dbOne @_ @Int tr [sql|SELECT count(*) FROM users.persistent_sessions WHERE user_id = ? AND id <> ?|] (coUser, otherSession.id.getPersistentSessionId)
      linked `shouldReturn` 1
      fst <$> formPost "/oauth/revoke" [("token", encodeUtf8 allAccess)] `shouldReturn` 200
      linked `shouldReturn` 0

      -- Self-hosted (#1337): the instance must be a public https origin answering /api/v1/me to the key
      -- (test/golden serves selfhosted.example.com 200 and stale.example.com 404); a refusal re-renders
      -- the page with the reason and never the key.
      let selfHosted url secret =
            Servant.runHandler
              $ effToServantHandlerTest tr.trTestClock tr.trUUIDRef tr.trATCtx tr.trLogger tr.trTracerProvider
              $ atAuthToBase tr.trSessAndHeader
              $ OAuth.authorizePostH
              $ Form.toForm (authReq callback challenge)
              <> Form.toForm ([("project_id", "self_hosted"), ("instance_url", url), ("api_key", secret), ("decision", "allow")] :: [(Text, Text)])
          refused url = selfHosted url "sk-self" <&> either (\e -> (Servant.errHTTPCode e, decodeUtf8 @Text (Servant.errBody e))) (const (0, ""))
      forM_ @[] [("http://selfhosted.example.com", "https address"), ("https://10.0.0.8", "private or local"), ("https://[fd00::1]", "private or local"), ("https://stale.example.com", "v0.6.20 or later")] \(url, why) ->
        refused url >>= \(st, page) -> (st, why `T.isInfixOf` page, url `T.isInfixOf` page, "sk-self" `T.isInfixOf` page) `shouldBe` (422, True, True, False)
      relayCode <-
        selfHosted "https://SelfHosted.example.com/" "sk-self" >>= \case
          Right h | Header l <- lookupResponseHeader @"Location" h, Just c <- param "code" l -> pure c
          other -> fail $ "no relay code: " <> show (void other)
      (_, relayTokens) <- formPost "/oauth/token" [("grant_type", "authorization_code"), ("code", encodeUtf8 relayCode), ("redirect_uri", encodeUtf8 callback), ("client_id", encodeUtf8 cid), ("code_verifier", verifier)]
      let relayAccess = tokenField "access_token" relayTokens
      -- The key is sealed at rest, and the grant names no cloud project.
      dbQuery tr [sql|SELECT project_id IS NULL, relay_url, relay_key NOT LIKE '%sk-self%' FROM users.oauth_grants WHERE relay_url IS NOT NULL|] () `shouldReturn` [(True, "https://selfhosted.example.com" :: Text, True)]
      -- The relay dials what 'tenantManager' vets; here every name resolves to the loopback fake instance,
      -- over plain http since a test cannot present a trusted certificate (the stored origin is https-only).
      (tenant, _, probe) <- Config.newProbeManagers (const $ Config.resolveHost "127.0.0.1") (const False)
      seen <- newIORef []
      instanceAnswer <- newIORef H.status200
      let fakeInstance req respond = do
            body <- Wai.strictRequestBody req
            modifyIORef' seen ((Wai.rawPathInfo req, List.lookup "Authorization" (Wai.requestHeaders req), body) :)
            answer <- readIORef instanceAnswer
            respond $ Wai.responseLBS answer [(H.hContentType, "application/json"), ("Mcp-Session-Id", "sess-1"), ("Set-Cookie", "instance=1"), ("Cache-Control", "public, max-age=600")] "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"from\":\"instance\"}}"
          server = Server.mkServer tr.trLogger tr.trATCtx{tenantManager = tenant} tr.trTracerProvider
      Warp.testWithApplication (pure fakeInstance) \port -> do
        dbExec tr [sql|UPDATE users.oauth_grants SET relay_url = ? WHERE relay_url IS NOT NULL|] (Only $ "http://instance.test:" <> show @Text port)
        let relayed = request server H.methodPost "/api/v1/mcp" [json, bearer relayAccess] (AE.encode $ rpc "tools/list" [])
        r <- relayed
        (status r, WT.simpleBody r, List.lookup "Mcp-Session-Id" (WT.simpleHeaders r), List.lookup "Set-Cookie" (WT.simpleHeaders r), List.lookup "Cache-Control" (WT.simpleHeaders r))
          `shouldBe` (200, "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"from\":\"instance\"}}", Just "sess-1", Nothing, Just "private, no-store")
        readIORef seen `shouldReturn` [("/api/v1/mcp", Just "Bearer sk-self", AE.encode $ rpc "tools/list" [])]
        -- Only the MCP endpoint is relayed, and the token is no cloud credential.
        status <$> request server H.methodGet "/api/v1/schema" [bearer relayAccess] "" `shouldReturn` 401
        -- An oversized request is refused before it is read or sent.
        status <$> WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.requestMethod = H.methodPost, Wai.requestHeaders = [json, bearer relayAccess], Wai.requestBodyLength = Wai.KnownLength 1_100_000} "/api/v1/mcp")) server `shouldReturn` 413
        length <$> readIORef seen `shouldReturn` 1
        -- An instance refusing its key ends the grant: the client is challenged to authorize again.
        writeIORef instanceAnswer H.status401
        refusedKey <- relayed
        (status refusedKey, isJust $ List.lookup "WWW-Authenticate" (WT.simpleHeaders refusedKey)) `shouldBe` (401, True)
        dbOne tr [sql|SELECT count(*) FROM users.oauth_grants WHERE relay_url IS NOT NULL|] () `shouldReturn` (0 :: Int)
        status <$> relayed `shouldReturn` 401
        length <$> readIORef seen `shouldReturn` 2
      -- connectRelay_buffersWholeAnswer: only the status of the instance's /api/v1/me matters, so little of its body is read.
      answered <- newIORef 0
      Warp.testWithApplication (pure \_ respond -> respond $ Wai.responseLBS H.status200 [] $ LBS.replicate 5_000_000 120) \port -> do
        let http :: forall x es. IOE :> es => Eff (HTTP ': es) x -> Eff es x
            http = interpret \_ -> \case
              GetWith opts _ -> liftIO do
                r <- Wreq.getWith opts $ "http://instance.test:" <> show port <> "/api/v1/me"
                r <$ writeIORef answered (LBS.length $ r ^. Wreq.responseBody)
              _ -> error "unexpected request"
        connected <-
          Servant.runHandler
            $ effToServantHandlerTestHTTP http tr.trTestClock tr.trUUIDRef tr.trATCtx{tenantManager = tenant, probeManager = probe} tr.trLogger tr.trTracerProvider
            $ atAuthToBase tr.trSessAndHeader
            $ OAuth.authorizePostH
            $ Form.toForm (authReq callback challenge)
            <> Form.toForm ([("project_id", "self_hosted"), ("instance_url", "https://instance.example.com"), ("api_key", "sk-self"), ("decision", "allow")] :: [(Text, Text)])
        isRight connected `shouldBe` True
      readIORef answered >>= (`shouldSatisfy` \n -> n > 0 && n <= 1_048_576)

    it "MCP JSON-RPC: initialize, tools/list, tool results as isError not RPC errors, POST bodies forwarded, notifications null" \tr -> do
      let reg = MCP.allTools apiV1OpenApiSpec (\pid tz input -> pure $ Right $ AE.object ["query" AE..= input, "project_id" AE..= pid, "timezone" AE..= tz])
          app = genericServeTWithContext (effToServantHandlerTest tr.trTestClock tr.trUUIDRef tr.trATCtx tr.trLogger tr.trTracerProvider) (apiV1Server (Authenticated testPid)) Servant.EmptyContext
          via a = toBaseServantResponse tr . handleJsonRpc reg (open a) testPid
          -- Protocol and composite-toolCall paths must never reach the REST app.
          send = via (error "REST app invoked unexpectedly")
          isError r = r ^? key "result" . key "isError"
      initialized <- send (rpc "initialize" [])
      (isJust (initialized ^? key "result" . key "protocolVersion"), isJust (initialized ^? key "result" . key "serverInfo" . key "name")) `shouldBe` (True, True)
      tools <- (^.. key "result" . key "tools" . _Array . traverse) <$> send (rpc "tools/list" [])
      case tools of
        t : _ -> [k | k <- ["name", "description", "inputSchema"], isNothing (t ^? key k)] `shouldBe` []
        [] -> expectationFailure "expected at least one tool"
      -- Composite workflow tools sit alongside the REST tools.
      filter (`notElem` (tools ^.. traverse . key "name" . _String)) ["find_error_patterns", "search_events_nl", "analyze_issue", "get_schema"] `shouldBe` []
      schema <- via app (toolCall "get_schema" [])
      isError schema `shouldBe` Just (AE.Bool False)
      liveSchemaFields (schema ^? key "result" . key "structuredContent") `shouldBe` Right (Map.keys (Schema.deriveSchema ParserExpr.flattenedOtelAttributes).fields)
      patterns <- send (toolCall "find_error_patterns" ["limit" AE..= (5 :: Int)])
      (isError patterns, isJust (patterns ^? key "result" . key "structuredContent" . key "patterns" . _Array), isJust (patterns ^? key "result" . key "structuredContent" . key "as_of")) `shouldBe` (Just (AE.Bool False), True, True)
      failures <- traverse send [toolCall "does_not_exist" [], toolCall "search_events_nl" ["input" AE..= ("" :: Text)], toolCall "search_events_nl" ["input" AE..= T.replicate 4001 "a"], toolCall "analyze_issue" ["issue_id" AE..= ("not-a-uuid" :: Text)]]
      map (\r -> (isError r, r ^? key "error")) failures `shouldBe` replicate 4 (Just (AE.Bool True), Nothing)
      -- mcpQueryArg_longKql_refusedBeforeTheApp: a tool's KQL reached the REST app unbounded.
      long <- send (toolCall "query_metrics" ["query" AE..= T.replicate 4001 "a"])
      long ^.. key "result" . key "content" . _Array . traverse . key "text" . _String `shouldBe` ["Query is 4001 characters; the limit is 4000."]
      send (AE.object ["jsonrpc" AE..= ("2.0" :: Text), "method" AE..= ("notifications/initialized" :: Text)]) `shouldReturn` AE.Null
      teamHandle <- ("body-test-" <>) . UUID.toText <$> UUIDV4.nextRandom
      created <- via app (toolCall "create_team" ["body" AE..= AE.object ["name" AE..= teamHandle, "handle" AE..= teamHandle]])
      (isError created, created ^? key "result" . key "structuredContent" . key "summary" . key "handle" . _String) `shouldBe` (Just (AE.Bool False), Just teamHandle)
      -- listAndNoContent_structuredObjects: list results came back as a bare array and deletes as
      -- nothing, so neither had an outputSchema and a list's structuredContent was not an object.
      let outputOf n = [t ^? key "outputSchema" | t <- tools, t ^? key "name" . _String == Just n]
      (outputOf "list_teams" ^.. traverse . _Just . key "properties" . key "items" . key "type" . _Array . traverse . _String, outputOf "delete_team" ^.. traverse . _Just . key "properties" . key "ok" . key "type" . _String) `shouldBe` (["array", "null"], ["boolean"])
      listed <- via app (toolCall "list_teams" [])
      teamHandle `elem` (listed ^.. key "result" . key "structuredContent" . key "items" . _Array . traverse . key "handle" . _String) `shouldBe` True
      deleted <- via app (toolCall "delete_team" ["team_id" AE..= (created ^? key "result" . key "structuredContent" . key "summary" . key "id" . _String)])
      (deleted ^? key "result" . key "structuredContent", deleted ^.. key "result" . key "content" . _Array . traverse . key "text" . _String) `shouldBe` (Just (AE.object ["ok" AE..= True]), ["OK"])

    let specJson = AE.toJSON apiV1OpenApiSpec
    let reg = MCP.allTools apiV1OpenApiSpec (\pid tz input -> pure $ Right $ AE.object ["query" AE..= input, "project_id" AE..= pid, "timezone" AE..= tz])
        dummyApp = error "dummyApp invoked unexpectedly"
        buildTestApp tr pid =
          genericServeTWithContext
            (effToServantHandlerTest tr.trTestClock tr.trUUIDRef tr.trATCtx tr.trLogger tr.trTracerProvider)
            (apiV1Server (Authenticated pid))
            Servant.EmptyContext
        rpcCall body =
          AE.object
            [ "jsonrpc" AE..= ("2.0" :: Text)
            , "id" AE..= (1 :: Int)
            , "method" AE..= ("tools/call" :: Text)
            , "params" AE..= body
            ]
        rpcCallNamed name args =
          rpcCall (AE.object ["name" AE..= (name :: Text), "arguments" AE..= args])

    it "returns an empty dashboard's title and widget list" $ \tr -> do
      created <- toBaseServantResponse tr $ ApiH.apiDashboardCreate keyActor testPid ApiT.DashboardInput{ApiT.title = "empty dashboard", ApiT.tags = Nothing, ApiT.teams = Nothing, ApiT.filePath = Nothing, ApiT.schema = Nothing}
      rendered <- toBaseServantResponse tr $ DashPage.apiDashboardData testPid created.summary.id Nothing Nothing (Just "1h") Nothing Nothing []
      rendered.id `shouldBe` created.summary.id
      rendered.title `shouldBe` "empty dashboard"
      rendered.widgets `shouldSatisfy` null

    it "runs the Agent project adapter through the same MCP route" \tr -> do
      let backend = Routes.mcpProjectTools
      result <- toBaseServantResponse tr $ AI.invoke backend ApiT.ApiKeyPrincipal testPid "get_project" Map.empty
      (result ^? key "isError") `shouldBe` Just (AE.Bool False)
      (result ^? key "structuredContent" . key "summary" . key "id" . _String) `shouldBe` Just testPid.toText
      direct <- toBaseServantResponse tr $ ApiH.apiProjectGet testPid
      result ^? key "structuredContent" `shouldBe` Just (AE.toJSON direct)

    it "catalog covers every published operation once" $ \_tr -> do
      let documented =
            S.fromList
              [ (H.renderStdMethod method, AEK.toText path)
              | Just (AE.Object paths) <- [specJson ^? key "paths"]
              , (path, AE.Object methods) <- AEKM.toList paths
              , (verb, _) <- AEKM.toList methods
              , Right method <- [H.parseMethod $ encodeUtf8 $ T.toUpper $ AEK.toText verb]
              , (H.renderStdMethod method, AEK.toText path) /= (H.methodPost, "/mcp")
              ]
          exposed = S.fromList [(binding.method, binding.path) | tool <- Map.elems reg, MCP.ViaOpenApi binding <- [tool.dispatch]]
          names = map (.name) (Map.elems Catalog.apiOperations) <> map (.name) Catalog.compositeTools <> map (.name) (Map.elems Catalog.localTools)
      exposed `shouldBe` documented
      Map.keysSet Catalog.apiOperations `shouldBe` documented
      length names `shouldBe` S.size (S.fromList names)
      let cliPaths = [c.command | o <- Operations.operations, c <- o.cli]
      length cliPaths `shouldBe` S.size (S.fromList cliPaths)
      -- Every CLI command with an id parameter has a listing to pick that id from.
      [o.name | o <- Operations.operations, not (null o.cli || null (Operations.pathParams o.path)), isNothing (Operations.listingOf (T.takeWhile (/= '/') (T.drop 1 o.path)))] `shouldBe` []
      Map.size Catalog.localTools `shouldBe` length [minBound .. maxBound :: Catalog.LocalOperation]

    it "requires an explicit Agent policy or exclusion for every MCP operation" $ \_tr -> do
      let policies = Map.mapMaybe (.agentPolicy) reg
          covered = Map.keysSet policies `S.union` Map.keysSet MCP.agentExclusions
      Map.keysSet reg `shouldBe` covered
      Map.keysSet policies `S.intersection` Map.keysSet MCP.agentExclusions `shouldBe` S.empty
      Map.lookup "list_metrics" policies `shouldBe` Just (MCP.ReadOnly PM.PView)
      Map.lookup "search_events" policies `shouldBe` Just (MCP.ReadOnly PM.PView)
      Map.lookup "create_monitor" policies `shouldBe` Just (MCP.ProjectWrite)
      for_ (["bulk_monitors", "remove_member", "delete_dashboard"] :: [Text]) \name -> Map.lookup name policies `shouldBe` Just (MCP.Administration PM.PView)
      for_ (["create_api_key", "activate_api_key", "deactivate_api_key", "delete_api_key"] :: [Text]) \name -> Map.lookup name policies `shouldBe` Just (MCP.Administration PM.PAdmin)

    it "toolsList_bodySchemaIncludesReferencedApiFields" $ \tr -> do
      let req = AE.object ["jsonrpc" AE..= ("2.0" :: Text), "id" AE..= (1 :: Int), "method" AE..= ("tools/list" :: Text)]
      resp <- toBaseServantResponse tr (handleJsonRpc reg (open dummyApp) testPid req)
      let tools = resp ^.. key "result" . key "tools" . _Array . traverse
          body name = do
            input <- find (\tool -> (tool ^? key "name" . _String) == Just name) tools >>= (^? key "inputSchema")
            schema <- input ^? key "properties" . key "body"
            let resolve value = fromMaybe value do
                  reference <- value ^? key "$ref" . _String
                  definition <- T.stripPrefix "#/$defs/" reference
                  input ^? key "$defs" . key (AEK.fromText definition)
                resolved = resolve schema
                alternatives = resolved ^.. key "oneOf" . _Array . traverse
            pure $ map resolve $ if null alternatives then [resolved] else alternatives
      for_ ([("create_monitor", [["title", "query", "alert_threshold"], ["title", "condition", "evaluation", "notify"]]), ("search_events", [["query", "since"]]), ("bulk_issues", [["action", "ids", "reason"]])] :: [(Text, [[Text]])]) $ \(name, variants) -> do
        schemas <- maybe (fail $ "Missing body schema: " <> toString name) pure $ body name
        for_ variants $ \fields ->
          schemas `shouldSatisfy` any (\schema -> all (\field -> isJust $ schema ^? key "properties" . key (AEK.fromText field)) fields)
      -- Agents read "first page" as page 1 and skipped every filtered issue list (prod, 2026-11-19).
      let page name = find (\tool -> (tool ^? key "name" . _String) == Just name) tools >>= (^? key "inputSchema" . key "properties" . key "page" . key "description" . _String)
      page "list_issues" `shouldSatisfy` maybe False ("0 is the first page" `T.isInfixOf`)
      for_ (tools ^.. traverse . key "inputSchema") $ \schema ->
        for_ (schema ^.. cosmos . key "$ref" . _String) $ \reference -> do
          definition <- maybe (fail $ "Unbound schema reference: " <> toString reference) pure $ T.stripPrefix "#/$defs/" reference
          schema ^? key "$defs" . key (AEK.fromText definition) `shouldSatisfy` isJust

    it "tools/list derives read hints from operation policy, including POST queries and privileged reads" $ \tr -> do
      let req = AE.object ["jsonrpc" AE..= ("2.0" :: Text), "id" AE..= (1 :: Int), "method" AE..= ("tools/list" :: Text)]
      resp <- toBaseServantResponse tr (handleJsonRpc reg (open dummyApp) testPid req)
      let tools = resp ^.. key "result" . key "tools" . _Array . traverse
          hint name = find (\tool -> (tool ^? key "name" . _String) == Just name) tools >>= (^? key "annotations" . key "readOnlyHint")
      for_ ([("search_events", True), ("get_api_key", True), ("analyze_issue", True), ("create_monitor", False), ("delete_dashboard", False)] :: [(Text, Bool)]) $ \(name, readOnly) ->
        hint name `shouldBe` Just (AE.Bool readOnly)
      hint "submit_rrweb_event" `shouldBe` Nothing

    it "tools/call list_metrics returns a project-scoped catalog page" $ \tr -> do
      runQueryEffect tr
        $ Hasql.interpExecute_
          [HI.sql|INSERT INTO otel_metrics_meta
          (project_id, metric_name, metric_type, metric_unit, metric_description, service_name, scope_name, metric_labels, first_seen_at, last_seen_at, first_timestamp, last_timestamp)
          VALUES (#{testPid}, 'checkout.duration', 'GAUGE', 'ms', 'request metric', 'checkout', 'test', '{}', #{frozenTime}, #{frozenTime}, #{frozenTime}, #{frozenTime})|]
      let oldTime = addUTCTime (-(8 * 24 * 3600)) frozenTime
      runQueryEffect tr
        $ Hasql.interpExecute_
          [HI.sql|INSERT INTO otel_metrics_meta
          (project_id, metric_name, metric_type, metric_unit, metric_description, service_name, scope_name, metric_labels, first_seen_at, last_seen_at, first_timestamp, last_timestamp)
          VALUES (#{testPid}, 'checkout.old', 'GAUGE', 'ms', 'old metric', 'checkout', 'test', '{}', #{oldTime}, #{oldTime}, #{oldTime}, #{oldTime})|]
      resp <-
        toBaseServantResponse tr
          $ handleJsonRpc
            reg
            (open $ buildTestApp tr testPid)
            testPid
            (rpcCallNamed "list_metrics" $ AE.object ["service" AE..= ("checkout" :: Text), "limit" AE..= (1 :: Int)])
      (resp ^? key "result" . key "isError") `shouldBe` Just (AE.Bool False)
      (resp ^? key "result" . key "structuredContent" . key "metrics" . _Array . ix 0 . key "metricName" . _String) `shouldBe` Just "checkout.duration"
      inactive <-
        toBaseServantResponse tr
          $ handleJsonRpc
            reg
            (open $ buildTestApp tr testPid)
            testPid
            (rpcCallNamed "list_metrics" $ AE.object ["service" AE..= ("checkout" :: Text), "active" AE..= False])
      (inactive ^? key "result" . key "structuredContent" . key "active") `shouldBe` Just (AE.Bool False)
      (inactive ^? key "result" . key "structuredContent" . key "metrics" . _Array . ix 0 . key "metricName" . _String) `shouldBe` Just "checkout.old"

    it "tools/call search_events_nl passes project and timezone to the registered translator" $ \tr -> do
      let req = rpcCallNamed "search_events_nl" $ AE.object ["input" AE..= ("checkout errors" :: Text), "timezone" AE..= ("Europe/Berlin" :: Text)]
      resp <- toBaseServantResponse tr (handleJsonRpc reg (open dummyApp) testPid req)
      (resp ^? key "result" . key "structuredContent" . key "project_id") `shouldBe` Just (AE.toJSON testPid)
      (resp ^? key "result" . key "structuredContent" . key "query") `shouldBe` Just (AE.String "checkout errors")
      (resp ^? key "result" . key "structuredContent" . key "timezone") `shouldBe` Just (AE.String "Europe/Berlin")
