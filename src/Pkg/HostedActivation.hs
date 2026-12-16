module Pkg.HostedActivation (refresh, claim, cohort, Project (..), Stage (..), stage, eligible, Subscriber (..), reserve) where

import Control.Lens ((.~), (^.), (^?))
import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Lens (key, _Array, _Bool, _Integer, _Object, _String)
import Data.Aeson.Types (parseMaybe)
import Data.Effectful.Hasql qualified as DB
import Data.Effectful.Wreq qualified as W
import Data.FileEmbed (embedFile)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.ProtoLens (defMessage)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, nominalDay)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601Show)
import Deriving.Aeson qualified as DAE
import Effectful.Reader.Static qualified as Reader
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Models.Ids (ProjectId)
import Models.Projects.Activation (appEvent)
import Network.Wreq qualified as Wreq
import Opentelemetry.OtlpServer (processLogsRequest)
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LS
import Proto.Opentelemetry.Proto.Common.V1.Common_Fields qualified as C
import Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as L
import Proto.Opentelemetry.Proto.Resource.V1.Resource_Fields qualified as R
import Relude
import System.Config qualified as Config
import System.Types (ATBackgroundCtx)
import UnliftIO.Exception (throwString)


data Project = Project
  { pid :: ProjectId
  , created :: UTCTime
  , prompt :: Maybe UTCTime
  , traffic :: Bool
  , disconnected :: Bool
  , returned :: Bool
  , seven :: Bool
  , installed :: Bool
  , linked :: Bool
  , pending :: Bool
  , ready :: Maybe UTCTime
  , usage :: Bool
  , recipient :: Maybe Text
  }
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


data Stage = Welcome | Start | Choose | Instrument | Review | Github | Explore | Verify | Waiting
  deriving stock (Bounded, Enum, Eq, Ord, Show)


stage :: Project -> Stage
stage p
  | p.installed && not p.linked = Choose
  | p.traffic = if p.linked then Explore else Github
  | p.usage = Verify
  | not p.linked = Start
  | isJust p.ready = Review
  | p.pending = Waiting
  | otherwise = Instrument


claim :: UTCTime -> ATBackgroundCtx Bool
claim now =
  DB.interpScalar
    [HI.sql|
  WITH claimed AS (
    INSERT INTO projects.activation_refresh (started_at) VALUES (#{now})
    ON CONFLICT (singleton) DO UPDATE SET started_at=excluded.started_at
    WHERE projects.activation_refresh.started_at <= excluded.started_at - interval '15 minutes'
    RETURNING 1)
  SELECT EXISTS (SELECT FROM claimed) |]


daysAgo :: UTCTime -> Integer -> UTCTime
daysAgo now n = addUTCTime (negate $ fromInteger n * nominalDay) now


cohort :: UTCTime -> ATBackgroundCtx [Project]
cohort now = do
  let since = daysAgo now 30
  rows <-
    DB.interp
      [HI.sql|
    SELECT p.id, p.created_at, f.prompt_copied_at,
           f.first_traffic_at IS NOT NULL, f.github_linked_at IS NOT NULL AND NOT coalesce(g.linked,false), f.returned_next_day_at IS NOT NULL, f.activated_in_seven_days,
           coalesce(g.installed, false) AS installed, coalesce(g.linked, false) AS linked,
           coalesce(setup.status <> 'failed',false), CASE WHEN setup.pr_url IS NOT NULL THEN setup.updated_at END,
           EXISTS (SELECT FROM projects.project_api_keys k WHERE k.project_id=p.id AND last_ingest_at IS NOT NULL)
           OR EXISTS (SELECT FROM apis.daily_usage d WHERE d.project_id=p.id AND total_requests + total_metrics > 0) AS usage,
           CASE WHEN m.permission='admin' AND u.active AND NOT u.is_sudo AND u.deleted_at IS NULL
                AND lower(p.payment_plan) IN ('free','onboarding')
                AND NOT EXISTS (SELECT FROM projects.project_members other JOIN projects.projects op ON op.id=other.project_id
                                WHERE other.user_id=u.id AND other.project_id<>p.id AND other.active AND other.deleted_at IS NULL
                                  AND op.active AND op.deleted_at IS NULL AND op.id<>'00000000-0000-0000-0000-000000000000')
                THEN lower(u.email) END AS recipient
    FROM projects.projects p
    JOIN projects.activation_funnel f ON f.project_id=p.id
    LEFT JOIN LATERAL (
        SELECT user_id, permission FROM projects.project_members WHERE project_id=p.id
          AND active AND deleted_at IS NULL ORDER BY created_at,id LIMIT 1
    ) m ON true
    LEFT JOIN users.users u ON u.id=m.user_id
    LEFT JOIN LATERAL (
        SELECT true AS installed, bool_or(r.id IS NOT NULL) AS linked
        FROM projects.git_credentials c LEFT JOIN projects.repositories r ON r.credential_id=c.id AND r.project_id=p.id
        WHERE c.project_id=p.id AND c.installation_id IS NOT NULL HAVING count(*)>0
    ) g ON true
    LEFT JOIN LATERAL (
        SELECT s.status,s.pr_url,s.updated_at FROM projects.onboarding_instrument_runs s
        JOIN projects.repositories r ON r.id=s.repository_id AND r.project_id=p.id
        WHERE s.project_id=p.id ORDER BY s.created_at DESC LIMIT 1
    ) setup ON true
    WHERE p.active AND p.deleted_at IS NULL AND p.id<>'00000000-0000-0000-0000-000000000000'
      AND p.created_at >= #{since}
    ORDER BY p.created_at DESC |]
  forM rows \(p :: Project) ->
    if p.traffic
      then pure p
      else do
        traffic <-
          DB.withHasqlTimefusion
            $ DB.interpScalar
              [HI.sql|
      SELECT EXISTS (SELECT FROM otel_logs_and_spans WHERE project_id=#{p.pid.toText}
        AND timestamp >= #{since} AND timestamp <= #{now} AND ^{appEvent}) |]
        pure p{traffic}


publish :: Text -> UTCTime -> [Project] -> ATBackgroundCtx ()
publish apiKey now rows =
  processLogsRequest (Just apiKey)
    $ defMessage
    & LS.resourceLogs
    .~ [ defMessage & L.resource . R.attributes
           .~ [str "service.name" "monoscope-activation"]
             & L.scopeLogs
           .~ [defMessage & L.logRecords .~ (summary : map project rows)]
       ]
  where
    str k v = defMessage & C.key .~ k & C.value . C.stringValue .~ v
    count k ps f = defMessage & C.key .~ k & C.value . C.intValue .~ fromIntegral (length (filter f ps))
    record event attrs =
      defMessage & L.timeUnixNano
        .~ round (utcTimeToPOSIXSeconds now * 1e9)
          & L.body
          . C.stringValue
        .~ ("activation." <> event) & L.attributes
        .~ (str "event" event : attrs)
    counts prefix ps = [count (prefix <> k) ps f | (k, f) <- [("projects", const True), ("linked", (.linked)), ("traffic", (.traffic)), ("both", \p -> p.linked && p.traffic)]]
    week i = filter (\p -> p.created > ago (i + 7) && p.created <= ago i) rows
    ago = daysAgo now
    summary =
      record "summary"
        $ counts "" rows
        <> counts "week_" (week 0)
        <> counts "prior_" (week 7)
        <> [ count k rows f
           | (k, f) <-
               [ ("installed", (.installed))
               , ("choose", (== Choose) . stage)
               , ("ready", (== Review) . stage)
               , ("instrument", (== Instrument) . stage)
               , ("neither", \p -> not (p.linked || p.traffic))
               , ("returned", (.returned))
               , ("seven", (.seven))
               ]
           ]
    project p =
      record
        "project"
        [ str "project" p.pid.toText
        , str "created" (show p.created.utctDay)
        , str "github" (if p.linked then "Linked" else if p.installed then "Installed" else "No")
        , str "data" (if p.traffic then "Yes" else "No")
        , str "stage" $ case stage p of
            Choose -> "Choose repository"
            Verify -> "Verify app data"
            Review -> "Review setup PR"
            Waiting -> "PR in progress"
            Instrument -> "Add telemetry"
            Explore -> "Explore traces"
            _ -> "Connect GitHub"
        ]


data Subscriber = Subscriber {id :: Int64, emailAddress :: Text, state :: Text, addedAt :: UTCTime}
  deriving stock (Generic)
  deriving (A.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.CamelToSnake]] Subscriber


slug :: Stage -> Text
slug = T.toLower . show


eligible :: UTCTime -> UTCTime -> Bool -> Subscriber -> [(Text, UTCTime)] -> Project -> Maybe Stage
eligible now cutover recover sub history p = do
  let action = stage p
      ago = daysAgo now
  guard $ sub.state == "active" && p.recipient == Just (T.toLower sub.emailAddress)
  guard $ action `notElem` [Verify, Waiting] && not p.disconnected
  guard
    $ if p.created < cutover
      then recover && null history && not (p.traffic || p.usage) && p.created <= ago 3
      else p.created >= ago 14
  guard $ action /= Review || any (>= ago 7) p.ready
  guard $ all (\(a, t) -> a /= slug action && t <= ago 1) history
  guard $ action `elem` [Review, Explore] || max p.created sub.addedAt <= ago 1
  guard $ action /= Instrument || all (<= ago 1) p.prompt
  pure action


reserve :: Int64 -> Stage -> UTCTime -> ATBackgroundCtx Bool
reserve sid action now =
  DB.interpScalar
    [HI.sql|
  WITH sent AS (INSERT INTO projects.activation_deliveries (subscriber, action, stamp)
    VALUES (#{sid}, #{slug action}, #{now}) ON CONFLICT DO NOTHING RETURNING 1)
  SELECT EXISTS (SELECT FROM sent) |]


-- Require each non-repeating sequence to match the reviewed message before enrolling anyone.
send :: Config.EnvConfig -> UTCTime -> UTCTime -> [Project] -> ATBackgroundCtx ()
send cfg now cutover rows = do
  let opts = W.defaults & W.header "X-Kit-Api-Key" .~ [encodeUtf8 cfg.kitApiKey]
      url :: Text -> String
      url path = "https://api.kit.com/v4/" <> toString path
      require :: Maybe a -> ATBackgroundCtx a
      require = maybe (throwString "Invalid activation configuration or Kit response") pure
      kitGet path params = do
        response <- W.getWith (opts & Wreq.params .~ params) (url path)
        require $ A.decode @A.Value (response ^. W.responseBody)
      pages path field params = do
        body <- kitGet path (("per_page", "100") : params)
        items <- require $ body ^? key field . _Array
        more <- require $ body ^? key "pagination" . key "has_next_page" . _Bool
        if not more
          then pure (toList items)
          else do
            cursor <- require $ body ^? key "pagination" . key "end_cursor" . _String
            (toList items <>) <$> pages path field (("after", cursor) : filter ((/= "after") . fst) params)
      subscribers path since = do
        values <- pages (path <> "/subscribers") "subscribers" [("status", "active"), ("added_after", toText $ iso8601Show since)]
        members <- require $ traverse (parseMaybe (A.parseJSON @Subscriber)) values
        pure $ Map.fromList [(T.toLower m.emailAddress, m) | m <- members, m.state == "active"]
      legacy = "sequences/1551852"
      ago = daysAgo now
  old <- kitGet legacy []
  unless (old ^? key "sequence" . key "active" . _Bool == Just False) $ throwString "Legacy onboarding sequence must be paused"
  sequences <- pages "sequences" "sequences" []
  templates <- require $ A.decodeStrict @(Map Text A.Object) $(embedFile "src/Pkg/ActivationEmails.json")
  targets <- forM [Welcome .. Explore] \action -> do
    let name = "Monoscope activation / " <> slug action
    sequenceInfo <- require $ single [s | s <- sequences, s ^? key "name" . _String == Just name]
    sid <- require $ sequenceInfo ^? key "id" . _Integer
    let path = "sequences/" <> show sid
    body <- kitGet (path <> "/emails") [("include_content", "true")]
    message <- require $ body ^? key "emails" . _Array >>= single . toList
    actual <- require $ message ^? _Object
    template <- require $ Map.lookup (slug action) templates
    let expected = KM.fromList [("published", A.Bool True), ("delay_value", A.Number 0), ("email_template_id", A.Number 3340052)] <> template
        enabled = (sequenceInfo ^? key "active" . _Bool) == Just True
        once = (sequenceInfo ^? key "repeat" . _Bool) == Just False
    unless (enabled && once && all (\(k, v) -> KM.lookup k actual == Just v) (KM.toList expected))
      $ throwString "Unverified Kit activation sequence"
    pure (action, path)
  earlier <- subscribers legacy (ago 31)
  fresh <- subscribers "forms/5502985" (max cutover $ ago 15)
  forM_ (Map.toList (Map.union earlier fresh)) \(address, sub) -> do
    history <- DB.interp [HI.sql| SELECT action, stamp FROM projects.activation_deliveries WHERE subscriber=#{sub.id} |]
    let choose ps = case filter ((== Just address) . (.recipient)) ps of
          [] -> welcome
          [p]
            | stage p == Start && isJust welcome -> welcome
            | otherwise -> eligible now cutover cfg.activationRecover sub history p
          _ -> Nothing
        welcome = Welcome <$ guard (sub.addedAt >= max cutover (ago 1) && null history)
    for_ (choose rows) \action -> do
      path <- require $ List.lookup action targets
      live <- kitGet ("subscribers/" <> show sub.id) []
      let active = (live ^? key "subscriber" . key "state" . _String) == Just "active"
          email = live ^? key "subscriber" . key "email_address" . _String
      when (active && fmap T.toLower email == Just address) do
        current <- Time.currentTime >>= cohort
        when (choose current == Just action) do
          -- A timeout can mean Kit accepted the request. Keep the reservation on failure.
          claimed <- reserve sub.id action now
          when claimed do
            void $ W.postWith opts (url $ path <> "/subscribers/" <> show sub.id) (A.object [])
            DB.interpExecute_
              [HI.sql| UPDATE projects.activation_deliveries SET confirmed=true
              WHERE subscriber=#{sub.id} AND action=#{slug action} |]
  where
    single [x] = Just x
    single _ = Nothing


refresh :: ATBackgroundCtx ()
refresh = do
  ctx <- Reader.ask @Config.AuthContext
  let cfg = ctx.config
  when (Config.hostedActivation cfg) do
    now <- Time.currentTime
    valid <-
      DB.interpScalar
        [HI.sql|SELECT EXISTS (SELECT FROM projects.project_api_keys
      WHERE project_id='87576849-4941-49d3-a15d-680fef88a1a8' AND key_prefix=#{cfg.telemetryApiKey}
        AND key_scope='ingest' AND active AND deleted_at IS NULL) |]
    unless valid $ throwString "Expected Past3 ingest key"
    claimed <- claim now
    when claimed do
      rows <- cohort now
      publish cfg.telemetryApiKey now rows
      for_ cfg.activationCutover \stamp -> case A.fromJSON (A.String stamp) of
        A.Success cutover | not (T.null cfg.kitApiKey) -> send cfg now cutover rows
        _ -> throwString "Invalid Kit activation cutover or missing key"
