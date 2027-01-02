module Models.Apis.Integrations (
  activeMembership,
  SlackChannel,
  SlackChannelError (..),
  slackChannel,
  SlackData (..),
  slackAgentScopesGranted,
  DiscordData (..),
  insertAccessToken,
  getSlackDataByTeamId,
  insertDiscordData,
  getDiscordDataByProjectId,
  Channel (..),
  getDiscordChannels,
  foreignDiscordChannels,
  DiscordChannelRefusal (..),
  getProjectSlackData,
  updateSlackDefaultChannel,
  getDashboardsForDiscord,
  getProjectDashboards,
  getDiscordData,
  deleteSlackData,
  redactSlackEvents,
  SlackInstall (..),
  createSlackInstall,
  SlackAuthorization (..),
  SlackEvidenceConsent (projectId, userId, teamId, slackUserId, verifier),
  SlackPKCE,
  newSlackPKCE,
  slackPKCEVerifier,
  slackPKCEChallenge,
  createSlackEvidenceConsent,
  consumeSlackAuthorization,
  SlackUserGrant (..),
  SlackTokenLifetime (..),
  slackEvidenceScopes,
  saveSlackEvidenceGrant,
  getSlackEvidenceGrant,
  SlackEvidenceSubject (..),
  memberSlackEvidenceSubject,
  SlackCredentialFailure (..),
  resolveSlackEvidenceGrant,
  revokeSlackEvidence,
  recordSlackTokenRevocation,
  SlackLink (..),
  SlackLinkProject (..),
  SlackPrincipal (..),
  createSlackLink,
  hasDeliveredSlackLink,
  markSlackLinkDelivered,
  getSlackLink,
  slackLinkProjects,
  completeSlackLink,
  resolveSlackPrincipal,
  resolveSlackPrincipalTx,
  slackChannelMember,
  slackDirectMessageOwner,
  slackThreadProject,
  bindSlackInvestigation,
  SlackSessionTitle,
  mkSlackSessionTitle,
  slackSessionTitleText,
  SlackTitleChange (..),
  recordSlackSessionEventTx,
  slackThreadTitle,
  slackInvestigationStopped,
  SlackConnect (..),
  SlackConnectInvite (..),
  InviteStatus (..),
  SlackConnectFailure (..),
  failureCode,
  inviteSettled,
  getSlackConnect,
  syncSlackConnect,
  syncProjectSlackConnect,
  slackConnectBacklog,
  slackConnectUrl,
) where

import Control.Lens ((.~), (^.))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Base64.Types (extractBase64)
import Data.CaseInsensitive qualified as CI
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID qualified as UUID
import Data.Effectful.Wreq qualified as HTTP
import Data.List (lookup)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Deriving.Aeson qualified as AE
import Deriving.Aeson.Stock qualified as DAE
import Effectful
import Effectful.Exception qualified as Exception
import Effectful.Log (Log)
import Effectful.Log qualified as Log
import Effectful.Time qualified as Time
import GHC.Records (HasField (getField))
import Hasql.Interpolate qualified as HI
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Models.Ids qualified as Projects
import Models.Projects.ProjectApiKeys qualified as Secrets
import Models.Projects.ProjectMembers (activeMembership)
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as ProjectsM
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), responseStatus)
import Network.HTTP.Types (statusCode)
import Network.Wreq (FormParam ((:=)))
import Network.Wreq qualified as Wreq
import Pkg.DeriveUtils (UUIDId, enumLit, liveProjectSql, refineText)
import Pkg.Slack (SlackTokenLifetime (..), SlackUserGrant (..), slackEvidenceScopes)
import Pkg.Slack qualified as Slack
import Relude
import System.Config (EnvConfig (..))
import System.Types (DB, Refusal (..))
import Text.Slugify (slugify)
import Utils (companyOf, inferWorkDomain)
import "base64" Data.ByteString.Base64.URL qualified as B64URL
import "crypton" Crypto.Hash (Digest, SHA256, hash)
import "ram" Data.ByteArray qualified as BA


data SlackChannel = SlackChannel Text Text
  deriving stock (Eq, Ord, Show)


instance HasField "teamId" SlackChannel Text where
  getField (SlackChannel team _) = team


instance HasField "channelId" SlackChannel Text where
  getField (SlackChannel _ channel) = channel


instance Aeson.ToJSON SlackChannel where
  toJSON channel = Aeson.object ["teamId" Aeson..= channel.teamId, "channelId" Aeson..= channel.channelId]


data SlackChannelError = WorkspaceRequired | ChannelRequired
  deriving stock (Eq, Show)


-- | A channel identity shared by destinations and evidence audiences.
--
-- >>> fmap (\channel -> (channel.teamId, channel.channelId)) (slackChannel "T1" "C123") == Right ("T1", "C123")
-- True
-- >>> slackChannel "T1" "D123" == Left ChannelRequired
-- True
-- >>> slackChannel "" "C123" == Left WorkspaceRequired
-- True
-- >>> fmap Aeson.toJSON (slackChannel "T1" "C123") == Right (Aeson.object ["teamId" Aeson..= ("T1" :: Text), "channelId" Aeson..= ("C123" :: Text)])
-- True
-- >>> fmap (Aeson.decode @SlackChannel . Aeson.encode) (slackChannel "T1" "C123") == (Just <$> slackChannel "T1" "C123")
-- True
-- >>> isLeft (Aeson.eitherDecode @SlackChannel "{\"teamId\":\"T1\",\"channelId\":\"D123\"}")
-- True
-- >>> fmap (\channel -> (channel :: SlackChannel){channelId = "D123"}) (slackChannel "T1" "C123")
-- ...
-- ...No data constructor of type constructor...SlackChannel...
-- ...has all of the fields:...
-- ...channelId...
-- ...
-- >>> Aeson.parseEither (Aeson.genericParseJSON Aeson.defaultOptions :: Aeson.Value -> Aeson.Parser SlackChannel) (Aeson.object ["teamId" Aeson..= ("" :: Text), "channelId" Aeson..= ("D123" :: Text)])
-- ...
-- ...No instance for...Generic SlackChannel...
-- ...
slackChannel :: Text -> Text -> Either SlackChannelError SlackChannel
slackChannel team channel
  | T.null (T.strip team) = Left WorkspaceRequired
  | T.length channel < 2 || not (T.isPrefixOf "C" channel || T.isPrefixOf "G" channel) || not (T.all (\c -> isAsciiUpper c || isDigit c) channel) = Left ChannelRequired
  | otherwise = Right $ SlackChannel team channel


instance Aeson.FromJSON SlackChannel where
  parseJSON = Aeson.withObject "Slack channel" \value -> do
    team <- value Aeson..: "teamId"
    channel <- value Aeson..: "channelId"
    either (fail . show) pure $ slackChannel team channel


data SlackLink = SlackLink {id :: UUIDId "slack_link", teamId :: Text, slackUserId :: Text, channelId :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


data SlackLinkProject = SlackLinkProject {projectId :: Projects.ProjectId, title :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


data SlackPrincipal = SlackPrincipal {userId :: Projects.UserId, projectId :: Projects.ProjectId, permission :: ProjectMembers.Permissions}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | The identity comes from the signed receipt, never from a link URL or form.
-- A retry reuses the same private link instead of minting another credential.
createSlackLink :: DB es => UUIDId "slack_link" -> UUIDId "slack_event" -> Eff es (Maybe SlackLink)
createSlackLink linkId receiptId =
  Hasql.interpOne
    [HI.sql|WITH request AS (
    INSERT INTO apis.slack_identity_requests (id, receipt_id)
    SELECT #{linkId}, id FROM apis.slack_events
    WHERE id = #{receiptId} AND (payload #>> '{event,type}' IN ('message', 'app_mention', 'monoscope_message_shortcut')
      OR (payload #>> '{event,type}' = 'app_home_opened' AND payload #>> '{event,tab}' = 'messages'))
      AND COALESCE(payload #>> '{event,user}', '') <> ''
      AND COALESCE(payload #>> '{event,channel}', '') <> ''
      AND payload #>> '{event,bot_id}' IS NULL AND payload #>> '{event,subtype}' IS NULL
    ON CONFLICT (receipt_id) DO UPDATE SET receipt_id = EXCLUDED.receipt_id
    RETURNING id, receipt_id, expires_at, consumed_at
  ) SELECT request.id, event.team_id, event.payload #>> '{event,user}', event.payload #>> '{event,channel}'
    FROM request JOIN apis.slack_events event ON event.id = request.receipt_id
    WHERE request.expires_at > now() AND request.consumed_at IS NULL|]


markSlackLinkDelivered :: DB es => UUIDId "slack_link" -> Eff es ()
markSlackLinkDelivered linkId =
  Hasql.interpExecute_
    [HI.sql|UPDATE apis.slack_identity_requests SET delivered_at = COALESCE(delivered_at, now()) WHERE id = #{linkId}|]


hasDeliveredSlackLink :: DB es => Text -> Text -> Text -> Eff es Bool
hasDeliveredSlackLink teamId channelId slackUserId = do
  request <-
    Hasql.interpOne @(HI.OneColumn Bool)
      [HI.sql|SELECT TRUE FROM apis.slack_identity_requests request
      JOIN apis.slack_events receipt ON receipt.id = request.receipt_id
      WHERE receipt.team_id = #{teamId} AND receipt.payload #>> '{event,channel}' = #{channelId}
        AND receipt.payload #>> '{event,user}' = #{slackUserId} AND request.delivered_at IS NOT NULL
        AND request.expires_at > now() AND request.consumed_at IS NULL LIMIT 1|]
  pure $ isJust request


getSlackLink :: DB es => UUIDId "slack_link" -> Eff es (Maybe SlackLink)
getSlackLink linkId =
  Hasql.interpOne
    [HI.sql|SELECT request.id, event.team_id, event.payload #>> '{event,user}', event.payload #>> '{event,channel}'
    FROM apis.slack_identity_requests request JOIN apis.slack_events event ON event.id = request.receipt_id
    WHERE request.id = #{linkId} AND request.expires_at > now() AND request.consumed_at IS NULL|]


slackLinkProjects :: DB es => Text -> Projects.UserId -> Eff es [SlackLinkProject]
slackLinkProjects teamId userId =
  Hasql.interp
    $ [HI.sql|SELECT project.id, project.title FROM projects.projects project
    JOIN projects.project_members member ON member.project_id = project.id
    JOIN users.users account ON account.id = member.user_id
    JOIN apis.slack installation ON installation.project_id = project.id
    WHERE installation.team_id = #{teamId} AND member.user_id = #{userId}|]
    <> ProjectMembers.activeMembership
    <> [HI.sql|ORDER BY project.title, project.id|]


-- | Lock the request so concurrent form submissions cannot bind it twice.
-- Existing identities cannot be reassigned to a different Monoscope account.
completeSlackLink :: DB es => UUIDId "slack_link" -> Projects.UserId -> Projects.ProjectId -> Eff es Bool
completeSlackLink linkId userId projectId = do
  affected <-
    Hasql.interpExecute
      $ [HI.sql|WITH request AS (
      SELECT request.id, event.team_id, event.payload #>> '{event,user}' AS slack_user_id
      FROM apis.slack_identity_requests request JOIN apis.slack_events event ON event.id = request.receipt_id
      JOIN apis.slack installation ON installation.team_id = event.team_id AND installation.project_id = #{projectId}
      JOIN projects.project_members member ON member.project_id = installation.project_id AND member.user_id = #{userId}
      JOIN users.users account ON account.id = member.user_id
      JOIN projects.projects project ON project.id = member.project_id
      WHERE request.id = #{linkId} AND request.expires_at > now() AND request.consumed_at IS NULL|]
      <> ProjectMembers.activeMembership
      <> [HI.sql|FOR UPDATE OF request
    ), identity AS (
      INSERT INTO apis.slack_identities (team_id, slack_user_id, user_id, project_id)
      SELECT team_id, slack_user_id, #{userId}, #{projectId} FROM request
      ON CONFLICT (team_id, slack_user_id) DO UPDATE SET project_id = EXCLUDED.project_id
      WHERE slack_identities.user_id = EXCLUDED.user_id
      RETURNING team_id, slack_user_id
    ) UPDATE apis.slack_identity_requests target SET consumed_at = now()
      FROM request JOIN identity USING (team_id, slack_user_id) WHERE target.id = request.id|]
  pure $ affected == 1


-- | Revalidate membership and the installation on every incoming investigation.
resolveSlackPrincipal :: DB es => Text -> Text -> Maybe Projects.ProjectId -> Eff es (Maybe SlackPrincipal)
resolveSlackPrincipal teamId slackUserId threadProject = Hasql.interpOne $ slackPrincipalSql teamId slackUserId threadProject


resolveSlackPrincipalTx :: Text -> Text -> Maybe Projects.ProjectId -> Tx.Transaction (Maybe SlackPrincipal)
resolveSlackPrincipalTx teamId slackUserId threadProject = Hasql.queryTx $ slackPrincipalSql teamId slackUserId threadProject


slackPrincipalSql :: Text -> Text -> Maybe Projects.ProjectId -> HI.Sql
slackPrincipalSql teamId slackUserId threadProject =
  [HI.sql|SELECT identity.user_id, member.project_id, ^{ProjectMembers.memberPermission} FROM apis.slack_identities identity
    JOIN projects.project_members member ON member.project_id = COALESCE(#{threadProject}, identity.project_id) AND member.user_id = identity.user_id
    JOIN users.users account ON account.id = identity.user_id
    JOIN projects.projects project ON project.id = member.project_id
    JOIN apis.slack installation ON installation.project_id = member.project_id AND installation.team_id = identity.team_id
    WHERE identity.team_id = #{teamId} AND identity.slack_user_id = #{slackUserId}|]
    <> ProjectMembers.activeMembership


-- | Proof comes from Slack's current channel membership, bound to a linked account.
slackChannelMember :: (DB es, HTTP.HTTP :> es) => Projects.ProjectId -> Projects.UserId -> SlackChannel -> Eff es Bool
slackChannelMember project user channel = do
  identities <- slackAudienceIdentities project user channel.teamId
  case nonEmpty identities of
    Nothing -> pure False
    Just ((_, token) :| _) -> members token (map fst identities) S.empty ""
  where
    members token users seen cursor = do
      response <-
        HTTP.getWith
          ( HTTP.defaults & Wreq.header "Authorization"
              .~ [encodeUtf8 $ "Bearer " <> token]
                & Wreq.param "channel"
              .~ [channel.channelId] & Wreq.param "limit"
              .~ ["200"] & Wreq.param "cursor"
              .~ [cursor]
          )
          "https://slack.com/api/conversations.members"
      case Aeson.eitherDecode (response ^. HTTP.responseBody) >>= Aeson.parseEither parsePage of
        Left _ -> pure False
        Right (current, next)
          | any (`elem` current) users -> pure True
          | T.null next || next `S.member` seen -> pure False
          | otherwise -> members token users (S.insert cursor seen) next
    parsePage = Aeson.withObject "Slack channel members" \value -> do
      ok <- value Aeson..: "ok"
      unless ok $ fail "Channel membership unavailable"
      users <- value Aeson..: "members"
      metadata <- value Aeson..:? "response_metadata"
      cursor <- maybe (pure "") (\object -> object Aeson..:? "next_cursor" Aeson..!= "") metadata
      pure (users :: [Text], T.strip cursor)


slackDirectMessageOwner :: (DB es, HTTP.HTTP :> es) => Projects.ProjectId -> Projects.UserId -> Text -> Text -> Text -> Eff es Bool
slackDirectMessageOwner project member team user channel = do
  identities <- slackAudienceIdentities project member team
  case lookup user identities of
    Nothing -> pure False
    Just token -> do
      response <-
        HTTP.getWith
          (HTTP.defaults & Wreq.header "Authorization" .~ [encodeUtf8 $ "Bearer " <> token] & Wreq.param "channel" .~ [channel])
          "https://slack.com/api/conversations.info"
      pure
        $ fromRight False
        $ Aeson.eitherDecode (response ^. HTTP.responseBody)
        >>= Aeson.parseEither
          ( Aeson.withObject "Slack direct message" \value -> do
              ok <- value Aeson..: "ok"
              info <- value Aeson..: "channel"
              direct <- info Aeson..: "is_im"
              peer <- info Aeson..: "user"
              identifier <- info Aeson..: "id"
              pure $ ok && direct && peer == user && identifier == channel
          )


slackAudienceIdentities :: DB es => Projects.ProjectId -> Projects.UserId -> Text -> Eff es [(Text, Text)]
slackAudienceIdentities project user team =
  Hasql.interp @[(Text, Text)]
    $ [HI.sql|SELECT identity.slack_user_id, installation.bot_token FROM apis.slack_identities identity
      JOIN projects.project_members member ON member.user_id = identity.user_id AND member.project_id = #{project}
      JOIN users.users account ON account.id = identity.user_id
      JOIN projects.projects project ON project.id = member.project_id
      JOIN apis.slack installation ON installation.project_id = member.project_id AND installation.team_id = identity.team_id
      WHERE identity.team_id = #{team} AND identity.user_id = #{user}|]
    <> activeMembership


slackThreadProject :: DB es => Text -> Text -> Text -> Eff es (Maybe Projects.ProjectId)
slackThreadProject teamId channelId threadTs =
  fmap HI.getOneColumn
    <$> Hasql.interpOne
      [HI.sql|SELECT project_id FROM (
    SELECT episode.project_id, 0 AS priority FROM apis.slack_incident_roots root
    JOIN apis.incident_episodes episode ON episode.id = root.episode_id
    WHERE root.team_id = #{teamId} AND root.channel_id = #{channelId} AND root.message_ts = #{threadTs}
    UNION ALL
    SELECT project_id, 1 AS priority FROM apis.slack_investigation_threads
    WHERE team_id = #{teamId} AND channel_id = #{channelId} AND thread_ts = #{threadTs}
  ) binding ORDER BY priority LIMIT 1|]


bindSlackInvestigation :: DB es => SlackPrincipal -> Text -> Text -> Text -> Eff es Bool
bindSlackInvestigation principal teamId channelId threadTs = do
  result <-
    Hasql.interpOne @(HI.OneColumn Bool)
      $ [HI.sql|INSERT INTO apis.slack_investigation_threads (team_id, channel_id, thread_ts, project_id)
      SELECT #{teamId}, #{channelId}, #{threadTs}, member.project_id FROM projects.project_members member
      JOIN projects.projects project ON project.id = member.project_id
      JOIN users.users account ON account.id = member.user_id
      JOIN apis.slack installation ON installation.project_id = project.id AND installation.team_id = #{teamId}
      WHERE member.project_id = #{principal.projectId} AND member.user_id = #{principal.userId}|]
      <> ProjectMembers.activeMembership
      <> [HI.sql|ON CONFLICT (team_id, channel_id, thread_ts) DO UPDATE SET thread_ts = EXCLUDED.thread_ts
      WHERE slack_investigation_threads.project_id = EXCLUDED.project_id RETURNING TRUE|]
  pure $ isJust result


newtype SlackSessionTitle = SlackSessionTitle Text
  deriving stock (Eq, Show)
  deriving newtype (AE.ToJSON)


-- $setup
-- >>> import Data.Aeson qualified as Aeson
-- >>> import Data.Aeson.Types qualified as Aeson
-- >>> import Data.Text qualified as T
-- >>> import Relude


-- | Slack session titles contain 1–200 characters and no null bytes.
-- >>> let title :: Maybe SlackSessionTitle; title = mkSlackSessionTitle "Checkout"
-- >>> fmap slackSessionTitleText title
-- Just "Checkout"
-- >>> map (isNothing . mkSlackSessionTitle) ["", " ", T.replicate 201 "x", "a\NULb"]
-- [True,True,True,True]
-- >>> (Aeson.decode . Aeson.encode =<< title) == title
-- True
mkSlackSessionTitle :: Text -> Maybe SlackSessionTitle
mkSlackSessionTitle value = SlackSessionTitle value <$ guard (not (T.null $ T.strip value) && T.length value <= 200 && not (T.any (== '\NUL') value))


slackSessionTitleText :: SlackSessionTitle -> Text
slackSessionTitleText (SlackSessionTitle value) = value


instance Aeson.FromJSON SlackSessionTitle where
  parseJSON = Aeson.withText "Slack session title" $ maybe (fail "Enter 1–200 characters without null bytes") pure . mkSlackSessionTitle


instance HI.DecodeValue SlackSessionTitle where
  decodeValue = refineText "Slack session title" mkSlackSessionTitle


data SlackTitleChange = SlackTitleChange {projectId :: Projects.ProjectId, channelId :: Text, threadTs :: Text, title :: SlackSessionTitle}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | Only a linked current member can update a thread; return newly accepted titles.
recordSlackSessionEventTx :: Text -> Text -> Tx.Transaction [SlackTitleChange]
recordSlackSessionEventTx teamId eventId =
  Hasql.queryTx
    $ [HI.sql|WITH changed AS (UPDATE apis.slack_investigation_threads thread
    SET stopped_through = CASE WHEN receipt.payload->'event'->>'type' = 'agent_session_stopped'
          THEN GREATEST(thread.stopped_through, (receipt.payload->'event'->>'event_ts')::numeric) ELSE thread.stopped_through END,
        title = CASE WHEN receipt.payload->'event'->>'type' = 'agent_session_title_changed'
          THEN receipt.payload->'event'->>'title' ELSE thread.title END,
        title_event_ts = CASE WHEN receipt.payload->'event'->>'type' = 'agent_session_title_changed'
          THEN (receipt.payload->'event'->>'event_ts')::numeric ELSE thread.title_event_ts END
    FROM apis.slack_events receipt
    JOIN apis.slack_identities identity ON identity.team_id = receipt.team_id AND identity.slack_user_id = receipt.payload->'event'->>'user'
    JOIN projects.project_members member ON member.user_id = identity.user_id
    JOIN users.users account ON account.id = member.user_id
    JOIN projects.projects project ON project.id = member.project_id
    JOIN apis.slack installation ON installation.project_id = member.project_id AND installation.team_id = receipt.team_id
    WHERE receipt.team_id = #{teamId} AND receipt.event_id = #{eventId}
      AND receipt.payload->'event'->>'type' IN ('agent_session_stopped', 'agent_session_title_changed')
      AND (receipt.payload->'event'->>'type' <> 'agent_session_title_changed' OR receipt.payload->'event'->>'team_id' = receipt.team_id)
      AND thread.team_id = receipt.team_id AND thread.project_id = member.project_id
      AND thread.channel_id = receipt.payload->'event'->>'channel'
      AND thread.thread_ts = receipt.payload->'event'->>'thread_ts'|]
    <> ProjectMembers.activeMembership
    <> [HI.sql| AND (receipt.payload->'event'->>'type' <> 'agent_session_title_changed'
      OR thread.title_event_ts IS NULL OR thread.title_event_ts < (receipt.payload->'event'->>'event_ts')::numeric)
      RETURNING thread.project_id, thread.channel_id, thread.thread_ts, thread.title,
        receipt.payload->'event'->>'type' AS kind)
      SELECT project_id, channel_id, thread_ts, title FROM changed WHERE kind = 'agent_session_title_changed'|]


slackThreadTitle :: DB es => Projects.ProjectId -> Text -> Text -> Text -> Eff es (Maybe SlackSessionTitle)
slackThreadTitle pid team channel thread =
  (HI.getOneColumn =<<)
    <$> Hasql.interpOne @(HI.OneColumn (Maybe SlackSessionTitle))
      [HI.sql|SELECT title FROM apis.slack_investigation_threads
      WHERE project_id = #{pid} AND team_id = #{team} AND channel_id = #{channel} AND thread_ts = #{thread}|]


slackInvestigationStopped :: DB es => Projects.ProjectId -> Text -> Text -> Text -> Text -> Eff es Bool
slackInvestigationStopped pid teamId channelId threadTs messageTs = do
  stopped <-
    Hasql.interpOne @(HI.OneColumn Bool)
      [HI.sql|SELECT TRUE FROM apis.slack_investigation_threads
      WHERE project_id = #{pid} AND team_id = #{teamId} AND channel_id = #{channelId}
        AND thread_ts = #{threadTs} AND stopped_through >= #{messageTs}::text::numeric|]
  pure $ isJust stopped


data SlackInstall = SlackInstall {projectId :: Projects.ProjectId, onboarding :: Bool}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | Installation modifies credentials shared by the whole project. Check current
-- admin membership, rather than the browser session's cached project list.
createSlackInstall :: DB es => UUIDId "slack_install" -> Projects.UserId -> Projects.ProjectId -> Bool -> Eff es Bool
createSlackInstall stateId userId projectId onboarding = createSlackAuthorization stateId userId projectId $ WorkspaceConsent onboarding


createSlackEvidenceConsent :: DB es => UUIDId "slack_install" -> Projects.UserId -> Projects.ProjectId -> Text -> SlackPKCE -> Eff es Bool
createSlackEvidenceConsent stateId userId projectId slackUserId verifier = createSlackAuthorization stateId userId projectId $ PersonalConsent slackUserId verifier


data SlackConsentPurpose = WorkspaceConsent Bool | PersonalConsent Text SlackPKCE


createSlackAuthorization :: DB es => UUIDId "slack_install" -> Projects.UserId -> Projects.ProjectId -> SlackConsentPurpose -> Eff es Bool
createSlackAuthorization stateId userId projectId purpose = do
  let (onboarding, slackUser, verifier) = case purpose of
        WorkspaceConsent requestedOnboarding -> (requestedOnboarding, Nothing, Nothing)
        PersonalConsent requestedUser pkce -> (False, Just requestedUser, Just $ slackPKCEVerifier pkce)
  affected <-
    withSlackCredentialLock projectId userId
      . fmap HI.getRowsAffected
      . Hasql.queryTx
      $ [HI.sql|WITH expired AS (DELETE FROM apis.slack_install_requests WHERE project_id = #{projectId} AND user_id = #{userId} AND expires_at <= now())
      INSERT INTO apis.slack_install_requests (id, user_id, project_id, onboarding, team_id, slack_user_id, code_verifier)
      SELECT #{stateId}, #{userId}, #{projectId}, #{onboarding}, identity.team_id, identity.slack_user_id, #{verifier}
      FROM projects.project_members member
      JOIN projects.projects project ON project.id = member.project_id
      JOIN users.users account ON account.id = member.user_id
      LEFT JOIN apis.slack installation ON installation.project_id = member.project_id
      LEFT JOIN apis.slack_identities identity ON identity.team_id = installation.team_id
        AND identity.slack_user_id = #{slackUser} AND identity.user_id = member.user_id
      WHERE member.project_id = #{projectId} AND member.user_id = #{userId}
        AND ((#{slackUser}::text IS NULL AND ^{ProjectMembers.memberPermission} = ^{enumLit ProjectMembers.PAdmin})
          OR (#{slackUser}::text IS NOT NULL AND identity.slack_user_id IS NOT NULL))|]
      <> ProjectMembers.activeMembership
  pure $ affected == 1


data SlackAuthorization = WorkspaceAuthorization SlackInstall | EvidenceAuthorization SlackEvidenceConsent


data SlackEvidenceConsent = SlackEvidenceConsent
  { id :: UUIDId "slack_install"
  , projectId :: Projects.ProjectId
  , userId :: Projects.UserId
  , teamId :: Text
  , slackUserId :: Text
  , verifier :: SlackPKCE
  }


newtype SlackPKCE = SlackPKCE Text
  deriving newtype (HI.EncodeValue)


instance HI.DecodeValue SlackPKCE where
  decodeValue = refineText "OAuth PKCE verifier" \text -> SlackPKCE text <$ guard (T.length text >= 43 && T.length text <= 128 && T.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-._~" :: String)) text)


newSlackPKCE :: UUID.UUIDEff :> es => Eff es SlackPKCE
newSlackPKCE = SlackPKCE . foldMap UUID.toText <$> replicateM 2 UUID.genUUID


slackPKCEVerifier :: SlackPKCE -> Text
slackPKCEVerifier (SlackPKCE text) = text


slackPKCEChallenge :: SlackPKCE -> Text
slackPKCEChallenge verifier = T.dropWhileEnd (== '=') $ extractBase64 $ B64URL.encodeBase64 $ BA.convert (hash (encodeUtf8 (slackPKCEVerifier verifier) :: ByteString) :: Digest SHA256)


-- | Claim once before contacting Slack. Keep personal receipts until the grant is
-- saved so a disconnect during exchange can invalidate the in-flight consent.
consumeSlackAuthorization :: DB es => UUIDId "slack_install" -> Projects.UserId -> Eff es (Maybe SlackAuthorization)
consumeSlackAuthorization stateId userId = do
  request <-
    Hasql.interpOne @(Projects.ProjectId, Bool, Maybe Text, Maybe Text, Maybe SlackPKCE)
      $ [HI.sql|UPDATE apis.slack_install_requests request SET consumed_at = now()
    FROM projects.project_members member, projects.projects project, users.users account
    WHERE request.id = #{stateId} AND request.user_id = #{userId} AND request.expires_at > now()
      AND request.consumed_at IS NULL
      AND member.project_id = request.project_id AND member.user_id = request.user_id
      AND project.id = member.project_id AND account.id = member.user_id
      AND ((request.team_id IS NULL AND ^{ProjectMembers.memberPermission} = ^{enumLit ProjectMembers.PAdmin})
        OR EXISTS (SELECT 1 FROM apis.slack_identities identity JOIN apis.slack installation
          ON installation.team_id = identity.team_id AND installation.project_id = request.project_id
          WHERE identity.team_id = request.team_id AND identity.slack_user_id = request.slack_user_id AND identity.user_id = request.user_id))|]
      <> ProjectMembers.activeMembership
      <> [HI.sql| RETURNING request.project_id, request.onboarding, request.team_id, request.slack_user_id, request.code_verifier |]
  pure $ request >>= \case
    (pid, onboarding, Nothing, Nothing, Nothing) -> Just $ WorkspaceAuthorization $ SlackInstall pid onboarding
    (pid, _, Just team, Just slackUser, Just verifier) -> Just $ EvidenceAuthorization $ SlackEvidenceConsent stateId pid userId team slackUser verifier
    _ -> Nothing


saveSlackEvidenceGrant :: (DB es, UUID.UUIDEff :> es) => ByteString -> SlackEvidenceConsent -> SlackUserGrant -> Eff es (Either Secrets.SecretError Bool)
saveSlackEvidenceGrant key consent grant = runExceptT do
  (token, refresh, expiresAt) <- ExceptT $ sealSlackGrant key grant
  affected <-
    lift
      $ withSlackCredentialLock consent.projectId consent.userId
      . fmap HI.getRowsAffected
      . Hasql.queryTx
      $ [HI.sql|WITH consent AS (
      DELETE FROM apis.slack_install_requests request
      USING projects.project_members member, projects.projects project, users.users account, apis.slack installation, apis.slack_identities identity
      WHERE request.id = #{consent.id} AND request.user_id = #{consent.userId} AND request.project_id = #{consent.projectId}
        AND request.team_id = #{grant.teamId} AND request.slack_user_id = #{grant.slackUserId}
        AND request.consumed_at IS NOT NULL AND request.expires_at > now()
        AND installation.project_id = request.project_id AND installation.team_id = request.team_id
        AND identity.team_id = request.team_id AND identity.slack_user_id = request.slack_user_id AND identity.user_id = request.user_id
        AND member.project_id = request.project_id AND member.user_id = request.user_id
        AND project.id = member.project_id AND account.id = member.user_id|]
      <> ProjectMembers.activeMembership
      <> [HI.sql|RETURNING request.project_id, request.user_id, request.team_id, request.slack_user_id
    ) INSERT INTO apis.slack_user_credentials (project_id, user_id, team_id, slack_user_id, access_token, refresh_token, expires_at, scopes)
      SELECT project_id, user_id, team_id, slack_user_id, #{token}, #{refresh}, #{expiresAt}, #{grant.scopes} FROM consent
      ON CONFLICT (project_id, user_id, team_id, slack_user_id) DO UPDATE SET
        access_token = EXCLUDED.access_token, refresh_token = EXCLUDED.refresh_token, expires_at = EXCLUDED.expires_at, scopes = EXCLUDED.scopes, refresh_state = #{Aeson RefreshIdle}|]
  pure $ affected == 1


sealSlackGrant :: UUID.UUIDEff :> es => ByteString -> SlackUserGrant -> Eff es (Either Secrets.SecretError (Text, Maybe Text, Maybe UTCTime))
sealSlackGrant key grant = runExceptT do
  token <- ExceptT $ Secrets.encryptSecret key $ encodeUtf8 grant.accessToken
  let (refreshToken, expiresAt) = case grant.lifetime of
        NonExpiring -> (Nothing, Nothing)
        Rotating refresh expires -> (Just refresh, Just expires)
  refresh <- traverse (ExceptT . Secrets.encryptSecret key . encodeUtf8) refreshToken
  pure (token, refresh, expiresAt)


data SlackEvidenceSubject = SlackEvidenceSubject {projectId :: Projects.ProjectId, userId :: Projects.UserId, teamId :: Text, slackUserId :: Text}
  deriving stock (Generic)
  deriving anyclass (Aeson.ToJSON, HI.DecodeRow)


data SlackCredentialFailure = SlackNotConnected | SlackAccountAmbiguous | SlackRefreshPending UTCTime | SlackRefreshUncertain | SlackRefreshRevoked | SlackRefreshStorageFailure Secrets.SecretError
  deriving stock (Eq, Show)


memberSlackEvidenceSubject :: DB es => Projects.ProjectId -> Projects.UserId -> Eff es (Either SlackCredentialFailure SlackEvidenceSubject)
memberSlackEvidenceSubject project user = do
  candidates <-
    Hasql.interp @[SlackEvidenceSubject]
      [HI.sql|SELECT credential.project_id, credential.user_id, credential.team_id, credential.slack_user_id
    FROM apis.slack_user_credentials credential
    JOIN apis.slack installation ON installation.project_id = credential.project_id AND installation.team_id = credential.team_id
    JOIN apis.slack_identities identity ON identity.team_id = credential.team_id AND identity.slack_user_id = credential.slack_user_id AND identity.user_id = credential.user_id
    WHERE credential.project_id = #{project} AND credential.user_id = #{user} LIMIT 2|]
  pure $ case candidates of
    [subject] -> Right subject
    [] -> Left SlackNotConnected
    _ -> Left SlackAccountAmbiguous


data SlackRefreshState = RefreshIdle | RefreshClaimed UUID.UUID UTCTime | RefreshUncertain UUID.UUID UTCTime
  deriving stock (Eq, Generic)
  deriving anyclass (Aeson.FromJSON, Aeson.ToJSON)


data SlackCredentialSnapshot = SlackCredentialSnapshot {version :: Text, refreshState :: SlackRefreshState, grant :: SlackUserGrant}


resolveSlackEvidenceGrant :: (DB es, HTTP.HTTP :> es, Time.Time :> es, UUID.UUIDEff :> es) => ByteString -> Text -> Text -> SlackEvidenceSubject -> Eff es (Either SlackCredentialFailure SlackUserGrant)
resolveSlackEvidenceGrant key clientId clientSecret subject = do
  now <- Time.currentTime
  credential <- readSlackCredential key subject
  case credential of
    Nothing -> pure $ Left SlackNotConnected
    Just snapshot -> case snapshot.grant.lifetime of
      NonExpiring -> pure $ Right snapshot.grant
      Rotating refresh expires
        | expires > addUTCTime 60 now -> pure $ Right snapshot.grant
        | otherwise -> case snapshot.refreshState of
            RefreshIdle -> refreshCredential now snapshot refresh
            RefreshClaimed _ started -> current $ if now < addUTCTime 120 started then SlackRefreshPending (addUTCTime 120 started) else SlackRefreshUncertain
            RefreshUncertain{} -> current SlackRefreshUncertain
  where
    refreshCredential now snapshot refresh = do
      owner <- UUID.genUUID
      let claimedState = RefreshClaimed owner now
          claimed = snapshot{refreshState = claimedState}
          uncertain = void $ changeSlackRefreshState subject claimed $ RefreshUncertain owner now
      acquired <- changeSlackRefreshState subject snapshot claimedState
      if not acquired
        then current $ SlackRefreshPending $ addUTCTime 1 now
        else
          ( do
              response <-
                Slack.withRateLimits subject.teamId (Slack.exchangeUserToken clientId clientSecret $ Slack.RefreshUserToken $ Slack.SlackTokenRefresh subject.teamId subject.slackUserId snapshot.grant.scopes refresh)
                  `Exception.catch` \(err :: Slack.SlackRateLimited) -> do
                    void $ changeSlackRefreshState subject claimed RefreshIdle
                    Exception.throwIO err
              case response of
                Left Slack.OAuthRevoked -> do
                  removed <- withSlackCredentialLock subject.projectId subject.userId $ Hasql.queryTx @HI.RowsAffected $ [HI.sql|DELETE FROM apis.slack_user_credentials target|] <> slackCredentialVersionSql subject claimed
                  if HI.getRowsAffected removed == 1 then pure $ Left SlackRefreshRevoked else current SlackRefreshRevoked
                Left _ -> uncertain >> current SlackRefreshUncertain
                Right grant -> do
                  sealed <- sealSlackGrant key grant
                  case sealed of
                    Left failure -> uncertain $> Left (SlackRefreshStorageFailure failure)
                    Right (token, nextRefresh, expiresAt) -> do
                      withSlackCredentialLock subject.projectId subject.userId
                        . Hasql.executeTx
                        $ [HI.sql|UPDATE apis.slack_user_credentials target SET access_token = #{token}, refresh_token = #{nextRefresh}, expires_at = #{expiresAt}, scopes = #{grant.scopes}, refresh_state = #{Aeson RefreshIdle}|]
                        <> slackCredentialVersionSql subject claimed
                      current SlackNotConnected
          )
            `Exception.onException` uncertain
    current failure = do
      now <- Time.currentTime
      credential <- readSlackCredential key subject
      pure $ case credential of
        Nothing -> Left SlackNotConnected
        Just snapshot -> if usableSlackGrant now snapshot.grant then Right snapshot.grant else Left failure


changeSlackRefreshState :: DB es => SlackEvidenceSubject -> SlackCredentialSnapshot -> SlackRefreshState -> Eff es Bool
changeSlackRefreshState subject snapshot next = withSlackCredentialLock subject.projectId subject.userId do
  affected <- Hasql.queryTx @HI.RowsAffected $ [HI.sql|UPDATE apis.slack_user_credentials target SET refresh_state = #{Aeson next}|] <> slackCredentialVersionSql subject snapshot
  pure $ HI.getRowsAffected affected == 1


slackCredentialVersionSql :: SlackEvidenceSubject -> SlackCredentialSnapshot -> HI.Sql
slackCredentialVersionSql subject snapshot =
  [HI.sql| WHERE target.project_id = #{subject.projectId} AND target.user_id = #{subject.userId} AND target.team_id = #{subject.teamId} AND target.slack_user_id = #{subject.slackUserId}
    AND target.access_token = #{snapshot.version} AND target.refresh_state = #{Aeson snapshot.refreshState}
    AND EXISTS (SELECT 1|]
    <> slackCredentialScopeSql subject
    <> [HI.sql|)|]


getSlackEvidenceGrant :: (DB es, Time.Time :> es) => ByteString -> Projects.ProjectId -> Projects.UserId -> Text -> Text -> Eff es (Maybe SlackUserGrant)
getSlackEvidenceGrant key pid userId teamId slackUserId = do
  now <- Time.currentTime
  credential <- readSlackCredential key $ SlackEvidenceSubject pid userId teamId slackUserId
  pure $ (.grant) <$> (credential >>= \snapshot -> snapshot <$ guard (usableSlackGrant now snapshot.grant))


usableSlackGrant :: UTCTime -> SlackUserGrant -> Bool
usableSlackGrant now grant = case grant.lifetime of
  NonExpiring -> True
  Rotating _ expires -> expires > now


readSlackCredential :: DB es => ByteString -> SlackEvidenceSubject -> Eff es (Maybe SlackCredentialSnapshot)
readSlackCredential key subject = do
  stored <-
    Hasql.interpOne @(Text, Maybe Text, Maybe UTCTime, V.Vector Text, Aeson SlackRefreshState)
      $ [HI.sql|SELECT credential.access_token, credential.refresh_token, credential.expires_at, credential.scopes, credential.refresh_state|]
      <> slackCredentialScopeSql subject
  pure $ stored >>= \(token, refresh, expiresAt, scopes, Aeson refreshState) -> do
    accessToken <- decodeUtf8 <$> rightToMaybe (Secrets.decryptSecret key token)
    refreshToken <- traverse (fmap decodeUtf8 . rightToMaybe . Secrets.decryptSecret key) refresh
    lifetime <- case (refreshToken, expiresAt) of
      (Nothing, Nothing) -> Just NonExpiring
      (Just refreshValue, Just expiry) -> Just $ Rotating refreshValue expiry
      _ -> Nothing
    pure $ SlackCredentialSnapshot token refreshState $ SlackUserGrant subject.teamId subject.slackUserId accessToken lifetime scopes


slackCredentialScopeSql :: SlackEvidenceSubject -> HI.Sql
slackCredentialScopeSql subject =
  [HI.sql| FROM apis.slack_user_credentials credential
      JOIN apis.slack installation ON installation.project_id = credential.project_id AND installation.team_id = credential.team_id
      JOIN apis.slack_identities identity ON identity.team_id = credential.team_id AND identity.slack_user_id = credential.slack_user_id AND identity.user_id = credential.user_id
      JOIN projects.project_members member ON member.project_id = credential.project_id AND member.user_id = credential.user_id
      JOIN projects.projects project ON project.id = member.project_id JOIN users.users account ON account.id = member.user_id
      WHERE credential.project_id = #{subject.projectId} AND credential.user_id = #{subject.userId} AND credential.team_id = #{subject.teamId} AND credential.slack_user_id = #{subject.slackUserId}|]
    <> ProjectMembers.activeMembership


revokeSlackEvidence :: DB es => Projects.ProjectId -> Projects.UserId -> Eff es ()
revokeSlackEvidence pid userId = Hasql.transaction TxS.ReadCommitted TxS.Write $ revokeSlackEvidenceTx pid userId MemberGrants


data SlackGrantSelection = MemberGrants | SlackUserGrants Text (V.Vector Text)


revokeSlackEvidenceTx :: Projects.ProjectId -> Projects.UserId -> SlackGrantSelection -> Tx.Transaction ()
revokeSlackEvidenceTx pid userId selection = withSlackCredentialLockTx pid userId do
  let selected = case selection of
        MemberGrants -> [HI.sql|TRUE|]
        SlackUserGrants team users -> [HI.sql|team_id = #{team} AND slack_user_id = ANY(#{users})|]
  Hasql.executeTx
    $ [HI.sql|WITH pending AS (DELETE FROM apis.slack_install_requests WHERE project_id = #{pid} AND user_id = #{userId} AND team_id IS NOT NULL AND (|]
    <> selected
    <> [HI.sql|)) DELETE FROM apis.slack_user_credentials WHERE project_id = #{pid} AND user_id = #{userId} AND (|]
    <> selected
    <> [HI.sql|)|]


-- Finish the receipt with the cleanup so a retry cannot revoke a later consent.
recordSlackTokenRevocation :: DB es => Text -> Text -> V.Vector Text -> Eff es ()
recordSlackTokenRevocation team eventId users = Hasql.transaction TxS.ReadCommitted TxS.Write do
  receipts <-
    Hasql.queryTx @[UUIDId "slack_event"]
      [HI.sql|SELECT id FROM apis.slack_events WHERE team_id = #{team} AND event_id = #{eventId}
      AND processed_at IS NULL AND payload #>> '{event,type}' = 'tokens_revoked'
      AND COALESCE(payload #> '{event,tokens,oauth}', '[]'::jsonb) = #{Aeson $ Aeson.toJSON users}
      FOR UPDATE|]
  for_ receipts \receipt -> do
    members <-
      Hasql.queryTx @[(Projects.ProjectId, Projects.UserId)]
        [HI.sql|SELECT project_id, user_id FROM (
        SELECT project_id, user_id FROM apis.slack_user_credentials WHERE team_id = #{team} AND slack_user_id = ANY(#{users})
        UNION SELECT project_id, user_id FROM apis.slack_install_requests WHERE team_id = #{team} AND slack_user_id = ANY(#{users})
      ) affected ORDER BY project_id, user_id|]
    for_ members \(pid, userId) -> revokeSlackEvidenceTx pid userId $ SlackUserGrants team users
    Hasql.executeTx [HI.sql|UPDATE apis.slack_events SET processed_at = now() WHERE id = #{receipt}|]


-- Separate statements give disconnect a fresh snapshot after an in-flight grant commits.
withSlackCredentialLock :: DB es => Projects.ProjectId -> Projects.UserId -> Tx.Transaction a -> Eff es a
withSlackCredentialLock pid userId = Hasql.transaction TxS.ReadCommitted TxS.Write . withSlackCredentialLockTx pid userId


withSlackCredentialLockTx :: Projects.ProjectId -> Projects.UserId -> Tx.Transaction a -> Tx.Transaction a
withSlackCredentialLockTx pid userId action = do
  void $ Hasql.queryTx @[HI.OneColumn Projects.UserId] [HI.sql|SELECT user_id FROM projects.project_members WHERE project_id = #{pid} AND user_id = #{userId} FOR UPDATE|]
  action


-- | OAuth-time Slack credentials + the channel the app was installed to.
--
-- @channelId@ and @channelName@ record the channel the user picked during
-- OAuth. @webhookUrl@ is the channel-bound incoming webhook Slack issues at
-- install time — POSTing to it delivers to that exact channel without
-- requiring the bot user to be a member. That's the only path that works for
-- private channels unless the user manually @/invite@s the bot.
--
-- Alert routing to this channel uses @webhookUrl@; routing to any additional
-- channels the user adds (via /here or the dropdown) uses chat.postMessage
-- with @botToken@ and does require bot membership. Both transports accept
-- thread_ts; only chat.postMessage returns the timestamp for a new root.
data SlackData = SlackData
  { projectId :: Projects.ProjectId
  , teamId :: Text
  , teamName :: Maybe Text
  , botToken :: Text
  , channelId :: Text
  , channelName :: Maybe Text
  , webhookUrl :: Maybe Text
  , scopes :: Maybe (V.Vector Text)
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (HI.DecodeRow, NFData)
  deriving (AE.FromJSON) via DAE.Snake SlackData


slackAgentScopesGranted :: SlackData -> Bool
slackAgentScopesGranted installation = maybe False (\grants -> all (`elem` grants) (["assistant:write", "chat:write"] :: [Text])) installation.scopes


insertAccessToken :: DB es => Projects.ProjectId -> Text -> Text -> Text -> Text -> Text -> Text -> Maybe (V.Vector Text) -> Eff es Int64
insertAccessToken pid teamId channelId teamName botToken channelName webhookUrl scopes =
  Hasql.interpExecute
    [HI.sql|INSERT INTO apis.slack
               (project_id, team_id, channel_id, team_name, bot_token, channel_name, webhook_url, scopes)
               VALUES (#{pid},#{teamId},#{channelId},#{teamName},#{botToken},#{channelName},#{webhookUrl},#{scopes})
               ON CONFLICT (project_id)
               DO UPDATE SET team_id = EXCLUDED.team_id, channel_id = EXCLUDED.channel_id, team_name = EXCLUDED.team_name, bot_token = EXCLUDED.bot_token, channel_name = EXCLUDED.channel_name, webhook_url = EXCLUDED.webhook_url, scopes = EXCLUDED.scopes |]


-- | Column order must match 'SlackData''s field order — 'HI.DecodeRow' is positional.
selectSlack :: HI.Sql
selectSlack = [HI.sql|SELECT project_id, team_id, team_name, bot_token, channel_id, channel_name, webhook_url, scopes FROM apis.slack |]


getProjectSlackData :: DB es => Projects.ProjectId -> Eff es (Maybe SlackData)
getProjectSlackData pid = Hasql.interpOne (selectSlack <> [HI.sql|WHERE project_id = #{pid}|])


getSlackDataByTeamId :: DB es => Text -> Eff es (Maybe SlackData)
getSlackDataByTeamId teamId = Hasql.interpOne (selectSlack <> [HI.sql|WHERE team_id = #{teamId}|])


-- | Change one project's default channel. An incoming webhook is tied to its
-- installation channel, so moving the default clears it and uses the bot API.
updateSlackDefaultChannel :: DB es => Projects.ProjectId -> Text -> Maybe Text -> Eff es Int64
updateSlackDefaultChannel pid channelId channelName =
  Hasql.interpExecute
    [HI.sql|UPDATE apis.slack SET channel_id = #{channelId}, channel_name = #{channelName},
      webhook_url = CASE WHEN channel_id = #{channelId} THEN webhook_url ELSE NULL END
      WHERE project_id = #{pid}|]


data DiscordData = DiscordData
  { projectId :: Projects.ProjectId
  , guildId :: Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (HI.DecodeRow, NFData)
  deriving (AE.FromJSON) via DAE.Snake DiscordData


insertDiscordData :: DB es => Projects.ProjectId -> Text -> Eff es Int64
insertDiscordData pid guildId =
  Hasql.interpExecute
    [HI.sql|INSERT INTO apis.discord
               (project_id, guild_id)
               VALUES (#{pid},#{guildId})
               ON CONFLICT (project_id)
               DO UPDATE SET guild_id = EXCLUDED.guild_id |]


selectDiscord :: HI.Sql
selectDiscord = [HI.sql|SELECT project_id, guild_id FROM apis.discord |]


getDiscordData :: DB es => Text -> Eff es (Maybe DiscordData)
getDiscordData guildId = Hasql.interpOne (selectDiscord <> [HI.sql|WHERE guild_id = #{guildId} AND ^{liveProjectSql "apis.discord.project_id"}|])


getDiscordDataByProjectId :: DB es => Projects.ProjectId -> Eff es (Maybe DiscordData)
getDiscordDataByProjectId pid = Hasql.interpOne (selectDiscord <> [HI.sql|WHERE project_id = #{pid}|])


data Channel = Channel
  { channelName :: Text
  , channelId :: Text
  , channelType :: Maybe Int
  }
  deriving (Generic, Show)
  deriving
    (AE.FromJSON, AE.ToJSON)
    via AE.CustomJSON '[AE.OmitNothingFields, AE.FieldLabelModifier '[AE.StripPrefix "channel", AE.CamelToSnake]] Channel


-- | 'Nothing' when Discord gave no list; the cause is logged here. A 429 is routine: Discord limits this
-- route per guild and a burst of page loads trips it (2026-12-17), so it must not fail the page that asked.
getDiscordChannels :: (HTTP.HTTP :> es, Log :> es) => Text -> Text -> Eff es (Maybe [Channel])
getDiscordChannels token guildId =
  Exception.try (HTTP.getWith (Wreq.defaults & Wreq.header "Authorization" .~ [encodeUtf8 $ "Bot " <> token]) (toString $ "https://discord.com/api/v10/guilds/" <> guildId <> "/channels")) >>= \case
    Left (HttpExceptionRequest _ (StatusCodeException r _)) | statusCode (responseStatus r) == 429 -> Nothing <$ Log.logInfo "Discord rate-limited the channel list" guildId
    Left err -> Nothing <$ Log.logAttention "Discord channel list failed" (guildId, show @Text err)
    Right r -> either (\err -> Nothing <$ Log.logAttention "Error decoding discord channels response" (guildId, err)) (pure . Just) $ Aeson.eitherDecode (r ^. Wreq.responseBody)


data DiscordChannelRefusal = DiscordUnverifiable | ForeignDiscordChannels (NonEmpty Text)
  deriving stock (Eq, Show)


instance Refusal DiscordChannelRefusal where
  refusalMessage = \case
    DiscordUnverifiable -> "Discord could not confirm the channels; try again in a moment."
    ForeignDiscordChannels ids -> "Not a channel of this project's Discord server: " <> T.intercalate ", " (toList ids)


-- | The submitted channel ids that are not channels of the project's installed guild (all of them
-- without an install). Alerts post with the operator's bot token, so an unbound id would reach any
-- guild the bot belongs to. An unlistable guild refuses the save rather than trusting the ids.
foreignDiscordChannels :: (DB es, HTTP.HTTP :> es, Log :> es) => Text -> Projects.ProjectId -> [Text] -> Eff es (Maybe DiscordChannelRefusal)
foreignDiscordChannels _ _ [] = pure Nothing
foreignDiscordChannels token pid ids =
  getDiscordDataByProjectId pid
    >>= maybe (pure $ Just []) (getDiscordChannels token . (.guildId))
    <&> maybe (Just DiscordUnverifiable) \owned -> viaNonEmpty ForeignDiscordChannels (filter (`notElem` map (.channelId) owned) ids)


-- | Shared (d.title, d.id::text) dashboard lookup; each caller supplies the
-- platform-specific JOIN + WHERE fragment (Slack/Discord share the same shape).
dashboardsByProjectJoin :: DB es => HI.Sql -> Eff es [(Text, Text)]
dashboardsByProjectJoin joinWhere = Hasql.interp ([HI.sql|SELECT d.title, d.id::text FROM projects.dashboards d |] <> joinWhere)


getProjectDashboards :: DB es => Projects.ProjectId -> Eff es [(Text, Text)]
getProjectDashboards pid = dashboardsByProjectJoin [HI.sql|WHERE d.project_id = #{pid}|]


getDashboardsForDiscord :: DB es => Text -> Eff es [(Text, Text)]
getDashboardsForDiscord guildId = dashboardsByProjectJoin [HI.sql|JOIN apis.discord dd ON d.project_id = dd.project_id WHERE dd.guild_id = #{guildId} AND ^{liveProjectSql "d.project_id"}|]


-- | A workspace's receipts lose their message content once no project keeps it installed.
deleteSlackData :: DB es => Projects.ProjectId -> Eff es Int64
deleteSlackData pid =
  Hasql.interpScalar
    [HI.sql|WITH removed AS (DELETE FROM apis.slack WHERE project_id = #{pid} RETURNING team_id),
    redacted AS (^{redactSlackEventsSql uninstalled} RETURNING 1)
    SELECT count(*) FROM removed|]
  where
    uninstalled =
      [HI.sql|team_id IN (SELECT team_id FROM removed)
      AND NOT EXISTS (SELECT 1 FROM apis.slack other WHERE other.team_id = slack_events.team_id AND other.project_id <> #{pid})|]


-- | Retention for receipts received before the cutoff, unless unprocessed with a live job still reading them.
redactSlackEvents :: DB es => UTCTime -> Eff es Int64
redactSlackEvents cutoff =
  Hasql.interpExecute
    $ redactSlackEventsSql
      [HI.sql|received_at < #{cutoff} AND (processed_at IS NOT NULL OR NOT EXISTS (
        SELECT 1 FROM background_jobs job WHERE job.status IN ('queued', 'locked', 'retry')
          AND ((job.payload->>'tag' = 'ProcessSlackEvent' AND job.payload->>'contents' = slack_events.id::text)
            OR (job.payload->>'tag' = 'ResetSlackSession' AND job.payload->'contents'->>2 = slack_events.id::text))))|]


-- | Strip what users wrote (including a shortcut's quoted message). Identity and
-- routing fields stay: dedup, run provenance and thread joins still read them, and
-- @text@ stays as "" so stored human messages still decode.
redactSlackEventsSql :: HI.Sql -> HI.Sql
redactSlackEventsSql scope =
  [HI.sql|UPDATE apis.slack_events SET redacted_at = now(), payload = payload || jsonb_build_object('event',
    ((payload->'event') - #{content}::text[])
    || CASE WHEN payload->'event' ? 'text' THEN '{"text": ""}'::jsonb ELSE '{}'::jsonb END
    || CASE WHEN jsonb_typeof(payload #> '{event,shortcut,message}') = 'object'
      THEN jsonb_build_object('shortcut', jsonb_set(payload #> '{event,shortcut}', '{message}', (payload #> '{event,shortcut,message}') - #{content}::text[]))
      ELSE '{}'::jsonb END)
  WHERE redacted_at IS NULL AND jsonb_typeof(payload->'event') = 'object' AND ^{scope}|]
  where
    content = V.fromList @Text ["text", "blocks", "attachments", "files", "message", "previous_message"]


-- Slack Connect: a channel in Monoscope's own workspace shared with a customer project.

data SlackConnect = SlackConnect {channelId :: Text, channelName :: Text, teamId :: Maybe Text, companyDomain :: Maybe Text, invites :: [SlackConnectInvite]}
  deriving stock (Generic, Show)


data SlackConnectInvite = SlackConnectInvite {email :: Text, status :: InviteStatus, attempts :: Int, invitedAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | Where one person's invite stands. Stored as @status@ plus the column only its case has (migration 0297).
data InviteStatus = Invited Text | AlreadyMember | InviteFailed Text
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (Aeson.FromJSON)
  deriving (HI.DecodeValue) via HI.AsJsonb InviteStatus


-- | Why a sync could not finish; each case reads differently to the person who asked.
data SlackConnectFailure
  = BotTokenUnset
  | SlackRejected {method :: Text, code :: Text, neededScope :: Maybe Text}
  | MalformedReply Text
  | SlackUnavailable (Maybe UTCTime)
  | -- | The asker's address is not on this company channel's domain.
    OutsideCompany Text
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Aeson.ToJSON)


-- | The parts of a Slack Web API reply that Slack Connect reads.
data SlackReply = SlackReply {ok :: Bool, code :: Maybe Text, needed :: Maybe Text, channel :: Maybe ConnectChannel, channels :: Maybe [ConnectChannel], inviteId :: Maybe Text, responseMetadata :: Maybe SlackCursor}
  deriving stock (Generic)
  deriving (AE.FromJSON) via AE.CustomJSON '[AE.FieldLabelModifier '[AE.Rename "code" "error", AE.CamelToSnake]] SlackReply


data ConnectChannel = ConnectChannel {id :: Text, name :: Text, contextTeamId :: Maybe Text}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake ConnectChannel


newtype SlackCursor = SlackCursor {nextCursor :: Text}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake SlackCursor


-- | Failed invites are retried by later syncs until this many attempts; after that only an explicit resend tries again.
maxInviteAttempts :: Int
maxInviteAttempts = 5


-- | The project's channel, with the invites every project on that channel has sent.
getSlackConnect :: DB es => Projects.ProjectId -> Eff es (Maybe SlackConnect)
getSlackConnect pid = do
  channel <- Hasql.interpOne @(Text, Text, Maybe Text, Maybe Text) [HI.sql|SELECT channel_id, channel_name, team_id, company_domain FROM projects.slack_connect_channels WHERE project_id = #{pid}|]
  forM channel \(channelId, channelName, teamId, companyDomain) ->
    SlackConnect channelId channelName teamId companyDomain
      <$> Hasql.interp
        [HI.sql|SELECT DISTINCT ON (email) email, CASE status WHEN 'invited' THEN jsonb_build_object('tag', 'Invited', 'contents', invite_id)
                                          WHEN 'already_member' THEN jsonb_build_object('tag', 'AlreadyMember')
                                          ELSE jsonb_build_object('tag', 'InviteFailed', 'contents', error) END, attempts::bigint, invited_at
                FROM projects.slack_connect_invites JOIN projects.slack_connect_channels USING (project_id)
                WHERE channel_id = #{channelId} ORDER BY email, status = 'failed', invited_at DESC|]


-- | 'syncSlackConnect' with this server's bot and staff and the project's current members.
-- The demo project never gets a channel.
syncProjectSlackConnect :: (DB es, HTTP.HTTP :> es, Log :> es) => EnvConfig -> Projects.ProjectId -> Bool -> Maybe Text -> Eff es (Either SlackConnectFailure (Maybe SlackConnect))
syncProjectSlackConnect cfg pid create resend =
  ProjectsM.activeProjectById pid >>= \case
    Nothing -> pure $ Right Nothing
    Just project -> do
      -- Member emails are typed by an admin, unverified; a sign-in (a session) proves the address.
      users <- ProjectsM.usersByProjectId pid
      signedIn <- map HI.getOneColumn <$> Hasql.interp [HI.sql| SELECT DISTINCT user_id FROM users.persistent_sessions WHERE user_id = ANY(#{V.fromList $ map (.id) users}) |]
      let emails = [CI.original u.email | u <- users, u.id `elem` signedIn]
          -- The founder's: a member added later must not tie the project to their employer. Staff open and join customer projects.
          founder = find (not . T.isSuffixOf "@monoscope.tech" . T.toLower . CI.original . (.email)) users
          company = inferWorkDomain . CI.original . (.email) =<< mfilter ((`elem` signedIn) . (.id)) founder
      syncSlackConnect cfg.slackConnectBotToken (filter (not . T.null) cfg.slackConnectTeamUserIds) pid company project.title (create && pid /= ProjectsM.demoProjectId) emails resend


-- | Opens the channel in the viewer's Slack client (web or desktop).
slackConnectUrl :: SlackConnect -> Text
slackConnectUrl c = "https://slack.com/app_redirect?channel=" <> c.channelId <> foldMap ("&team=" <>) c.teamId


-- | When @create@ and the project has no channel, joins the one its @company@ (a work-email domain)
-- already has, else creates one (adding Monoscope's staff and a
-- welcome), then sends a Slack Connect invite to every email not yet settled, plus @resend@ again.
-- Slack accepts one recipient per invite; invites are full (not external_limited) so customers can
-- add their own colleagues. Failures are recorded per email and logged; an unusable bot token or
-- missing scope fails the whole sync with Slack's error code.
--
-- A channel is created under a name ending in the project id, so @name_taken@ on create can only be
-- this project's own channel (a concurrent sync's, or one whose save was lost) and is reused. Once
-- saved it is renamed after the company, else the project title. Projects share both, so such a
-- name never proves ownership: a taken one moves to company and title, then to numbers.
--
-- A company channel invites only addresses on its domain. Anyone can add a colleague of that company
-- to their own project, so membership alone must not open the channel.
syncSlackConnect :: (DB es, HTTP.HTTP :> es, Log :> es) => Text -> [Text] -> Projects.ProjectId -> Maybe Text -> Text -> Bool -> [Text] -> Maybe Text -> Eff es (Either SlackConnectFailure (Maybe SlackConnect))
syncSlackConnect token staff pid company title create emails resend
  | T.null token = failed BotTokenUnset
  | otherwise = Slack.withRateLimits "monoscope-slack-connect" do
      existing <- getSlackConnect pid
      channel <- case existing of
        Just c -> pure $ Right $ Just c
        Nothing | create -> joinCompany >>= maybe createChannel (pure . Right . Just)
        Nothing -> pure $ Right Nothing
      case channel of
        Left err -> failed err
        Right Nothing -> pure $ Right Nothing
        Right (Just saved) -> do
          c <-
            if hasIdSuffix saved.channelName
              then do
                claimCompany
                whenLeftM_ (Exception.trySync $ dropIdSuffix saved.channelId) (renameFailed saved.channelId . Aeson.String . show)
                fromMaybe saved <$> getSlackConnect pid
              else pure saved
          -- Failed invites no sync will retry (off-domain, or settled through a sibling project) would keep the project in the sweep.
          Hasql.interpExecute_
            [HI.sql|DELETE FROM projects.slack_connect_invites i USING projects.slack_connect_channels c
                    WHERE i.project_id = #{pid} AND c.project_id = #{pid} AND i.status = 'failed' AND c.company_domain IS NOT NULL
                      AND (split_part(i.email, '@', 2) <> c.company_domain
                        OR EXISTS (SELECT 1 FROM projects.slack_connect_invites s JOIN projects.slack_connect_channels sc USING (project_id)
                                   WHERE sc.channel_id = c.channel_id AND s.email = i.email AND s.status <> 'failed'))|]
          let norm = T.toLower . T.strip
              resend' = norm <$> resend
              outside e = find ((/= inferWorkDomain e) . Just) c.companyDomain
              settled = S.fromList [i.email | i <- c.invites, inviteSettled i.status || i.attempts >= maxInviteAttempts]
          for_ (ordNub [e | e <- map norm (emails <> maybeToList resend), not (T.null e), isNothing (outside e), Just e == resend' || e `S.notMember` settled]) \email -> do
            status <-
              call "conversations.inviteShared" ["channel" := c.channelId, "emails" := email, "external_limited" := ("false" :: Text)] <&> \case
                Right r -> maybe (InviteFailed "invite_id missing from Slack's reply") Invited r.inviteId
                Left SlackRejected{code = "already_in_channel"} -> AlreadyMember
                Left err -> InviteFailed $ failureCode err
            let (statusTag, inviteId, err) = case status of
                  Invited i -> ("invited" :: Text, Just i, Nothing)
                  AlreadyMember -> ("already_member", Nothing, Nothing)
                  InviteFailed e -> ("failed", Nothing, Just e)
            for_ err \e -> Log.logAttention "Slack Connect invite failed" $ Aeson.object ["project_id" Aeson..= pid, "email" Aeson..= email, "error" Aeson..= e]
            Hasql.interpExecute_
              [HI.sql|INSERT INTO projects.slack_connect_invites (project_id, email, status, invite_id, error, attempts, invited_at) VALUES (#{pid}, #{email}, #{statusTag}, #{inviteId}, #{err}, (#{statusTag} = 'failed')::int, now())
                      ON CONFLICT (project_id, email) DO UPDATE SET status = EXCLUDED.status, invite_id = EXCLUDED.invite_id, error = EXCLUDED.error, invited_at = now(),
                        attempts = CASE WHEN EXCLUDED.status = 'failed' THEN slack_connect_invites.attempts + 1 ELSE 0 END|]
          maybe (Right <$> getSlackConnect pid) (pure . Left . OutsideCompany) $ outside =<< resend'
  where
    failed err = Left err <$ Log.logAttention "Slack Connect sync failed" (Aeson.object ["project_id" Aeson..= pid, "error" Aeson..= err])
    slug = guarded (not . T.null) . T.dropWhileEnd (== '-') . T.take 60 . slugify
    titleSlug = fromMaybe "project" $ slug title
    companySlug = slug . companyOf =<< company
    baseName = "monoscope-" <> fromMaybe titleSlug companySlug
    cleanNames =
      baseName
        : ["monoscope-" <> both | Just c <- [companySlug], c /= titleSlug, Just both <- [slug $ c <> "-" <> fromMaybe titleSlug (T.stripPrefix (c <> "-") titleSlug)]]
          <> [baseName <> "-" <> show n | n <- [2 :: Int ..]]
    idSuffix = "-" <> T.take 6 pid.toText
    hasIdSuffix = T.isSuffixOf idSuffix
    channelName = "monoscope-" <> titleSlug <> idSuffix
    renameFailed (cid :: Text) (err :: Aeson.Value) = Log.logAttention "Slack Connect channel rename failed" $ Aeson.object ["project_id" Aeson..= pid, "channel" Aeson..= cid, "error" Aeson..= err]
    joinCompany = do
      Hasql.interpExecute_
        [HI.sql|INSERT INTO projects.slack_connect_channels (project_id, channel_id, channel_name, team_id, company_domain)
                SELECT #{pid}, channel_id, channel_name, team_id, company_domain FROM projects.slack_connect_channels
                WHERE company_domain = #{company}::text ORDER BY created_at LIMIT 1 ON CONFLICT (project_id) DO NOTHING|]
      getSlackConnect pid
    -- Channels from before companies shared one: the first becomes the company's, the rest stay their
    -- project's own, as does any channel that already let in someone from outside the company.
    claimCompany =
      Hasql.interpExecute_
        [HI.sql|UPDATE projects.slack_connect_channels SET company_domain = #{company}::text
                WHERE project_id = #{pid} AND company_domain IS NULL
                  AND NOT EXISTS (SELECT 1 FROM projects.slack_connect_channels WHERE company_domain = #{company}::text)
                  AND NOT EXISTS (SELECT 1 FROM projects.slack_connect_invites WHERE project_id = #{pid} AND status <> 'failed' AND split_part(email, '@', 2) NOT IN (#{company}::text, 'monoscope.tech'))|]
    -- Best effort: on failure the channel keeps its name, and the daily sweep tries again.
    dropIdSuffix cid = do
      used <- S.fromList . map HI.getOneColumn <$> Hasql.interp [HI.sql|SELECT channel_name FROM projects.slack_connect_channels WHERE starts_with(channel_name, #{baseName})|]
      let save name = Hasql.interpExecute_ [HI.sql|UPDATE projects.slack_connect_channels SET channel_name = #{name} WHERE channel_id = #{cid}|]
          refused = renameFailed cid . Aeson.toJSON
          -- Renaming to the name it already has succeeds, so a concurrent sync lands on the same one.
          try (name :| rest) =
            call "conversations.rename" ["channel" := cid, "name" := name] >>= \case
              Right r -> save $ maybe name (.name) r.channel
              Left err@SlackRejected{code = "name_taken"} -> maybe (refused err) try $ nonEmpty rest
              Left err -> refused err
      call "conversations.info" ["channel" := cid] >>= \case
        -- Someone already renamed it in Slack.
        Right SlackReply{channel = Just ch} | not (hasIdSuffix ch.name) -> save ch.name
        -- Only that check needs groups:read, so a token without it still renames.
        Left err@SlackRejected{code} | code /= "missing_scope" -> refused err
        _ -> whenJust (nonEmpty $ take 5 $ filter (`S.notMember` used) cleanNames) try
    createChannel =
      call "conversations.create" ["name" := channelName, "is_private" := ("true" :: Text)] >>= \case
        Right SlackReply{channel = Just ch} -> setUp ch >> saveChannel ch
        Right _ -> pure $ Left $ MalformedReply "conversations.create"
        Left taken@SlackRejected{code = "name_taken"} -> findOwn Nothing >>= either (pure . Left) (maybe (pure $ Left taken) saveChannel)
        Left err -> pure $ Left err
    findOwn cursor =
      call "users.conversations" (["types" := ("private_channel" :: Text), "exclude_archived" := ("true" :: Text), "limit" := ("1000" :: Text)] <> ["cursor" := c | c <- maybeToList cursor]) >>= \case
        Left err -> pure $ Left err
        Right r -> case find ((== channelName) . (.name)) (fold r.channels) of
          -- A project titled with another's id prefix can hold this name; its saved channel is never ours.
          Just ch -> Right . maybe (Just ch) (\(HI.OneColumn (_ :: Text)) -> Nothing) <$> Hasql.interpOne [HI.sql|SELECT channel_id FROM projects.slack_connect_channels WHERE channel_id = #{ch.id} AND project_id <> #{pid} LIMIT 1|]
          Nothing -> maybe (pure $ Right Nothing) (findOwn . Just) (mfilter (not . T.null) $ (.nextCursor) <$> r.responseMetadata)
    -- Staff and the welcome are best effort, but a channel without them must not go unnoticed.
    setUp ch =
      for_ ([("conversations.invite", ["channel" := ch.id, "users" := T.intercalate "," staff]) | not (null staff)] <> [("chat.postMessage", ["channel" := ch.id, "text" := welcome])]) \(m, ps) ->
        whenLeftM_ (call m ps) \e -> Log.logAttention "Slack Connect channel setup step failed" (Aeson.object ["project_id" Aeson..= pid, "channel" Aeson..= ch.id, "error" Aeson..= e])
    -- Returns the stored row, which is the first writer's if two syncs raced.
    saveChannel ch = do
      Hasql.interpExecute_ [HI.sql|INSERT INTO projects.slack_connect_channels (project_id, channel_id, channel_name, team_id, company_domain) VALUES (#{pid}, #{ch.id}, #{ch.name}, #{ch.contextTeamId}, #{company}) ON CONFLICT (project_id) DO NOTHING|]
      Right <$> getSlackConnect pid
    welcome = "Welcome to your shared channel with the Monoscope team. Ask us anything here: setup, alerts, a confusing trace, or feature requests. A person reads every message." :: Text
    call method (params :: [FormParam]) = do
      response <- HTTP.postWith (HTTP.defaults & Wreq.header "Authorization" .~ [encodeUtf8 $ "Bearer " <> token]) ("https://slack.com/api/" <> toString @Text method) params
      pure $ case Aeson.decode @SlackReply $ response ^. HTTP.responseBody of
        Just r | r.ok -> Right r
        Just SlackReply{code = Just code, needed} -> Left $ SlackRejected method code needed
        _ -> Left $ MalformedReply method


-- | Invited or already in the channel: nothing left to send.
inviteSettled :: InviteStatus -> Bool
inviteSettled = \case
  Invited _; AlreadyMember -> True
  InviteFailed _ -> False


-- | The short form stored on a failed invite and shown in its retry hint.
failureCode :: SlackConnectFailure -> Text
failureCode = \case
  BotTokenUnset -> "bot_token_unset"
  SlackRejected{code, neededScope} -> code <> foldMap (\s -> " (needs " <> s <> ")") neededScope
  MalformedReply m -> "malformed reply from " <> m
  SlackUnavailable _ -> "slack_unavailable"
  OutsideCompany domain -> "not a " <> domain <> " address"


-- | Recently active projects (usage in the last 30 days) with no Slack Connect channel yet, or with
-- a member whose invite failed, and any project whose channel name still ends in the project id.
-- The daily sweep syncs these, which backfills older projects and retries anything that failed at
-- creation (e.g. while the bot token lacked a scope). Channels still to be named go first, oldest
-- project first, so a company's original channel becomes its shared one.
slackConnectBacklog :: DB es => UTCTime -> Eff es [Projects.ProjectId]
slackConnectBacklog now =
  Hasql.interp
    [HI.sql|SELECT p.id FROM projects.projects p
            LEFT JOIN projects.slack_connect_channels c ON c.project_id = p.id
            CROSS JOIN LATERAL (SELECT COALESCE(c.channel_name LIKE '%-' || left(p.id::text, 6), FALSE) AS unnamed) n
            WHERE p.active AND p.deleted_at IS NULL
              AND (n.unnamed
                   OR EXISTS (SELECT 1 FROM apis.daily_usage u WHERE u.project_id = p.id AND u.created_at > #{now}::timestamptz - interval '30 days')
                     AND (c.project_id IS NULL
                       OR EXISTS (SELECT 1 FROM projects.slack_connect_invites i WHERE i.project_id = p.id AND i.status = 'failed' AND i.attempts < #{maxInviteAttempts})))
            ORDER BY n.unnamed DESC, CASE WHEN n.unnamed THEN p.created_at END, p.created_at DESC LIMIT 100|]
