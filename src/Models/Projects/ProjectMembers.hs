module Models.Projects.ProjectMembers (
  ProjectMembers (..),
  insertProjectMembers,
  CreateProjectMembers (..),
  ProjectMemberVM (..),
  ProjectMemberWithStatusVM (..),
  Permissions (..),
  TeamId,
  ProjectMemberId,
  selectActiveProjectMembers,
  getActiveProjectMemberByUserId,
  selectAllProjectMembers,
  getUserPermission,
  activeMembership,
  memberPermission,
  memberPermissionsSql,
  getSessionPermission,
  sessionPermissionSql,
  sessionAndProjectAtLeast,
  sessionAndProjectAtLeastMember,
  updateProjectMembersPermissons,
  softDeleteProjectMembers,
  deactivateNonOwnerMembers,
  activateAllMembers,
  TeamDetails (..),
  createTeam,
  updateTeam,
  getTeams,
  getTeamByHandle,
  getTeamsByHandles,
  getTeamsVM,
  getEveryoneTeam,
  TeamVM (..),
  deleteTeams,
  getTeamsById,
  teamsOrEveryone,
  getTeamById,
  Team (..),
  TeamMemberVM (..),
  teamToDetails,
  addSlackChannelToEveryoneTeam,
  addDiscordChannelToEveryoneTeam,
  addPagerdutyServiceToEveryoneTeam,
  removeSlackChannelsFromEveryoneTeam,
  removePagerdutyServicesFromEveryoneTeam,
  setEveryoneTeamEmails,
  setEveryoneTeamPhones,
  NotificationChannel (..),
  channelTargets,
  isChannelEnabled,
  whenChannelEnabled,
  teamHasAnyEnabledChannel,
  resolveTeamEmails,
) where

import Data.Aeson qualified as AE
import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Data.Effectful.Hasql qualified as Hasql
import Data.OpenApi (ToSchema)
import Data.Text.Display (Display, display)
import Data.Time (UTCTime, ZonedTime)
import Data.Vector qualified as V
import Database.PostgreSQL.Entity.Types (
  CamelToSnake,
  Entity,
  FieldModifiers,
  GenericEntity,
  PrimaryKey,
  Schema,
  TableName,
 )
import Database.PostgreSQL.Simple (FromRow, ToRow)
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Database.PostgreSQL.Simple.ToField (ToField)
import Effectful (Eff, type (:>))
import Effectful.Error.Static qualified as EffError
import Effectful.Log (Log)
import Effectful.Reader.Static qualified as EffReader
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Models.Projects.Projects qualified as Projects
import Pkg.DeriveUtils (SqlEnum, UUIDId, WrappedEnumSC (..), selectFrom)
import Relude
import Servant (FromHttpApiData, Header, Headers, ServerError (errHeaders), err403)
import System.Logging qualified as Log
import System.Types (DB)
import Web.Cookie (SetCookie)


-- | Typed ids for the two tables this module owns.
type TeamId = UUIDId "team"


type ProjectMemberId = UUIDId "project_member"


data Permissions
  = PView
  | PEdit
  | PAdmin
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, SqlEnum, ToField, ToSchema) via WrappedEnumSC ('Just "projects.project_permissions") "P" Permissions


-- Hand-written: hasql's 'Row' has a nominal role, so DecodeRow cannot be derived via a wrapper.
instance HI.DecodeRow Permissions where
  decodeRow = HI.getOneColumn <$> HI.decodeRow


data ProjectMembers = ProjectMembers
  { id :: ProjectMemberId
  , createdAt :: ZonedTime
  , updatedAt :: ZonedTime
  , deletedAt :: Maybe ZonedTime
  , active :: Bool
  , projectId :: Projects.ProjectId
  , userId :: Projects.UserId
  , permission :: Permissions
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[Schema "projects", TableName "project_members", PrimaryKey "id", FieldModifiers '[CamelToSnake]] ProjectMembers)


data CreateProjectMembers = CreateProjectMembers
  { projectId :: Projects.ProjectId
  , userId :: Projects.UserId
  , permission :: Permissions
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[Schema "projects", TableName "project_members", PrimaryKey "id", FieldModifiers '[CamelToSnake]] CreateProjectMembers)


-- | Insert members and sync their (lower-cased) emails into each project's @everyone
-- team in one CTE — @everyone.notify_emails is the alert audience (see resolveTeamEmails),
-- so a missed sync silently mutes the new member.
insertProjectMembers :: (DB es, Log :> es) => [CreateProjectMembers] -> Eff es Int64
insertProjectMembers [] = pure 0
insertProjectMembers members = do
  let pids = map (.projectId) members
  teamsUpdated <-
    Hasql.interpExecute
      [HI.sql|
        WITH ins AS (
          INSERT INTO projects.project_members(project_id, user_id, permission)
          SELECT * FROM unnest(#{pids}::uuid[], #{map (.userId) members}::uuid[], #{map (.permission) members}::projects.project_permissions[])
          ON CONFLICT (project_id, user_id) DO UPDATE SET active = TRUE, deleted_at = NULL, permission = EXCLUDED.permission
          RETURNING project_id, user_id
        ),
        added AS (
          SELECT ins.project_id, array_agg(DISTINCT lower(u.email::text)) AS emails
          FROM ins JOIN users.users u ON u.id = ins.user_id
          GROUP BY ins.project_id
        )
        UPDATE projects.teams t
          SET notify_emails = ARRAY(SELECT DISTINCT unnest(t.notify_emails || a.emails))
          FROM added a
          WHERE t.project_id = a.project_id AND t.is_everyone AND t.deleted_at IS NULL |]
  let distinctPids = ordNub pids
  when (teamsUpdated < fromIntegral (length distinctPids))
    $ Log.logAttention "insertProjectMembers: @everyone sync updated fewer teams than projects — some members may be unreachable"
    $ AE.object ["project_ids" AE..= distinctPids, "teams_updated" AE..= teamsUpdated]
  pure teamsUpdated


data ProjectMemberVM = ProjectMemberVM
  { id :: ProjectMemberId
  , userId :: Projects.UserId
  , permission :: Permissions
  , email :: CI Text
  , first_name :: Text
  , last_name :: Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData)


selectActiveProjectMembers :: DB es => Projects.ProjectId -> Eff es [ProjectMemberVM]
selectActiveProjectMembers pid =
  Hasql.interp
    $ [HI.sql| SELECT pm.id, pm.user_id, pm.permission, us.email, us.first_name, us.last_name FROM projects.project_members pm
           JOIN users.users us ON (pm.user_id=us.id)
           JOIN projects.projects p ON p.id = pm.project_id
           WHERE pm.project_id=#{pid}::uuid |]
    <> Projects.accessibleMembership
    <> [HI.sql| ORDER BY pm.created_at, pm.id |]


getActiveProjectMemberByUserId :: DB es => Projects.ProjectId -> Projects.UserId -> Eff es (Maybe ProjectMemberVM)
getActiveProjectMemberByUserId pid uid =
  Hasql.interpOne
    $ [HI.sql|
      SELECT pm.id, pm.user_id, pm.permission, us.email, us.first_name, us.last_name
      FROM projects.project_members pm JOIN users.users us ON (pm.user_id = us.id)
      JOIN projects.projects p ON p.id = pm.project_id
      WHERE pm.project_id = #{pid} AND pm.user_id = #{uid} |]
    <> Projects.accessibleMembership


-- | Current account, project, and plan eligibility, shared by member and Slack authorization.
-- Requires the query to alias @projects.project_members@ as @member@,
-- @users.users@ as @account@ and @projects.projects@ as @project@.
activeMembership :: HI.Sql
activeMembership =
  [HI.sql| AND member.active AND member.deleted_at IS NULL AND account.active AND account.deleted_at IS NULL
    AND project.active AND project.deleted_at IS NULL
    AND (lower(project.payment_plan) <> 'free' OR member.user_id = |]
    <> Projects.freeTierOwner "project.id"
    <> ")"
    <> Projects.guestOnlyOnDemo "project.id" "member.user_id"


-- | A membership's effective role. The shared demo guest is anyone on the internet: it edits the
-- public demo sandbox, never admin, and 'activeMembership' drops its memberships anywhere else.
-- Requires the @member@ and @account@ aliases of 'activeMembership'.
memberPermission :: HI.Sql
memberPermission = [HI.sql|CASE WHEN account.email = #{Projects.demoGuestEmail} THEN #{PEdit} ELSE member.permission END|]


memberPermissionsSql :: HI.Sql -> HI.Sql
memberPermissionsSql scope =
  [HI.sql|SELECT member.project_id, member.user_id, ^{memberPermission} AS permission
    FROM projects.project_members member
    JOIN users.users account ON account.id = member.user_id
    JOIN projects.projects project ON project.id = member.project_id WHERE (|]
    <> scope
    <> [HI.sql|)|]
    <> activeMembership


getUserPermission :: DB es => Projects.ProjectId -> Projects.UserId -> Eff es (Maybe Permissions)
getUserPermission pid uid =
  Hasql.interp
    $ [HI.sql|SELECT permission FROM (|]
    <> memberPermissionsSql [HI.sql|member.project_id = #{pid} AND member.user_id = #{uid}|]
    <> [HI.sql|) eligible|]


getSessionPermission :: DB es => Projects.ProjectId -> Projects.UserId -> Eff es (Maybe Permissions)
getSessionPermission pid user = Hasql.interp $ sessionPermissionSql pid user


sessionPermissionSql :: Projects.ProjectId -> Projects.UserId -> HI.Sql
sessionPermissionSql pid user =
  [HI.sql|WITH member_permission AS (|]
    <> memberPermissionsSql [HI.sql|member.project_id = #{pid} AND member.user_id = #{user}|]
    <> [HI.sql|) SELECT permission FROM member_permission
      UNION ALL SELECT #{PAdmin} FROM users.users account
      WHERE account.id = #{user} AND account.active AND account.deleted_at IS NULL AND account.is_sudo
        AND EXISTS (SELECT 1 FROM projects.projects WHERE id = #{pid})
        AND NOT EXISTS (SELECT 1 FROM member_permission)|]


-- | 'Projects.sessionAndProject' (members only), then at least @perm@ on the project. A membership's
-- role is authoritative even for sudo users; sudo only stands in for a missing membership.
sessionAndProjectAtLeast
  :: (DB es, EffError.Error ServerError :> es, EffReader.Reader (Headers '[Header "Set-Cookie" SetCookie] Projects.Session) :> es)
  => Permissions
  -> Projects.ProjectId
  -> Eff es (Projects.Session, Projects.Project)
sessionAndProjectAtLeast perm pid = do
  sp@(sess, _) <- Projects.sessionAndProject pid
  unlessM (any (>= perm) <$> getSessionPermission pid sess.user.id) $ EffError.throwError $ refusal sess.user
  pure sp


-- | 'sessionAndProjectAtLeast' for writes that mint credentials or send through operator accounts,
-- which the public demo guest never gets even on the demo it may edit.
sessionAndProjectAtLeastMember
  :: (DB es, EffError.Error ServerError :> es, EffReader.Reader (Headers '[Header "Set-Cookie" SetCookie] Projects.Session) :> es)
  => Permissions
  -> Projects.ProjectId
  -> Eff es (Projects.Session, Projects.Project)
sessionAndProjectAtLeastMember perm pid = do
  sp@(sess, _) <- sessionAndProjectAtLeast perm pid
  when (Projects.isDemoGuest sess.user) $ EffError.throwError $ refusal sess.user
  pure sp


-- | The demo's guest is told how to get past it; a bare 403 leaves the button they pressed doing nothing.
refusal :: Projects.User -> ServerError
refusal user
  | Projects.isDemoGuest user = err403{errHeaders = [("HX-Reswap", "none"), ("HX-Trigger", toStrict $ AE.encode $ AE.object ["triggerToast" AE..= AE.object ["value" AE..= ([["error", "Sign up to do this", "Visitors can look around the demo but not change this.", "/login?screen_hint=signup"]] :: [[Text]])]])]}
  | otherwise = err403


updateProjectMembersPermissons :: DB es => [(ProjectMemberId, Permissions)] -> Eff es ()
updateProjectMembersPermissons [] = pass
updateProjectMembersPermissons vals =
  Hasql.interpExecute_
    [HI.sql| UPDATE projects.project_members pm
           SET permission = u.perm::projects.project_permissions
           FROM unnest(#{ids}::uuid[], #{perms}::text[]) AS u(id, perm)
           WHERE pm.id = u.id |]
  where
    (ids, perms) = unzip vals


-- | Soft-delete members and strip their emails from the matching @everyone
-- notify_emails — the list is the authoritative audience, so leaving stale
-- addresses would keep paging ex-members.
softDeleteProjectMembers :: (DB es, Time :> es) => NonEmpty ProjectMemberId -> Eff es ()
softDeleteProjectMembers ids = do
  now <- Time.currentTime
  Hasql.interpExecute_
    [HI.sql|
      WITH del AS (
        UPDATE projects.project_members SET active = FALSE, deleted_at = #{now}
        WHERE id = ANY(#{toList ids}::uuid[])
        RETURNING project_id, user_id
      ),
      affected AS (
        SELECT del.project_id, lower(u.email::text) AS email
        FROM del JOIN users.users u ON u.id = del.user_id
      )
      UPDATE projects.teams t SET notify_emails = ARRAY(
        SELECT e FROM unnest(t.notify_emails) e
        WHERE lower(e) <> ALL(SELECT email FROM affected WHERE project_id = t.project_id)
      )
      WHERE t.is_everyone = TRUE AND t.deleted_at IS NULL
        AND t.project_id IN (SELECT project_id FROM affected) |]


-- | Deactivate all non-owner members (Free-plan downgrade) and strip their
-- emails from @everyone in one atomic CTE. Externally-added emails (not tied
-- to any project member) are preserved.
deactivateNonOwnerMembers :: DB es => Projects.ProjectId -> Eff es ()
deactivateNonOwnerMembers pid =
  Hasql.interpExecute_
    $ [HI.sql|
      WITH del AS (
        UPDATE projects.project_members SET active = FALSE
        WHERE project_id = #{pid} AND user_id != |]
    <> Projects.freeTierOwner [HI.sql|#{pid}|]
    <> [HI.sql| RETURNING user_id
      ),
      removed AS (SELECT lower(u.email::text) AS email FROM del JOIN users.users u ON u.id = del.user_id)
      UPDATE projects.teams t SET notify_emails = ARRAY(
        SELECT e FROM unnest(t.notify_emails) e WHERE lower(e) <> ALL(SELECT email FROM removed)
      )
      WHERE t.is_everyone = TRUE AND t.deleted_at IS NULL AND t.project_id = #{pid} |]


activateAllMembers :: DB es => Projects.ProjectId -> Eff es Int64
activateAllMembers pid = Hasql.interpExecute [HI.sql| UPDATE projects.project_members SET active = TRUE WHERE project_id = #{pid} |]


data ProjectMemberWithStatusVM = ProjectMemberWithStatusVM
  { id :: ProjectMemberId
  , userId :: Projects.UserId
  , permission :: Permissions
  , email :: CI Text
  , first_name :: Text
  , last_name :: Text
  , active :: Bool
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData)


selectAllProjectMembers :: DB es => Projects.ProjectId -> Eff es [ProjectMemberWithStatusVM]
selectAllProjectMembers pid =
  Hasql.interp
    [HI.sql| SELECT pm.id, pm.user_id, pm.permission, us.email, us.first_name, us.last_name, pm.active
           FROM projects.project_members pm JOIN users.users us ON (pm.user_id=us.id)
           WHERE pm.project_id=#{pid}::uuid AND pm.deleted_at IS NULL AND pm.active = TRUE ORDER BY pm.created_at ASC |]


data TeamDetails = TeamDetails
  { name :: Text
  , description :: Text
  , handle :: Text
  , members :: V.Vector Projects.UserId
  , notifyEmails :: V.Vector Text
  , slackChannels :: V.Vector Text
  , discordChannels :: V.Vector Text
  , phoneNumbers :: V.Vector Text
  , pagerdutyServices :: V.Vector Text
  , disabledChannels :: V.Vector Text
  }
  deriving stock (Eq, Generic, Show)


createTeam :: DB es => Projects.ProjectId -> Maybe Projects.UserId -> TeamDetails -> Eff es (Maybe TeamId)
createTeam pid uidM TeamDetails{name, description, handle, members, notifyEmails, slackChannels, discordChannels, phoneNumbers, pagerdutyServices, disabledChannels}
  | handle == "everyone" = pure Nothing -- Prevent creating team with reserved handle
  | otherwise =
      Hasql.interpOne
        [HI.sql| INSERT INTO projects.teams
               (project_id, created_by, name, description, handle, members, notify_emails, slack_channels, discord_channels, phone_numbers, pagerduty_services, disabled_channels)
               VALUES (#{pid}, #{uidM}, #{name}, #{description}, #{handle}, #{members}::uuid[], #{notifyEmails}, #{slackChannels}, #{discordChannels}, #{phoneNumbers}, #{pagerdutyServices}, #{disabledChannels})
               ON CONFLICT (project_id, handle) DO NOTHING
               RETURNING id |]


getEveryoneTeam :: DB es => Projects.ProjectId -> Eff es (Maybe Team)
getEveryoneTeam pid =
  Hasql.interp
    (selectFrom @Team <> [HI.sql| WHERE project_id = #{pid} AND is_everyone = TRUE AND deleted_at IS NULL |])


updateTeam :: DB es => Projects.ProjectId -> TeamId -> TeamDetails -> Eff es Int64
updateTeam pid tid TeamDetails{name, description, handle, members, notifyEmails, slackChannels, discordChannels, phoneNumbers, pagerdutyServices, disabledChannels} =
  Hasql.interpExecute
    [HI.sql| UPDATE projects.teams
           SET name = #{name}, description = #{description}, handle = #{handle}, members = #{members}::uuid[], notify_emails = #{notifyEmails}, slack_channels = #{slackChannels}, discord_channels = #{discordChannels}, phone_numbers = #{phoneNumbers}, pagerduty_services = #{pagerdutyServices}, disabled_channels = #{disabledChannels}
           WHERE project_id = #{pid} AND id = #{tid} |]


data Team = Team
  { id :: TeamId
  , name :: Text
  , description :: Text
  , handle :: Text
  , members :: V.Vector Projects.UserId
  , created_by :: Maybe Projects.UserId
  , created_at :: UTCTime
  , updated_at :: UTCTime
  , notify_emails :: V.Vector Text
  , slack_channels :: V.Vector Text
  , discord_channels :: V.Vector Text
  , phone_numbers :: V.Vector Text
  , pagerduty_services :: V.Vector Text
  , disabled_channels :: V.Vector Text
  , is_everyone :: Bool
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData)
  deriving (Entity) via (GenericEntity '[Schema "projects", TableName "teams", PrimaryKey "id"] Team)


getTeams :: DB es => Projects.ProjectId -> Eff es [Team]
getTeams pid =
  Hasql.interp
    (selectFrom @Team <> [HI.sql| WHERE project_id = #{pid} AND deleted_at IS NULL ORDER BY is_everyone DESC, created_at ASC |])


-- | The one 'TeamVM' projection (teams + their member objects); the caller only
-- supplies the extra WHERE predicate, so the member aggregation can't drift.
teamsVMQuery :: HI.Sql -> HI.Sql
teamsVMQuery cond =
  [HI.sql|
      SELECT
        t.id,
        t.created_at,
        t.updated_at,
        t.created_by,
        t.name,
        t.handle,
        t.description,
        t.notify_emails,
        t.slack_channels,
        t.discord_channels,
        t.phone_numbers,
        t.pagerduty_services,
        t.disabled_channels,
        t.is_everyone,
        COALESCE(
          array_agg(
            jsonb_build_object(
              'memberId', u.id,
              'memberName', concat_ws(' ', u.first_name, u.last_name),
              'memberEmail', u.email,
              'memberAvatar', '/api/avatar/' || u.id::text
            ) ORDER BY u.first_name, u.last_name
          ) FILTER (WHERE u.id IS NOT NULL),
          '{}'
        ) AS members
      FROM projects.teams t
      LEFT JOIN unnest(t.members) AS mid ON true
      LEFT JOIN users.users u ON u.id = mid
      WHERE t.deleted_at IS NULL AND |]
    <> cond
    <> [HI.sql|
      GROUP BY t.id, t.created_at, t.updated_at, t.created_by, t.name, t.handle,
               t.description, t.notify_emails, t.slack_channels, t.discord_channels, t.phone_numbers, t.pagerduty_services, t.disabled_channels, t.is_everyone
      ORDER BY t.is_everyone DESC, t.created_at ASC |]


getTeamsVM :: DB es => Projects.ProjectId -> Eff es [TeamVM]
getTeamsVM pid = Hasql.interp $ teamsVMQuery [HI.sql| t.project_id = #{pid} |]


data TeamVM = TeamVM
  { id :: TeamId
  , created_at :: UTCTime
  , updated_at :: UTCTime
  , created_by :: Maybe Projects.UserId
  , name :: Text
  , handle :: Text
  , description :: Text
  , notify_emails :: V.Vector Text
  , slack_channels :: V.Vector Text
  , discord_channels :: V.Vector Text
  , phone_numbers :: V.Vector Text
  , pagerduty_services :: V.Vector Text
  , disabled_channels :: V.Vector Text
  , is_everyone :: Bool
  , members :: V.Vector TeamMemberVM
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData)


data TeamMemberVM = TeamMemberVM
  { memberId :: Projects.UserId
  , memberEmail :: Text
  , memberName :: Text
  , memberAvatar :: Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, NFData)
  deriving (FromField) via Aeson TeamMemberVM
  deriving (HI.DecodeValue) via HI.AsJsonb TeamMemberVM


getTeamByHandle :: DB es => Projects.ProjectId -> Text -> Eff es (Maybe TeamVM)
getTeamByHandle pid handle = listToMaybe <$> getTeamsByHandles pid [handle]


deleteTeams :: (DB es, Time :> es) => Projects.ProjectId -> V.Vector TeamId -> Eff es ()
deleteTeams pid tids
  | V.null tids = pass
  | otherwise = do
      now <- Time.currentTime
      Hasql.interpExecute_
        [HI.sql| UPDATE projects.teams SET deleted_at = #{now} WHERE project_id = #{pid} AND id = ANY(#{tids}::uuid[]) AND is_everyone = FALSE |]
      Hasql.interpExecute_
        [HI.sql| UPDATE apis.prometheus_scrape_configs SET teams = ARRAY(SELECT t FROM unnest(teams) t WHERE t <> ALL(#{tids}::uuid[])) WHERE project_id = #{pid} AND teams && #{tids}::uuid[] |]


getTeamsById :: DB es => Projects.ProjectId -> V.Vector TeamId -> Eff es [Team]
getTeamsById pid tids
  | V.null tids = pure []
  | otherwise = Hasql.interp (selectFrom @Team <> [HI.sql| WHERE project_id = #{pid} AND id = ANY(#{tids}::uuid[]) AND deleted_at IS NULL |])


-- | The teams an alert goes to: the chosen ones, or @everyone when none are. Chosen teams
-- that no longer exist are reported, since @everyone then hears an alert meant for others.
teamsOrEveryone :: (DB es, Log :> es) => Projects.ProjectId -> V.Vector TeamId -> Eff es [Team]
teamsOrEveryone pid tids = do
  chosen <- getTeamsById pid tids
  when (not (V.null tids) && null chosen) $ Log.logWarn "Alert configured with teams but none found (possibly deleted)" (pid, V.length tids)
  if null chosen then maybeToList <$> getEveryoneTeam pid else pure chosen


getTeamById :: DB es => Projects.ProjectId -> TeamId -> Eff es (Maybe Team)
getTeamById pid tid =
  Hasql.interpOne
    (selectFrom @Team <> [HI.sql| WHERE project_id = #{pid} AND id = #{tid} AND deleted_at IS NULL |])


-- | Bulk fetch teams by handles — one round trip instead of mapping getTeamByHandle.
getTeamsByHandles :: DB es => Projects.ProjectId -> [Text] -> Eff es [TeamVM]
getTeamsByHandles _ [] = pure []
getTeamsByHandles pid handles = Hasql.interp $ teamsVMQuery [HI.sql| t.project_id = #{pid} AND t.handle = ANY(#{handles}) |]


teamToDetails :: Team -> TeamDetails
teamToDetails t = TeamDetails{name = t.name, description = t.description, handle = t.handle, members = t.members, notifyEmails = t.notify_emails, slackChannels = t.slack_channels, discordChannels = t.discord_channels, phoneNumbers = t.phone_numbers, pagerdutyServices = t.pagerduty_services, disabledChannels = t.disabled_channels}


-- | Run a TeamDetails update against the @everyone team. When the team is
-- missing we log attention rather than silently no-opping — callers of the
-- dependents (disconnect handlers, onboarding, integrations save) assume the
-- write succeeded and surface a success toast; silence here hides real bugs.
modifyEveryoneTeamDetails :: (DB es, Log :> es) => Projects.ProjectId -> (TeamDetails -> TeamDetails) -> Eff es ()
modifyEveryoneTeamDetails pid f =
  getEveryoneTeam pid
    >>= maybe
      (Log.logAttention "modifyEveryoneTeamDetails: no @everyone team; write ignored" (AE.object ["project_id" AE..= pid]))
      (\team -> void $ updateTeam pid team.id $ f (teamToDetails team))


-- | Race-free idempotent append to one of @everyone's text[] columns. Returns True
-- if the value was actually added, False if it was already present (or there was
-- no team). Single UPDATE, no read-modify-write window.
appendEveryoneTarget :: DB es => HI.Sql -> Projects.ProjectId -> Text -> Eff es Bool
appendEveryoneTarget col pid val =
  (> 0)
    <$> Hasql.interpExecute
      ( [HI.sql| UPDATE projects.teams SET |]
          <> col
          <> [HI.sql| = array_append(|]
          <> col
          <> [HI.sql|, #{val})
             WHERE project_id = #{pid} AND is_everyone = TRUE AND deleted_at IS NULL AND NOT (#{val} = ANY(|]
          <> col
          <> [HI.sql|))|]
      )


addSlackChannelToEveryoneTeam
  , addDiscordChannelToEveryoneTeam
  , addPagerdutyServiceToEveryoneTeam
    :: DB es => Projects.ProjectId -> Text -> Eff es Bool
addSlackChannelToEveryoneTeam = appendEveryoneTarget [HI.sql|slack_channels|]
addDiscordChannelToEveryoneTeam = appendEveryoneTarget [HI.sql|discord_channels|]
addPagerdutyServiceToEveryoneTeam = appendEveryoneTarget [HI.sql|pagerduty_services|]


removeSlackChannelsFromEveryoneTeam
  , removePagerdutyServicesFromEveryoneTeam
    :: (DB es, Log :> es) => Projects.ProjectId -> Eff es ()
removeSlackChannelsFromEveryoneTeam pid = modifyEveryoneTeamDetails pid \d -> d{slackChannels = mempty}
removePagerdutyServicesFromEveryoneTeam pid = modifyEveryoneTeamDetails pid \d -> d{pagerdutyServices = mempty}


setEveryoneTeamEmails
  , setEveryoneTeamPhones
    :: (DB es, Log :> es) => Projects.ProjectId -> V.Vector Text -> Eff es ()
setEveryoneTeamEmails pid v = modifyEveryoneTeamDetails pid \d -> d{notifyEmails = v}
setEveryoneTeamPhones pid v = modifyEveryoneTeamDetails pid \d -> d{phoneNumbers = v}


-- | The notify_emails column is now the single source of truth for who gets
-- paged — @everyone syncs member emails in/out at add/remove time, so no
-- implicit expansion is needed here.
resolveTeamEmails :: Team -> [CI Text]
resolveTeamEmails team = V.toList $ fmap CI.mk team.notify_emails


-- | The notification channels a team can route alerts to. Encodes (via
-- 'display') to "email"/"slack"/"discord"/"phone"/"pagerduty" — the strings
-- stored in @disabled_channels@ and the keys the settings UI toggles.
data NotificationChannel = Email | Slack | Discord | Phone | Pagerduty
  deriving stock (Bounded, Enum, Eq, Generic, Show)
  deriving (Display) via WrappedEnumSC 'Nothing "" NotificationChannel


-- | The configured targets for a channel on a team (recipient emails / channel
-- ids / service keys). Empty ⇒ nowhere to send. The single source of the
-- channel→column mapping, so "phone" can't drift from @phone_numbers@.
channelTargets :: NotificationChannel -> Team -> V.Vector Text
channelTargets = \case
  Email -> (.notify_emails)
  Slack -> (.slack_channels)
  Discord -> (.discord_channels)
  Phone -> (.phone_numbers)
  Pagerduty -> (.pagerduty_services)


-- | A channel is enabled for a team iff it's not listed in disabled_channels.
-- Absence of targets on the team is a separate question ('channelTargets').
isChannelEnabled :: NotificationChannel -> Team -> Bool
isChannelEnabled ch t = not $ V.elem (display ch) t.disabled_channels


whenChannelEnabled :: Applicative f => NotificationChannel -> Team -> f () -> f ()
whenChannelEnabled ch team = when (isChannelEnabled ch team && not (V.null $ channelTargets ch team))


-- | True iff at least one channel has a populated, enabled target list.
-- notify_emails is the authoritative email audience (kept in sync with
-- project members), so it's treated like any other channel — empty means
-- undeliverable.
teamHasAnyEnabledChannel :: Team -> Bool
teamHasAnyEnabledChannel t = any (\ch -> not (V.null (channelTargets ch t)) && isChannelEnabled ch t) [minBound ..]
