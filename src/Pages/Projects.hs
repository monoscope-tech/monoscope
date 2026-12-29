module Pages.Projects (
  -- ListProjects
  listProjectsGetH,
  ListProjectsGet (..),
  -- Integrations
  CreateProjectForm (..),
  NotifListForm (..),
  integrationsSettingsGetH,
  updateNotificationsChannel,
  PagerdutyConnectForm (..),
  pagerdutyConnectH,
  pagerdutyDisconnectH,
  trackerConnectH,
  trackerDisconnectH,
  trackerSettingsH,
  slackDisconnectH,
  -- ManageMembers
  manageMembersGetH,
  manageMembersPostH,
  deleteMemberH,
  ManageMembersForm (..),
  manageSubGetH,
  stripeCheckoutInitH,
  StripeCheckoutForm (..),
  ManageMembers (..),
  -- ManageTeams
  manageTeamsGetH,
  -- CreateProject
  createProjectPostH,
  CreateProjectFormError (..),
  pricingUpdateH,
  startUnpaidPlan,
  UnpaidPlan (..),
  PricingUpdateForm (..),
  projectSettingsGetH,
  projectOnboardingH,
  deleteProjectGetH,
  CreateProject (..),
  CreateProjectResp (..),
  manageTeamPostH,
  manageTeamBulkActionH,
  TeamForm (..),
  teamGetH,
  ManageTeams (..),
  TBulkActionForm (..),
  IntegrationsConfig,
  IntegrationsSaved (..),
  IntegrationChange (..),
  ChannelsRejection (..),
  PagerdutyKeyTooShort (..),
  SlackNotInstalled (..),
  MemberRemoved (..),
  MemberRejection (..),
  BillingRedirect (..),
  BillingRejection (..),
  TeamRejection (..),
  TeamSaved (..),
  TeamsDeleted (..),
  TeamsDeleteRejection (..),
  ProjectDeleted (..),
  DemoProjectProtected (..),
  PricingUpdated (..),
  PricingRejection (..),
)
where

import BackgroundJobs qualified
import BackgroundJobs.Types qualified as Jobs
import Control.Lens ((^.))
import Data.Aeson qualified as AE
import Data.Cache qualified as Cache
import Data.CaseInsensitive qualified as CI
import Data.Char (isAlphaNum, isAscii, isDigit, isLower)
import Data.Default (Default (..))
import Data.Effectful.Notify qualified as Notify
import Data.Effectful.UUID qualified as UUID
import Data.Effectful.Wreq
import Data.Effectful.Wreq qualified as W
import Data.List (partition)
import Data.List.Unique (uniq)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Display (display)
import Data.Time
import Data.UUID qualified as RealUUID
import Data.Valor (Valor, check1, failIf, validateM)
import Data.Valor qualified as Valor
import Data.Vector qualified as V
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAES
import Effectful
import Effectful.Error.Static (throwError)
import Effectful.Exception (trySync)
import Effectful.Reader.Static (ask)
import Fmt
import GHC.Records (HasField (getField))
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx
import Lucid.Hyperscript (__)
import Models.Apis.Integrations (DiscordChannelRefusal, SlackData, foreignDiscordChannels, getDiscordDataByProjectId, getProjectSlackData)
import Models.Apis.Integrations qualified as Integrations
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.ProjectMembers (TeamMemberVM (..), TeamVM (..))
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects (OnboardingStep (Integration, Pricing, QuickStart))
import Models.Projects.Projects qualified as Projects
import NeatInterpolation (text)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), mkPageCtx, settingsContentTarget, stepUrl)
import Pages.Bots.Discord qualified as Discord
import Pages.Bots.Slack qualified as SlackP
import Pages.Bots.Utils qualified as BotUtils
import Pages.Components (BadgeColor (..), EmptyStateCfg (..), EmptyStateSize (..), FieldCfg (..), FieldSize (..), IconBadgeSize (..), PanelCfg (..), PanelStyle (..), brandLogo_, callout_, connectionBadge_, dangerAction_, dialogTrigger_, dirtyFormSaveAttr_, disclosure_, emptyState_, filterInputAttr_, formField_, formSelectField_, headerRow_, iconBadge_, nativeDialog_, options_, panel_, roleOptions_, searchInput_, sectionLabel_, settingsH2_, settingsSection_, signOutButton_, swapTarget_, tagInput_, toggleRow_, tonePill_)
import Pages.Settings qualified as Settings
import Pkg.Components.Table (Table (..))
import Pkg.Components.Table qualified as Table
import Pkg.Components.Widget (Widget (..), WidgetType (..), widget_)
import Pkg.DeriveUtils (UUIDId (..), WrappedEnumSC (..))
import Pkg.EmailTemplates qualified as ET
import Pkg.Git qualified as Git
import Pkg.OnboardingDiscovery qualified as Discovery
import Pkg.Tickets qualified as Tickets
import Relude hiding (ask, asks)
import Servant (addHeader)
import Servant.API (Header)
import Servant.API.ResponseHeaders (Headers)
import Servant.Server (err302, err500, err503, errBody, errHeaders)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Logging qualified as Log
import System.Types (ATAuthCtx, ActionResult, Done, Outcome (..), Refusal (..), RespHeaders, Says (..), act, addErrorToast, addRespHeaders, addSuccessToast, addTriggerEvent, done, redirectCS)
import Utils (LoadingSize (..), encodeText, faSprite_, fmtInt, htmxIndicator_, isDemoAndNotSudo, lookupValueText)
import Web.FormUrlEncoded (FromForm)
import Web.Links qualified as Links


--------------------------------------------------------------------------------
-- ListProjects
--------------------------------------------------------------------------------

listProjectsGetH :: ATAuthCtx (RespHeaders ListProjectsGet)
listProjectsGetH = do
  (sess, project, bw) <- mkPageCtx (UUIDId RealUUID.nil)
  appCtx <- ask @AuthContext
  let bwconf = bw{currProject = Nothing, pageTitle = "Projects", hideNavbar = True, pageActions = Nothing}

  projects <- V.fromList <$> Projects.selectProjectsForUser sess.persistentSession.userId
  restrictedProjectTitles <- Projects.restrictedFreeProjectTitles sess.persistentSession.userId
  let demoProject =
        (def :: Projects.ProjectListItem)
          { Projects.title = project.title
          , Projects.description = project.description
          , Projects.createdAt = project.createdAt
          }

  if V.null projects && null restrictedProjectTitles && not appCtx.config.showDemoProject
    then throwError $ err302{errHeaders = [("Location", encodeUtf8 Links.urls.projects.onboardingProject)]}
    else addRespHeaders $ ListProjectsGet (PageCtx bwconf (projects, demoProject, appCtx.config.showDemoProject)) restrictedProjectTitles


data ListProjectsGet = ListProjectsGet
  { unwrap :: PageCtx (V.Vector Projects.ProjectListItem, Projects.ProjectListItem, Bool)
  , restrictedProjectTitles :: [Text]
  }
  deriving stock (Show)


instance ToHtml ListProjectsGet where
  toHtml (ListProjectsGet (PageCtx bwconf (projects, demoProject, showDemoProject)) restrictedProjectTitles) = toHtml $ PageCtx bwconf $ listProjectsBody bwconf.sessM projects demoProject showDemoProject restrictedProjectTitles
  toHtmlRaw = toHtml


listProjectsBody :: Maybe Projects.Session -> V.Vector Projects.ProjectListItem -> Projects.ProjectListItem -> Bool -> [Text] -> Html ()
listProjectsBody sessM projects demoProject showDemoProject restrictedProjectTitles = do
  nav_ [class_ "fixed top-0 left-0 right-0 bg-bgBase border-b border-strokeWeak z-50"] do
    div_ [class_ "flex items-center justify-between px-4 py-3"] do
      a_ [href_ Links.urls.projects.listGet, class_ "flex items-center"] $ brandLogo_ "h-6"
      div_ [class_ "flex items-center gap-3"] do
        label_ [class_ "swap swap-rotate"] do
          input_
            ( [ type_ "checkbox"
              , class_ "theme-controller"
              , id_ "dark-mode-toggle-navbar"
              , onclick_ "toggleDarkMode()"
              ]
                <> [checked_ | maybe True (\s -> s.theme /= "light") sessM]
            )
          span_ [class_ "swap-off"] $ faSprite_ "sun-bright" "regular" "h-5 w-5"
          span_ [class_ "swap-on"] $ faSprite_ "moon-stars" "regular" "h-5 w-5"
        a_ [class_ "btn btn-ghost btn-sm", href_ "https://monoscopehq.com/docs/", target_ "_blank"] "Docs"
        signOutButton_ [class_ "btn btn-ghost btn-sm text-textError"] "Logout"

  section_ [id_ "main-content", class_ "mx-auto max-md:px-2 px-4 py-6 pb-36 pt-20 overflow-y-auto h-full"] do
    headerRow_ [class_ "mb-8"] do
      h2_ [class_ "text-textStrong text-3xl font-semibold"] "Projects"
      a_ [class_ "btn btn-primary btn-sm", href_ Links.urls.projects.onboardingProject] (faSprite_ "plus" "regular" "h-4 w-4 mr-2" >> "New Project")

    forM_ restrictedProjectTitles \title -> div_ [class_ "mb-4"] $ callout_ BrandBadge Nothing do
      strong_ $ toHtml title
      " is on the Free plan. Only the project owner can access it. Ask the owner to upgrade to enable team access."

    unless (V.null projects) $ div_ [class_ "mb-12"] do
      h3_ [class_ "text-textWeak text-lg font-medium mb-4"] "Your Projects"
      div_ [class_ "grid grid-cols-1 md:grid-cols-2 lg:grid-cols-3 gap-4"] $ mapM_ projectCard_ $ V.toList projects

    when showDemoProject $ div_ [] do
      h3_ [class_ "text-textWeak text-lg font-medium mb-4"] "Demo Project"
      div_ [class_ "grid grid-cols-1 md:grid-cols-2 lg:grid-cols-3 gap-4"] $ projectCard_ demoProject


projectCard_ :: Projects.ProjectListItem -> Html ()
projectCard_ project = do
  div_ [class_ "surface-raised hover:shadow-md transition-shadow duration-200 overflow-hidden group"] do
    a_ [href_ (Links.urls.homeGet project.id), class_ "block"] do
      div_ [class_ "p-5 pb-3"] do
        div_ [class_ "flex justify-between items-start mb-3"] do
          div_ [class_ "flex-1 min-w-0"] do
            h4_ [class_ "text-textStrong font-semibold text-lg truncate group-hover:text-textBrand transition-colors"] $ toHtml project.title
            p_ [class_ "text-textWeak text-sm mt-1 line-clamp-2"] $ toHtml project.description
          faSprite_ "arrow-right" "regular" "h-4 w-4 text-iconNeutral opacity-0 group-hover:opacity-100 transition-opacity ml-2 mt-1"

        div_ [class_ "flex items-center justify-between text-sm text-textWeak"] do
          let created = fmt @Text $ dateDashF project.createdAt
          div_ [class_ "flex items-center gap-1"] do
            faSprite_ "calendar" "regular" "h-3.5 w-3.5"
            time_ [datetime_ created] $ toHtml created

          unless (V.null project.usersDisplayImages)
            $ div_ [class_ "flex -space-x-2"] do
              project.usersDisplayImages & V.toList & take 3 & mapM_ \imgSrc ->
                img_ [class_ "inline-block h-6 w-6 rounded-full ring-2 ring-base-100", src_ imgSrc, alt_ "User avatar", term "loading" "lazy", term "decoding" "async"]
              when (V.length project.usersDisplayImages > 3)
                $ span_ [class_ "flex items-center justify-center h-6 w-6 rounded-full bg-fillWeak text-textWeak text-xs ring-2 ring-base-100"]
                $ toHtml ("+" <> show (V.length project.usersDisplayImages - 3))

      div_ [class_ "border-t border-strokeWeak bg-fillWeaker/30 px-4 pt-8 h-36"] do
        widget_
          $ (def :: Widget)
            { wType = WTTimeseriesLine
            , id = Just project.id.toText
            , hideSubtitle = Just True
            , _projectId = Just project.id
            , naked = Just True
            , hideLegend = Just True
            , standalone = Just True
            }


--------------------------------------------------------------------------------
-- Integrations
--------------------------------------------------------------------------------

data CreateProjectForm = CreateProjectForm
  { title :: Text
  , description :: Text
  , emails :: [Text]
  , permissions :: [ProjectMembers.Permissions]
  , timeZone :: Text
  , errorAlerts :: Maybe Text
  , endpointAlerts :: Maybe Text
  , requireBoundPubsub :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default, FromForm)


integrationsSettingsGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (PageCtx IntegrationsConfig))
integrationsSettingsGetH = addRespHeaders <=< integrationsPage


integrationsPage :: Projects.ProjectId -> ATAuthCtx (PageCtx IntegrationsConfig)
integrationsPage pid = do
  (_, _, bw) <- mkPageCtx pid
  slackInfo <- getProjectSlackData pid
  discordInfo <- getDiscordDataByProjectId pid
  channelsE <- resolveSlackChannels slackInfo
  let channels = fromRight [] channelsE
  everyoneTeamM <- ProjectMembers.getEveryoneTeam pid
  let pagerdutyKey = listToMaybe . V.toList . (.pagerduty_services) =<< everyoneTeamM
      existingSlackChannels = maybe V.empty (.slack_channels) everyoneTeamM
      knownChannelIds = S.fromList $ map BotUtils.channelId channels
      -- Seed extras with the stored default channel name (captured at OAuth time),
      -- since the bot often can't query conversations.info for it later.
      defaultChannel = slackInfo >>= \d -> (\n -> BotUtils.Channel n d.channelId Nothing) <$> d.channelName
      seededExtras = maybeToList $ mfilter ((`S.notMember` knownChannelIds) . BotUtils.channelId) defaultChannel
      seededIds = S.fromList $ map BotUtils.channelId seededExtras
      missingIds = filter (`S.notMember` (knownChannelIds <> seededIds)) $ V.toList existingSlackChannels
  fetchedExtras <- maybe (pure []) (\d -> mapMaybeM (SlackP.getSlackChannelInfo d.botToken) missingIds) slackInfo
  projectM <- Projects.projectById pid
  includeUserIdentityInAlerts <- Projects.includeAlertUserIdentity pid
  tracker <- Tickets.getTracker pid
  repositories <- filter (\r -> r.host == Git.GitHub && isJust r.credentialId) <$> GitSync.getRepositories pid
  let extraSlackChannels = seededExtras <> fetchedExtras
  pure
    $ PageCtx
      bw{pageTitle = "Integrations", isSettingsPage = True}
      IntegrationsConfig
        { projectId = pid
        , disabledChannels = maybe V.empty (.disabled_channels) everyoneTeamM
        , phones = maybe V.empty (.phone_numbers) everyoneTeamM
        , emails = maybe V.empty (.notify_emails) everyoneTeamM
        , slackData = slackInfo
        , pagerdutyKey
        , discordConnected = isJust discordInfo
        , slackChannels = channels
        , extraSlackChannels
        , existingSlackChannels
        , everyoneTeamId = (.id) <$> everyoneTeamM
        , slackChannelsError = leftToMaybe channelsE
        , alertsOff = maybe [] (\p -> [l | (l, enabled) <- [("Runtime error alerts", p.errorAlerts), ("New endpoint alerts", p.endpointAlerts)], not enabled]) projectM
        , includeUserIdentityInAlerts
        , tracker
        , repositories
        }


data NotifListForm = NotifListForm
  { enabledChannels :: [Text]
  , phones :: [Text]
  , emails :: [Text]
  , slackChannels :: [Text]
  , includeUserIdentityInAlerts :: Maybe Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, FromForm)


-- | Every notification channel, in wire form. Derived from the type rather than listed,
-- so a new constructor cannot be forgotten here — the handler writes
-- @disabled_channels = allChannels \\ enabledChannels@, and a channel missing from this
-- list is silently treated as enabled for every project.
--
-- Pinned, because the wire spellings are what the form posts and what
-- @disabled_channels@ stores: a change here silently re-enables a channel everywhere.
--
-- >>> allChannels
-- ["email","slack","discord","phone","pagerduty"]
allChannels :: [Text]
allChannels = map display [minBound .. maxBound :: ProjectMembers.NotificationChannel]


-- | The integrations panel after a change, and which change it was.
data IntegrationsSaved = IntegrationsSaved IntegrationChange IntegrationsConfig


data IntegrationChange = ChannelsUpdated | PagerdutyConnected | PagerdutyDisconnected | SlackDisconnected | TrackerConnected | TrackerDisconnected | TrackerSettingsSaved
  deriving stock (Eq, Show)


instance ToHtml IntegrationsConfig where
  toHtml = toHtml . integrationsBody
  toHtmlRaw = toHtml


instance ToHtml IntegrationsSaved where
  toHtml (IntegrationsSaved _ cfg) = toHtml cfg
  toHtmlRaw = toHtml


instance Outcome IntegrationsSaved where
  outcomeBody = toHtml
  outcomeToast (IntegrationsSaved change _) = Just case change of
    ChannelsUpdated -> "Updated Notification Channels successfully"
    PagerdutyConnected -> "PagerDuty connected"
    PagerdutyDisconnected -> "PagerDuty disconnected"
    SlackDisconnected -> "Slack disconnected"
    TrackerConnected -> "Tickets connected"
    TrackerDisconnected -> "Tickets disconnected"
    TrackerSettingsSaved -> "Ticket settings saved"


integrationsSaved :: Projects.ProjectId -> IntegrationChange -> ATAuthCtx IntegrationsSaved
integrationsSaved pid change = IntegrationsSaved change . (.content) <$> integrationsPage pid


data ChannelsRejection = UnknownChannel | DiscordNotConnected | SlackNotConnected | PhoneNumberRequired | InvalidPhoneNumbers [Text]
  deriving stock (Eq, Show)


instance Refusal ChannelsRejection where
  refusalMessage = \case
    UnknownChannel -> "Invalid notification channels. Reload this page and try again."
    DiscordNotConnected -> "You need to connect Discord to this project first."
    SlackNotConnected -> "You need to connect Slack to this project first."
    PhoneNumberRequired -> "Provide at least one whatsapp number"
    InvalidPhoneNumbers ns -> "Use the international format with a country code (e.g. +2348012345678): " <> T.intercalate ", " ns


data PagerdutyKeyTooShort = PagerdutyKeyTooShort
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "PagerDuty integration key is too short" PagerdutyKeyTooShort


data SlackNotInstalled = SlackNotInstalled
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Failed to disconnect Slack" SlackNotInstalled


updateNotificationsChannel :: Projects.ProjectId -> NotifListForm -> ATAuthCtx (ActionResult ChannelsRejection IntegrationsSaved)
updateNotificationsChannel pid NotifListForm{enabledChannels, phones, emails, slackChannels, includeUserIdentityInAlerts} = act do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  validateNotificationChannels pid enabledChannels phones >>= traverse \validPhones -> do
    projectM <- Projects.projectById pid
    slackInfoM <- getProjectSlackData pid
    everyoneTeamM <- ProjectMembers.getEveryoneTeam pid
    whenJust everyoneTeamM \team -> do
      -- The submitted list is authoritative: the tagify input is seeded with every
      -- stored channel (resolved or not), so anything absent from it was deliberately
      -- removed — including the OAuth-time default, which projects do swap away from.
      let oldChannels = S.fromList $ V.toList team.slack_channels
          requested = ordNub slackChannels
          addedChannels = filter (`S.notMember` oldChannels) requested

      -- Gate-on-reachability: try the welcome message for each newly-added
      -- channel; drop any where Slack says not_in_channel / channel_not_found
      -- / etc. so we don't persist unreachable routes that fail every alert.
      unreachable <- case (,) <$> projectM <*> slackInfoM of
        Just (project, slackInfo) ->
          lefts <$> forM addedChannels \cid -> do
            -- OAuth-default channel: probe via the channel-bound webhook URL
            -- (works for private channels; no bot membership needed).
            -- Other channels: probe via chat.postMessage (needs bot membership).
            -- A dead OAuth webhook (uninstalled app, revoked token) shouldn't
            -- persist as a routing target any more than an un-invited channel.
            r <- trySync $ case (cid == slackInfo.channelId, slackInfo.webhookUrl) of
              (True, Just url) -> SlackP.sendSlackWelcomeViaWebhook url project.title
              _ -> SlackP.sendSlackWelcomeMessage slackInfo.botToken cid project.title
            case r of
              Right () -> pure (Right cid)
              Left err -> do
                SlackP.logWelcomeMessageFailure cid err
                pure (Left cid)
        Nothing -> do
          unless (null addedChannels)
            $ addErrorToast "Slack workspace is not linked to this project; new channels were not saved." Nothing
          pure addedChannels

      void
        $ ProjectMembers.updateTeam pid team.id
        $ (ProjectMembers.teamToDetails team)
          { ProjectMembers.slackChannels = V.fromList $ filter (`notElem` unreachable) requested
          , ProjectMembers.notifyEmails = V.fromList emails
          , ProjectMembers.phoneNumbers = V.fromList validPhones
          , ProjectMembers.disabledChannels = V.fromList $ filter (`notElem` enabledChannels) allChannels
          }

      unless (null unreachable)
        $ addErrorToast ("Could not reach Slack channel(s): " <> T.intercalate ", " unreachable <> ". Invite Monoscope to each channel and try again.") Nothing
    whenJust includeUserIdentityInAlerts $ Projects.setIncludeAlertUserIdentity pid
    integrationsSaved pid ChannelsUpdated


-- | Right carries the phone numbers normalised to E.164.
validateNotificationChannels :: Projects.ProjectId -> [Text] -> [Text] -> ATAuthCtx (Either ChannelsRejection [Text])
validateNotificationChannels _ enabledChannels _
  | any (`notElem` allChannels) enabledChannels = pure $ Left UnknownChannel
validateNotificationChannels pid enabledChannels phones = do
  discord <- requireIntegration "discord" DiscordNotConnected enabledChannels (getDiscordDataByProjectId pid)
  slack <- requireIntegration "slack" SlackNotConnected enabledChannels (getProjectSlackData pid)
  -- Numbers are checked only while WhatsApp is on: a stale one must not block saving other channels.
  let phoneOn = "phone" `elem` enabledChannels
      (invalid, valid) = Notify.partitionPhones phones
  pure $ discord *> slack *> when (phoneOn && null phones) (Left PhoneNumberRequired) *> when (phoneOn && not (null invalid)) (Left $ InvalidPhoneNumbers invalid) $> bool phones valid phoneOn


-- | Resolve the live Slack channel list for an (already-fetched) SlackData.
--
-- @Left@ carries Slack's error code so callers can tell "this workspace has no
-- channels we can see" apart from "this install can no longer talk to Slack" —
-- an empty list means both otherwise, which is how 34 installs sat on the
-- settings page reading "Connected" while every alert was rejected.
resolveSlackChannels :: Maybe SlackData -> ATAuthCtx (Either Text [BotUtils.Channel])
resolveSlackChannels = maybe (pure $ Right []) \d ->
  SlackP.getSlackChannels d.botToken d.teamId <&> \case
    Nothing -> Left "unreachable"
    Just r | r.ok -> Right $ fromMaybe [] r.channels
    Just r -> Left $ fromMaybe "unknown" r.error


-- | Shared prologue for the team list and team detail pages: project members
-- plus the project's resolved Slack and Discord channels.
teamPageData :: Projects.ProjectId -> ATAuthCtx (V.Vector ProjectMembers.ProjectMemberVM, [BotUtils.Channel], [BotUtils.Channel])
teamPageData pid = do
  appCtx <- ask @AuthContext
  projMembers <- V.fromList <$> ProjectMembers.selectActiveProjectMembers pid
  channels <- fromRight [] <$> (getProjectSlackData pid >>= resolveSlackChannels)
  discordChannels <- getDiscordDataByProjectId pid >>= maybe (pure []) (fmap (fromMaybe []) . Discord.getDiscordChannels appCtx.config.discordBotToken . (.guildId))
  pure (projMembers, channels, discordChannels)


-- | When @channel@ is toggled on, the corresponding integration row must exist.
requireIntegration :: Text -> ChannelsRejection -> [Text] -> ATAuthCtx (Maybe a) -> ATAuthCtx (Either ChannelsRejection ())
requireIntegration channel err enabled fetch
  | channel `elem` enabled = maybeToRight err . void <$> fetch
  | otherwise = pure (Right ())


newtype PagerdutyConnectForm = PagerdutyConnectForm {integrationKey :: Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


-- | Audit an integration connect/disconnect for @name@ against the current session.
logIntegrationAudit :: Projects.ProjectId -> Projects.AuditEvent -> Text -> ATAuthCtx ()
logIntegrationAudit pid event name = do
  sess <- Projects.getSession
  Projects.logAuditS pid event sess $ Just $ AE.object ["integration" AE..= name]


pagerdutyConnectH :: Projects.ProjectId -> PagerdutyConnectForm -> ATAuthCtx (ActionResult PagerdutyKeyTooShort IntegrationsSaved)
pagerdutyConnectH pid form = act do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let key = T.strip form.integrationKey
  if T.length key < 20
    then pure $ Left PagerdutyKeyTooShort
    else do
      void $ ProjectMembers.addPagerdutyServiceToEveryoneTeam pid key
      logIntegrationAudit pid Projects.AEIntegrationConnected "pagerduty"
      Right <$> integrationsSaved pid PagerdutyConnected


pagerdutyDisconnectH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (Done IntegrationsSaved))
pagerdutyDisconnectH pid = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  ProjectMembers.removePagerdutyServicesFromEveryoneTeam pid
  logIntegrationAudit pid Projects.AEIntegrationDisconnected "pagerduty"
  done =<< integrationsSaved pid PagerdutyDisconnected


-- | Connect the tracker that @connect@ validates and saves.
trackerConnectH :: Projects.ProjectId -> ATAuthCtx (Either Tickets.TicketError Tickets.Tracker) -> ATAuthCtx (ActionResult Tickets.TicketError IntegrationsSaved)
trackerConnectH pid connect = act do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  connect >>= traverse \tracker -> do
    logIntegrationAudit pid Projects.AEIntegrationConnected $ Tickets.providerLabel $ Tickets.trackerProvider tracker
    integrationsSaved pid TrackerConnected


trackerDisconnectH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (Done IntegrationsSaved))
trackerDisconnectH pid = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  Tickets.getTracker pid >>= traverse_ \tracker -> do
    Tickets.disconnectTracker pid
    logIntegrationAudit pid Projects.AEIntegrationDisconnected $ Tickets.providerLabel $ Tickets.trackerProvider tracker
  done =<< integrationsSaved pid TrackerDisconnected


trackerSettingsH :: Projects.ProjectId -> Tickets.TrackerSettings -> ATAuthCtx (RespHeaders (Done IntegrationsSaved))
trackerSettingsH pid settings = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  Tickets.saveTrackerSettings pid settings
  done =<< integrationsSaved pid TrackerSettingsSaved


slackDisconnectH :: Projects.ProjectId -> ATAuthCtx (ActionResult SlackNotInstalled IntegrationsSaved)
slackDisconnectH pid = act do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  deleted <- Integrations.deleteSlackData pid
  if deleted > 0
    then do
      void $ ProjectMembers.removeSlackChannelsFromEveryoneTeam pid
      logIntegrationAudit pid Projects.AEIntegrationDisconnected "slack"
      Right <$> integrationsSaved pid SlackDisconnected
    else pure $ Left SlackNotInstalled


data IntegrationsConfig = IntegrationsConfig
  { projectId :: Projects.ProjectId
  , disabledChannels :: V.Vector Text
  , phones :: V.Vector Text
  , emails :: V.Vector Text
  , slackData :: Maybe SlackData
  , pagerdutyKey :: Maybe Text
  , discordConnected :: Bool
  , slackChannels :: [BotUtils.Channel]
  , extraSlackChannels :: [BotUtils.Channel]
  , existingSlackChannels :: V.Vector Text
  , everyoneTeamId :: Maybe ProjectMembers.TeamId
  , -- \| Slack's error code when the channel list couldn't be fetched. Present ⇒
    -- the install can't reach Slack's API, so chat.postMessage delivery is dead too.
    slackChannelsError :: Maybe Text
  , -- \| Labels of the project-level alert toggles that are switched off. A
    -- connected Slack with these off delivers nothing, which is invisible here otherwise.
    alertsOff :: [Text]
  , includeUserIdentityInAlerts :: Bool
  , tracker :: Maybe Tickets.Tracker
  , repositories :: [GitSync.Repository]
  }


integrationsBody :: IntegrationsConfig -> Html ()
integrationsBody IntegrationsConfig{..} = do
  settingsSection_ do
    settingsH2_ "Integrations"

    callout_ BrandBadge Nothing do
      "Channels configured here are automatically included in the "
      a_ [href_ (Links.urls.projects.teamGet projectId "everyone" Nothing), class_ "font-medium text-textBrand underline"] "@everyone"
      " team."

    -- Form posts `enabledChannels` (the set of channel types whose toggles are checked);
    -- the handler writes `disabled_channels = allChannels \\ enabledChannels` on @everyone.
    -- `allChannels` is derived from 'NotificationChannel', so adding a constructor is
    -- enough — see the note there.
    div_ [id_ "integrations-form-section"] do
      div_ [id_ "notifsForm"] do
        let ems = encodeText $ V.toList emails
            tgs = encodeText $ V.toList phones
            disabledSet = S.fromList $ V.toList disabledChannels
            integrations =
              [ ("email", Settings.TCEmail, "Email", True, faSprite_ "envelope" "solid" "h-4 w-4", renderEmailIntegration ems)
              , ("slack", Settings.TCSlack, "Slack", isJust slackData, faSprite_ "slack" "solid" "h-4 w-4", renderSlackIntegration projectId slackData slackChannels extraSlackChannels existingSlackChannels slackChannelsError alertsOff)
              , ("discord", Settings.TCDiscord, "Discord", discordConnected, faSprite_ "discord" "solid" "h-4 w-4", renderDiscordIntegration projectId)
              , ("phone", Settings.TCWhatsapp, "WhatsApp", not $ V.null phones, faSprite_ "whatsapp" "solid" "h-4 w-4", renderWhatsappIntegration tgs)
              , ("pagerduty", Settings.TCPagerduty, "PagerDuty", isJust pagerdutyKey, faSprite_ "pager" "solid" "h-4 w-4", renderPagerdutyIntegration projectId (isJust pagerdutyKey))
              ]
                :: [(Text, Settings.TestChannel, Text, Bool, Html (), Html ())]

        div_ [class_ "sticky top-0 z-10 flex flex-wrap items-center justify-between gap-3 border-b border-strokeWeak bg-bgBase py-3", id_ "integrations-save-bar"] do
          div_ [class_ "min-w-0"] do
            p_ [class_ "font-medium text-sm text-textStrong"] "Notification settings"
            p_ [id_ "integrations-save-status", class_ "text-sm text-textWeak", term "role" "status", term "aria-live" "polite"] "Save changes to apply your settings."
          button_
            ( [ class_ "btn btn-primary shrink-0"
              , type_ "button"
              , id_ "integrations-save"
              , hxPost_ $ Links.urls.projects.notificationsUpdateChannelPost projectId
              , hxVals_ "js:{enabledChannels: Array.from(document.querySelectorAll('input[name=\"notifChannel\"]:checked')).map(i => i.value), phones: window.getTagValues('#phones_input'), emails: window.getTagValues('#emails_input'), slackChannels: window.getTagValues('#slack-channels-input'), includeUserIdentityInAlerts: document.querySelector('#include-user-identity-in-alerts').checked}"
              , [__| on input or change from #notifsForm
                  if event.target.matches('[data-tagify]') and JSON.stringify(window.getTagValues('#' + event.target.id)) is JSON.stringify(JSON.parse(event.target.getAttribute('data-tagify-initial') or '[]')) exit end
                  put 'Unsaved changes' into #integrations-save-status
                |]
              ]
                <> integrationsSwapAttrs_
            )
            "Save changes"

        div_ [class_ "divide-y divide-strokeWeak rounded-xl border border-strokeWeak"] do
          forM_ integrations \(val, testCh, title, configured, icon, content) ->
            renderNotificationOption projectId everyoneTeamId title val testCh (S.notMember val disabledSet) configured icon content

        div_ [class_ "mt-4 rounded-xl border border-strokeWeak p-3"]
          $ toggleRow_ "include-user-identity-in-alerts" "Include affected user identity in alerts" "Includes the telemetry user name and email in Slack error alerts. Enabled by default; turn it off if alerts for this project must not contain PII. Tenant or project context is always included."
          $ name_ "includeUserIdentityInAlerts"
          : [checked_ | includeUserIdentityInAlerts]

      renderTracker projectId tracker repositories

    -- Test History
    div_ [class_ "pt-6 border-t border-strokeWeak space-y-2"] do
      sectionLabel_ "Test History"
      div_ [id_ "test-history", hxGet_ $ Links.urls.projects.notificationsTestHistoryGet projectId, hxTrigger_ "load, testSent from:body", hxSwap_ "innerHTML"] do
        p_ [class_ "text-textWeak text-sm py-4"] "Loading..."


-- | Fired after a "send test alert" form submits, so any `testSent from:body`-listening panel refreshes.
testSentAttr_ :: Attribute
testSentAttr_ = [__| on htmx:after:request from closest <form/> trigger testSent on body |]


-- | Shared htmx target/select/swap for actions that re-render the integrations panel.
integrationsSwapAttrs_ :: [Attribute]
integrationsSwapAttrs_ = [hxTarget_ "#integrations-form-section", hxSelect_ "#integrations-form-section", hxSwap_ "outerHTML swap:0.3s"]


-- | @enabled@ is False until a channel is configured.
renderInlineTestButton :: Projects.ProjectId -> Settings.TestChannel -> Maybe ProjectMembers.TeamId -> Bool -> Bool -> Html ()
renderInlineTestButton pid channel teamIdM primary enabled =
  form_ [hxPost_ $ Links.urls.projects.notificationsTestPost pid, hxSwap_ "none", hxTrigger_ "submit", class_ "inline"] do
    input_ [type_ "hidden", name_ "channel", value_ (display channel)]
    input_ [type_ "hidden", name_ "issueType", value_ "runtime_exception"]
    whenJust teamIdM \tid -> input_ [type_ "hidden", name_ "teamId", value_ tid.toText]
    button_ ([type_ "submit", class_ $ bool "btn btn-xs gap-1" "btn btn-xs btn-primary tap-target gap-1" primary, testSentAttr_] <> [disabled_ "" | not enabled]) do
      faSprite_ "flask-vial" "regular" "h-3 w-3"
      "Test"


-- | @value@ is the notification-channel toggle key (@phone@ for WhatsApp);
-- @testCh@ is the separate channel name the test endpoint expects.
renderNotificationOption :: Projects.ProjectId -> Maybe ProjectMembers.TeamId -> Text -> Text -> Settings.TestChannel -> Bool -> Bool -> Html () -> Html () -> Html ()
renderNotificationOption pid teamIdM title value testCh isChecked isConfigured icon extraContent = do
  let isActive = isChecked && isConfigured
  div_ [] do
    -- Compact row: icon, name, test, toggle
    div_ [class_ "flex items-center gap-3 p-3"] do
      div_ [class_ $ "flex items-center justify-center shrink-0 w-7 h-7 rounded-md " <> bool "bg-fillWeak" "bg-fillBrand-weak" isActive] icon
      span_ [class_ "text-sm font-medium text-textStrong flex-1 min-w-0"] $ toHtml title
      div_ [class_ "flex items-center gap-2 shrink-0", id_ $ value <> "-test-button"]
        $ renderInlineTestButton pid testCh teamIdM False isActive
      label_ [class_ "relative inline-flex items-center cursor-pointer tap-target", Aria.label_ $ if isChecked then "Disable " <> title else "Enable " <> title] do
        input_ [type_ "checkbox", value_ value, name_ "notifChannel", if isChecked then checked_ else title_ $ "Enable " <> title, class_ "toggle toggle-sm toggle-primary"]

    div_ [class_ "px-3 pb-3 pt-0 pl-13"] extraContent


renderEmailIntegration :: Text -> Html ()
renderEmailIntegration ems = do
  p_ [class_ "text-xs text-textWeak mb-2"] "Everyone listed here receives email alerts for this project. New members are added automatically — remove anyone who shouldn't be paged."
  formField_ FieldSm def "Recipients" "emails_input" False $ Just $ tagInput_ "emails_input" "Add email address" [data_ "tagify-initial" ems]


renderWhatsappIntegration :: Text -> Html ()
renderWhatsappIntegration tgs = formField_ FieldSm def "Phone numbers" "phones_input" False $ Just $ tagInput_ "phones_input" "Enter phone numbers" [data_ "tagify-initial" tgs]


renderSlackIntegration :: Projects.ProjectId -> Maybe SlackData -> [BotUtils.Channel] -> [BotUtils.Channel] -> V.Vector Text -> Maybe Text -> [Text] -> Html ()
renderSlackIntegration pid slackData channels extraChannels existingChannels channelsError alertsOff = do
  let oauthUrl = Links.urls.slackInstallGet pid False

  case slackData of
    Just sd -> do
      -- A stored install is not a working one. When Slack rejects our token the
      -- only channel that can still receive anything is the OAuth-time default,
      -- via its incoming webhook — say so instead of a green "Connected".
      let deadToken = isJust channelsError
          webhookAlive = isJust sd.webhookUrl
      div_ [class_ $ "rounded-lg p-2.5 text-xs mb-3 " <> if deadToken then "bg-fillWarning-weak" else "bg-fillBrand-weak"] do
        div_ [class_ "flex items-center gap-1.5"] do
          if deadToken
            then faSprite_ "triangle-exclamation" "regular" "w-3.5 h-3.5 text-iconWarning"
            else faSprite_ "circle-check" "solid" "w-3.5 h-3.5 text-iconSuccess"
          span_ [class_ "text-textStrong font-medium"] $ toHtml $ maybe ("Connected (Team ID: " <> sd.teamId <> ")") ("Workspace: " <>) sd.teamName
        unless (Integrations.slackAgentScopesGranted sd) $ p_ [class_ "text-textWeak ml-5 mt-1"] "Reconnect Slack to grant Agent permissions. Existing alert destinations remain configured."
        when (isNothing sd.teamName) $ p_ [class_ "text-textWeak ml-5"] "Reconnect to see workspace name"
        whenJust channelsError \err -> p_ [class_ "text-textWeak ml-5 mt-1"] do
          toHtml
            $ if webhookAlive
              then "Slack rejected this app's token (" <> err <> "), so alerts only reach the channel picked at install. Reconnect to post to other channels."
              else "Slack rejected this app's token (" <> err <> "). No alerts are being delivered — click Reconnect to restore them."
        unless (null alertsOff) $ p_ [class_ "text-textWeak ml-5 mt-1"] do
          toHtml (T.intercalate " and " alertsOff <> " are switched off for this project — those alerts never reach Slack. ")
          a_ [href_ (Links.urls.projects.settingsGet pid), class_ "font-medium text-textBrand underline"] "Project settings"

      -- Always include saved channels in the whitelist so enforceWhitelist + resolve
      -- render the chip. `extraChannels` covers names we could fetch via
      -- conversations.info (DMs, MPIMs, private channels the bot is a member of);
      -- for channels the bot can't see at all, fall back to the raw id as the name.
      let knownIds = S.fromList $ map BotUtils.channelId (channels <> extraChannels)
          unresolved = [AE.object ["value" AE..= c, "name" AE..= c] | c <- V.toList existingChannels, S.notMember c knownIds]
          slackWhitelist = encodeText $ map channelJSON (channels <> extraChannels) <> unresolved
          existingJSON = encodeText $ V.toList existingChannels
          -- Enforcing a whitelist we couldn't fetch leaves the user unable to type
          -- anything at all; fall back to accepting a pasted channel id.
          enforce = [data_ "tagify-enforce-whitelist" "" | isNothing channelsError]
      div_ [class_ "mb-3"] $ formField_ FieldSm def "Slack channels" "slack-channels-input" False $ Just $ tagInput_ "slack-channels-input" (if isJust channelsError then "Paste a Slack channel ID" else "Add Slack channels") ([data_ "tagify-whitelist" slackWhitelist, data_ "tagify-text-prop" "name", data_ "tagify-initial" existingJSON, data_ "tagify-resolve" ""] <> enforce)

      div_ [class_ "flex items-center gap-2"] do
        a_ [target_ "_blank", class_ "btn btn-xs", href_ oauthUrl] "Reconnect"
        form_ ([hxDelete_ $ Links.urls.projects.slackDisconnect pid, hxConfirm_ "Are you sure you want to disconnect Slack?", hxTrigger_ "submit"] <> integrationsSwapAttrs_) do
          button_ [class_ "btn btn-xs btn-ghost text-textError", type_ "submit"] "Disconnect"
    Nothing -> do
      a_ [target_ "_blank", class_ "btn btn-xs", href_ oauthUrl] "Connect Slack agent"


renderDiscordIntegration :: Projects.ProjectId -> Html ()
renderDiscordIntegration pid =
  a_ [target_ "_blank", class_ "btn btn-xs gap-1.5", href_ $ Links.urls.discordInstallGet pid False] do
    faSprite_ "discord" "solid" "h-3.5 w-3.5"
    "Add to Discord"


-- | Where the project's tickets go. One tracker at a time, so connecting is offered only while there is none.
renderTracker :: Projects.ProjectId -> Maybe Tickets.Tracker -> [GitSync.Repository] -> Html ()
renderTracker pid trackerM repositories = div_ [class_ "pt-6 space-y-2", id_ "tracker-integration"] do
  sectionLabel_ "Tickets"
  p_ [class_ "text-xs text-textWeak"] "Create a ticket from any issue. When Monoscope opens a fix pull request, it also creates the issue's ticket and links the two. Tickets get a comment when their issue is resolved, reopened or archived."
  case trackerM of
    Just tracker -> div_ [class_ "space-y-3 rounded-xl border border-strokeWeak p-3"] do
      div_ [class_ "flex items-center gap-2"] do
        span_ [class_ "text-sm font-medium text-textStrong"] $ toHtml $ Tickets.providerLabel (Tickets.trackerProvider tracker) <> ": " <> tracker.label
        connectionBadge_ True
        button_ ([class_ "btn btn-xs btn-ghost text-textError ml-auto", type_ "button", hxPost_ $ Links.urls.projects.trackerDisconnect pid] <> integrationsSwapAttrs_) "Disconnect"
      form_ ([hxPost_ $ Links.urls.projects.trackerSettings pid, hxTrigger_ "change"] <> integrationsSwapAttrs_)
        $ toggleRow_ "close-on-resolve" "Close tickets when their issue is resolved" "A ticket opens again if its issue is reopened or comes back."
        $ [name_ "closeOnResolve", value_ "true"]
        <> [checked_ | tracker.closeOnResolve]
    Nothing -> div_ [class_ "divide-y divide-strokeWeak rounded-xl border border-strokeWeak"] do
      form_ ([class_ "flex flex-col gap-2 p-3", hxPost_ $ Links.urls.projects.linearConnect pid] <> integrationsSwapAttrs_) do
        p_ [class_ "text-sm font-medium text-textStrong"] "Linear"
        formField_ FieldSm def{inputType = "password", hint = Just "Get from: Linear → Settings → Security & access → Personal API keys", extraAttrs = [autocomplete_ "off"]} "API key" "apiKey" True Nothing
        formField_ FieldSm def{placeholder = "ENG", hint = Just "The letters before the number in your ticket IDs, like ENG in ENG-123"} "Team identifier" "team" True Nothing
        button_ [class_ "btn btn-sm w-max", type_ "submit"] "Connect Linear"
      form_ ([class_ "flex flex-col gap-2 p-3", hxPost_ $ Links.urls.projects.githubIssuesConnect pid] <> integrationsSwapAttrs_) do
        p_ [class_ "text-sm font-medium text-textStrong"] "GitHub Issues"
        if null repositories
          then p_ [class_ "text-xs text-textWeak"] "Connect a GitHub repository to this project first."
          else do
            formSelectField_ FieldSm "Repository" "repositoryId" True $ options_ Nothing [(r.id.toText, r.owner <> "/" <> r.repo) | r <- repositories]
            button_ [class_ "btn btn-sm w-max", type_ "submit"] "Connect GitHub Issues"


renderPagerdutyIntegration :: Projects.ProjectId -> Bool -> Html ()
renderPagerdutyIntegration pid = div_ [id_ "pagerduty-integration"] . bool disconnectedUI connectedUI
  where
    connectedUI = do
      div_ [class_ "flex items-center gap-2"] do
        connectionBadge_ True
        button_ ([class_ "btn btn-xs btn-ghost text-textError", hxPost_ $ Links.urls.projects.pagerdutyDisconnect pid] <> integrationsSwapAttrs_) "Disconnect"
    disconnectedUI = form_ ([class_ "flex flex-col gap-2", hxPost_ $ Links.urls.projects.pagerdutyConnect pid] <> integrationsSwapAttrs_) do
      formField_ FieldSm def{placeholder = "Events API v2 Integration Key", hint = Just "Get from: PagerDuty → Services → Integrations → Events API v2"} "Integration Key" "integrationKey" False Nothing
      button_ [class_ "btn btn-sm w-max", type_ "submit"] "Connect"


--------------------------------------------------------------------------------
-- ManageMembers
--------------------------------------------------------------------------------

data ManageMembersForm = ManageMembersForm
  { emails :: [Text]
  , permissions :: [ProjectMembers.Permissions]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromForm)


manageMembersPostH :: Projects.ProjectId -> Maybe Text -> ManageMembersForm -> ATAuthCtx (RespHeaders ManageMembers)
manageMembersPostH pid onboardingM form = do
  (sess, project) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  appCtx <- ask @AuthContext
  let currUserId = sess.persistentSession.userId
  projMembers <- ProjectMembers.selectActiveProjectMembers pid
  let invitable e = validEmail e || any ((== e) . CI.original . (.email)) projMembers
      (usersAndPermissions, invalid) = partition (invitable . fst) $ filter (not . T.null . fst) $ zip (form.emails <&> T.strip) form.permissions & uniq
  let uAndPOldAndChanged =
        usersAndPermissions
          & mapMaybe \(email, permission) ->
            (,permission) . (.id) <$> find (\a -> CI.original a.email == email && a.permission /= permission) projMembers

  let uAndPNew = filter (\(email, _) -> not $ any (\a -> CI.original a.email == email) projMembers) usersAndPermissions

  let deletedUAndP =
        projMembers
          & filter (\pm -> pm.userId /= currUserId && not (any (\(email, _) -> CI.original pm.email == email) usersAndPermissions))
          & map (.id)

  newProjectMembers <- forM uAndPNew \(email, permission) -> do
    -- createEmptyUser is a get-or-create, so the lookup is only an optimisation:
    -- losing the race to a concurrent invite now returns the winner's id instead
    -- of crashing the handler.
    userId' <-
      Projects.userIdByEmail email
        >>= maybe (Projects.createEmptyUser email) (pure . Just)
        >>= maybe (throwError err500{errBody = "Could not resolve user for " <> encodeUtf8 email}) pure

    when (userId' /= currUserId) $ BackgroundJobs.enqueueJobs appCtx [BackgroundJobs.InviteUserToProject currUserId pid email project.title]
    pure (email, permission, userId')

  _ <-
    ProjectMembers.insertProjectMembers
      $ newProjectMembers
      & filter (\(_, _, id') -> id' /= currUserId)
      & map \(_, permission, id') -> ProjectMembers.CreateProjectMembers pid id' permission

  unless (null uAndPOldAndChanged)
    $ void
    $ ProjectMembers.updateProjectMembersPermissons uAndPOldAndChanged

  whenJust (nonEmpty deletedUAndP) $ void . ProjectMembers.softDeleteProjectMembers
  when (Projects.isFreeTier project.paymentPlan) $ void $ ProjectMembers.deactivateNonOwnerMembers pid
  unless (null uAndPNew) $ Jobs.insertJob $ Jobs.SlackConnectSync pid False
  unless (null uAndPNew)
    $ Projects.logAuditS pid Projects.AEMemberAdded sess
    $ Just
    $ AE.object ["added" AE..= map fst uAndPNew]
  unless (null uAndPOldAndChanged) $ Projects.logAuditS pid Projects.AEMemberPermissionChanged sess Nothing

  projMembersLatest <- V.fromList <$> ProjectMembers.selectAllProjectMembers pid
  teamsCount <- length <$> ProjectMembers.getTeamsVM pid
  case onboardingM of
    Just _ -> redirectCS $ stepUrl pid Integration
    Nothing ->
      addSuccessToast
        ( if Projects.isFreeTier project.paymentPlan && not (null uAndPNew)
            then "Members invited! Upgrade to enable team access."
            else "Updated Members List Successfully"
        )
        Nothing
  unless (null invalid) $ addErrorToast ("Not invited, invalid email: " <> T.intercalate ", " (map fst invalid)) Nothing
  addRespHeaders $ ManageMembersPost (pid, projMembersLatest, project.paymentPlan, teamsCount, Just ProjectMembers.PAdmin)


data TeamForm = TeamForm
  { teamName :: Text
  , teamDescription :: Text
  , teamHandle :: Text
  , teamMembers :: V.Vector Projects.UserId
  , notifEmails :: V.Vector Text
  , slackChannels :: V.Vector Text
  , discordChannels :: V.Vector Text
  , phoneNumbers :: V.Vector Text
  , pagerdutyServices :: V.Vector Text
  , teamId :: Maybe ProjectMembers.TeamId
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, FromForm)


data TeamRejection
  = NonMemberInTeam
  | DuplicateHandle
  | TeamNameRequired
  | TeamNameTooShort
  | TeamNameTooLong
  | TeamNameInvalidChars
  | HandleRequired
  | HandleTooShort
  | HandleTooLong
  | HandleInvalidChars
  | HandleNotLowercaseStart
  | InvalidTeamEmail Text
  | DiscordChannels DiscordChannelRefusal
  deriving stock (Eq, Show)


instance Refusal TeamRejection where
  refusalMessage = \case
    NonMemberInTeam -> "Some team members are not project members"
    DuplicateHandle -> "Team handle already exists for this project."
    TeamNameRequired -> "Team name is required"
    TeamNameTooShort -> "Team name must be at least 3 characters"
    TeamNameTooLong -> "Team name must be less than 100 characters"
    TeamNameInvalidChars -> "Invalid characters in team name"
    HandleRequired -> "Handle is required"
    HandleTooShort -> "Handle must be at least 3 characters"
    HandleTooLong -> "Handle must be less than 50 characters"
    HandleInvalidChars -> "Handle must be lowercase, no spaces, and hyphens only"
    HandleNotLowercaseStart -> "Handle must start with a lowercase letter"
    InvalidTeamEmail email -> "Invalid email format: " <> email
    DiscordChannels refusal -> refusalMessage refusal


-- | The page a team save lands on: the team itself when edited from its own view.
data TeamSaved = TeamCreated Projects.ProjectId | TeamUpdated Projects.ProjectId (Maybe Text)
  deriving stock (Eq, Show)


instance Outcome TeamSaved where
  outcomeRedirect =
    Just . \case
      TeamCreated pid -> Links.urls.projects.teamsManageGet pid Nothing
      TeamUpdated pid handleM -> maybe (Links.urls.projects.teamsManageGet pid Nothing) (\h -> Links.urls.projects.teamGet pid h Nothing) handleM
  outcomeToast =
    Just . \case
      TeamCreated _ -> "Team saved successfully"
      TeamUpdated _ _ -> "Team updated successfully"


validateTeamDetails :: Text -> Text -> V.Vector Text -> Either TeamRejection ()
validateTeamDetails name handle notifEmails = validateName name >> validateHandle handle >> forM_ notifEmails validateEmail
  where
    validateName n
      | T.null (T.strip n) = Left TeamNameRequired
      | T.length (T.strip n) < 3 = Left TeamNameTooShort
      | T.length n > 100 = Left TeamNameTooLong
      | not $ T.all (\c -> isAlphaNum c || c `T.elem` " -_") n = Left TeamNameInvalidChars
      | otherwise = pass
    validateHandle h
      | T.null h = Left HandleRequired
      | T.length h < 3 = Left HandleTooShort
      | T.length h > 50 = Left HandleTooLong
      | not $ T.all (\c -> isLower c || isDigit c || c == '-') h = Left HandleInvalidChars
      | not $ any (isLower . fst) (T.uncons h) = Left HandleNotLowercaseStart
      | otherwise = pass
    validateEmail email = unless (validEmail email) $ Left $ InvalidTeamEmail email


-- | The @users_email_format@ check, plus a dotted domain, so a bad invite is refused rather than 500ing the insert.
--
-- >>> map validEmail ["a.b+c@x.io", "a@sub-1.x.io", "a b@x.io", "a@x", "@x.io", "a@-x.io", "a@x..io", "é@x.io"]
-- [True,True,False,False,False,False,False,False]
validEmail :: Text -> Bool
validEmail email = case T.splitOn "@" email of
  [user, domain] | not (T.null user), T.all (\c -> isAscii c && (isAlphaNum c || T.elem c ".!#$%&'*+/=?^_`{|}~-")) user, labels@(_ : _ : _) <- T.splitOn "." domain -> all label labels
  _ -> False
  where
    label l = not (T.null l) && T.length l <= 63 && T.all (\c -> isAscii c && (isAlphaNum c || c == '-')) l && T.head l /= '-' && T.last l /= '-'


manageTeamPostH :: Projects.ProjectId -> TeamForm -> Maybe Text -> ATAuthCtx (ActionResult TeamRejection TeamSaved)
manageTeamPostH pid form tmView = act do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  projMembers <- V.fromList <$> ProjectMembers.selectActiveProjectMembers pid
  let validMemberIds = V.map (.userId) projMembers
      teamDetails = ProjectMembers.TeamDetails form.teamName form.teamDescription form.teamHandle form.teamMembers form.notifEmails form.slackChannels form.discordChannels form.phoneNumbers form.pagerdutyServices V.empty
      saved outcome = Right outcome <$ addTriggerEvent "closeModal" ""
  appCtx <- ask @AuthContext
  unbound <- foreignDiscordChannels appCtx.config.discordBotToken pid (V.toList form.discordChannels)
  case (V.all (`V.elem` validMemberIds) form.teamMembers, validateTeamDetails form.teamName form.teamHandle form.notifEmails, form.teamId) of
    (False, _, _) -> pure $ Left NonMemberInTeam
    (_, Left e, _) -> pure $ Left e
    _ | Just refusal <- unbound -> pure $ Left $ DiscordChannels refusal
    (_, _, Just tid) -> do
      _ <- ProjectMembers.updateTeam pid tid teamDetails
      saved $ TeamUpdated pid (form.teamHandle <$ tmView)
    (_, _, Nothing) ->
      ProjectMembers.createTeam pid (Just sess.persistentSession.userId) teamDetails >>= \case
        Just _ -> saved $ TeamCreated pid
        Nothing -> pure $ Left DuplicateHandle


newtype TBulkActionForm = TBulkActionForm
  { itemId :: [UUID.UUID]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromForm)


-- | Outside the team list view, the browser goes back to it.
data TeamsDeleted = TeamsDeleted Projects.ProjectId (Maybe Text)
  deriving stock (Eq, Show)


instance Outcome TeamsDeleted where
  outcomeRedirect (TeamsDeleted pid listViewM) = Links.urls.projects.teamsManageGet pid Nothing <$ guard (isNothing listViewM)


data TeamsDeleteRejection = TeamsNotOwned | UnknownTeamAction
  deriving stock (Eq, Show)


instance Refusal TeamsDeleteRejection where
  refusalMessage = \case
    TeamsNotOwned -> "You may only delete teams you own"
    UnknownTeamAction -> "Invalid action"


manageTeamBulkActionH :: Projects.ProjectId -> Text -> TBulkActionForm -> Maybe Text -> ATAuthCtx (ActionResult TeamsDeleteRejection TeamsDeleted)
manageTeamBulkActionH pid action TBulkActionForm{itemId} listViewM = act do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  case action of
    "delete" -> do
      teamVm <- ProjectMembers.getTeamsById pid $ V.fromList $ coerce itemId
      if all (\team -> Just sess.user.id == team.created_by) teamVm
        then Right (TeamsDeleted pid listViewM) <$ ProjectMembers.deleteTeams pid (V.fromList $ coerce itemId)
        else pure $ Left TeamsNotOwned
    _ -> pure $ Left UnknownTeamAction


data ManageTeams
  = ManageTeamsGet (PageCtx (Projects.ProjectId, V.Vector ProjectMembers.ProjectMemberVM, [BotUtils.Channel], [BotUtils.Channel], V.Vector ProjectMembers.TeamVM))
  | ManageTeamsGet' (Projects.ProjectId, V.Vector ProjectMembers.ProjectMemberVM, [BotUtils.Channel], [BotUtils.Channel], V.Vector ProjectMembers.TeamVM)
  | ManageTeamGet (PageCtx (Projects.ProjectId, ProjectMembers.TeamVM, V.Vector ProjectMembers.ProjectMemberVM, [BotUtils.Channel], [BotUtils.Channel]))
  | ManageTeamGet' (Projects.ProjectId, ProjectMembers.TeamVM, V.Vector ProjectMembers.ProjectMemberVM, [BotUtils.Channel], [BotUtils.Channel])
  | ManageTeamGetError (PageCtx (Projects.ProjectId, Text))


instance ToHtml ManageTeams where
  toHtml (ManageTeamsGet (PageCtx bwconf (pid, members, slackChannels, discordChannels, teams))) = toHtml $ PageCtx bwconf $ manageTeamsPage pid members slackChannels discordChannels teams
  toHtml (ManageTeamsGet' (pid, members, slackChannels, discordChannels, teams)) = toHtml $ manageTeamsPage pid members slackChannels discordChannels teams
  toHtml (ManageTeamGet (PageCtx bwconf (pid, team, members, slackChannels, discordChannels))) = toHtml $ PageCtx bwconf $ teamPage pid team members slackChannels discordChannels
  toHtml (ManageTeamGet' (pid, team, members, slackChannels, discordChannels)) = toHtml $ teamPage pid team members slackChannels discordChannels
  toHtml (ManageTeamGetError (PageCtx bwconf (pid, message))) = toHtml $ PageCtx bwconf $ teamPageNF pid message
  toHtmlRaw = toHtml


manageTeamsGetH :: Projects.ProjectId -> Maybe Text -> ATAuthCtx (RespHeaders ManageTeams)
manageTeamsGetH pid layoutM = do
  (_, _, bw) <- mkPageCtx pid
  (projMembers, channels, discordChannels) <- teamPageData pid
  teams <- V.fromList <$> ProjectMembers.getTeamsVM pid
  let bwconf = bw{pageTitle = "Team", isSettingsPage = True}
      payload = (pid, projMembers, channels, discordChannels, teams)
  addRespHeaders $ maybe (ManageTeamsGet $ PageCtx bwconf payload) (const $ ManageTeamsGet' payload) layoutM


-- | Tagify option shape for a single channel: `#`-prefixed display name + raw id.
channelJSON :: BotUtils.Channel -> AE.Value
channelJSON x = AE.object ["name" AE..= ("#" <> x.channelName), "value" AE..= x.channelId]


manageTeamsPage :: Projects.ProjectId -> V.Vector ProjectMembers.ProjectMemberVM -> [BotUtils.Channel] -> [BotUtils.Channel] -> V.Vector ProjectMembers.TeamVM -> Html ()
manageTeamsPage pid projMembers channels discordChannels teams = do
  settingsSection_ do
    headerRow_ [class_ "max-w-2xl"] do
      settingsH2_ "Team"
      dialogTrigger_ "n-new-team-modal" [class_ "btn btn-sm btn-primary gap-1.5 whitespace-nowrap"] $ faSprite_ "plus" "regular" "w-3 h-3" >> "New Team"
      teamModal pid Nothing projMembers channels discordChannels False
    div_ [class_ "max-w-2xl"] $ teamTabsHeader_ pid "teams" (V.length projMembers) (V.length teams)

    if V.null teams
      then div_ [class_ "py-12 text-center surface-raised rounded-2xl max-w-2xl"] $ emptyState_ def{size = ESCompact} "No teams yet" "Create a team to route alerts to the right people."
      else
        div_ [class_ "w-full"]
          $ toHtml
            Table
              { config = def{Table.elemID = "teams_table", Table.renderAsTable = True}
              , columns =
                  [ Table.col "Name" \team -> nameCell pid team.name team.description team.handle team.is_everyone
                  , Table.col "Members" $ memberCell . (.members)
                  , Table.col "Notifications" notifsCell
                  , Table.col "Modified" \team -> span_ [class_ "monospace text-textWeak text-xs whitespace-nowrap"] $ toHtml $ toText $ formatTime defaultTimeLocale "%b %-e" team.updated_at
                  ]
              , rows = teams
              , features =
                  def
                    { Table.rowAttrs = Just $ const [class_ "group/row hover:bg-fillWeaker"]
                    , Table.search = if V.length teams >= 5 then Just Table.ClientSide else Nothing
                    }
              }


nameCell :: Projects.ProjectId -> Text -> Text -> Text -> Bool -> Html ()
nameCell pid name description handle isEveryone = do
  span_ [class_ "flex items-center gap-2 min-w-0"] do
    a_ [href_ (Links.urls.projects.teamGet pid handle Nothing), class_ "font-medium text-textStrong hover:text-textBrand hover:underline underline-offset-2"] $ toHtml name
    when isEveryone $ tonePill_ BrandBadge "Default"
    span_ [class_ "text-textWeak text-sm overflow-ellipsis truncate"] $ toHtml description


memberCell :: V.Vector ProjectMembers.TeamMemberVM -> Html ()
memberCell members = do
  div_ [class_ "inline-block flex -space-x-2"] do
    forM_ members \m ->
      div_ [class_ "inline-block mx-0.5", term "data-tippy-content" m.memberName]
        $ img_ [class_ "inline-block h-6 w-6 rounded-full border border-strokeWeak ", src_ m.memberAvatar, alt_ "User avatar", term "loading" "lazy", term "decoding" "async"]


notifsCell :: ProjectMembers.TeamVM -> Html ()
notifsCell team =
  div_ [class_ "flex items-center gap-2"]
    $ forM_
      ( [ (team.slack_channels, "slack", "Slack")
        , (team.discord_channels, "discord", "Discord")
        , (team.notify_emails, "envelope", "Email")
        , (team.pagerduty_services, "pager", "PagerDuty")
        ]
          :: [(V.Vector Text, Text, Text)]
      )
      \(ch, icon, tip) -> unless (V.null ch) $ div_ [term "data-tippy-content" tip] $ faSprite_ icon "solid" "h-3.5 w-3.5"


teamGetH :: Projects.ProjectId -> Text -> Maybe Text -> ATAuthCtx (RespHeaders ManageTeams)
teamGetH pid handle layoutM = do
  (_, _, bw) <- mkPageCtx pid
  teamVm <- ProjectMembers.getTeamByHandle pid handle
  (projMembers, channels, discordChannels) <- teamPageData pid
  case teamVm of
    Just team -> do
      let bwconf =
            bw
              { pageTitle = "Team details"
              , pageActions =
                  if team.is_everyone
                    then Nothing
                    else Just $ dialogTrigger_ (team.handle <> "-new-team-modal") [class_ "btn btn-sm gap-2"] do
                      faSprite_ "pen-to-square" "regular" "h-4 w-4"
                      "Edit"
              }
      let payload = (pid, team, projMembers, channels, discordChannels)
      addRespHeaders $ maybe (ManageTeamGet $ PageCtx bwconf payload) (const $ ManageTeamGet' payload) layoutM
    Nothing -> addRespHeaders $ ManageTeamGetError $ PageCtx bw{pageTitle = "Team details"} (pid, handle)


teamPage :: Projects.ProjectId -> ProjectMembers.TeamVM -> V.Vector ProjectMembers.ProjectMemberVM -> [BotUtils.Channel] -> [BotUtils.Channel] -> Html ()
teamPage pid team projMembers slackChannels discordChannels = do
  let isEveryone = team.is_everyone
      notifRow_ :: Text -> Text -> Html () -> [Text] -> Bool -> Html ()
      notifRow_ icon iconType lbl vals inherited = div_ [class_ "flex items-start gap-3 py-2.5 px-4"] do
        span_ [class_ "w-5 h-5 flex items-center justify-center shrink-0"] $ faSprite_ icon iconType "h-4 w-4 text-iconNeutral"
        div_ [class_ "flex-1 min-w-0"] do
          div_ [class_ "text-sm font-medium text-textStrong"] lbl
          div_ [class_ "text-xs text-textWeak mt-0.5 break-words"] do
            if null vals then span_ [class_ "italic"] "Not configured" else toHtml $ T.intercalate ", " vals
            when inherited $ span_ [class_ "ml-1 text-textBrand"] "· from Integrations"
      resolveChannel chans cid = maybe cid (("#" <>) . (.channelName)) $ find (\x -> x.channelId == cid) chans
      lazySection_ :: Text -> Text -> Text -> Text -> Text -> Html ()
      lazySection_ secId icon title searchPh url = div_ [class_ "surface-raised rounded-2xl overflow-hidden"] do
        div_ [class_ "flex items-center justify-between w-full p-4 border-b border-strokeWeak"] do
          span_ [class_ "flex items-center gap-2 text-sm font-semibold text-textStrong"] (faSprite_ icon "regular" "h-4 w-4" >> toHtml title)
          searchInput_ "w-64 bg-fillWeak border-0" searchPh [filterInputAttr_ $ "#" <> secId <> " tr"]
        div_ [class_ "w-full max-h-96 overflow-y-auto", id_ secId] do
          unless (T.null url) $ a_ [hxGet_ url, hxTrigger_ "intersect once", hxTarget_ $ "#" <> secId, hxSwap_ "outerHTML"] ""
          emptyState_ def{icon = Just icon, size = ESCompact} ("No " <> T.toLower title <> " linked") ""
  section_ [id_ "main-content", class_ "w-full py-8"] $ div_ [class_ "max-md:px-2 px-4 w-full"] do
    div_ [class_ "mb-6 flex items-center gap-3"] do
      a_ [href_ (Links.urls.projects.teamsManageGet pid Nothing), class_ "text-iconNeutral hover:text-iconBrand"] $ faSprite_ "arrow-left" "regular" "h-4 w-4"
      h2_ [class_ "text-textStrong text-3xl font-semibold flex items-center gap-2"] do
        toHtml team.name
        when isEveryone $ tonePill_ BrandBadge "Default"
    when isEveryone
      $ div_ [class_ "mb-6"]
      $ callout_ BrandBadge Nothing do
        "@everyone automatically includes all project members. "
        "Channels configured on the "
        a_ [href_ (Links.urls.projects.integrationGet pid), class_ "text-textBrand underline"] "Integrations page"
        " are automatically included in @everyone."
    div_ [class_ "flex gap-4 h-full"] do
      div_ [class_ "w-4/12 space-y-4"] do
        panel_ Raised def{icon = Just "circle-info"} "Details" do
          div_ [class_ "space-y-2 text-sm"] do
            div_ [class_ "flex gap-2"] $ span_ [class_ "text-textWeak w-16"] "Handle" >> span_ [class_ "text-textStrong"] (toHtml $ "@" <> team.handle)
            unless (T.null team.description) $ div_ [class_ "flex gap-2"] $ span_ [class_ "text-textWeak w-16"] "About" >> span_ [class_ "text-textStrong"] (toHtml team.description)
        let members = if isEveryone then (\m -> ("/api/avatar/" <> m.userId.toText, m.first_name <> " " <> m.last_name, CI.original m.email)) <$> projMembers else (\m -> (m.memberAvatar, m.memberName, m.memberEmail)) <$> team.members
        panel_ Raised def{icon = Just "users", subtitle = Just $ " (" <> show (V.length members) <> ")"} "Members" do
          div_ [class_ "divide-y divide-strokeWeak -mx-4"] $ forM_ members \(avatar, name, email) ->
            div_ [class_ "flex items-center gap-3 py-2.5 px-4"] $ img_ [src_ avatar, class_ "w-8 h-8 rounded-full border border-strokeWeak", term "loading" "lazy", term "decoding" "async"] >> div_ [] (div_ [class_ "text-sm font-medium text-textStrong"] (toHtml name) >> div_ [class_ "text-xs text-textWeak"] (toHtml email))
        panel_ Raised def{icon = Just "bell"} "Notifications" $ div_ [class_ "divide-y divide-strokeWeak -mx-4"] do
          notifRow_ "envelope" "regular" "Email" (V.toList team.notify_emails) isEveryone
          notifRow_ "slack" "solid" "Slack" (V.toList $ V.map (resolveChannel slackChannels) team.slack_channels) isEveryone
          notifRow_ "discord" "solid" "Discord" (V.toList $ V.map (resolveChannel discordChannels) team.discord_channels) isEveryone
          notifRow_ "whatsapp" "solid" "WhatsApp" (V.toList team.phone_numbers) False
          notifRow_ "pager" "solid" "PagerDuty" (V.toList team.pagerduty_services) False
          unless isEveryone do
            let hasAnyChannel = not (V.null team.notify_emails && V.null team.slack_channels && V.null team.discord_channels && V.null team.phone_numbers && V.null team.pagerduty_services)
            div_ [class_ "px-4 pt-3 pb-2"] do
              callout_ BrandBadge (Just "Test your notification setup") $ div_ [class_ "flex items-center justify-between gap-3"] do
                "Sends a test alert to all configured channels"
                renderInlineTestButton pid Settings.TCAll (Just team.id) True hasAnyChannel
              div_ [id_ $ "team-test-history-" <> team.id.toText, hxGet_ (Links.urls.projects.notificationsTestHistoryGet pid), hxTrigger_ "testSent from:body", hxSwap_ "innerHTML", class_ "mt-3"] mempty
      div_ [class_ "flex-1 space-y-4"] do
        lazySection_ "monitors-section" "bell" "Monitors" "Search monitors..." ((Links.urls.monitors pid).teamAlertsGetH team.id)
        lazySection_ "dashboards-section" "chart-area" "Dashboards" "Search dashboards..." (Links.urls.dashboardsGetList pid Nothing Nothing (Just team.id) Nothing Nothing Nothing def)
        lazySection_ "services-section" "server" "Services" "Search services..." ""
    unless isEveryone $ teamModal pid (Just team) projMembers slackChannels discordChannels True


teamPageNF :: Projects.ProjectId -> Text -> Html ()
teamPageNF pid handle = do
  section_ [id_ "main-content", class_ "w-full py-16"]
    $ emptyState_ def{icon = Just "circle-xmark"} ("Team not found: " <> handle) "We couldn't find the team you're looking for."


manageMembersGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders ManageMembers)
manageMembersGetH pid = do
  (sess, project, bw) <- mkPageCtx pid
  permission <- ProjectMembers.getSessionPermission pid sess.user.id
  projMembers <- V.fromList <$> ProjectMembers.selectAllProjectMembers pid
  teamsCount <- length <$> ProjectMembers.getTeamsVM pid
  let bwconf = bw{pageTitle = "Team", isSettingsPage = True}
  addRespHeaders $ ManageMembersGet $ PageCtx bwconf (pid, projMembers, project.paymentPlan, teamsCount, permission)


data ManageMembers
  = ManageMembersGet {unwrapGet :: PageCtx (Projects.ProjectId, V.Vector ProjectMembers.ProjectMemberWithStatusVM, Text, Int, Maybe ProjectMembers.Permissions)}
  | ManageMembersPost {unwrapPost :: (Projects.ProjectId, V.Vector ProjectMembers.ProjectMemberWithStatusVM, Text, Int, Maybe ProjectMembers.Permissions)}


instance ToHtml ManageMembers where
  toHtml (ManageMembersGet (PageCtx bwconf (pid, members, plan, teamsCount, permission))) = toHtml $ PageCtx bwconf $ manageMembersBody pid members plan teamsCount permission
  toHtml (ManageMembersPost (pid, members, plan, teamsCount, permission)) = toHtml $ manageMembersBody pid members plan teamsCount permission
  toHtmlRaw = toHtml


teamTabsHeader_ :: Projects.ProjectId -> Text -> Int -> Int -> Html ()
teamTabsHeader_ pid active membersCount teamsCount = do
  let tab label key count = do
        let url = if key == "members" then Links.urls.projects.membersManageGet pid else Links.urls.projects.teamsManageGet pid Nothing
        a_
          ( [ class_ $ "flex items-center gap-2 a-tab border-b border-b-strokeWeak px-3 py-2 text-sm" <> (if active == key then " t-tab-active" else "")
            , href_ url
            ]
              <> swapTarget_ (T.drop 1 settingsContentTarget) url
          )
          do
            toHtml (label :: Text)
            span_ [class_ "text-textDisabled text-xs font-normal"] $ toHtml $ fmtInt count
  div_ [class_ "justify-start items-start gap-4 flex mb-6 text-sm"] do
    tab "Members" "members" membersCount
    tab "Teams" "teams" teamsCount


manageMembersBody :: Projects.ProjectId -> V.Vector ProjectMembers.ProjectMemberWithStatusVM -> Text -> Int -> Maybe ProjectMembers.Permissions -> Html ()
manageMembersBody pid projMembers paymentPlan teamsCount permission =
  settingsSection_ do
    settingsH2_ "Team"
    teamTabsHeader_ pid "members" (V.length projMembers) teamsCount
    unless canManage $ p_ [class_ "mb-4 text-sm text-textWeak"] "A project admin can invite members, change roles, and remove members."

    div_ [class_ "space-y-6"] do
      when (Projects.isFreeTier paymentPlan && V.length projMembers > 1)
        $ callout_ WarningBadge (Just "Free projects are limited to the project owner") "Additional team members are disabled and cannot access the project. Upgrade to enable team access."

      form_ [class_ "space-y-6", hxPost_ $ Links.urls.projects.membersManagePost pid Nothing, hxTarget_ settingsContentTarget, hxSwap_ "innerHTML", hxIndicator_ "#submitIndicator"] do
        when canManage $ div_ [class_ "space-y-2"] do
          label_ [class_ "text-sm font-medium text-textStrong block", Lucid.for_ "new-member-email"] "Invite new member"
          div_ [class_ "flex flex-wrap gap-2"] do
            input_ [type_ "email", name_ "emails", id_ "new-member-email", Aria.label_ "Invite new member email", class_ "input input-sm input-bordered min-w-0 w-full sm:w-auto sm:flex-1", placeholder_ "colleague@company.com", required_ "true"]
            select_ [name_ "permissions", Aria.label_ "New member role", class_ "select select-sm select-bordered w-28", data_ "tippy-content" roleTooltip] $ roleOptions_ Nothing
            button_ [class_ "btn btn-sm btn-primary gap-1", hxIndicator_ "#inviteIndicator"] do
              htmxIndicator_ "inviteIndicator" LdXS
              faSprite_ "paper-plane" "regular" "w-3 h-3"
              span_ "Invite"
          p_ [class_ "text-xs text-textWeak"] $ toHtml roleTooltip

        div_ [class_ "space-y-3"] do
          headerRow_ [] do
            h3_ [class_ "text-sm font-medium text-textStrong"] $ toHtml $ "Members (" <> fmtInt (V.length projMembers) <> ")"
            when (canManage && not (V.null projMembers)) $ button_
              [ class_ "btn btn-sm gap-1.5"
              , disabled_ "true"
              , id_ "saveMembersBtn"
              , term "formnovalidate" ""
              , [__| on change from closest <form/> remove @disabled from me then add .btn-primary to me end
                  on click if #new-member-email.validity.typeMismatch call #new-member-email.reportValidity() halt end
                |]
              ]
              do
                faSprite_ "check" "regular" "w-3 h-3"; "Save changes"
          div_ [class_ "divide-y divide-strokeWeak rounded-xl border border-strokeWeak overflow-hidden"]
            $ if V.null projMembers
              then emptyState_ def{size = ESCompact} "No members yet" "Invite someone to get started."
              else V.imapM_ (memberRowWithStatus pid canManage) projMembers
  where
    canManage = permission == Just ProjectMembers.PAdmin
    roleTooltip :: Text
    roleTooltip = "Admin: manage team, billing, and settings · Editor: create dashboards and alerts · Viewer: read-only"


memberRowWithStatus :: Projects.ProjectId -> Bool -> Int -> ProjectMembers.ProjectMemberWithStatusVM -> Html ()
memberRowWithStatus pid canManage idx prM = do
  let email = CI.original prM.email
      memberId = prM.id.toText
      isOwner = idx == 0
      isDisabled = not prM.active && not isOwner
  div_ [class_ $ "px-4 py-3 flex items-center gap-3" <> if isDisabled then " opacity-60" else "", id_ $ "member-" <> memberId] do
    div_ [class_ "flex-1 min-w-0"] $ div_ [class_ "flex items-center gap-2"] do
      input_ [type_ "text", name_ "emails", Aria.label_ ("Email address for " <> email), value_ email, readonly_ "true", class_ $ "bg-transparent w-full text-sm truncate focus:outline-none cursor-default" <> if isDisabled then " text-textWeak" else " text-textStrong"]
      when isOwner $ tonePill_ BrandBadge "Owner"
      when isDisabled $ tonePill_ WarningBadge "Disabled"
    div_ [class_ "flex items-center gap-2"] do
      select_ ([name_ "permissions", Aria.label_ ("Role for " <> email), class_ $ "select select-sm select-bordered text-sm" <> if isDisabled then " opacity-50" else ""] <> [disabled_ "" | not canManage]) $ roleOptions_ (Just $ display prM.permission)
      when (canManage && not isOwner) $ button_ [class_ "btn btn-sm btn-ghost text-iconNeutral hover:text-iconError hover:bg-fillError-weak", Aria.label_ "Remove member", hxDelete_ $ Links.urls.projects.membersDeleteH pid prM.id, hxTarget_ $ "#member-" <> memberId, hxSwap_ "outerHTML", hxConfirm_ "Remove this member from the project?"] $ faSprite_ "trash" "regular" "w-4 h-4"


-- | The member's row is swapped for this empty body.
data MemberRemoved = MemberRemoved
  deriving stock (Eq, Generic, Show)
  deriving (Outcome) via Says "Member removed" MemberRemoved


data MemberRejection = MemberNotFound | CannotRemoveSelf
  deriving stock (Eq, Show)


instance Refusal MemberRejection where
  refusalMessage = \case
    MemberNotFound -> "Member not found"
    CannotRemoveSelf -> "You cannot remove yourself"


deleteMemberH :: Projects.ProjectId -> ProjectMembers.ProjectMemberId -> ATAuthCtx (ActionResult MemberRejection MemberRemoved)
deleteMemberH pid memberId = act do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  let currUserId = sess.persistentSession.userId
  projMembers <- ProjectMembers.selectActiveProjectMembers pid
  case find (\m -> m.id == memberId) projMembers of
    Nothing -> pure $ Left MemberNotFound
    Just member | member.userId == currUserId -> pure $ Left CannotRemoveSelf
    Just member -> do
      _ <- ProjectMembers.softDeleteProjectMembers (memberId :| [])
      Projects.logAuditS pid Projects.AEMemberRemoved sess $ Just $ AE.object ["removed_email" AE..= CI.original member.email]
      pure $ Right MemberRemoved


-- | A billing provider page (portal or checkout) the browser is sent to.
newtype BillingRedirect = BillingRedirect Text
  deriving stock (Eq, Show)


instance Outcome BillingRedirect where outcomeRedirect (BillingRedirect url) = Just url


data BillingRejection = PortalSessionFailed | CustomerIdMissing | SubscriptionIdMissing | NoActiveSubscription | CheckoutSessionFailed
  deriving stock (Eq, Show)


instance Refusal BillingRejection where
  refusalMessage = \case
    PortalSessionFailed -> "Failed to create billing portal"
    CustomerIdMissing -> "Customer ID not found"
    SubscriptionIdMissing -> "Subscription ID not found"
    NoActiveSubscription -> "No active subscription"
    CheckoutSessionFailed -> "Failed to create checkout session"


manageSubGetH :: Projects.ProjectId -> ATAuthCtx (ActionResult BillingRejection BillingRedirect)
manageSubGetH pid = act do
  (_, project) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  appCtx <- ask @AuthContext
  let envCfg = appCtx.config
  case Projects.projectProvider project of
    Projects.StripeProvider ->
      case project.customerId <|> project.orderId of
        Just customerId | not (T.null customerId) -> do
          maybeToRight PortalSessionFailed . fmap BillingRedirect <$> Settings.createStripePortalSession envCfg.stripeSecretKey customerId (Settings.billingUrl envCfg.hostUrl pid)
        _ -> pure $ Left CustomerIdMissing
    Projects.LemonSqueezyProvider -> do
      sub <- maybe (pure Nothing) (lsGet @SubPortalDataVals envCfg.lemonSqueezyApiKey . ("https://api.lemonsqueezy.com/v1/subscriptions/" <>)) project.subId
      pure $ maybeToRight SubscriptionIdMissing $ BillingRedirect . (.dataVal.attributes.urls.customerPortal) <$> sub
    Projects.NoBillingProvider -> pure $ Left NoActiveSubscription


newtype StripeCheckoutForm = StripeCheckoutForm {plan :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


stripeCheckoutInitH :: Projects.ProjectId -> StripeCheckoutForm -> ATAuthCtx (ActionResult BillingRejection BillingRedirect)
stripeCheckoutInitH pid form = act do
  (sess, project) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  appCtx <- ask @AuthContext
  let envCfg = appCtx.config
      lapsedSubId = guard (Projects.isFreeTier project.paymentPlan && Projects.projectProvider project == Projects.StripeProvider) *> mfilter (not . T.null) project.subId
  debts <-
    maybe
      (pure [])
      ( BackgroundJobs.getStripeInvoices envCfg.stripeSecretKey BackgroundJobs.OpenInvoices
          >=> either
            (\err -> Log.logAttention "Stripe reactivation invoice lookup failed" (pid.toText, err) >> throwError err503{errBody = "Unable to verify outstanding invoices. Please retry."})
            (pure . filter (\i -> i.status == "open" && i.amountRemaining > 0))
      )
      lapsedSubId
  -- Keyed to the buyer, not the project: people run several projects, and each one
  -- used to mint its own Stripe customer and hand out its own 30-day trial.
  billing <- Projects.userBilling sess.user.id
  maybeToRight CheckoutSessionFailed
    . fmap BillingRedirect
    <$> Settings.createStripeCheckoutSession
      (not billing.hasSubscribedBefore)
      billing.stripeCustomerId
      debts
      envCfg.stripeSecretKey
      envCfg.hostUrl
      pid
      form.plan
      envCfg.stripePriceIdGraduated
      envCfg.stripePriceIdGraduatedOverage
      envCfg.stripePriceIdByos


-- | Lemon Squeezy responses come wrapped in @{"data": ...}@. The Haskell
-- field is @dataVal@ (since @data@ is a keyword); 'Rename' maps it to the
-- on-the-wire key without a manual instance.
newtype LSData a = LSData {dataVal :: a}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "dataVal" "data"]] (LSData a)


-- | Bearer GET against api.lemonsqueezy.com, decoding the @{data: ...}@ wrapper.
lsGet :: forall a es. (AE.FromJSON a, HTTP :> es) => Text -> Text -> Eff es (Maybe (LSData a))
lsGet apiKey url = do
  response <- W.getWith (Settings.lemonSqueezyOpts apiKey) (toString url)
  pure $ AE.decode $ response ^. responseBody


newtype SubUrls = SubUrls {customerPortal :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAES.Snake SubUrls


newtype SubPortalAttributes = SubPortalAttributes {urls :: SubUrls}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAES.Snake SubPortalAttributes


newtype SubPortalDataVals = SubPortalDataVals {attributes :: SubPortalAttributes}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAES.Snake SubPortalDataVals


--------------------------------------------------------------------------------
-- CreateProject
--------------------------------------------------------------------------------

data CreateProjectFormError = CreateProjectFormError
  { titleE :: Maybe [String]
  , descriptionE :: Maybe [String]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default)


createProjectFormToModel :: Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> Text -> CreateProjectForm -> Projects.CreateProject
createProjectFormToModel pid subId firstSubItemId orderId paymentPlan CreateProjectForm{..} =
  Projects.CreateProject
    { id = pid
    , -- Read once, when the weekly report routine is provisioned ('Issues.provisionReportRoutines').
      weeklyNotif = True
    , dailyNotif = False
    , endpointAlerts = isJust endpointAlerts
    , errorAlerts = isJust errorAlerts
    , ..
    }


createProjectFormV :: Monad m => Valor CreateProjectForm m CreateProjectFormError
createProjectFormV =
  CreateProjectFormError
    <$> check1 (.title) (failIf ["name can't be empty"] T.null)
    <*> check1 (.description) Valor.pass


projectOnboardingH :: ATAuthCtx (Headers '[Header "Location" Text] (PageCtx (Html ())))
projectOnboardingH = do
  appCtx <- ask @AuthContext
  let envCfg = appCtx.config
  sess <- Projects.getSession
  -- The shared demo guest owns nothing: its projects never resolve, so each visit would add another.
  -- @/to_login@ drops the guest cookie first.
  when (Projects.isDemoGuest sess.user) $ throwError err302{errHeaders = [("Location", "/to_login?redirect_to=/p/new")]}
  projects <- Projects.selectProjectsForUser sess.persistentSession.userId
  let bwconf = (def :: BWConfig){sessM = Just sess, currProject = Nothing, pageTitle = "New Project", config = appCtx.config}
  pid <- case find (\pr -> Projects.isOnboarding pr.paymentPlan) projects of
    Just p -> pure p.id
    Nothing -> do
      pid <- UUIDId <$> UUID.genUUID
      _ <- Projects.insertProject Projects.CreateProject{id = pid, title = Discovery.suggestProjectName (CI.original sess.user.email), description = "", paymentPlan = "ONBOARDING", timeZone = "", subId = Nothing, firstSubItemId = Nothing, orderId = Nothing, weeklyNotif = True, dailyNotif = True, endpointAlerts = True, errorAlerts = True}
      projectKeyUUID <- UUID.genUUID
      encryptedKeyB64 <- ProjectApiKeys.encodeApiKeyB64 envCfg.apiKeyEncryptionSecretKey projectKeyUUID
      pApiKey <- ProjectApiKeys.newProjectApiKeys pid projectKeyUUID "Default API Key" ProjectApiKeys.ScopeIngest encryptedKeyB64
      _ <- ProjectApiKeys.insertProjectApiKey pApiKey
      _ <- ProjectMembers.insertProjectMembers [ProjectMembers.CreateProjectMembers pid sess.user.id ProjectMembers.PAdmin]
      Projects.logAuditS pid Projects.AEProjectCreated sess Nothing
      -- Name and region start inferred, so setup opens on connecting code; both stay editable a step back.
      void $ Projects.completeOnboardingStep pid (show QuickStart)
      pure pid
  pure $ addHeader (Links.urls.projects.onboading pid Nothing) $ PageCtx bwconf ""


data CreateProjectResp = CreateProjectResp
  { sess :: Projects.PersistentSession
  , pid :: Projects.ProjectId
  , env :: EnvConfig
  , paymentPlan :: Text
  , form :: CreateProjectForm
  , formError :: CreateProjectFormError
  , pro :: Projects.Project
  , isAdmin :: Bool
  }
  deriving stock (Generic, Show)


data CreateProject
  = CreateProject (PageCtx (Projects.PersistentSession, Projects.ProjectId, EnvConfig, Text, Bool, CreateProjectForm, CreateProjectFormError, Projects.Project))
  | ProjectPost CreateProjectResp
  deriving stock (Generic, Show)


instance HasField "unwrapCreateProjectResp" CreateProject (Maybe CreateProjectResp) where
  getField (CreateProject _) = Nothing
  getField (ProjectPost cpr) = Just cpr


instance ToHtml CreateProject where
  toHtml (CreateProject (PageCtx bwconf (_, pid, _, _, isAdmin, prf, _, _))) = toHtml $ PageCtx bwconf $ createProjectBody pid isAdmin prf
  toHtml (ProjectPost cpr) = toHtml $ createProjectBody cpr.pid cpr.isAdmin cpr.form
  toHtmlRaw = toHtml


projectSettingsGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders CreateProject)
projectSettingsGetH pid = do
  (sess, project, bw) <- mkPageCtx pid
  appCtx <- ask @AuthContext
  let onFlag = bool Nothing (Just "on")
      createProj =
        CreateProjectForm
          { title = project.title
          , description = project.description
          , emails = []
          , permissions = []
          , timeZone = project.timeZone
          , errorAlerts = onFlag project.errorAlerts
          , endpointAlerts = onFlag project.endpointAlerts
          , requireBoundPubsub = onFlag project.requireBoundPubsub
          }

  let bwconf = bw{pageTitle = "Project", isSettingsPage = True}
  isAdmin <- (== Just ProjectMembers.PAdmin) <$> ProjectMembers.getSessionPermission pid sess.user.id
  addRespHeaders $ CreateProject $ PageCtx bwconf (sess.persistentSession, pid, appCtx.config, project.paymentPlan, isAdmin, createProj, def @CreateProjectFormError, project)


data ProjectDeleted = ProjectDeleted
  deriving stock (Eq, Show)


instance Outcome ProjectDeleted where
  outcomeRedirect ProjectDeleted = Just "/"
  outcomeToast ProjectDeleted = Just "Deleted Project successfully"


data DemoProjectProtected = DemoProjectProtected
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Can't perform this action on the demo project" DemoProjectProtected


deleteProjectGetH :: Projects.ProjectId -> ATAuthCtx (ActionResult DemoProjectProtected ProjectDeleted)
deleteProjectGetH pid = act do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  appCtx <- ask @AuthContext
  if isDemoAndNotSudo pid sess.user.isSudo
    then pure $ Left DemoProjectProtected
    else do
      -- Before the row goes away: a subscription left running on a deleted project
      -- keeps charging the customer, and their next signup opens a second one.
      whenJustM (Projects.projectById pid) $ Settings.cancelProjectSubscription appCtx.config
      apiKeys <- ProjectApiKeys.projectApiKeysByProjectId pid
      Projects.deleteProject pid
      liftIO $ forM_ apiKeys \key -> Cache.insert appCtx.projectKeyCache key.keyPrefix Nothing
      BackgroundJobs.enqueueJobs appCtx [BackgroundJobs.DeletedProject pid]
      Right ProjectDeleted <$ Projects.logAuditS pid Projects.AEProjectDeleted sess Nothing


createProjectPostH :: Projects.ProjectId -> CreateProjectForm -> ATAuthCtx (RespHeaders CreateProject)
createProjectPostH pid createP = do
  (sess, project) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PEdit pid
  appCtx <- ask @AuthContext
  validationRes <- validateM createProjectFormV createP
  -- Only an admin sees the key-binding toggle, so only an admin's save may change it.
  isAdmin <- (== Just ProjectMembers.PAdmin) <$> ProjectMembers.getSessionPermission pid sess.user.id
  case validationRes of
    Right cpe -> addRespHeaders $ ProjectPost (CreateProjectResp sess.persistentSession pid appCtx.config "" createP cpe project isAdmin)
    Left cp -> processProjectPostForm isAdmin cp pid


data SubAttributes = SubAttributes
  { firstSubscriptionItem :: Settings.FirstSubItem
  , productName :: Text
  , status :: LSSubStatus
  , userEmail :: Maybe (CI.CI Text)
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAES.Snake SubAttributes


-- | Lemon Squeezy's subscription statuses; an unknown one fails the decode, so it never attaches.
data LSSubStatus = LSOnTrial | LSActive | LSPaused | LSPastDue | LSUnpaid | LSCancelled | LSExpired
  deriving stock (Eq, Read, Show)
  deriving (AE.FromJSON) via WrappedEnumSC 'Nothing "LS" LSSubStatus


newtype SubDataVals = SubDataVals {attributes :: SubAttributes}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAES.Snake SubDataVals


data PricingUpdateForm = PricingUpdateForm
  { orderIdM :: Maybe Text
  , plan :: Maybe Text
  , isOnboarding :: Maybe Bool
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default, FromForm)


-- | Onboarding continues into the project; elsewhere the pricing modal closes.
data PricingUpdated = PricingOnboarded Projects.ProjectId | PricingSaved
  deriving stock (Eq, Show)


instance Outcome PricingUpdated where
  outcomeRedirect = \case
    PricingOnboarded pid -> Just $ Links.urls.homeGet pid
    PricingSaved -> Nothing
  outcomeToast = \case
    PricingOnboarded _ -> Nothing
    PricingSaved -> Just "Pricing updated successfully"


data PricingRejection = SubscriptionLookupFailed | SubscriptionBilledElsewhere | SubscriptionNotActive | SubscriptionNotBound
  deriving stock (Eq, Generic, Show)


instance Refusal PricingRejection where
  refusalMessage = \case
    SubscriptionLookupFailed -> "Something went wrong while fetching subscription id"
    SubscriptionBilledElsewhere -> "This subscription already belongs to another project"
    SubscriptionNotActive -> "This subscription is no longer active"
    SubscriptionNotBound -> "We could not confirm this order was placed for this project. If you just paid, your plan updates once Lemon Squeezy confirms the payment."


pricingUpdateH :: Projects.ProjectId -> PricingUpdateForm -> ATAuthCtx (ActionResult PricingRejection PricingUpdated)
pricingUpdateH pid PricingUpdateForm{orderIdM, plan, isOnboarding} = act do
  (sess, project) <- ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PAdmin pid
  appCtx <- ask @AuthContext
  let envCfg = appCtx.config
      apiKey = envCfg.lemonSqueezyApiKey
  written <- case plan of
    Just "Open Source" | envCfg.basicAuthEnabled -> Right () <$ startUnpaidPlan OpenSource sess project
    _ -> case orderIdM of
      -- The order id comes from the form: it must be a number (it is spliced into the provider
      -- URL), its subscription must still be live (a cancelled, expired or refunded order kept its
      -- ids after the downgrade), must not already pay for another project, and must have been bought
      -- for this one (its checkout's webhook named it, or the buyer is the caller), or one admin could
      -- meter their usage onto someone else's subscription.
      Just orderId | T.null orderId || not (T.all isDigit orderId) -> pure $ Left SubscriptionLookupFailed
      Just orderId ->
        lsGet @[SubDataVals] apiKey ("https://api.lemonsqueezy.com/v1/orders/" <> orderId <> "/subscriptions") >>= \case
          Just sub | Just target <- viaNonEmpty head sub.dataVal -> do
            let subId = show target.attributes.firstSubscriptionItem.subscriptionId
                firstSubId = show target.attributes.firstSubscriptionItem.id
                productName = target.attributes.productName
                attach = do
                  setPlan sess project productName subId firstSubId orderId
                  void $ ProjectMembers.activateAllMembers pid
                  Right () <$ Settings.notifyPlanChange envCfg project (ET.planUpgradedEmail productName)
            if target.attributes.status `notElem` [LSActive, LSOnTrial, LSPastDue]
              then pure $ Left SubscriptionNotActive
              else
                Projects.subItemHolder pid firstSubId >>= \case
                  Projects.HeldElsewhere -> pure $ Left SubscriptionBilledElsewhere
                  Projects.BoundHere -> attach
                  Projects.Unclaimed -> if target.attributes.userEmail == Just sess.user.email then attach else pure $ Left SubscriptionNotBound
          _ -> pure $ Left SubscriptionLookupFailed
      Nothing -> Right () <$ startUnpaidPlan Free sess project
  forM written \() ->
    if Projects.isOnboarding project.paymentPlan || isOnboarding == Just True
      then pure $ PricingOnboarded pid
      else PricingSaved <$ addTriggerEvent "closeModal" ""


-- | The plans a project has without paying: Open Source (self-hosted only) keeps every member;
-- Free cancels any subscription and keeps only the owner.
data UnpaidPlan = OpenSource | Free


startUnpaidPlan :: UnpaidPlan -> Projects.Session -> Projects.Project -> ATAuthCtx ()
startUnpaidPlan plan sess project = do
  envCfg <- (.config) <$> ask @AuthContext
  case plan of
    OpenSource -> setPlan sess project "Open Source" "" "" "" >> void (ProjectMembers.activateAllMembers project.id)
    Free -> do
      -- Free clears sub_id below; cancel first, or the provider keeps billing a sub nothing points at.
      whenJustM (Projects.projectById project.id) (Settings.cancelProjectSubscription envCfg)
      setPlan sess project "Free" "" "" ""
      void $ ProjectMembers.deactivateNonOwnerMembers project.id
      unless (Projects.isOnboarding project.paymentPlan || Projects.isFreeTier project.paymentPlan)
        $ Settings.notifyPlanChange envCfg project (ET.planDowngradedEmail "was cancelled")


-- | Record the plan change; a project leaving onboarding is announced and synced.
setPlan :: Projects.Session -> Projects.Project -> Text -> Text -> Text -> Text -> ATAuthCtx ()
setPlan sess project name sid fid oid = do
  let pid = project.id
  appCtx <- ask @AuthContext
  void $ Projects.updateProjectPricing pid (Projects.PlanName name) (Projects.SubId sid) (Projects.SubItemId fid) (Projects.OrderId oid)
  void $ Projects.completeOnboardingStep pid (show Pricing)
  Projects.logAuditS pid Projects.AEPlanChanged sess $ Just $ AE.object ["plan" AE..= name]
  when (Projects.isOnboarding project.paymentPlan) do
    let fullName = sess.user.firstName <> " " <> sess.user.lastName
        foundUsFrom = fromMaybe "" $ project.questions >>= (`lookupValueText` "foundUsFrom")
    BackgroundJobs.enqueueJobs appCtx [BackgroundJobs.AnnounceNewProject sess.user.id pid fullName [foundUsFrom] foundUsFrom, BackgroundJobs.SlackConnectSync pid True, BackgroundJobs.SyncProjectContacts pid]


processProjectPostForm :: Bool -> Valor.Valid CreateProjectForm -> Projects.ProjectId -> ATAuthCtx (RespHeaders CreateProject)
processProjectPostForm isAdmin cpRaw pid = do
  appCtx <- ask @AuthContext
  let envCfg = appCtx.config
  (sess, project) <- Projects.sessionAndProject pid

  let cp = Valor.unValid cpRaw
  if isDemoAndNotSudo pid sess.user.isSudo
    then addErrorToast "Can't perform this action on the demo project" Nothing
    else do
      _ <- Projects.updateProject (createProjectFormToModel pid project.subId project.firstSubItemId project.orderId project.paymentPlan cp)
      when isAdmin $ Projects.setRequireBoundPubsub pid (isJust cp.requireBoundPubsub)
      Projects.logAuditS pid Projects.AEProjectUpdated sess Nothing
      addSuccessToast "Updated Project successfully" Nothing
  addRespHeaders $ ProjectPost (CreateProjectResp sess.persistentSession pid envCfg "" cp (def @CreateProjectFormError) project isAdmin)


createProjectBody :: Projects.ProjectId -> Bool -> CreateProjectForm -> Html ()
createProjectBody pid isAdmin cp = do
  settingsSection_ do
    settingsH2_ "Project Settings"

    form_
      [ class_ "space-y-5 sm:space-y-8"
      , hxPost_ $ Links.urls.projects.createPost pid
      , hxTarget_ settingsContentTarget
      , hxSwap_ "innerHTML"
      , id_ "createUpdateBodyForm"
      , hxIndicator_ "#createIndicator"
      ]
      do
        -- Project details
        div_ [class_ "space-y-4"] do
          formField_ FieldSm def{value = cp.title, placeholder = "My Project"} "Project Name" "title" True Nothing
          -- The browser fills this list once, so a morph must leave it alone.
          div_ [id_ "timeZoneField", term "hx-morph-skip-children" ""] $ formSelectField_ FieldSm "Timezone" "timeZone" False do
            option_ [value_ cp.timeZone, [__|init repeat for tz in Intl.supportedValuesOf('timeZone') make an Option from tz, tz then call my parentElement.add(it) end|]] $ toHtml cp.timeZone
          formField_ FieldSm def{inputType = "textarea", value = cp.description, placeholder = "What is this project about?", extraAttrs = [rows_ "3"]} "Description" "description" False Nothing

        -- Alert configuration
        div_ [class_ "border-t border-strokeWeak pt-1"]
          $ alertConfiguration pid cp

        when isAdmin
          $ div_ [class_ "border-t border-strokeWeak pt-4"]
          $ toggleRow_ "requireBoundPubsub" "Require API key on Pub/Sub messages" "Accept request logs published through Pub/Sub only when the message carries this project's API key. Turn on once every SDK sending to this project is updated."
          $ name_ "requireBoundPubsub"
          : [checked_ | isJust cp.requireBoundPubsub]

        -- Save button: muted until form is dirty
        div_ [class_ "flex justify-end pt-2"] do
          button_ [id_ "saveBtn", class_ "btn gap-1.5 btn-ghost text-textWeak max-sm:btn-block max-sm:btn-md sm:btn-sm", type_ "submit", disabled_ "true", dirtyFormSaveAttr_] do
            htmxIndicator_ "createIndicator" LdXS
            faSprite_ "floppy-disk" "regular" "w-3 h-3"
            span_ "Save Changes"

    -- Danger zone — compact
    div_ [class_ "border border-strokeError-weak rounded-xl p-4 flex max-sm:flex-col sm:items-center sm:justify-between gap-4"] do
      div_ [class_ "flex items-center gap-3 min-w-0"] do
        iconBadge_ IconSm ErrorBadge "triangle-alert"
        div_ [class_ "min-w-0"] do
          h3_ [class_ "text-sm font-medium text-textStrong"] "Delete project"
          p_ [class_ "text-xs text-textWeak"] "Permanently remove this project and all associated data."
      dangerAction_ "delete-project-modal" "trash" "Delete Project" "Delete project?" "This permanently removes the project and all associated data. This action cannot be undone." [hxDelete_ $ Links.urls.projects.deleteGet pid] "Delete project"


alertConfiguration :: Projects.ProjectId -> CreateProjectForm -> Html ()
alertConfiguration pid cp =
  div_ do
    div_ [class_ "flex items-center gap-2 mb-3"] do
      iconBadge_ IconXs NeutralBadge "bell"
      span_ [class_ "text-sm font-semibold text-textStrong"] "Notifications"
    div_ [class_ "divide-y divide-strokeWeak"]
      $ forM_
        ( [ ("New endpoint alerts", "endpointAlerts", "List newly detected API endpoints in the daily digest, sent at 9am in the project's time zone", isJust cp.endpointAlerts)
          , ("Runtime error alerts", "errorAlerts", "Receive immediate notifications for system errors", isJust cp.errorAlerts)
          ]
            :: [(Text, Text, Text, Bool)]
        )
        \(lbl, forId, descr, checked) -> div_ [class_ "py-3 first:pt-0 last:pb-0"] $ toggleRow_ forId lbl descr $ name_ forId : [checked_ | checked]
    p_ [class_ "mt-3 text-sm text-textWeak"] do
      "Weekly and daily reports are AI routines. "
      a_ [href_ $ Links.urls.aiRoutinesGet pid, class_ "text-textBrand hover:underline"] "Manage report routines"


-- Main Modal Component
teamModal :: Projects.ProjectId -> Maybe ProjectMembers.TeamVM -> V.Vector ProjectMembers.ProjectMemberVM -> [BotUtils.Channel] -> [BotUtils.Channel] -> Bool -> Html ()
teamModal pid team projMembers slackChans discordChans isInTeamView = do
  let encodeField f = encodeText $ maybe [] f team
      -- Tagify whitelists: members by user id and by email, channels by id.
      whiteList = encodeText $ (\x -> AE.object ["name" AE..= (x.first_name <> " " <> x.last_name), "email" AE..= x.email, "value" AE..= x.userId]) <$> projMembers
      emailWhiteList = encodeText $ (\x -> AE.object ["name" AE..= x.email, "value" AE..= x.email]) <$> projMembers
      -- Saved ids stay in the whitelist under their raw id when the provider could not list them (rate
      -- limit, lost access, deleted channel): resolving against a list without them empties the field,
      -- and saving the modal would then erase the team's channels.
      withSaved saved chans = encodeText $ map channelJSON chans <> [AE.object ["name" AE..= c, "value" AE..= c] | c <- maybe [] (toList . saved) team, c `notElem` map (.channelId) chans]
      (channelWhiteList, discordWhiteList) = (withSaved (.slack_channels) slackChans, withSaved (.discord_channels) discordChans)
      name = maybe "" (.name) team
      handle = maybe "" (.handle) team
      description = maybe "" (.description) team
      isEveryoneTeam = maybe False (.is_everyone) team
      prefix = maybe "n" (.handle) team
      modalId = prefix <> "-new-team-modal"
      mkId suffix = prefix <> "-" <> suffix
      membersTags = encodeField \t -> (.toText) . (.memberId) <$> t.members
      notifEmails = encodeField (.notify_emails)
      slackChannels = encodeField (.slack_channels)
      discordChannels = encodeField (.discord_channels)
      pagerdutyServicesTags = encodeField (.pagerduty_services)
      field_ lbl fid cfg = formField_ FieldSm cfg{inputId = Just (mkId fid), extraAttrs = required_ "true" : cfg.extraAttrs <> [disabled_ "" | isEveryoneTeam]} lbl fid False Nothing

  nativeDialog_ modalId (if isJust team then "Edit Team" else "Create Team") "p-6 max-w-lg w-full" do
    form_ [hxPost_ $ Links.urls.projects.teamsManagePost pid (guard isInTeamView $> "true"), hxExt_ "json-enc", hxVals_ [text|js:{teamMembers: window.getTagValues('#$prefix-team-members-input'), notifEmails: window.getTagValues('#$prefix-notif-emails-input'), slackChannels: window.getTagValues('#$prefix-slack-channels-input'), discordChannels: window.getTagValues('#$prefix-discord-channels-input'), pagerdutyServices: window.getTagValues('#$prefix-pagerduty-services-input'), phoneNumbers: []}|], hxSwap_ "none", class_ "flex flex-col gap-0 w-full"] do
      whenJust ((.id) <$> team) \tid -> input_ [type_ "hidden", name_ "teamId", value_ tid.toText]

      div_ [class_ "flex-1 overflow-y-auto max-h-[60vh] mt-4 divide-y divide-strokeWeak"] do
        -- Details
        div_ [class_ "space-y-3 pb-4"] do
          div_ [class_ "grid grid-cols-2 gap-3"] do
            field_ "Team Name" "teamName" def{placeholder = "e.g. Backend Team", value = name, extraAttrs = [autofocus_]}
            field_ "Handle" "teamHandle" def{placeholder = "e.g. backend-team", value = handle, extraAttrs = [pattern_ "^[a-z][a-z0-9\\-]*$"]}
          formField_ FieldSm def{inputType = "textarea", placeholder = "What does this team do?", value = description, inputId = Just (mkId "teamDescription"), extraAttrs = [class_ "min-h-12 resize-none"]} "Description" "teamDescription" False Nothing

        -- Members
        unless isEveryoneTeam
          $ div_ [class_ "py-4 space-y-1"]
          $ do
            sectionLabel_ "Members"
            formField_ FieldSm def "" (mkId "team-members-input") False
              $ Just
              $ tagInput_
                (mkId "team-members-input")
                "Start typing to search members..."
                [data_ "tagify-whitelist" whiteList, data_ "tagify-enforce-whitelist" "", data_ "tagify-text-prop" "name", data_ "tagify-initial" membersTags, data_ "tagify-resolve" ""]

        when isEveryoneTeam
          $ div_ [class_ "py-4"]
          $ callout_ BrandBadge Nothing do
            "The @everyone team automatically includes all project members. Use the "
            a_ [href_ (Links.urls.projects.integrationGet pid), class_ "text-textBrand underline"] "Integrations page"
            " for project-wide channels."

        -- Notifications
        div_ [class_ "pt-4 space-y-2"] do
          sectionLabel_ "Notifications"
          div_ [class_ "divide-y divide-strokeWeak [&>*]:py-2.5"] do
            forM_
              ( [ ("envelope", "Email", "notif-emails-input", "Add email addresses...", [data_ "tagify-whitelist" emailWhiteList, data_ "tagify-text-prop" "name", data_ "tagify-initial" notifEmails])
                , ("slack", "Slack", "slack-channels-input", "Add Slack channels...", [data_ "tagify-whitelist" channelWhiteList, data_ "tagify-enforce-whitelist" "", data_ "tagify-text-prop" "name", data_ "tagify-initial" slackChannels, data_ "tagify-resolve" ""])
                , ("discord", "Discord", "discord-channels-input", "Add Discord channels...", [data_ "tagify-whitelist" discordWhiteList, data_ "tagify-enforce-whitelist" "", data_ "tagify-text-prop" "name", data_ "tagify-initial" discordChannels, data_ "tagify-resolve" ""])
                ]
                  :: [(Text, Text, Text, Text, [Attribute])]
              )
              \(ic, lbl, fid, ph, attrs) -> formField_ FieldSm def{icon = Just ic} lbl (mkId fid) False $ Just $ tagInput_ (mkId fid) ph attrs
            formField_ FieldSm def{icon = Just "pager"} "PagerDuty" (mkId "pagerduty-services-input") False $ Just do
              tagInput_ (mkId "pagerduty-services-input") "Add integration keys..." [data_ "tagify-text-prop" "name", data_ "tagify-initial" pagerdutyServicesTags]
              disclosure_ [class_ "mt-1.5"] "text-xs text-textWeak hover:text-textStrong" "How to get your integration key"
                $ ol_ [class_ "text-xs text-textWeak space-y-1 mt-2 ml-4 list-decimal list-inside"] do
                  li_ "Open PagerDuty → Services"
                  li_ "Select your service → Integrations tab"
                  li_ "Add 'Events API v2' integration"
                  li_ "Copy the Integration Key"

      div_ [class_ "mt-3 flex justify-end gap-2"] do
        button_ [type_ "button", class_ "btn btn-sm btn-ghost", [__|on click call (closest <dialog/>).close()|]] "Cancel"
        button_ [class_ "btn btn-sm btn-primary", type_ "submit"]
          $ toHtml (if isJust team then "Save Changes" else "Create Team" :: Text)
