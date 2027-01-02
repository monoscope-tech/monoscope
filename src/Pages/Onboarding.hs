-- | Onboarding: QuickStart (project name + data region) routes to one of
-- AutoInstrument (GitHub + Setup agent PR), MonitorUrl (zero-code uptime) or
-- Instrument (AI-agent prompt / SDK / CLI), then Alerts. Info/Survey/NotifChannel/
-- Integration/Pricing are the legacy steps, still served for old @?step=@ links.
-- User-facing copy says "Setup agent", never the internal @pi-durable@ name.
module Pages.Onboarding (
  onboardingGetH,
  onboardingWithAccountH,
  setupNotice_,
  OnboardingStep (..),
  onboardingQuickStartPostH,
  onboardingDiscoverUrlsPostH,
  onboardingCreateUptimesPostH,
  onboardingStartInstrumentPostH,
  onboardingInstrumentStatusGetH,
  onboardingServiceRootsGetH,
  onboardingFinishPostH,
  onboardingAlertsPostH,
  onboardingInfoPostH,
  onboardingConfPostH,
  phoneEmailPostH,
  checkIntegrationGet,
  promptCopiedH,
  onboardingStepSkipped,
  dismissChecklistH,
  proxyLandingH,
  QuickStartForm (..),
  DiscoverUrlForm (..),
  CreateUptimesForm (..),
  StartInstrumentForm (..),
  OnboardingRedirect (..),
  DiscoveredEndpointsHtml (..),
  CreatedUptimesHtml (..),
  InstrumentStatusHtml (..),
  ServiceRootsHtml (..),
  NotifChannelForm (..),
  OnboardingInfoForm (..),
  OnboardingConfForm (..),
  OnboardingGet (..),
  OnboardingStepData (..),
  OnboardingStepPost (..),
  OnboardingPhoneEmailsPost (..),
  ChecklistDismissed (..),
  IntegrationCheck (..),
  InvalidAlertPhone (..),
  NoEventsYet (..),
  ProxiedPage (..),
) where

import BackgroundJobs.Types (BgJobs (AdConversion), Conversion (Activated), insertJob)
import Control.Lens qualified as L
import Data.Aeson qualified as AE
import Data.Aeson.Lens (key, _Array, _String)
import Data.CaseInsensitive qualified as CI
import Data.Default (def)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Notify qualified as Notify
import Data.Effectful.UUID qualified as UUID
import Data.Effectful.Wreq (HTTP)
import Data.Effectful.Wreq qualified as W (defaults, getWith, responseBody)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.Vector qualified as V (Vector, fromList, (!?))
import Database.PostgreSQL.Simple.Newtypes (getAeson)
import Effectful (Eff, (:>))
import Effectful.Concurrent.Async (concurrently)
import Effectful.Error.Static (Error, throwError)
import Effectful.Exception (trySync)
import Effectful.Reader.Static (ask)
import Effectful.State.Static.Local qualified as State
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Transaction.Sessions qualified as TxS
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx
import Lucid.Hyperscript (__)
import Models.Apis.Integrations (getDiscordDataByProjectId, getProjectSlackData)
import Models.Apis.MonitorDefinitions qualified as MD
import Models.Apis.Monitors qualified as Monitors
import Models.Apis.PrometheusScrapeConfigs qualified as PromCfg
import Models.Apis.Uptime qualified as Uptime
import Models.Projects.Activation qualified as Activation
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.OnboardingInstrument qualified as OI
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects (OnboardingStep (..))
import Models.Projects.Projects qualified as Projects
import NeatInterpolation (text)
import Network.Wreq qualified as Wreq
import Pages.BodyWrapper (BWConfig (..), Dep (..), PageCtx (..), loadDeps, mkAIPageCtx, stepUrl)
import Pages.Components
import Pages.Projects (UnpaidPlan (..), startUnpaidPlan)
import Pages.Settings qualified as Settings
import Pkg.DeriveUtils (UUIDId (..), assetUrl)
import Pkg.OnboardingDiscovery qualified as Discovery
import Pkg.OnboardingInstrument qualified as Instrument
import Pkg.Parser (requestKql)
import Relude hiding (ask)
import Servant (NoContent (..), ServerError, err404, err502)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Logging qualified as Log
import System.Types (ATAuthCtx, ActionResult, Done, HXRedirectDest, HXReswap, Outcome (..), Refusal (..), RespHeaders, Says (..), TriggerEvents, XWidgetJSON, act, addErrorToast, addRespHeaders, addTriggerEvent, done, redirectCS)
import Text.HTML.SanitizeXSS (sanitizeBalance)
import Utils (LoadingSize (..), LoadingType (..), encodeText, faSprite_, getDurationNSMS, inferWorkDomain, loadingIndicator_, lookupValueText, safeScrapeUrl, suggestProjectName, toUriStr)
import Web.Auth (mcpPath)
import Web.FormUrlEncoded
import Web.Links


-- Handlers -----------------------------------------------------------------------------

onboardingGetH :: Projects.ProjectId -> Maybe OnboardingStep -> ATAuthCtx (RespHeaders OnboardingGet)
onboardingGetH pid stepM = onboardingWithAccountH pid stepM Nothing


onboardingWithAccountH :: Projects.ProjectId -> Maybe OnboardingStep -> Maybe GitSync.GitHubCredentialId -> ATAuthCtx (RespHeaders OnboardingGet)
onboardingWithAccountH pid stepM preferred = do
  -- Onboarding renders with hideNavbar = True, so use mkAIPageCtx instead of mkPageCtx
  -- to skip 6 unused sidebar/facet/activation queries on every step transition.
  (sess, project, bw) <- mkAIPageCtx pid
  appCtx <- ask @AuthContext
  let questions = fromMaybe (AE.Object []) project.questions
      q = fromMaybe "" . lookupValueText questions
      host = T.dropWhileEnd (== '/') appCtx.config.hostUrl
      activeKey = do
        perms <- ProjectMembers.getSessionPermission pid sess.user.id
        if not (Projects.isDemoGuest sess.user) && any (>= ProjectMembers.PEdit) perms then Instrument.ensureActiveApiKey appCtx.config.apiKeyEncryptionSecretKey pid else pure "<API_KEY>"
      loadInstrumentData initialTab = do
        ((creds, repos), (latestRun, apiKey)) <-
          concurrently
            (concurrently (GitSync.getGitHubCredentials pid) (GitSync.getRepositories pid))
            (concurrently (OI.latestRunForProject pid) activeKey)
        let accounts = [c.id | c <- creds, isJust c.installationId]
        pure
          $ InstrumentHubStep
            { stepPid = pid
            , inOnboarding = Projects.isOnboarding project.paymentPlan || pid == Projects.demoProjectId
            , repositoryCount = length repos
            , apiKey = apiKey
            , hostUrl = host
            , initialTab = initialTab
            , repositorySetup = case accounts of
                [] -> InstallGitHub
                [account] -> PickRepositories (Just account)
                _ -> PickRepositories (mfilter (`elem` accounts) preferred)
            , repositories = filter (any (`elem` accounts) . (.credentialId)) repos
            , latestRun = latestRun
            }
      quickStart = do
        let email = CI.original sess.user.email
            suggestedName = if project.title `elem` ["", "Onboarding Project"] then suggestProjectName email else project.title
            loc = let l = q "location" in if T.null l then "usa" else l
            suggestedUrl = ("https://" <>) <$> inferWorkDomain email
        existingUptimes <- PromCfg.configsByProjectId pid PromCfg.CKUptime
        pure $ QuickStartStep pid suggestedName loc (length existingUptimes) suggestedUrl
      resume
        | not (Projects.isOnboarding project.paymentPlan) = QuickStart
        -- Finished before finishing settled a plan: Proceed or Skip there now lands on Home.
        | show Alerts `elem` project.onboardingStepsCompleted = Alerts
        | show QuickStart `elem` project.onboardingStepsCompleted = AutoInstrument
        | otherwise = QuickStart
  stepData <- case fromMaybe resume stepM of
    QuickStart; MonitorUrl -> quickStart
    Instrument -> loadInstrumentData TabAI
    AutoInstrument -> when (Projects.isOnboarding project.paymentPlan) (Activation.recordActivationMilestone pid Activation.SetupReached) >> loadInstrumentData TabGitHub
    Alerts -> do
      ((hasSlack, hasDiscord), (everyoneTeamM, pendingSetup)) <-
        concurrently
          (concurrently (isJust <$> getProjectSlackData pid) (isJust <$> getDiscordDataByProjectId pid))
          (concurrently (ProjectMembers.getEveryoneTeam pid) (OI.pendingSetup pid))
      let userEmail = CI.original sess.user.email
          phone = fromMaybe "" $ everyoneTeamM >>= (V.!? 0) . (.phone_numbers)
          existingEmails = maybe mempty (.notify_emails) everyoneTeamM
          emails = if null existingEmails then V.fromList [userEmail] else existingEmails
      pure
        $ AlertsStep
          { stepPid = pid
          , pendingSetup = pendingSetup
          , userEmail = userEmail
          , alertsPhone = phone
          , alertsEmails = emails
          , alertsEnableFreetier = appCtx.config.enableFreetier
          , slackUrl = urls.slackInstallGet pid True
          , discordUrl = urls.discordInstallGet pid True
          , hasSlack = hasSlack
          , hasDiscord = hasDiscord
          }
    Complete -> pure $ CompleteStep pid
    Survey -> pure $ SurveyStep pid (q "location") (questions L.^.. key "functionality" . _Array . traverse . _String)
    NotifChannel -> do
      hasSlack <- isJust <$> getProjectSlackData pid
      hasDiscord <- isJust <$> getDiscordDataByProjectId pid
      everyoneTeamM <- ProjectMembers.getEveryoneTeam pid
      let phone = fromMaybe "" $ everyoneTeamM >>= (V.!? 0) . (.phone_numbers)
          slackUrl = urls.slackInstallGet pid True
          discordUrl = urls.discordInstallGet pid True
      pure $ NotifChannelStep pid slackUrl discordUrl phone (maybe mempty (.notify_emails) everyoneTeamM) hasSlack hasDiscord
    Integration -> IntegrationStep pid <$> activeKey
    Pricing -> do
      billing <- Projects.userBilling sess.user.id
      let checkout u = Settings.lsCheckoutUrl appCtx.config u pid
      pure $ PricingStep pid (checkout appCtx.config.lemonSqueezyUrl) (checkout appCtx.config.lemonSqueezyCriticalUrl) project.paymentPlan appCtx.config.enableFreetier appCtx.config.basicAuthEnabled (not billing.hasSubscribedBefore)
    Info -> pure $ InfoStep pid sess.user.firstName sess.user.lastName (q "companyName") (q "companySize") (q "foundUsFrom")
  addRespHeaders $ OnboardingGet $ PageCtx bw{currProject = Nothing, hideNavbar = True} stepData


onboardingQuickStartPostH :: Projects.ProjectId -> QuickStartForm -> ATAuthCtx (RespHeaders (Done OnboardingRedirect))
onboardingQuickStartPostH pid form = do
  (_, project) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let cleanTitle = let t = T.strip form.projectName in if T.null t then project.title else t
      cleanLoc = let l = T.strip form.location in if l `elem` ["usa", "eu", "asia"] then l else "usa"
      answers = HI.AsJsonb $ AE.object ["location" AE..= cleanLoc, "companyName" AE..= cleanTitle]
  Hasql.transaction TxS.ReadCommitted TxS.Write do
    Hasql.executeTx [HI.sql|UPDATE projects.projects SET title = #{cleanTitle}, questions = COALESCE(questions, '{}'::jsonb) || #{answers} WHERE id = #{pid}|]
    Hasql.executeTx (Projects.completeOnboardingStepSql pid (show QuickStart))
  dest <- case form.next of
    "auto" -> do
      hasGitHub <- any (isJust . (.installationId)) <$> GitSync.getGitHubCredentials pid
      pure $ if hasGitHub then stepUrl pid AutoInstrument else urls.githubAppInstall pid (Just "onboarding") Nothing
    "repositories" -> pure $ stepUrl pid AutoInstrument
    "url" -> pure $ stepUrl pid MonitorUrl
    "alerts" -> pure $ stepUrl pid Alerts
    other
      | "instrument:" `T.isPrefixOf` other ->
          let target = T.drop 11 other
           in pure $ stepUrl pid Instrument <> "#" <> target
    _ -> pure $ stepUrl pid Instrument
  done $ OnboardingRedirect dest


onboardingDiscoverUrlsPostH :: Projects.ProjectId -> DiscoverUrlForm -> ATAuthCtx (RespHeaders DiscoveredEndpointsHtml)
onboardingDiscoverUrlsPostH pid form = do
  -- The probe is an outbound request the caller chooses: it sends through the operator's
  -- network, so it needs at least an editor and never the shared demo guest.
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  appCtx <- ask @AuthContext
  let raw = T.strip form.url
  case Discovery.normalizeTargetUrl raw of
    Nothing ->
      addRespHeaders
        $ DiscoveredEndpointsHtml
          pid
          (Left "Enter a public http:// or https:// URL or domain (for example, acme.com or https://api.acme.com/health).")
          raw
          []
    Just normalized -> do
      (probes, suggestions) <- Discovery.discoverEndpoints appCtx.config pid appCtx.scrapeManager normalized
      if null suggestions
        then
          let reason = fromMaybe "Could not reach this host." $ viaNonEmpty head $ mapMaybe (.err) probes
           in addRespHeaders
                $ DiscoveredEndpointsHtml
                  pid
                  (Left $ "Couldn't reach " <> normalized <> " (" <> reason <> "). Check that it's publicly accessible and try again.")
                  normalized
                  []
        else addRespHeaders $ DiscoveredEndpointsHtml pid (Right normalized) normalized suggestions


onboardingCreateUptimesPostH :: Projects.ProjectId -> CreateUptimesForm -> ATAuthCtx (RespHeaders CreatedUptimesHtml)
onboardingCreateUptimesPostH pid form = do
  (_, project) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let valid = mapMaybe selectedCheck form.selected
      distinct = ordNubOn (.url) valid
      selected = take Discovery.maxSuggestions distinct
      cap = (Projects.planLimits project.paymentPlan).checksPerKind
  forM_ selected $ PromCfg.ensureUptime cap pid
  checks <- PromCfg.configsByProjectId pid PromCfg.CKUptime
  let saved = mapMaybe (\s -> find (\c -> c.enabled && c.url == s.url) checks) selected
      warning
        | null form.selected = Just "Select at least one endpoint to start monitoring."
        | length selected < length distinct = Just $ "Choose up to " <> show Discovery.maxSuggestions <> " endpoints at a time."
        | length valid < length form.selected = Just "Discover endpoints again to check for a public URL that returns a 2xx or 3xx response."
        | length saved == length selected = Nothing
        | any (\c -> not c.enabled && any ((== c.url) . (.url)) selected) checks = Just "A selected check is paused. You can resume it after setup."
        | length checks >= cap = Just $ "Your plan allows " <> show cap <> " uptime checks. You can manage them after setup."
        | otherwise = Just "A check name is already in use. You can rename it after setup."
      title = fromMaybe project.title $ mfilter (not . T.null) (T.strip <$> form.projectName)
  page <-
    if null saved
      then pure Nothing
      else do
        markStepCompleted pid (show MonitorUrl)
        Uptime.ensureDefaultStatusPage pid title $ map (.id.unUUIDId) saved
  addRespHeaders $ CreatedUptimesHtml (map (\c -> (c.name, c.url)) saved) warning page
  where
    selectedCheck entry = do
      SelectedEndpoint url label expected <- AE.decodeStrict (encodeUtf8 entry)
      guard $ safeScrapeUrl url && expected >= 200 && expected < 400
      pure PromCfg.UptimeSpec{name = if T.null label then url else label, url, interval = 60, expected, regions = [], method = PromCfg.MGet, headers = PromCfg.RequestHeaders mempty, body = Nothing, contains = Nothing, teams = []}


onboardingStartInstrumentPostH :: Projects.ProjectId -> StartInstrumentForm -> ATAuthCtx (RespHeaders InstrumentStatusHtml)
onboardingStartInstrumentPostH pid form = do
  (_, project) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  repos <- GitSync.getRepositories pid
  let repoM = find (\r -> r.owner <> "/" <> r.repo == T.strip form.repoFullName) repos
      branch = fromMaybe "main" $ mfilter (not . T.null . T.strip) form.branch
      targetKind = fromMaybe "auto" $ mfilter (not . T.null . T.strip) form.targetKind
      rootPath = maybe "" (T.dropAround (== '/') . T.strip) form.rootPath
  OI.createRun pid ((.id) <$> repoM) (T.strip form.repoFullName) branch targetKind rootPath >>= \case
    Right run -> do
      when (Projects.isOnboarding project.paymentPlan) $ redirectCS $ stepUrl pid Alerts
      addRespHeaders (InstrumentStatusHtml pid (Just run) Nothing)
    Left refusal -> OI.latestRunForProject pid >>= \runM -> addRespHeaders $ InstrumentStatusHtml pid runM (Just refusal)


onboardingInstrumentStatusGetH :: Projects.ProjectId -> Maybe OI.RunId -> ATAuthCtx (RespHeaders InstrumentStatusHtml)
onboardingInstrumentStatusGetH pid runIdM = do
  void $ Projects.sessionAndProject pid
  runM <- maybe (OI.latestRunForProject pid) (OI.getRun pid) runIdM
  addRespHeaders $ InstrumentStatusHtml pid runM Nothing


-- | The repository's default branch and service folders; the picker shows only for monorepos.
onboardingServiceRootsGetH :: Projects.ProjectId -> Maybe Text -> ATAuthCtx (RespHeaders ServiceRootsHtml)
onboardingServiceRootsGetH pid repoFullNameM = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let repoFullName = maybe "" T.strip repoFullNameM
  repos <- GitSync.getRepositories pid
  let repoM = find (\r -> r.owner <> "/" <> r.repo == repoFullName) repos
  addRespHeaders . ServiceRootsHtml =<< Instrument.listServiceRoots pid ((.id) <$> repoM) repoFullName


onboardingFinishPostH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (Done OnboardingRedirect))
onboardingFinishPostH pid = ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PEdit pid >>= uncurry completeOnboarding >>= done


-- | Onboarding ends on Home. The first time, the project gets an internal status page and error-rate and
-- p95 monitors that notify the everyone team; monitors are matched by title, so neither a retry nor a
-- rename duplicates them. An admin also starts it on its unpaid plan (upgrades live in billing settings);
-- the plan is not an editor's to choose, so after theirs the next admin to open the project finishes on this step.
completeOnboarding :: Projects.Session -> Projects.Project -> ATAuthCtx OnboardingRedirect
completeOnboarding sess project = do
  let pid = project.id
  markStepCompleted pid (show Alerts)
  when (Projects.isOnboarding project.paymentPlan) do
    openSource <- (.config.basicAuthEnabled) <$> ask @AuthContext
    whenM (any (>= ProjectMembers.PAdmin) <$> ProjectMembers.getSessionPermission pid sess.user.id)
      $ startUnpaidPlan (bool Free OpenSource openSource) sess project
    now <- Time.currentTime
    teams <- maybeToList . fmap (.id) <$> ProjectMembers.getEveryoneTeam pid
    let interval = (Projects.planLimits $ bool "Free" "Open Source" openSource).minCheckIntervalMins
        -- The share of requests matching @hit@, measured only over 20+ requests: below that the query returns
        -- no row, which the evaluator skips, so a new project's first few failures don't page anyone.
        -- p95 above 2s is exactly "over 5% of requests slower than 2s", which keeps that guard expressible.
        monitor title hit warning =
          (def :: MD.MonitorInput)
            { MD.title = title
            , MD.query = requestKql <> " | summarize hits = countif(" <> hit <> "), requests = count() | extend share = hits * 100.0 / requests | where requests >= 20"
            , MD.unit = Just "%"
            , MD.alertThreshold = 5
            , MD.warningThreshold = warning
            , MD.checkIntervalMins = interval
            , MD.timeWindowMins = max 15 interval
            , MD.teams = teams
            }
    forM_
      [ monitor "Error rate above 5%" "status_code == \"ERROR\" or coalesce(attributes.http.response.status_code, 0) >= 500" (Just 2)
      , monitor "p95 latency above 2s" "duration > 2000000000" Nothing
      ]
      \inp -> whenNothingM_ (Monitors.queryMonitorByTitle pid inp.title) do
        mid <- Monitors.QueryMonitorId <$> UUID.genUUID
        -- Written directly: 'Monitors.queryMonitorUpsert' would record the member's MonitorCreated milestone.
        either (Log.logAttention "Default monitor did not compile" . (inp.title,)) (Hasql.interpExecute_ . Monitors.queryMonitorUpsertSql) $ MD.monitorFromInput pid now mid Nothing inp
    void $ Uptime.ensureDefaultStatusPage pid project.title []
  pure $ OnboardingRedirect $ urls.homeGet pid


onboardingAlertsPostH :: Projects.ProjectId -> NotifChannelForm -> ATAuthCtx (ActionResult InvalidAlertPhone OnboardingRedirect)
onboardingAlertsPostH pid form = act do
  -- ...AtLeastMember: writes @everyone phone/email sent via operator Twilio/mail; keep the demo guest out.
  (sess, project) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let cleanEmails = V.fromList $ ordNub $ filter (not . T.null) $ map T.strip form.emails
      cleanPhone = mfilter (not . T.null) (Just $ T.strip form.phoneNumber)
  case traverse Notify.parsePhoneE164 cleanPhone of
    Nothing -> pure $ Left InvalidAlertPhone
    Just phone -> do
      let numbers = V.fromList (maybeToList phone)
      Hasql.interpExecute_
        [HI.sql|UPDATE projects.teams
                SET notify_emails = COALESCE(NULLIF(#{cleanEmails}::text[], '{}'), notify_emails),
                    phone_numbers = COALESCE(NULLIF(#{numbers}::text[], '{}'), phone_numbers)
                WHERE project_id = #{pid} AND is_everyone AND deleted_at IS NULL|]
      Right <$> completeOnboarding sess project


-- Forms & Outcomes ---------------------------------------------------------------------

data RepositorySetup = InstallGitHub | PickRepositories (Maybe GitSync.GitHubCredentialId)
  deriving stock (Show)


data InstrumentTab = TabAI | TabGitHub | TabManual | TabCLI
  deriving stock (Eq, Generic, Show)


data QuickStartForm = QuickStartForm
  { projectName :: Text
  , location :: Text
  , next :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


newtype DiscoverUrlForm = DiscoverUrlForm {url :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data SelectedEndpoint = SelectedEndpoint {url :: Text, name :: Text, expectedStatus :: Int}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data CreateUptimesForm = CreateUptimesForm
  { selected :: [Text]
  , projectName :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data StartInstrumentForm = StartInstrumentForm
  { repoFullName :: Text
  , branch :: Maybe Text
  , targetKind :: Maybe Text
  , rootPath :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


newtype OnboardingRedirect = OnboardingRedirect Text
  deriving stock (Eq, Show)


instance Outcome OnboardingRedirect where
  outcomeRedirect (OnboardingRedirect u) = Just u


data DiscoveredEndpointsHtml = DiscoveredEndpointsHtml
  { discPid :: Projects.ProjectId
  , discResult :: Either Text Text
  , discUrl :: Text
  , discSuggestions :: [OI.SuggestedUrl]
  }
  deriving stock (Show)


instance ToHtml DiscoveredEndpointsHtml where
  toHtml = toHtml . renderDiscoveredEndpoints
  toHtmlRaw = toHtml


data CreatedUptimesHtml = CreatedUptimesHtml
  { createdChecks :: [(Text, Text)]
  , setupWarning :: Maybe Text
  , createdStatusPage :: Maybe Uptime.StatusPage
  }
  deriving stock (Show)


instance ToHtml CreatedUptimesHtml where
  toHtml = toHtml . renderCreatedUptimes
  toHtmlRaw = toHtml


data InstrumentStatusHtml = InstrumentStatusHtml
  { statusPid :: Projects.ProjectId
  , statusRun :: Maybe OI.InstrumentRun
  , statusRefusal :: Maybe OI.StartRefusal
  }
  deriving stock (Show)


instance ToHtml InstrumentStatusHtml where
  toHtml (InstrumentStatusHtml pid runM refusalM) = toHtml do
    forM_ refusalM \refusal -> div_ [class_ "mb-3", role_ "alert"] case refusal of
      OI.RunInProgress -> callout_ WarningBadge (Just "A setup run is already in progress") "Wait for it to finish before starting another."
      OI.UnpaidPrUsed -> callout_ BrandBadge (Just "Free projects include one setup PR") $ upgrade "Upgrade to run the Setup agent on more repositories."
      OI.UnpaidDailyLimit -> callout_ BrandBadge (Just "Daily setup limit reached") $ upgrade "Free projects can start 3 setup runs a day. Try again tomorrow, or upgrade."
    renderAgentProgress_ pid runM
    where
      upgrade msg = toHtml @Text msg >> " " >> a_ [href_ $ urls.manageBillingGet pid, class_ "text-textBrand hover:underline"] "See plans"
  toHtmlRaw = toHtml


newtype ServiceRootsHtml = ServiceRootsHtml {serviceRoots :: Either Text (Text, NonEmpty (Text, Text))}
  deriving stock (Show)


instance ToHtml ServiceRootsHtml where
  toHtml (ServiceRootsHtml res) = toHtml @(Html ()) case res of
    Left _ -> p_ [class_ "text-xs text-textWeak"] "Couldn't list this repository's folders; the Setup agent will start from its root."
    Right (branch, roots) -> do
      input_ [type_ "hidden", name_ "branch", value_ branch]
      when (length roots > 1) $ fieldset_ [class_ "space-y-1.5"] do
        legend_ [class_ "text-xs font-medium text-textStrong mb-1.5"] "Service to instrument"
        forM_ (zip [0 :: Int ..] $ toList roots) \(i, (dir, stack)) ->
          label_ [class_ "flex cursor-pointer items-center gap-2 rounded-lg border border-strokeWeak bg-bgBase px-3 py-2 text-sm has-[:checked]:border-strokeBrand-strong has-[:checked]:bg-fillBrand-weak"] do
            input_ $ [type_ "radio", name_ "rootPath", value_ dir, class_ "radio radio-xs"] <> [checked_ | i == 0]
            span_ [class_ "min-w-0 truncate font-mono text-xs text-textStrong"] $ toHtml $ if T.null dir then "Repository root" else dir
            span_ [class_ "ms-auto shrink-0 text-xs text-textWeak"] $ toHtml stack
  toHtmlRaw = toHtml


data OnboardingInfoForm = OnboardingInfoForm
  { firstName :: Text
  , lastName :: Text
  , companyName :: Text
  , companySize :: Text
  , whereDidYouHearAboutUs :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, FromForm)


data OnboardingConfForm = OnboardingConfForm
  { location :: Text
  , functionality :: [Text]
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data NotifChannelForm = NotifChannelForm
  { phoneNumber :: Text
  , emails :: [Text]
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, FromForm)


data OnboardingStepData
  = QuickStartStep
      { stepPid :: Projects.ProjectId
      , projectName :: Text
      , location :: Text
      , uptimeCount :: Int
      , suggestedUrl :: Maybe Text
      }
  | InstrumentHubStep
      { stepPid :: Projects.ProjectId
      , inOnboarding :: Bool
      , repositoryCount :: Int
      , apiKey :: Text
      , hostUrl :: Text
      , initialTab :: InstrumentTab
      , repositorySetup :: RepositorySetup
      , repositories :: [GitSync.Repository]
      , latestRun :: Maybe OI.InstrumentRun
      }
  | AlertsStep
      { stepPid :: Projects.ProjectId
      , pendingSetup :: Maybe OI.PendingSetup
      , userEmail :: Text
      , alertsPhone :: Text
      , alertsEmails :: V.Vector Text
      , alertsEnableFreetier :: Bool
      , slackUrl :: Text
      , discordUrl :: Text
      , hasSlack :: Bool
      , hasDiscord :: Bool
      }
  | InfoStep
      { stepPid :: Projects.ProjectId
      , firstName :: Text
      , lastName :: Text
      , companyName :: Text
      , companySize :: Text
      , foundUsFrom :: Text
      }
  | SurveyStep
      { stepPid :: Projects.ProjectId
      , location :: Text
      , functionality :: [Text]
      }
  | NotifChannelStep
      { stepPid :: Projects.ProjectId
      , slackUrl :: Text
      , discordUrl :: Text
      , phoneNumber :: Text
      , emails :: V.Vector Text
      , hasSlack :: Bool
      , hasDiscord :: Bool
      }
  | IntegrationStep
      { stepPid :: Projects.ProjectId
      , apiKey :: Text
      }
  | PricingStep
      { stepPid :: Projects.ProjectId
      , lemonUrl :: Text
      , criticalUrl :: Text
      , paymentPlan :: Text
      , enableFreetier :: Bool
      , basicAuthEnabled :: Bool
      , trialEligible :: Bool
      }
  | CompleteStep
      { stepPid :: Projects.ProjectId
      }
  deriving stock (Generic, Show)


newtype OnboardingGet = OnboardingGet (PageCtx OnboardingStepData)
  deriving stock (Generic, Show)


instance ToHtml OnboardingGet where
  toHtml (OnboardingGet (PageCtx bwconf stepData)) = toHtml $ PageCtx bwconf $ renderStep stepData
    where
      renderStep = \case
        QuickStartStep{..} -> step1ProjectUptimePage stepPid projectName location uptimeCount suggestedUrl
        InstrumentHubStep{..} -> step2InstrumentPage stepPid inOnboarding repositoryCount apiKey hostUrl initialTab repositorySetup repositories latestRun
        AlertsStep{..} -> step3AlertsPage stepPid pendingSetup alertsPhone alertsEmails alertsEnableFreetier slackUrl discordUrl hasSlack hasDiscord
        CompleteStep{..} -> onboardingCompleteBody stepPid
        SurveyStep{..} -> onboardingConfigBody stepPid location functionality
        NotifChannelStep{..} -> notifChannelsWithUrls slackUrl discordUrl stepPid phoneNumber emails hasDiscord hasSlack
        IntegrationStep{..} -> integrationsPage stepPid apiKey
        PricingStep{..} -> pricingPage stepPid lemonUrl criticalUrl paymentPlan enableFreetier basicAuthEnabled trialEligible
        InfoStep{..} -> onboardingInfoBody stepPid firstName lastName companyName companySize foundUsFrom
  toHtmlRaw = toHtml


data OnboardingStepPost = OnboardingStepPost Projects.ProjectId OnboardingStep
  deriving stock (Eq, Show)


instance Outcome OnboardingStepPost where outcomeRedirect (OnboardingStepPost pid step) = Just $ stepUrl pid step


data ChecklistDismissed = ChecklistDismissed
  deriving stock (Eq, Show)
  deriving anyclass (Outcome)


data RecentEvent = RecentEvent
  { service :: Text
  , operation :: Text
  , latency :: Maybe Int64
  , timestamp :: UTCTime
  , traceId :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (HI.DecodeRow)


data IntegrationCheck
  = AwaitingEvents Projects.ProjectId Text
  | Verified
  | AppActivity Projects.ProjectId (NonEmpty RecentEvent)
  | EarlierActivity Projects.ProjectId
  | ProceedToPricing Projects.ProjectId
  deriving stock (Eq, Show)


instance ToHtml IntegrationCheck where
  toHtml = \case
    AwaitingEvents pid language -> toHtml $ integrationPoller_ pid language
    Verified -> div_ [class_ "flex items-center gap-2 text-textSuccess"] do
      span_ "verified"
      faSprite_ "circle-check" "regular" "h-4 w-4"
    AppActivity pid events ->
      div_ ([id_ "app-activity", class_ "rounded-xl border border-strokeWeak bg-bgRaised p-4 space-y-3", role_ "status"] <> if length events < 5 then pollActivity pid "onboarding" else []) do
        let latestTrace = listToMaybe $ mapMaybe (.traceId) $ toList events
        div_ [class_ "flex items-center gap-2 font-medium text-textSuccess"] do
          faSprite_ "circle-check" "solid" "size-4"
          if isJust latestTrace then "Trace received" else "Event received"
        forM_ events \event -> div_ [class_ "flex flex-wrap items-center gap-2 text-sm"] do
          span_ [class_ "break-all text-textWeak"] $ toHtml event.service
          code_ [class_ "break-all text-textStrong"] $ toHtml event.operation
          forM_ event.latency $ span_ [class_ "ml-auto tabular-nums text-textStrong"] . toHtml . getDurationNSMS . fromIntegral
        case latestTrace of
          Just tid -> do
            p_ [class_ "text-sm text-textWeak"] "Expand the latest trace to see where time went and read related logs."
            activityLink pid (Just tid) "Inspect trace"
          Nothing -> activityLink pid Nothing "Explore logs"
    EarlierActivity pid -> div_ ([id_ "app-activity", class_ "space-y-2 text-sm", role_ "status"] <> pollActivity pid "onboarding") do
      p_ "Your app has sent data. Make another request to see it here."
      activityLink pid Nothing "Open Explorer"
    ProceedToPricing _ -> mempty
    where
      activityLink pid mTrace label =
        let query = maybe "" (\tid -> "?query=" <> toUriStr ("trace_id == " <> encodeText (tid :: Text))) mTrace
         in externalLink_ [href_ $ logExplorerUrl pid <> query, target_ "_blank", rel_ "noopener"] label
  toHtmlRaw = toHtml


instance Outcome IntegrationCheck where
  outcomeBody = toHtml
  outcomeRedirect = \case
    ProceedToPricing pid -> Just $ stepUrl pid Pricing
    AwaitingEvents{}; Verified; AppActivity{}; EarlierActivity{} -> Nothing


data InvalidAlertPhone = InvalidAlertPhone
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "Enter a phone number with a country code, e.g. +1 202 555 0145." InvalidAlertPhone


data NoEventsYet = NoEventsYet
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "No events found yet" NoEventsYet


newtype ProxiedPage = ProxiedPage Text


instance ToHtml ProxiedPage where
  toHtml (ProxiedPage t) = toHtmlRaw $ T.replace "href=\"/" "href=\"https://monoscopehq.com/" $ sanitizeBalance t
  toHtmlRaw = toHtml


data OnboardingPhoneEmailsPost = OnboardingPhoneEmailsPost
  { projectId :: Projects.ProjectId
  , emails :: V.Vector Text
  , enableFreetier :: Bool
  }
  deriving stock (Generic, Show)


instance ToHtml OnboardingPhoneEmailsPost where
  toHtml (OnboardingPhoneEmailsPost pid emails enableFreetier) = toHtmlRaw $ inviteTeamMemberModal pid emails enableFreetier
  toHtmlRaw = toHtml


onboardingStepSkipped :: Projects.ProjectId -> Maybe OnboardingStep -> ATAuthCtx (RespHeaders (Done OnboardingStepPost))
onboardingStepSkipped pid stepM = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  whenJust stepM $ markStepCompleted pid . show
  done $ OnboardingStepPost pid $ bool Info Pricing (stepM == Just Integration)


dismissChecklistH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (Done ChecklistDismissed))
dismissChecklistH pid = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  markStepCompleted pid "checklist_dismissed"
  done ChecklistDismissed


markStepCompleted :: Hasql.Hasql :> es => Projects.ProjectId -> Text -> Eff es ()
markStepCompleted pid = void . Projects.completeOnboardingStep pid


phoneEmailPostH :: Projects.ProjectId -> NotifChannelForm -> ATAuthCtx (RespHeaders OnboardingPhoneEmailsPost)
phoneEmailPostH pid form = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  appCtx <- ask @AuthContext
  memberEmails <- map (CI.original . (.email)) <$> Projects.usersByProjectId pid
  markStepCompleted pid $ show NotifChannel
  ProjectMembers.setEveryoneTeamEmails pid (V.fromList form.emails)
  unless (T.null $ T.strip form.phoneNumber) $ case Notify.parsePhoneE164 form.phoneNumber of
    Just phone -> ProjectMembers.setEveryoneTeamPhones pid (V.fromList [phone])
    Nothing -> addErrorToast "Phone number not saved: use the international format with a country code, e.g. +2348012345678" Nothing
  addRespHeaders $ OnboardingPhoneEmailsPost pid (V.fromList $ ordNub $ form.emails <> memberEmails) appCtx.config.enableFreetier


promptCopiedH :: Projects.ProjectId -> ATAuthCtx NoContent
promptCopiedH pid = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  Activation.recordActivationMilestone pid Activation.PromptCopied
  pure NoContent


checkIntegrationGet :: Projects.ProjectId -> Maybe Text -> ATAuthCtx (ActionResult NoEventsYet IntegrationCheck)
checkIntegrationGet pid languageM = act do
  void $ Projects.sessionAndProject pid
  now <- Time.currentTime
  let live = languageM == Just "onboarding"
  recorded <- Activation.reachedMilestone pid $ if live then Activation.AppTraffic else Activation.IngestVerified
  -- Keep the live window short. Unbounded scans plan the entire project history.
  event <-
    if live
      then do
        events <-
          Hasql.withHasqlTimefusion
            $ Hasql.interp
              [HI.sql| SELECT coalesce(resource___service___name, ''), coalesce(name, 'Log'), duration, timestamp, nullif(context___trace_id, '')
                 FROM otel_logs_and_spans WHERE project_id = #{pid.toText} AND timestamp >= #{addUTCTime (-600) now}
                 AND timestamp <= #{now} AND ^{Activation.appEvent} ORDER BY timestamp DESC LIMIT 5 |]
        pure $ viaNonEmpty (AppActivity pid) events
      else
        if recorded
          then pure $ Just Verified
          else Hasql.withHasqlTimefusion $ fmap (const Verified) <$> Hasql.interpOne @Text [HI.sql|SELECT context___span_id FROM otel_logs_and_spans WHERE project_id = #{pid.toText} AND timestamp >= #{addUTCTime (-86400) now} LIMIT 1|]
  case event of
    Nothing | recorded -> pure $ Right $ if live then EarlierActivity pid else Verified
    Nothing -> pure $ maybeToRight NoEventsYet $ AwaitingEvents pid <$> languageM
    Just received | live && recorded -> pure $ Right received
    Just received -> do
      case received of
        AppActivity _ events -> Activation.recordTraffic pid (last events).timestamp
        _ -> pass
      markStepCompleted pid $ show Integration
      Activation.recordActivationMilestones Activation.IngestVerified Nothing [pid] >>= traverse_ \p -> do
        insertJob $ AdConversion $ Activated p
        addTriggerEvent "adConversion" $ AE.object ["name" AE..= ("activated" :: Text), "id" AE..= p]
      pure $ Right $ maybe (ProceedToPricing pid) (const received) languageM


onboardingInfoPostH :: Projects.ProjectId -> OnboardingInfoForm -> ATAuthCtx (RespHeaders (Done OnboardingStepPost))
onboardingInfoPostH pid form = do
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  let answers = HI.AsJsonb $ AE.object ["companyName" AE..= form.companyName, "companySize" AE..= form.companySize, "foundUsFrom" AE..= form.whereDidYouHearAboutUs]
  Hasql.interpExecute_ [HI.sql| update projects.projects set title=#{form.companyName}, questions = COALESCE(questions, '{}'::jsonb) || #{answers} where id=#{pid} |]
  markStepCompleted pid $ show Info
  Hasql.interpExecute_ [HI.sql| update users.users set first_name=#{form.firstName}, last_name=#{form.lastName} where id=#{sess.user.id} |]
  done $ OnboardingStepPost pid Survey


onboardingConfPostH :: Projects.ProjectId -> OnboardingConfForm -> ATAuthCtx (RespHeaders (Done OnboardingStepPost))
onboardingConfPostH pid form = do
  void $ ProjectMembers.sessionAndProjectAtLeast ProjectMembers.PEdit pid
  let answers = HI.AsJsonb $ AE.object ["functionality" AE..= form.functionality, "location" AE..= form.location]
  Hasql.interpExecute_ [HI.sql| update projects.projects set questions = COALESCE(questions, '{}'::jsonb) || #{answers} where id=#{pid} |]
  markStepCompleted pid $ show Survey
  done $ OnboardingStepPost pid NotifChannel


-- Unified 3-Step Onboarding Sequence (matching Monoscope's native onboarding style) -----

onboardingStepWrapperOf_ :: Int -> Int -> Text -> Text -> Html () -> Html ()
onboardingStepWrapperOf_ total step title prevUrl content =
  div_ [class_ "w-full max-w-xl mx-auto mt-20 md:mt-[156px] mb-10 px-4 md:px-0"]
    $ div_ [class_ "flex-col gap-4 flex w-full"] (stepIndicatorOf total step title prevUrl >> content)


-- | Step 1 of 3: Project settings + optional uptime discovery, run only when asked
step1ProjectUptimePage :: Projects.ProjectId -> Text -> Text -> Int -> Maybe Text -> Html ()
step1ProjectUptimePage pid suggestedName selectedLoc uptimeCount suggestedUrlM =
  onboardingStepWrapperOf_ 3 1 "Set up your project" "" do
    div_ [class_ "flex flex-col gap-8 mt-4"] do
      form_
        [ id_ "step1-project-form"
        , class_ "flex flex-col gap-6"
        , hxPost_ $ urls.projects.onboardingQuickStartPost pid
        , hxSwap_ "none"
        , hxIndicator_ "#loadingIndicator, #step1-proceed-spin"
        ]
        do
          formField_ FieldMd def{value = suggestedName} "Project name" "projectName" True Nothing
          formField_ FieldMd def "Where should your project be hosted?" "location" True
            $ Just
            $ div_ [class_ "pt-2 flex flex-wrap gap-6"] do
              forM_ ([("usa", "USA"), ("eu", "EU"), ("asia", "Asia")] :: [(Text, Text)]) \(val, lbl) ->
                div_ [class_ "inline-flex items-center gap-2.5"] do
                  input_ $ [class_ "radio radio-primary radio-sm", type_ "radio", name_ "location", value_ val, id_ $ "loc-" <> val, required_ "required"] <> [checked_ | val == selectedLoc]
                  label_ [class_ "text-textStrong text-sm cursor-pointer", Lucid.for_ $ "loc-" <> val] $ toHtml lbl

      -- Optional 10-second AI Uptime Discovery (auto-detects domain & app/api subdomains from work email)
      section_ [class_ "p-4 bg-fillWeak border border-strokeWeak rounded-xl space-y-3", Aria.label_ "Instant uptime monitoring"] do
        div_ [class_ "flex flex-wrap items-center justify-between gap-2"] do
          div_ do
            div_ [class_ "flex flex-wrap items-center gap-2"] do
              h2_ [class_ "text-sm font-medium text-textStrong"] "Monitor a live URL"
              span_ [class_ "text-xs text-textWeak"] "(optional)"
              when (isJust suggestedUrlM && uptimeCount == 0)
                $ span_ [class_ "rounded-full bg-fillBrand-weak px-2 py-0.5 text-[11px] font-medium text-textBrand"] "Detected from email"
            p_ [class_ "text-xs text-textWeak mt-0.5"] "Choose endpoints to check every minute and add to your status page."
          when (uptimeCount > 0)
            $ tonePill_ NeutralBadge
            $ show uptimeCount
            <> if uptimeCount == 1 then " check saved" else " checks saved"

        form_
          [ class_ "flex flex-col gap-2 sm:flex-row"
          , hxPost_ $ urls.projects.onboardingDiscoverUrlsPost pid
          , hxTarget_ "#url-discovery-results"
          , hxSwap_ "innerHTML"
          , hxIndicator_ "#url-discover-spinner"
          ]
          do
            label_ [Lucid.for_ "monitor-url", class_ "sr-only"] "URL or domain to monitor"
            input_ [type_ "text", term "inputmode" "url", id_ "monitor-url", name_ "url", value_ (fromMaybe "" suggestedUrlM), required_ "required", placeholder_ "https://api.acme.com or acme.com", class_ "input input-sm h-10 w-full min-w-0 flex-1 bg-bgBase border-strokeWeak text-sm"]
            button_ [type_ "submit", class_ "btn btn-sm h-10 shrink-0 rounded-lg border border-strokeWeak bg-bgBase text-sm font-medium text-textStrong hover:bg-bgRaised gap-2 cursor-pointer active:scale-[0.96] transition-transform"] do
              span_ [id_ "url-discover-spinner", class_ "htmx-indicator"] $ faSprite_ "spinner" "regular" "size-3.5 animate-spin"
              span_ "Discover endpoints"

        div_ [id_ "url-discovery-results", class_ "space-y-3"] pass

      div_ [class_ "flex flex-wrap items-center gap-3"] do
        button_
          [ type_ "submit"
          , term "form" "step1-project-form"
          , name_ "next"
          , value_ "repositories"
          , term "hx-disabled-elt" "this"
          , class_ "btn-primary ps-6 pe-5 py-3 text-base rounded-xl cursor-pointer inline-flex items-center gap-2 active:scale-[0.96] transition-transform disabled:opacity-70"
          ]
          do
            span_ "Proceed"
            span_ [id_ "step1-proceed-spin", class_ "htmx-indicator"] $ faSprite_ "spinner" "regular" "size-3.5 animate-spin"
            faSprite_ "arrow-right" "regular" "size-3.5"


renderDiscoveredEndpoints :: DiscoveredEndpointsHtml -> Html ()
renderDiscoveredEndpoints DiscoveredEndpointsHtml{..} = case discResult of
  Left errMsg ->
    div_ [role_ "alert", class_ "rounded-xl border border-strokeError-weak bg-fillError-weak px-4 py-3 flex items-start gap-3 text-sm"] do
      faSprite_ "circle-exclamation" "solid" "mt-0.5 size-4 shrink-0 text-textError"
      p_ [class_ "text-textError"] $ toHtml errMsg
  Right _ ->
    div_ [class_ "rounded-xl bg-bgRaised ring-1 ring-strokeWeak/70 p-4 space-y-3", role_ "status", Aria.live_ "polite"] do
      div_ [class_ "flex items-center justify-between gap-2"] do
        span_ [class_ "text-sm font-medium text-textStrong"] "Recommended endpoints"
        tonePill_ SuccessBadge $ show (length discSuggestions) <> " reachable"
      renderQuickUptimeForm_ discPid discSuggestions


renderQuickUptimeForm_ :: Projects.ProjectId -> [OI.SuggestedUrl] -> Html ()
renderQuickUptimeForm_ pid suggestions =
  form_
    [ class_ "space-y-3 group/checks"
    , hxPost_ $ urls.projects.onboardingCreateUptimesPost pid
    , hxInclude_ "#projectName"
    , term "hx-disabled-elt" "find button"
    , hxTarget_ "#url-discovery-results"
    , hxSwap_ "innerHTML"
    ]
    do
      div_ [class_ "divide-y divide-strokeWeak/60 rounded-lg border border-strokeWeak/70 bg-bgBase overflow-hidden"] do
        forM_ suggestions \s ->
          label_ [class_ "flex cursor-pointer items-start gap-3 px-3.5 py-2.5 hover:bg-fillWeak/50 transition-colors"] do
            input_
              $ [ type_ "checkbox"
                , name_ "selected"
                , value_ $ decodeUtf8 $ AE.encode (SelectedEndpoint s.url s.name s.expectedStatus)
                , class_ "checkbox checkbox-sm checkbox-primary mt-0.5 shrink-0"
                ]
              <> [checked_ | s.recommended]
            div_ [class_ "min-w-0 flex-1"] do
              div_ [class_ "flex flex-wrap items-center gap-2"] do
                span_ [class_ "text-sm font-medium text-textStrong"] $ toHtml s.name
                whenJust s.statusCode \code ->
                  span_ [class_ "rounded-md bg-fillSuccess-weak px-1.5 py-0.5 text-xs font-medium tabular-nums text-textSuccess"]
                    $ toHtml
                    $ show code
                    <> maybe "" (\ms -> " · " <> show ms <> " ms") s.latencyMs
                span_ [class_ "text-xs text-textWeak"] $ toHtml s.reason
              p_ [class_ "truncate font-mono text-xs text-textWeak mt-0.5"] $ toHtml s.url
      p_ [class_ "text-sm text-textWeak group-has-[:checked]/checks:hidden"] "Select at least one endpoint to start monitoring."
      button_ [type_ "submit", class_ "hidden group-has-[:checked]/checks:inline-flex btn btn-sm h-auto py-2 rounded-lg border border-strokeWeak bg-bgBase text-textStrong hover:bg-fillWeak cursor-pointer"] "Enable checks and set up status page"


renderCreatedUptimes :: CreatedUptimesHtml -> Html ()
renderCreatedUptimes CreatedUptimesHtml{..} = do
  whenJust setupWarning $ p_ [role_ "alert", class_ "text-sm text-textError"] . toHtml
  unless (null createdChecks) $ div_ [class_ "rounded-xl border border-strokeSuccess-weak bg-fillSuccess-weak px-4 py-3.5 space-y-3", role_ "status", Aria.live_ "polite"] do
    div_ [class_ "flex flex-wrap items-center gap-2 text-sm"] do
      faSprite_ "circle-check" "solid" "size-4 text-textSuccess shrink-0"
      span_ [class_ "font-medium text-textStrong"] $ toHtml $ show (length createdChecks) <> if length createdChecks == 1 then " uptime check enabled" else " uptime checks enabled"
    ul_ [class_ "space-y-1 text-xs text-textWeak"] do
      forM_ createdChecks \(name, u) ->
        li_ [class_ "flex flex-wrap items-center gap-2"] do
          span_ [class_ "font-medium text-textStrong"] $ toHtml name
          span_ [class_ "font-mono break-all"] $ toHtml u
    case createdStatusPage of
      Just page -> div_ [class_ "flex flex-wrap items-center gap-2 text-sm text-textStrong"] do
        toHtml page.title
        tonePill_ NeutralBadge "Internal only"
      Nothing -> p_ [class_ "text-sm text-textWeak"] "Your checks are saved. You can create a status page after setup."


-- | Step 2 of 3: Connect code and send data
-- AI Agent Prompt, GitHub Auto-PR, Manual SDK & Infra docs, and CLI Quick Test live seamlessly
-- in the same split-screen layout with pure-CSS Tier-1 switching.
step2InstrumentPage
  :: Projects.ProjectId
  -> Bool
  -> Int
  -> Text
  -> Text
  -> InstrumentTab
  -> RepositorySetup
  -> [GitSync.Repository]
  -> Maybe OI.InstrumentRun
  -> Html ()
step2InstrumentPage pid inOnboarding repositoryCount apiKey host initialTab repositorySetup repos latestRunM = do
  let useAgent = initialTab /= TabGitHub || (not (null repos) && isNothing latestRunM)
      picking =
        null repos && initialTab == TabGitHub && case repositorySetup of
          PickRepositories{} -> True
          InstallGitHub -> False
      continueButton :: Html ()
      continueButton = a_ [href_ $ if inOnboarding then stepUrl pid Alerts else urls.homeGet pid, class_ "btn gap-2 group-has-[#app-activity]/pg:btn-primary"] do
        faSprite_ "circle-check" "solid" "hidden group-has-[#app-activity]/pg:block size-4"
        if inOnboarding then "Continue to alerts" else "Return to Home"
        faSprite_ "arrow-right" "regular" "size-3.5"
      repoNames = T.intercalate ", " [r.owner <> "/" <> r.repo | r <- repos]
  div_ [class_ "w-full flex flex-col md:flex-row min-h-screen md:h-screen md:overflow-hidden group/pg group/hub"] do
    div_ [class_ "w-full md:w-1/2 bg-bgRaised md:h-full flex flex-col"] do
      div_ [class_ "flex-1 overflow-y-auto pt-16 md:pt-24 px-4 md:px-6 lg:px-10 pb-24 md:pb-8"] $ div_ [class_ "@container/setup mx-auto max-w-2xl space-y-5"] do
        let title
              | picking = "Which repository runs your app?"
              | null repos = "Connect your application"
              | otherwise = "Start sending data"
        if inOnboarding
          then stepIndicatorOf 3 2 title (stepUrl pid QuickStart)
          else h1_ [class_ "text-textStrong text-xl md:text-4xl"] $ toHtml @Text title
        when (repositoryCount > 0) $ div_ [class_ "flex flex-wrap items-center gap-2 text-sm"] do
          faSprite_ "circle-check" "solid" "size-4 text-textSuccess"
          span_ [class_ "text-textSuccess"]
            $ toHtml
            $ show repositoryCount
            <> if repositoryCount == 1 then " repository connected" else " repositories connected"
          when (repositoryCount > length repos) $ p_ [class_ "text-textWeak"] "Automatic PR reviews require the GitHub App. Token connections provide source access."

        when (null repos) $ div_ [class_ "space-y-4"] do
          case repositorySetup of
            InstallGitHub -> do
              p_ [class_ "text-sm text-textWeak"] "Connect your code for PR reviews, then use your coding agent or ask Monoscope to add monitoring."
              a_ [href_ $ urls.githubAppInstall pid (Just "onboarding") Nothing, class_ "btn btn-primary gap-2 h-11 px-5 max-sm:w-full"] do
                faSprite_ "github" "solid" "size-4"
                "Connect GitHub"
            PickRepositories account -> do
              p_ [class_ "flex flex-wrap items-center gap-x-2 gap-y-1 text-sm text-textWeak"] do
                faSprite_ "github" "solid" "size-4"
                "GitHub connected"
                span_ [class_ "hidden sm:inline", Aria.hidden_ "true"] "·"
                span_ [class_ "max-sm:w-full font-medium text-textStrong"] "Choose a repository to continue"
              div_ [hxGet_ $ urls.repositoryConnectGet pid account, hxTrigger_ "load", hxSelect_ "#repository-connect-content", hxSwap_ "outerHTML", class_ "text-sm text-textWeak", role_ "status"] "Loading repositories…"
          label_ [class_ "inline-flex items-center gap-2 text-sm text-textBrand cursor-pointer hover:underline md:has-[:checked]:hidden has-[:focus-visible]:outline"] do
            panelInput_ (not useAgent) "inst-tab-github"
            "How setup works"
            faSprite_ "chevron-right" "regular" "size-3"

        (if picking then tool_ "code" "Other ways to connect your app" else id) do
          when (null repos)
            $ details_ [hxGet_ $ urls.repositoryTokenGet pid, hxTrigger_ "toggle once", hxSelect_ "#repository-token-content", hxTarget_ "find div", hxSwap_ "innerHTML", class_ "space-y-3"] do
              summary_ [class_ "cursor-pointer text-sm text-textBrand hover:underline"] "GitLab, Bitbucket or another host"
              div_ [class_ "text-sm text-textWeak"] "Loading connection form…"
          unless picking
            $ if null repos
              then h2_ [class_ "text-lg font-semibold text-textStrong"] "Other ways to send data"
              else p_ [class_ "text-sm text-textWeak"] "Run your app locally to see your first trace without waiting for a deployment."
          div_ [class_ "space-y-2"] do
            setupOption_ useAgent "inst-tab-ai" do
              faSprite_ "sparkles" "regular" "size-4 text-textBrand"
              div_ [class_ "space-y-1 py-1"] do
                span_ "Use a coding agent"
                unless (null repos) do
                  span_ [class_ "ml-2 text-xs text-textBrand"] "Recommended"
                  p_ [class_ "text-xs font-normal text-textWeak"] "Copy a prompt into Claude Code, Cursor or Codex."
            unless (null repos) $ setupOption_ (not useAgent) "inst-tab-github" do
              faSprite_ "github" "solid" "size-4"
              div_ [class_ "space-y-1 py-1"] do
                span_ "Let Monoscope set it up"
                p_ [class_ "text-xs font-normal text-textWeak"] "Get a pull request to review and deploy."
            details_ [class_ "group/sdk"] do
              summary_ [class_ "list-none flex items-center gap-3 min-h-11 px-4 text-sm font-medium text-textStrong cursor-pointer rounded-lg border border-strokeWeak hover:bg-fillWeak"] do
                faSprite_ "code" "regular" "size-4"
                "Set up manually with an SDK"
                faSprite_ "chevron-right" "regular" "size-3 ml-auto group-open/sdk:rotate-90"
              forM_ integrationGroups \grp -> div_ [class_ "mt-4"] do
                div_ [class_ "text-textWeak text-sm font-medium mb-2"] $ toHtml grp.name
                div_ [class_ "grid @min-[21rem]/setup:grid-cols-2 gap-2"] do
                  forM_ grp.languages \l -> setupOption_ False ("m-lang-" <> l.slug) do
                    div_ [class_ "flex w-full items-center justify-between overflow-hidden"] do
                      div_ [class_ "flex items-center gap-2 text-sm min-w-0"] do
                        img_ [class_ "h-5 w-5 shrink-0", alt_ "", src_ $ "/public/assets/svgs/" <> l.slug <> ".svg"]
                        span_ [class_ "truncate text-textStrong"] $ toHtml l.label

        div_ [class_ "border-t border-strokeWeak pt-2 divide-y divide-strokeWeak"] do
          section_ [class_ "space-y-3 py-3 text-sm text-textWeak", Aria.labelledby_ "mcp-heading"] do
            h2_ [id_ "mcp-heading", class_ "flex items-center gap-3 font-medium text-textStrong"] $ faSprite_ "link" "regular" "size-4 text-iconNeutral" >> "Connect your coding agent with MCP"
            p_ "Add this server to Claude Code, Cursor or Codex and sign in to Monoscope. Your agent can then query traces, logs and issues while it works."
            copyField_ "mcp-server-url" (host <> mcpPath)
            a_ [href_ $ urls.projects.integrationGet pid, target_ "_blank", rel_ "noopener", class_ "inline-block text-textBrand hover:underline"] "Open all integrations"
          tool_ "key" "API key and test event" do
            copyField_ "api-key-display" apiKey
            dialogTrigger_ "telemetrygen-modal" [class_ "text-textBrand underline font-medium cursor-pointer"] "Send a test event with the CLI"

      div_ [class_ "flex items-center justify-between gap-3 fixed bottom-0 inset-x-0 md:static shrink-0 z-10 bg-bgRaised border-t border-strokeWeak px-4 md:px-6 lg:px-10 py-3"] do
        if picking && inOnboarding
          then do
            a_ [href_ $ stepUrl pid Alerts, class_ "text-sm text-textWeak hover:underline group-has-[#app-activity]/pg:hidden"] "Continue without a repository"
            div_ [class_ "hidden group-has-[#app-activity]/pg:block"] continueButton
          else do
            continueButton
            when inOnboarding $ button_ [type_ "button", hxPost_ $ urls.projects.onboardingFinishPost pid, hxSwap_ "none", term "hx-disabled-elt" "this", class_ "text-sm text-textBrand underline cursor-pointer"] "Skip alerts"

    -- Right half: Monoscope native bg-bgBase full-height panel
    div_ [class_ "w-full md:w-1/2 md:h-full overflow-hidden md:border-l border-weak", id_ "docs-panel"] do
      div_ [class_ "md:hidden sticky top-0 z-20 bg-bgBase border-b border-strokeWeak p-3 hidden", id_ "docs-panel-back"] do
        button_
          [ class_ "flex items-center gap-2 text-textBrand cursor-pointer"
          , type_ "button"
          , [__|on click remove .open from #docs-panel|]
          ]
          do
            faSprite_ "arrow-left" "regular" "h-4 w-4"
            span_ "Back to selection"

      div_ [id_ "guide-content", class_ "w-full md:h-full overflow-y-auto bg-bgBase"] do
        -- ── PANEL 1: AI Agent Prompt (Claude Code / Cursor / Codex) ──
        section_ [id_ "panel-ai", class_ "hidden group-has-[#inst-tab-ai:checked]/pg:block max-w-2xl mx-auto space-y-6 px-6 py-8 md:px-8 lg:px-10 md:pt-24 md:pb-6"] do
          div_ [class_ "flex items-center gap-3.5"] do
            div_ [class_ "flex items-center -space-x-2 shrink-0", Aria.hidden_ "true"] do
              forM_ (["brand-claude", "brand-cursor", "brand-openai"] :: [Text]) \b ->
                span_ [class_ "inline-flex size-9 items-center justify-center rounded-full bg-bgRaised border border-strokeWeak ring-2 ring-bgBase text-textStrong"]
                  $ faSprite_ b "solid" "size-4"
            div_ [class_ "min-w-0"] do
              h2_ [class_ "text-lg font-semibold text-textStrong"] "Run your app locally"
              p_ [class_ "text-xs text-textWeak mt-0.5"] "Paste the prompt into a trusted coding agent in your project folder."

          -- Segmented target selector with comfortable breathing room (wraps cleanly if narrow, never clips)
          div_ [class_ "flex flex-wrap items-center rounded-xl border border-strokeWeak bg-bgRaised p-1.5 gap-1", id_ "ai-target-pills", role_ "tablist"] do
            forM_ (zip [0 :: Int ..] aiTargets) \(idx, t) ->
              label_
                [ data_ "target" t.slug
                , class_ "ai-target-pill inline-flex cursor-pointer items-center justify-center gap-1.5 whitespace-nowrap rounded-lg px-3 py-1.5 text-xs font-medium text-textWeak hover:text-textStrong has-[:checked]:bg-bgBase has-[:checked]:text-textStrong has-[:checked]:shadow-xs has-[:checked]:ring-1 has-[:checked]:ring-strokeWeak transition-colors"
                ]
                do
                  input_ $ [type_ "radio", name_ "ai-target", id_ $ "ai-t-" <> t.slug, class_ "sr-only"] <> [checked_ | idx == 0]
                  faSprite_ t.icon "regular" "size-3.5 shrink-0"
                  span_ $ toHtml t.label

          forM_ aiTargets \t ->
            div_ [id_ $ "ai-target-" <> t.slug, class_ $ "hidden space-y-4 " <> t.showClass] do
              div_ [class_ "rounded-xl border border-strokeWeak bg-bgRaised overflow-hidden"] do
                div_ [class_ "p-5 space-y-3"] do
                  unless (null repos) $ p_ [class_ "text-sm font-medium break-all"] $ toHtml repoNames
                  button_
                    [ type_ "button"
                    , class_ "btn btn-primary w-full gap-2"
                    , hxPost_ $ urls.projects.onboardingPromptCopied pid
                    , hxTrigger_ "copied"
                    , hxSwap_ "none"
                    , [__|on click
                       set source to the first <pre/> in my parentElement then call navigator.clipboard.writeText(source.textContent)
                       send copied to me
                       send successToast(value:['Setup prompt copied']) to <body/>
                     catch error
                       set preview to the first <details/> in my parentElement then set preview.open to true
                     end|]
                    ]
                    do
                      faSprite_ "copy" "regular" "size-4"
                      "Copy setup prompt"
                  p_ [class_ "text-xs text-textWeak"] "Includes your project API key. Keep it private."
                  details_ [class_ "space-y-2"] do
                    summary_ [class_ "text-sm text-textBrand cursor-pointer"] "Preview prompt"
                    pre_ [id_ $ "prompt-src-" <> t.slug, class_ "max-h-64 overflow-y-auto font-mono text-xs leading-relaxed whitespace-pre-wrap break-words select-all"] do
                      unless (null repos) $ toHtml $ "Work in the current checkout. Confirm it matches a connected repository (" <> repoNames <> ") before editing.\n"
                      toHtml $ "If supported, configure the Monoscope MCP server at " <> host <> mcpPath <> " for this workspace. Use interactive sign-in, never the ingestion key. Do not commit credentials or deploy changes.\n"
                      toHtml $ t.prompt pid host apiKey

                div_ [class_ "px-5 py-4 border-t border-strokeWeak bg-bgRaised space-y-2"] do
                  p_ [class_ "text-[11px] font-medium uppercase tracking-wider text-textWeak"] "What your agent will do"
                  ul_ [class_ "space-y-1.5"] do
                    forM_ t.steps \(stepTitle, _) ->
                      li_ [class_ "flex items-center gap-2 text-xs text-textWeak"] do
                        faSprite_ "circle-check" "regular" "size-3.5 shrink-0 text-textSuccess"
                        span_ $ toHtml stepTitle

              whenJust t.quickCmd \qc ->
                div_ [class_ "rounded-xl border border-strokeWeak bg-bgRaised p-5 space-y-2.5"] do
                  div_ [class_ "flex items-center justify-between gap-2"] do
                    span_ [class_ "text-xs font-medium text-textWeak"] $ toHtml qc.label
                    copyButton_ "btn btn-xs border border-strokeWeak bg-bgBase text-textStrong hover:bg-fillWeak gap-1" "size-3" ("#quick-cmd-" <> t.slug <> ".textContent") []
                  pre_ [id_ $ "quick-cmd-" <> t.slug, class_ "overflow-x-auto rounded-lg bg-bgBase border border-strokeWeak p-3.5 font-mono text-xs text-textStrong whitespace-pre"]
                    $ toHtml (qc.body host apiKey)

        div_ [id_ "live-preview", class_ "group-has-[#inst-tab-github:checked]/pg:hidden max-w-2xl mx-auto space-y-3 px-6 md:px-8 lg:px-10 pb-6 group-has-[input[id^=m-lang]:checked]/pg:pt-4"] do
          integrationPoller_ pid "onboarding"
          div_ [class_ "hidden max-md:group-has-[#app-activity]/pg:block"] continueButton

        -- ── PANEL 2: GitHub Auto-PR (Setup Agent / pi-durable) ──
        section_ [id_ "panel-github", class_ "hidden group-has-[#inst-tab-github:checked]/pg:block max-w-2xl mx-auto space-y-6 px-6 py-8 md:px-8 lg:px-10 md:pt-24 md:pb-12"] do
          if null repos
            then do
              h2_ [class_ "text-2xl font-semibold text-textStrong"] $ if picking then "Once you select a repository" else "What happens next"
              let benefit :: Text -> Text -> Text -> Html ()
                  benefit icon heading detail = div_ [class_ "flex items-start gap-4"] do
                    faSprite_ icon "regular" "size-5 mt-1 shrink-0 text-textBrand"
                    div_ [class_ "space-y-1"] do
                      h3_ [class_ "font-medium text-textStrong"] $ toHtml heading
                      p_ [class_ "text-sm text-textWeak"] $ toHtml detail
              benefit "code-branch" "Get automatic PR reviews" "Monoscope reviews your pull requests and explains how changes could affect production."
              benefit "bug" "Auto Fix" "When Monoscope traces a production error to your code, it can open a pull request with a proposed fix."
              benefit "sparkles" "Auto Improve" "Every Monday, Monoscope checks production data for a way to improve performance or reliability."
              div_ [class_ "group-has-[#repository-data-received]/pg:hidden"]
                $ benefit "chart-line" "Start sending data" "Use your coding agent to see traces locally, or ask Monoscope to prepare a setup PR."
              div_ [class_ "hidden group-has-[#repository-data-received]/pg:block"]
                $ benefit "circle-check" "Your app is already sending data" "You’ll go straight to alert settings."
              p_ [class_ "border-t border-strokeWeak pt-5 text-sm text-textWeak"] do
                "To request a Proof recording, comment "
                code_ [class_ "text-textBrand"] "@monoscope prove it"
                " on a pull request."
            else do
              h2_ [class_ "text-2xl font-semibold text-textStrong"] "Add OpenTelemetry"
              p_ [class_ "text-sm text-textWeak"] "Monoscope will prepare a pull request. Review, merge and deploy it to start sending data."
              form_
                [ class_ "rounded-xl border border-strokeWeak bg-bgRaised p-4 space-y-3"
                , hxPost_ $ urls.projects.onboardingStartInstrumentPost pid
                , hxTarget_ "#setup-agent-panel"
                , hxSwap_ "innerHTML"
                ]
                do
                  div_ [class_ "flex items-center justify-between gap-2"] do
                    label_ [Lucid.for_ "repoFullName", class_ "text-xs font-medium text-textStrong"] "Target repository"
                  div_ [class_ "flex flex-col sm:flex-row gap-2"] do
                    select_ [id_ "repoFullName", name_ "repoFullName", class_ "select select-sm h-10 w-full min-w-0 flex-1 bg-bgBase border-strokeWeak text-sm"] do
                      forM_ repos \r ->
                        let full = r.owner <> "/" <> r.repo
                         in option_ [value_ full] $ toHtml full
                    button_ [type_ "submit", class_ "btn btn-primary h-10 shrink-0 rounded-lg text-sm font-medium gap-2 cursor-pointer"] do
                      faSprite_ "sparkles" "regular" "size-3.5"
                      span_ "Request setup PR"
                  div_ [id_ "service-roots", hxGet_ (urls.projects.onboardingServiceRootsGet pid Nothing), hxTrigger_ "load, change from:#repoFullName", hxInclude_ "#repoFullName", hxSwap_ "innerHTML"] mempty

              div_ [id_ "setup-agent-panel"] $ renderAgentProgress_ pid latestRunM

              let envText = "OTEL_EXPORTER_OTLP_ENDPOINT=" <> host <> "/v1/traces\nMONOSCOPE_API_KEY=" <> apiKey
              tool_ "key" "Show production environment variables" do
                p_ "Add these to your hosting provider when merging the PR. Keep the API key out of source control."
                pre_ [id_ "prod-env-vars", class_ "overflow-x-auto rounded-lg bg-bgRaised border border-strokeWeak p-3 font-mono text-xs text-textStrong whitespace-pre"] $ toHtml envText
                copyButton_ "btn btn-xs border border-strokeWeak bg-bgBase text-textStrong hover:bg-fillWeak gap-1.5" "size-3" "#prod-env-vars.textContent" []

        -- ── PANEL 3: Manual SDK, Infrastructure & Database Docs (native master style) ──
        forM_ (concatMap (.languages) integrationGroups) \l ->
          div_ [class_ $ "hidden " <> manualShowClass l.slug, id_ $ "m-guide-" <> l.slug] do
            div_ [class_ "sticky top-0 z-10 bg-bgBase px-6 md:px-12 pt-4 pb-3 border-b border-strokeWeak"]
              $ div_ [class_ "inline-flex flex-wrap gap-1.5", role_ "tablist"]
              $ forM_ (zip [0 :: Int ..] l.frameworks) \(idx, fw) ->
                label_ [class_ "relative inline-flex cursor-pointer items-center gap-1.5 rounded-lg border border-strokeWeak bg-bgRaised px-3 py-1.5 text-xs font-medium text-textWeak hover:text-textStrong has-[:checked]:border-strokeBrand-strong has-[:checked]:bg-fillBrand-weak has-[:checked]:text-textBrand transition-colors"] do
                  input_
                    $ [ type_ "radio"
                      , name_ $ "m-fw-" <> l.slug
                      , class_ "sr-only"
                      , hxGet_ $ "/proxy/docs/sdks/" <> fw.docsPath
                      , hxTarget_ $ "#m-fw-content-" <> l.slug
                      , term "hx-sync" $ "#m-fw-content-" <> l.slug <> ":replace"
                      , hxTrigger_ "change"
                      , hxSwap_ "innerHTML"
                      , hxSelect_ "#mainArticle"
                      , hxIndicator_ $ "#m-fw-ind-" <> l.slug
                      ]
                    <> [checked_ | idx == 0]
                  unless (T.null fw.icon) $ img_ [class_ "size-4", alt_ "", loading_ "lazy", src_ $ "https://monoscopehq.com/assets/img/framework-logos/" <> fw.icon]
                  span_ $ toHtml fw.name
            div_ [class_ "px-6 md:px-12 py-6"] do
              div_ [id_ $ "m-fw-ind-" <> l.slug, class_ "htmx-indicator flex justify-center py-6"] $ loadingIndicator_ LdMD LdDots
              div_
                [ id_ $ "m-fw-content-" <> l.slug
                , hxGet_ $ "/proxy/docs/sdks/" <> foldMap (.docsPath) (listToMaybe l.frameworks)
                , hxTrigger_ $ "change from:#m-lang-" <> l.slug <> " once"
                , term "hx-sync" "this:replace"
                , hxSwap_ "innerHTML"
                , hxSelect_ "#mainArticle"
                , class_ "prose prose-sm prose-slate dark:prose-invert max-w-none prose-a:!text-textBrand prose-a:!underline"
                ]
                ""

  cliQuickTestModal_ "cli-install-cmd" ("curl -fsSL https://monoscopehq.com/install.sh | sh && monoscope auth login && monoscope config set project " <> pid.toText) "cli-send-cmd"

  -- Mobile docs-panel overlay + hide proxied marketing-site chrome
  style_
    "@media(max-width:767px){#docs-panel{display:none}#docs-panel.open{display:flex;flex-direction:column;position:fixed;inset:0;z-index:50;background:var(--color-bgBase);overflow-y:auto}#docs-panel.open #docs-panel-back{display:block}}#docs-panel .breadcrumbs,#docs-panel .ai-menu-wrap{display:none}"
  link_ [rel_ "stylesheet", href_ (assetUrl "/public/assets/deps/highlightjs/atom-one-dark.min.css")]
  let hljsDeps = loadDeps [HighlightJs]
  script_
    [text|
      (function() {
        var hash = (window.location.hash || '').replace(/^#/, '');
        if (hash === 'github') { var g = document.getElementById('inst-tab-github'); if (g) g.checked = true; }
        else { var radio = hash && document.getElementById('ai-t-' + hash); if (radio) radio.checked = true; }
        document.body.addEventListener('htmx:after:process', function(event) {
          var target = event.target.closest('[id^="m-fw-content-"]');
          if (target) { ${hljsDeps}.then(function() { target.querySelectorAll('pre code').forEach(function(b) { hljs.highlightElement(b); }); }); }
        });
      })();
    |]
  where
    tool_ :: Text -> Text -> Html () -> Html ()
    tool_ icon title content = details_ [class_ "group/tool text-sm text-textWeak pb-1"] do
      summary_ [class_ "list-none cursor-pointer min-h-11 flex items-center gap-3 font-medium text-textStrong hover:text-textBrand"] do
        faSprite_ icon "regular" "size-4 text-iconNeutral"
        toHtml title
        faSprite_ "chevron-right" "regular" "size-3 ml-auto group-open/tool:rotate-90"
      div_ [class_ "space-y-3 pb-3"] content
    setupOption_ :: Bool -> Text -> Html () -> Html ()
    setupOption_ isChecked tid content =
      label_ [class_ "relative group/li min-h-11 px-4 py-2 rounded-lg border border-strokeWeak hover:bg-fillWeak has-[:focus-visible]:outline has-[:checked]:border-strokeBrand-strong has-[:checked]:bg-fillBrand-weak flex items-center gap-3 text-sm font-medium text-textStrong cursor-pointer"] do
        panelInput_ isChecked tid
        content
        faSprite_ "chevron-right" "regular" "size-3 shrink-0 ml-auto"
    panelInput_ :: Bool -> Text -> Html ()
    panelInput_ isChecked tid =
      input_
        $ [ type_ "radio"
          , name_ "inst-tab"
          , class_ "sr-only"
          , id_ tid
          , [__|on click[window.innerWidth < 768] add .open to #docs-panel then set #guide-content.scrollTop to 0|]
          ]
        <> [checked_ | isChecked]

    manualShowClass = \case
      "js" -> "group-has-[#m-lang-js:checked]/pg:block"
      "go" -> "group-has-[#m-lang-go:checked]/pg:block"
      "py" -> "group-has-[#m-lang-py:checked]/pg:block"
      "elixir" -> "group-has-[#m-lang-elixir:checked]/pg:block"
      "php" -> "group-has-[#m-lang-php:checked]/pg:block"
      "java" -> "group-has-[#m-lang-java:checked]/pg:block"
      "cs" -> "group-has-[#m-lang-cs:checked]/pg:block"
      "linux" -> "group-has-[#m-lang-linux:checked]/pg:block"
      "docker" -> "group-has-[#m-lang-docker:checked]/pg:block"
      "kubernetes" -> "group-has-[#m-lang-kubernetes:checked]/pg:block"
      "kafka" -> "group-has-[#m-lang-kafka:checked]/pg:block"
      "postgresql" -> "group-has-[#m-lang-postgresql:checked]/pg:block"
      "mongodb" -> "group-has-[#m-lang-mongodb:checked]/pg:block"
      "mysql" -> "group-has-[#m-lang-mysql:checked]/pg:block"
      _ -> ""


setupNotice_ :: Maybe Projects.ProjectId -> OI.PendingSetup -> Html ()
setupNotice_ homePid (OI.PendingSetup repo status prUrl) = div_ [class_ "rounded-lg border border-strokeWeak p-4 space-y-1 text-sm"] do
  p_ [class_ "font-medium break-all"] $ toHtml $ repo <> " linked"
  p_ [class_ "text-textWeak"] case status of
    OI.RunFailed -> "Setup failed. Return to setup to try again."
    OI.RunCompleted -> "Review and deploy the setup PR, then send a request to your app."
    _ -> "The setup agent is working in the background. Review and deploy its PR to start sending data."
  forM_ homePid \pid -> case prUrl of
    Just url -> a_ [href_ url, target_ "_blank", rel_ "noopener", class_ "text-textBrand hover:underline"] "Review setup PR"
    Nothing -> a_ [href_ $ stepUrl pid AutoInstrument, class_ "text-textBrand hover:underline"] "View setup progress"


-- | Step 3 of 3: Alerts, then Home
step3AlertsPage :: Projects.ProjectId -> Maybe OI.PendingSetup -> Text -> V.Vector Text -> Bool -> Text -> Text -> Bool -> Bool -> Html ()
step3AlertsPage pid pendingSetup phone notifyEmails enableFreetier slackUrl discordUrl hasSlack hasDiscord =
  onboardingStepWrapperOf_ 3 3 "How should we notify you about issues?" (stepUrl pid AutoInstrument) do
    div_ [class_ "flex flex-col w-full gap-8 mt-4"] do
      forM_ pendingSetup $ setupNotice_ Nothing
      -- Group 1: Real-time chat channels (12px intra-group gap, aligned px-4 py-3 edges)
      div_ [class_ "flex flex-col gap-3"] do
        p_ [class_ "text-sm text-textWeak"] "Once you send enough HTTP traffic, Home flags rising error rates and slower responses. Connect Slack or Discord for incident alerts and PR updates."
        div_ [class_ "w-full gap-3 grid grid-cols-1 md:grid-cols-2"] do
          compactChannelCard_ "Slack" "/public/assets/svgs/slack.svg" hasSlack slackUrl
          compactChannelCard_ "Discord" "/public/assets/svgs/discord.svg" hasDiscord discordUrl

      -- Group 2: Editable notification emails + optional SMS disclosure
      form_
        [ id_ "step3-alerts-form"
        , class_ "flex flex-col gap-6"
        , hxPost_ $ urls.projects.onboardingAlertsPost pid
        , hxExt_ "json-enc"
        , hxVals_ "js:{phoneNumber: (document.getElementById('phoneNumber') || {}).value || '', emails: window.getTagValues('#emails')}"
        , hxSwap_ "none"
        , hxIndicator_ "#loadingIndicator, #step3-proceed-spin"
        ]
        do
          formField_ FieldMd def "Notification emails" "emails" False
            $ Just
            $ tagInput_ "emails" "" [data_ "tagify-initial" $ decodeUtf8 $ AE.encode notifyEmails]

          details_ ([class_ "group/sms"] <> [open_ "" | not (T.null phone)]) do
            summary_ [class_ "inline-flex items-center gap-2 text-sm font-medium text-textBrand hover:text-textStrong cursor-pointer select-none list-none"] do
              faSprite_ "chevron-right" "regular" "size-3 transition-transform duration-150 ease-out group-open/sms:rotate-90"
              span_ "Add phone number for SMS alerts"
            div_ [class_ "pt-3"]
              $ formField_ FieldMd def{inputType = "tel", value = phone, placeholder = "+1 555 123 4567"} "Phone number" "phoneNumber" False Nothing

      -- Group 3: Progressive disclosure for inviting teammates (inline, never a surprise modal)
      details_ [class_ "group/inv"] do
        summary_ [class_ "inline-flex items-center gap-2 text-sm font-medium text-textBrand hover:text-textStrong cursor-pointer select-none list-none"] do
          faSprite_ "chevron-right" "regular" "size-3 transition-transform duration-150 ease-out group-open/inv:rotate-90"
          span_ "Invite teammates"
        div_ [class_ "pt-3 space-y-3"] do
          when enableFreetier
            $ callout_ BrandBadge Nothing "Only the project owner can access a Free project. Invited members remain disabled until you upgrade."
          form_
            [ class_ "flex flex-col sm:flex-row items-stretch sm:items-center gap-2"
            , hxPost_ $ urls.projects.membersManagePost pid Nothing
            , hxSwap_ "none"
            , hxIndicator_ "#loadingIndicator"
            , [__|on htmx:afterRequest if event.detail.successful set (first <input[name='emails']/> in me).value to '' then remove .hidden from #invite-sent-msg|]
            ]
            do
              input_ [type_ "email", name_ "emails", required_ "required", placeholder_ "teammate@company.com", class_ "input input-sm h-10 flex-1 min-w-0 bg-bgRaised border-strokeWeak text-sm"]
              select_ [name_ "permissions", class_ "select select-sm h-10 w-full sm:w-28 shrink-0 bg-bgRaised border-strokeWeak text-sm"] $ roleOptions_ Nothing
              button_ [type_ "submit", class_ "btn btn-sm h-10 shrink-0 rounded-lg border border-strokeWeak bg-bgRaised text-textStrong hover:bg-fillWeak px-4 cursor-pointer active:scale-[0.96] transition-transform"] "Send invite"
          p_ [id_ "invite-sent-msg", class_ "hidden text-xs text-textSuccess"] "Invitation sent — you can add another teammate or continue below."

      -- Group 4: Primary CTA + quiet skip (32px inter-group separation)
      div_ [class_ "flex items-center gap-4"] do
        button_
          [ type_ "submit"
          , term "form" "step3-alerts-form"
          , term "hx-disabled-elt" "this"
          , class_ "btn-primary ps-8 pe-6 py-3 text-base rounded-xl cursor-pointer inline-flex items-center gap-2 active:scale-[0.96] transition-transform disabled:opacity-70"
          ]
          do
            span_ "Proceed"
            span_ [id_ "step3-proceed-spin", class_ "htmx-indicator"] $ faSprite_ "spinner" "regular" "size-3.5 animate-spin"
            faSprite_ "arrow-right" "regular" "size-3.5"
        button_
          [ type_ "button"
          , class_ "px-3 py-2.5 inline-flex items-center underline text-textBrand text-base cursor-pointer disabled:opacity-60"
          , hxPost_ $ urls.projects.onboardingFinishPost pid
          , hxSwap_ "none"
          , hxIndicator_ "#loadingIndicator"
          , term "hx-disabled-elt" "this"
          ]
          "Skip"


renderAgentPipelinePreview_ :: Html ()
renderAgentPipelinePreview_ =
  div_ [class_ "space-y-3"] do
    p_ [class_ "text-[11px] font-medium uppercase tracking-wider text-textWeak"] "How the setup agent works"
    ol_ [class_ "space-y-3"] do
      forM_
        ( [ ("1", "Clone & detect stack", "Identifies language, framework, and package manager automatically")
          , ("2", "Add OpenTelemetry SDK", "Configures OTLP/HTTP export reading MONOSCOPE_API_KEY from env")
          , ("3", "Verify live test span", "Runs an isolated test request and confirms telemetry arrives here")
          , ("4", "Open Pull Request", "Pushes a clean, secret-free branch ready for review")
          ]
            :: [(Text, Text, Text)]
        )
        \(n, ttl, sub) ->
          li_ [class_ "flex items-start gap-3"] do
            span_ [class_ "mt-0.5 flex size-5 shrink-0 items-center justify-center rounded-full border border-strokeWeak bg-bgBase text-[11px] font-semibold tabular-nums text-textWeak"] $ toHtml n
            div_ [class_ "min-w-0"] do
              p_ [class_ "text-xs font-medium text-textStrong"] $ toHtml ttl
              p_ [class_ "text-xs text-textWeak mt-0.5"] $ toHtml sub


renderAgentProgress_ :: Projects.ProjectId -> Maybe OI.InstrumentRun -> Html ()
renderAgentProgress_ pid runM =
  div_
    ( [class_ "rounded-xl border border-strokeWeak bg-bgRaised p-5 space-y-5", role_ "status", Aria.live_ "polite"]
        <> case runM of
          Just r
            | not (OI.isTerminal r.status) ->
                [ hxGet_ $ urls.projects.onboardingInstrumentStatusGet pid (Just r.id)
                , hxTrigger_ "every 2s"
                , hxSwap_ "outerHTML"
                ]
          _ -> []
    )
    do
      case runM of
        Nothing -> renderAgentPipelinePreview_
        Just r -> do
          div_ [class_ "flex flex-wrap items-center justify-between gap-2"] do
            div_ [class_ "min-w-0"] do
              h2_ [class_ "truncate text-base font-semibold text-textStrong"] $ toHtml $ "Setup agent · " <> r.repoFullName
              unless (T.null r.detectedStack)
                $ p_ [class_ "text-xs text-textWeak mt-0.5"]
                $ toHtml
                $ "Detected: "
                <> r.detectedStack
            case r.status of
              OI.RunCompleted -> tonePill_ SuccessBadge "Verified & PR opened"
              OI.RunFailed -> tonePill_ ErrorBadge "Needs attention"
              _ -> tonePill_ BrandBadge "Running durably"

          ul_ [class_ "space-y-2.5"] do
            forM_ (getAeson r.phases) \p ->
              li_ [class_ "flex items-start gap-2.5 text-sm"] do
                phaseIcon_ p.state
                div_ [class_ "min-w-0 flex-1"] do
                  span_ [class_ $ if p.state == OI.PhasePending then "text-textWeak" else "font-medium text-textStrong"] $ toHtml p.label
                  whenJust p.detail (span_ [class_ "ms-2 text-xs text-textWeak tabular-nums"] . toHtml)

          unless (T.null r.diffPreview)
            $ div_ [class_ "space-y-1.5"] do
              p_ [class_ "text-xs font-medium text-textWeak"] "Diff preview"
              pre_ [class_ "max-h-56 overflow-y-auto rounded-lg bg-bgBase/80 p-3 font-mono text-xs text-textStrong whitespace-pre-wrap break-words"] $ toHtml r.diffPreview

          when (r.status == OI.RunFailed)
            $ div_ [role_ "alert", class_ "rounded-lg border border-strokeError-weak bg-fillError-weak p-4 space-y-3"] do
              p_ [class_ "text-sm font-medium text-textError"] $ toHtml $ fromMaybe "The setup agent couldn't finish automatically." r.errorSummary
              whenJust r.errorLog \lg ->
                details_ [class_ "text-xs"] do
                  summary_ [class_ "cursor-pointer font-medium text-textWeak hover:text-textStrong"] "View diagnostic log"
                  pre_ [class_ "mt-2 max-h-40 overflow-y-auto rounded-md bg-bgBase p-2.5 font-mono text-xs text-textWeak whitespace-pre-wrap break-all"] $ toHtml lg
              label_ [Lucid.for_ "inst-tab-ai", class_ "btn btn-sm btn-primary rounded-lg cursor-pointer"] "Finish locally with AI prompt"

          div_ [class_ "flex flex-wrap items-center justify-between gap-3 pt-2 border-t border-strokeWeak/60"] do
            p_ [class_ "text-xs text-textWeak"] "Safe to leave — runs durably in the background."
            case (r.prUrl, r.prNumber) of
              (Just prUrl, Just prNum) ->
                a_ [href_ prUrl, target_ "_blank", rel_ "noopener noreferrer", class_ "btn btn-sm btn-primary rounded-lg gap-1.5"] do
                  span_ $ toHtml $ "View PR #" <> show prNum <> " on GitHub"
                  faSprite_ "arrow-up-right-from-square" "regular" "size-3"
              _ -> pass
  where
    phaseIcon_ = \case
      OI.PhaseDone -> faSprite_ "circle-check" "solid" "mt-0.5 size-4 shrink-0 text-textSuccess"
      OI.PhaseRunning -> faSprite_ "spinner" "regular" "mt-0.5 size-4 shrink-0 animate-spin text-textBrand"
      OI.PhaseFailed -> faSprite_ "circle-exclamation" "solid" "mt-0.5 size-4 shrink-0 text-textError"
      OI.PhasePending -> span_ [class_ "mt-1 size-3 shrink-0 rounded-full border border-strokeStrong", Aria.hidden_ "true"] mempty


data QuickCmd = QuickCmd {label :: Text, body :: Text -> Text -> Text}


data AITarget = AITarget
  { slug :: Text
  , label :: Text
  , icon :: Text
  , showClass :: Text
  , steps :: [(Text, Text)]
  , prompt :: Projects.ProjectId -> Text -> Text -> Text
  , quickCmd :: Maybe QuickCmd
  }


aiTargets :: [AITarget]
aiTargets =
  [ AITarget
      "backend"
      "Backend"
      "code"
      "group-has-[#ai-t-backend:checked]/hub:block"
      [ ("Detect framework & install OpenTelemetry", "Adds standard auto-instrumentation for Node, Go, Python, Java, PHP, Elixir, or .NET")
      , ("Configure OTLP export without hardcoded secrets", "Reads MONOSCOPE_API_KEY from env and exports traces & logs to your workspace")
      , ("Emit & verify a live test span", "Runs a local request and confirms arrival in Monoscope before finishing")
      ]
      ( \pid host apiKey ->
          unlines
            [ "Instrument this backend service with OpenTelemetry for Monoscope (project " <> pid.toText <> "):"
            , "1. Inspect the project and find the local development command."
            , "2. Detect the language/framework and install the standard OpenTelemetry auto-instrumentation SDK."
            , "3. Export traces and logs via OTLP/HTTP to " <> host <> "/v1/traces (and /v1/logs) with header \"x-api-key\" read from MONOSCOPE_API_KEY (never hardcode secrets in git)."
            , "4. Run the app locally with OTEL_EXPORTER_OTLP_ENDPOINT=" <> host <> " and MONOSCOPE_API_KEY='" <> apiKey <> "'. Exercise a safe read-only endpoint and report the route and service name."
            , "5. Verify the request arrived in this project using Monoscope MCP or the CLI. If sign-in is needed, ask me to sign in. Report any verification failure."
            ]
      )
      Nothing
  , AITarget
      "frontend"
      "Frontend"
      "web"
      "group-has-[#ai-t-frontend:checked]/hub:block"
      [ ("Install Web OpenTelemetry SDK", "Captures page loads, Web Vitals, fetch/XHR requests, and unhandled browser errors")
      , ("Propagate traceparent headers to your API", "Links frontend user sessions directly to backend traces end-to-end")
      , ("Trigger & verify a live browser span", "Starts your dev server and confirms telemetry arrives in Monoscope")
      ]
      ( \pid host apiKey ->
          unlines
            [ "Add Monoscope Real User Monitoring (Web RUM) and browser OpenTelemetry to this frontend app (project " <> pid.toText <> "):"
            , "1. Add Monoscope skills: npx skills add monoscope-tech/skills"
            , "2. Install @opentelemetry/sdk-trace-web, @opentelemetry/instrumentation-document-load, @opentelemetry/instrumentation-fetch, and @opentelemetry/exporter-trace-otlp-http."
            , "3. Configure OTLP/HTTP export to " <> host <> "/v1/traces with header \"x-api-key\" from NEXT_PUBLIC_MONOSCOPE_KEY / VITE_MONOSCOPE_KEY, capturing page loads, Web Vitals, unhandled JS errors, and traceparent propagation to our API."
            , "4. Start the dev server, trigger a page load with key " <> apiKey <> ", and verify the browser span appears in Monoscope."
            ]
      )
      ( Just
          $ QuickCmd
            "Install Web OTel packages"
            (\_ _ -> "npm install @opentelemetry/sdk-trace-web @opentelemetry/exporter-trace-otlp-http @opentelemetry/auto-instrumentations-web")
      )
  , AITarget
      "kubernetes"
      "K8s / Docker"
      "server"
      "group-has-[#ai-t-kubernetes:checked]/hub:block"
      [ ("Generate OpenTelemetry Collector config", "Creates Helm DaemonSet values or Docker Compose with logs, host, and kubelet metrics")
      , ("Wire x-api-key via Secret or env var", "Exports OTLP/HTTP securely without committing credentials")
      , ("Validate & verify live cluster telemetry", "Dry-runs or deploys the collector and confirms metrics and logs arrive")
      ]
      ( \pid host apiKey ->
          unlines
            [ "Instrument this Kubernetes / Docker infrastructure with OpenTelemetry Collector for Monoscope (project " <> pid.toText <> "):"
            , "1. Add Monoscope skills: npx skills add monoscope-tech/skills"
            , "2. Create Helm values (open-telemetry/opentelemetry-collector DaemonSet) or Docker Compose collector config enabling logsCollection, hostMetrics, and kubeletMetrics."
            , "3. Configure otlphttp exporter to " <> host <> " with x-api-key from a Kubernetes Secret / MONOSCOPE_API_KEY env var."
            , "4. Apply or test with dry-run, then verify cluster metrics/logs arrive in Monoscope using `monoscope logs --since 5m`."
            ]
      )
      ( Just
          $ QuickCmd
            "Quick Helm install command"
            ( \host apiKey ->
                "helm repo add open-telemetry https://open-telemetry.github.io/opentelemetry-helm-charts && \\\n"
                  <> "helm upgrade --install monoscope-otel open-telemetry/opentelemetry-collector \\\n"
                  <> "  --set mode=daemonset --set presets.logsCollection.enabled=true --set presets.hostMetrics.enabled=true \\\n"
                  <> "  --set config.exporters.otlphttp.endpoint="
                  <> host
                  <> " \\\n"
                  <> "  --set config.exporters.otlphttp.headers.x-api-key="
                  <> apiKey
            )
      )
  , AITarget
      "server"
      "Linux"
      "terminal"
      "group-has-[#ai-t-server:checked]/hub:block"
      [ ("Install otelcol-contrib on your host", "Enables CPU, memory, disk, network, and systemd/journald log receivers")
      , ("Load credentials from /etc/monoscope/env", "Keeps MONOSCOPE_API_KEY outside config files")
      , ("Start systemd service & confirm arrival", "Verifies host metrics stream into Monoscope immediately")
      ]
      ( \pid host _ ->
          unlines
            [ "Set up host metrics and systemd/journald log collection on this Linux server for Monoscope (project " <> pid.toText <> "):"
            , "1. Install otelcol-contrib and configure hostmetrics (cpu, memory, disk, filesystem, network) + journald receivers."
            , "2. Export via otlphttp to " <> host <> " with x-api-key read from /etc/monoscope/env (MONOSCOPE_API_KEY)."
            , "3. Start the systemd service and verify host metrics arrive in Monoscope."
            ]
      )
      ( Just
          $ QuickCmd
            "One-line Monoscope CLI + test event"
            (\_ _ -> "curl -fsSL https://monoscopehq.com/install.sh | sh && monoscope auth login && monoscope send-event -m \"server connected\" --service linux-host")
      )
  , AITarget
      "database"
      "Databases"
      "database"
      "group-has-[#ai-t-database:checked]/hub:block"
      [ ("Detect your database engines", "Inspects compose, Helm, Terraform, or ORM config for Postgres, MySQL, Mongo, or Redis")
      , ("Generate read-only OTel receiver config", "Collects query, connection, and replication metrics via env credentials")
      , ("Verify live database metrics", "Confirms telemetry reaches your Monoscope workspace")
      ]
      ( \pid host apiKey ->
          unlines
            [ "Configure OpenTelemetry database telemetry (PostgreSQL, MySQL, MongoDB, or Redis) for Monoscope (project " <> pid.toText <> "):"
            , "1. Add Monoscope skills: npx skills add monoscope-tech/skills"
            , "2. Detect which databases this project uses (docker-compose, Helm, Terraform, or ORM config) and generate an otelcol-contrib receiver config (postgresql / mysql / mongodb / redis) using read-only monitoring credentials from env vars."
            , "3. Export metrics via otlphttp to " <> host <> " with x-api-key from MONOSCOPE_API_KEY (" <> apiKey <> " for local verification)."
            , "4. Verify database metrics appear in Monoscope."
            ]
      )
      Nothing
  ]


compactChannelCard_ :: Text -> Text -> Bool -> Text -> Html ()
compactChannelCard_ serviceName iconPath isConnected connectUrl =
  div_ [class_ "px-4 py-3 rounded-xl border border-strokeWeak bg-fillWeak justify-between items-center flex"] do
    div_ [class_ "items-center gap-2 flex overflow-hidden"] do
      img_ [src_ iconPath, alt_ "", class_ "size-5 shrink-0"]
      span_ [class_ "text-textStrong text-base font-medium truncate"] $ toHtml serviceName
    if isConnected
      then connectionBadge_ True
      else a_ [href_ connectUrl, target_ "_blank", rel_ "noopener noreferrer", class_ "border px-3 h-8 flex items-center shadow-xs border-[var(--brand-color)] rounded-md text-textBrand text-sm hover:bg-fillBrand-weak active:scale-[0.96] transition-[color,background-color,transform]"] "Connect"


-- Legacy & Shared Steps (Preserved for backwards compatibility) ------------------------

onboardingCompleteBody :: Projects.ProjectId -> Html ()
onboardingCompleteBody pid =
  div_ [class_ "w-full max-w-xl h-full flex items-center mx-auto relative px-4 md:px-0"] $ do
    div_ [class_ "flex-col gap-4 flex w-full p-14 my-auto border border-weak rounded-2xl"] $ do
      iconBadge_ IconLg SuccessBadge "circle-check"
      div_ [class_ "flex flex-col gap-2"] do
        h3_ [class_ " text-textStrong  text-2xl"] "Onboarding completed!"
        p_ [class_ " text-textWeak text-sm"] "You're all set! You can now start exploring the monoscope dashboard by clicking the button below."
      a_ [class_ "btn-primary py-2  rounded-lg text-center mt-1", href_ $ urls.homeGet pid] "Go to your project"


pricingPage :: Projects.ProjectId -> Text -> Text -> Text -> Bool -> Bool -> Bool -> Html ()
pricingPage pid lemon critical paymentPlan freeTierEnabled basicAuthEnabled trialEligible =
  div_ [class_ "w-full max-w-[1100px] mx-auto mt-[70px] mb-10 px-4 md:px-0"] $ do
    div_ [class_ "flex-col gap-4 flex w-full"] $ do
      a_ [href_ "/", class_ "absolute top-4 left-4 md:top-10 md:left-10 py-2 pr-2 rounded-xs"] $ brandLogo_ "h-7"
      h1_ [class_ "text-textStrong text-xl md:text-4xl"] "Choose a plan"
      paymentPlanPicker pid lemon critical paymentPlan freeTierEnabled basicAuthEnabled trialEligible True Projects.NoBillingProvider
      div_ [class_ "flex flex-col gap-2 w-full pb-20"] do
        span_ [class_ "text-textStrong text-2xl mt-20"] "FAQ"
        div_ [class_ "join join-vertical w-full mt-4"] do
          faQ "What is an event?" "An event is any of span, log, or metric that you send to Monoscope."
          faQ "How do you handle security and sensitive data?" "We employ encryption and authentication measures to ensure the security of your data during transmission and storage. All our SDKs also support redacting data. You can simply specify the JSONPath to the fields that you don't want the SDKs to forward to Monoscope, and those sensitive fields will be stripped out/redacted before the data even leaves your servers and replaced with the text \"CLIENT REDACTED\" on our end. We will never see anything you don't want us to see."
          faQ "What makes us better than others?" "Aside from the standard observability features like traces, logs, and metrics, Monoscope takes it a step further by monitoring request payloads for both incoming and outgoing requests, automatic error reporting, and payload-change detection — giving engineering teams all the information they need to seamlessly debug and fix issues in their servers."
  where
    faQ :: Text -> Text -> Html ()
    faQ question answer =
      details_ [class_ "collapse collapse-arrow join-item border border-strokeWeak"] do
        summary_ [class_ "collapse-title text-textStrong font-medium"] $ toHtml question
        div_ [class_ "collapse-content text-textWeak leading-relaxed"] $ p_ $ toHtml answer


data Framework = Framework {name :: Text, icon :: Text, docsPath :: Text}


data Language = Language {slug :: Text, label :: Text, frameworks :: [Framework]}


data IntegrationGroup = IntegrationGroup {name :: Text, languages :: [Language]}


integrationGroups :: [IntegrationGroup]
integrationGroups =
  [ IntegrationGroup
      "Applications"
      [ Language
          "js"
          "Javascript"
          [ Framework "ExpressJS" "express-icon.png" "nodejs/expressjs"
          , Framework "AdonisJS" "adonis-icon.svg" "nodejs/adonisjs"
          , Framework "Fastify" "fastify-icon.png" "nodejs/fastifyjs"
          , Framework "NestJS" "nest-icon.png" "nodejs/nestjs"
          , Framework "NextJS" "next-icon.svg" "nodejs/nextjs"
          ]
      , Language
          "go"
          "Golang"
          [ Framework "Chi" "chi-logo.svg" "golang/chi"
          , Framework "Echo" "echo-logo.png" "golang/echo"
          , Framework "Fiber" "fiber-logo.svg" "golang/fiber"
          , Framework "Gin" "gin-logo.png" "golang/gin"
          , Framework "Gorilla Mux" "mux-logo.png" "golang/gorillamux"
          , Framework "Native" "go-logo.svg" "golang/native"
          ]
      , Language
          "py"
          "Python"
          [ Framework "Django" "django-icon.png" "python/django"
          , Framework "FastAPI" "fastapi-icon.png" "python/fastapi"
          , Framework "Flask" "flask-icon.png" "python/flask"
          , Framework "Pyramid" "pyramid-icon.png" "python/pyramid"
          ]
      , Language "elixir" "Elixir" [Framework "Phoenix" "phoenix-logo.png" "elixir/phoenix"]
      , Language
          "php"
          "PHP"
          [ Framework "Laravel" "laravel-icon.png" "php/laravel"
          , Framework "Slim" "slim-icon.png" "php/slim"
          , Framework "Symfony" "symfony-icon.png" "php/symfony"
          ]
      , Language "java" "Java" [Framework "Spring Boot" "springboot-logo.svg" "java/springboot"]
      , Language "cs" "C#" [Framework ".Net Core" "netcore-logo.png" "dotnet/dotnetcore"]
      ]
  , IntegrationGroup
      "Infrastructure"
      [ Language "linux" "Linux" [Framework "Linux" "linux.svg" "infrastructure/linux"]
      , Language "docker" "Docker" [Framework "Docker" "docker.svg" "infrastructure/docker"]
      , Language "kubernetes" "Kubernetes" [Framework "Kubernetes" "kubernetes.svg" "infrastructure/kubernetes"]
      , Language "kafka" "Kafka" [Framework "Kafka" "kafka.svg" "infrastructure/kafka"]
      ]
  , IntegrationGroup
      "Databases"
      [ Language "postgresql" "PostgreSQL" [Framework "PostgreSQL" "postgresql.svg" "databases/postgres"]
      , Language "mongodb" "MongoDB" [Framework "MongoDB" "mongodb.svg" "databases/mongodb"]
      , Language "mysql" "MySQL" [Framework "MySQL" "mysql.svg" "databases/mysql"]
      ]
  ]


-- IMPORTANT: DO NOT DELETE. Needed for the tailwindcss to generate classes.
-- [class_ "group-has-[#check-js:checked]/pg:block group-has-[#check-go:checked]/pg:block group-has-[#check-elixir:checked]/pg:block group-has-[#check-py:checked]/pg:block group-has-[#check-java:checked]/pg:block"]
-- [class_ "group-has-[#check-php:checked]/pg:block group-has-[#check-cs:checked]/pg:block"]
-- [class_ "group-has-[#check-linux:checked]/pg:block group-has-[#check-docker:checked]/pg:block group-has-[#check-kubernetes:checked]/pg:block group-has-[#check-kafka:checked]/pg:block"]
-- [class_ "group-has-[#check-postgresql:checked]/pg:block group-has-[#check-mongodb:checked]/pg:block group-has-[#check-mysql:checked]/pg:block"]
-- [class_ "text-left pb-12 prose prose-slate dark:prose-invert prose-headings:font-medium prose-a:text-secondary prose-a:underline prose-a:underline-offset-4 prose-img:w-full prose-img:rounded-md prose-img:drop-shadow-md prose-img:border prose-img:border-base-200 prose-p:leading-relaxed prose-headings:scroll-mt-40 prose-pre:p-0 before:prose-li:bg-secondary before:prose-li:text-secondary prose-strong:font-medium prose-secondary w-full"]

integrationsPage :: Projects.ProjectId -> Text -> Html ()
integrationsPage pid apikey =
  div_ [class_ "w-full flex flex-col md:flex-row min-h-screen md:h-screen md:overflow-hidden group/pg"] do
    div_ [class_ "w-full md:w-1/2 bg-bgRaised md:h-full flex flex-col"] do
      div_ [class_ "pt-14 md:pt-[156px] px-4 md:px-12 flex-shrink-0"]
        $ div_ [class_ "max-w-xl"] (stepIndicator 4 "Connect code and send data" (stepUrl pid NotifChannel))
      div_ [class_ "flex-col w-full gap-3 md:gap-4 flex mt-3 md:mt-4 px-4 md:px-12 overflow-y-auto flex-grow pb-20 md:pb-4"] do
        p_ [class_ "text-textWeak leading-relaxed text-sm md:text-base"] do
          "Select your stack below for integration instructions."

        div_ [class_ "mt-2 md:mt-6 mb-0 p-3 md:p-4 bg-fillWeak border border-strokeWeak rounded-xl"] do
          div_ [class_ "mb-1.5 md:mb-2 text-textWeak text-sm"] "Your API Key"
          copyField_ "api-key-display" apikey

        div_ [class_ "mb-4 px-4 py-2.5 bg-gradient-to-r from-fillInformation-weak to-transparent border border-strokeInformation-weak rounded-lg"] do
          p_ [class_ "text-sm text-textStrong"] do
            "Want to test quickly? "
            dialogTrigger_
              "telemetrygen-modal"
              [class_ "text-textBrand hover:text-textStrong underline font-medium cursor-pointer"]
              "Send a test event"
            " with the CLI"

        forM_ integrationGroups \grp -> div_ [class_ "mb-4 md:mb-6"] do
          div_ [class_ "text-textWeak text-lg md:text-xl mb-2"] $ toHtml grp.name
          div_ [class_ "grid grid-cols-2 gap-2"] $ forM_ grp.languages languageItem

        integrationCta_ False
      integrationCta_ True

    div_ [class_ "w-full md:w-1/2 md:h-full overflow-hidden md:border-l border-weak", id_ "docs-panel"] do
      div_ [class_ "md:hidden sticky top-0 z-20 bg-bgBase border-b border-strokeWeak p-3 hidden", id_ "docs-panel-back"] do
        button_
          [ class_ "flex items-center gap-2 text-textBrand cursor-pointer"
          , type_ "button"
          , [__|on click remove .open from #docs-panel|]
          ]
          do
            faSprite_ "arrow-left" "regular" "h-4 w-4"
            span_ "Back to selection"
      div_ [class_ "md:h-full flex flex-col"] do
        div_ [class_ "w-full md:h-full overflow-y-auto rounded-2xl blue-gradient-box bg-bgBase"] do
          div_ [class_ "max-md:hidden p-12 text-center group-has-[.checkbox:checked]/pg:hidden flex items-center justify-center h-full"]
            $ emptyState_ def{icon = Just "brackets-curly", action = ESCustom walkthroughs} "Select your stack on the left to begin" "You can also check out our youtube videos for more interactive walkthroughs."

          forM_ (concatMap (.languages) integrationGroups) \l ->
            div_ [class_ $ "p-4 lang-guide hidden group-has-[#check-" <> l.slug <> ":checked]/pg:block", id_ $ l.slug <> "_main"] do
              div_ [class_ "px-2 md:px-8 sticky top-0 z-10 bg-bgBase py-2"]
                $ div_ [class_ "inline-block tabs tabs-box tabs-outline p-0 bg-bgBase text-textWeak border ", role_ "tablist"]
                $ forM_ (zip [0 :: Int ..] l.frameworks) \(idx, fw) ->
                  label_ [class_ "tab gap-2 items-center", Lucid.for_ $ "fw-tab-" <> l.slug <> "-" <> show idx] do
                    input_
                      $ [ type_ "radio"
                        , name_ $ "tab-" <> l.slug
                        , id_ $ "fw-tab-" <> l.slug <> "-" <> show idx
                        , class_ "hidden"
                        , Aria.label_ fw.name
                        , data_ "guide-url" $ "https://monoscopehq.com/docs/sdks/" <> fw.docsPath
                        , hxGet_ $ "/proxy/docs/sdks/" <> fw.docsPath
                        , hxTarget_ $ "#fw-content-" <> l.slug
                        , term "hx-sync" $ "#fw-content-" <> l.slug <> ":replace"
                        , hxTrigger_ "change"
                        , hxSwap_ "innerHTML"
                        , hxSelect_ "#mainArticle"
                        , hxIndicator_ $ "#fw-indicator-" <> l.slug
                        ]
                      <> [checked_ | idx == 0]
                    unless (T.null fw.icon) $ img_ [class_ "h-5 w-5", src_ $ "https://monoscopehq.com/assets/img/framework-logos/" <> fw.icon]
                    span_ $ toHtml fw.name

              div_ [class_ "relative p-2 md:p-8"] do
                div_ [id_ $ "fw-indicator-" <> l.slug, class_ "htmx-indicator flex justify-center py-5"]
                  $ loadingIndicator_ LdMD LdDots
                div_
                  [ id_ $ "fw-content-" <> l.slug
                  , hxGet_ $ "/proxy/docs/sdks/" <> foldMap (.docsPath) (listToMaybe l.frameworks)
                  , hxTrigger_ "intersect once"
                  , term "hx-sync" "this:replace"
                  , hxSwap_ "innerHTML"
                  , hxSelect_ "#mainArticle"
                  , class_ "prose-a:!text-textBrand prose-a:!underline"
                  ]
                  ""

    cliQuickTestModal_ "install-cmd" "curl https://monoscopehq.com/install.sh | sh && monoscope auth login" "telemetrygen-cmd"

    link_ [rel_ "stylesheet", href_ (assetUrl "/public/assets/deps/highlightjs/atom-one-dark.min.css")]

    let hljsDeps = loadDeps [HighlightJs]
    script_
      [text|
        ${hljsDeps}.then(() => hljs.highlightAll());
        document.body.addEventListener('htmx:after:process', function(event) {
          const target = event.target.closest('[id^="fw-content-"],[id^="m-fw-content-"]');
          if (target) {
            ${hljsDeps}.then(() => target.querySelectorAll('pre code').forEach(block => hljs.highlightElement(block)));
          }
        });
      |]
  where
    walkthroughs = div_ [class_ "flex flex-col gap-3 w-full max-w-md"] do
      div_ [class_ "grid grid-cols-2 gap-4 w-full"]
        $ forM_ ["Q-tGuIkDmyk?si=BIHn2vN1m9gDs_9v", "OALS4ckfOdI"] \vid ->
          div_ [class_ "relative overflow-hidden rounded-lg border border-weak", style_ "padding-bottom: 56.25%;"]
            $ iframe_
              [ class_ "absolute top-0 left-0 w-full h-full"
              , src_ $ "https://www.youtube.com/embed/" <> vid
              , title_ "YouTube video player"
              , term "frameborder" "0"
              , term "allow" "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share"
              , term "referrerpolicy" "strict-origin-when-cross-origin"
              , term "allowfullscreen" ""
              ]
              ""
      a_ [href_ "https://www.youtube.com/@monoscope", target_ "_blank", class_ "text-textBrand hover:underline text-sm font-medium"] "Watch more tutorials →"

    integrationCta_ isMobile =
      div_ [class_ $ bool "max-md:hidden flex items-center gap-4 py-8" "md:hidden fixed bottom-0 left-0 right-0 bg-bgRaised border-t border-strokeWeak pl-4 pr-18 py-3 flex items-center gap-3 z-30" isMobile] do
        button_ [class_ $ bool "btn-primary px-8 py-3 text-xl rounded-xl cursor-pointer flex items-center" "btn-primary px-6 py-2.5 text-base rounded-xl cursor-pointer flex-1 flex items-center justify-center" isMobile, hxGet_ $ urls.projects.onboardingIntegrationCheck pid Nothing, hxSwap_ "none", hxIndicator_ "#loadingIndicator"] "Confirm & Proceed"
        a_ [class_ $ bool "px-4 py-3 flex items-center underline text-textBrand text-xl cursor-pointer" "px-3 py-2.5 flex items-center underline text-textBrand text-base cursor-pointer" isMobile, type_ "button", hxPost_ $ urls.projects.onboardingSkipped pid (Just Integration)] "Skip"

    languageItem l =
      label_ [class_ "group/li h-12 px-3 py-2 bg-transparent rounded-xl border border-strokeWeak justify-start items-center gap-3 inline-flex cursor-pointer"] do
        input_
          [ type_ "checkbox"
          , class_ "checkbox shrink-0"
          , id_ $ "check-" <> l.slug
          , value_ l.slug
          , onchange_ $ "if(this.checked){var dp=document.getElementById('docs-panel');if(window.innerWidth<768){dp.classList.add('open');requestAnimationFrame(function(){dp.scrollTop=0});}else{requestAnimationFrame(function(){document.getElementById('" <> l.slug <> "_main').scrollIntoView({behavior:'smooth'})});}}"
          ]
        div_ [class_ "flex w-full items-center justify-between overflow-hidden"] do
          div_ [class_ "flex items-center gap-2 text-sm min-w-0"] do
            img_ [class_ "h-5 w-5", src_ $ "/public/assets/svgs/" <> l.slug <> ".svg"]
            span_ $ toHtml l.label
          div_ [class_ "hidden group-has-[.checkbox:checked]/li:block text-sm"]
            $ integrationPoller_ pid (T.replace "#" "sharp" l.label)


pollActivity :: Projects.ProjectId -> Text -> [Attribute]
pollActivity pid language = [hxGet_ $ urls.projects.onboardingIntegrationCheck pid (Just language), hxSwap_ "outerHTML", hxTrigger_ "intersect delay:5s"]


integrationPoller_ :: Projects.ProjectId -> Text -> Html ()
integrationPoller_ pid language =
  div_
    (class_ "flex items-center gap-1 shrink-0" : pollActivity pid language)
    if language == "onboarding"
      then div_ [class_ "flex items-center gap-3 rounded-xl border border-strokeWeak bg-bgRaised p-4 text-sm w-full", role_ "status"] do
        faSprite_ "spinner" "regular" "size-4 animate-spin text-textBrand"
        "Waiting for your first event"
      else do
        span_ [class_ "text-textStrong hidden md:inline text-xs"] "waiting"
        faSprite_ "spinner" "regular" "h-4 w-4 animate-spin shrink-0"


onboardingStepWrapper_ :: Int -> Text -> Text -> Html () -> Html ()
onboardingStepWrapper_ step title prevUrl content =
  div_ [class_ "w-full max-w-xl mx-auto mt-20 md:mt-[156px] mb-10 px-4 md:px-0"]
    $ div_ [class_ "flex-col gap-4 flex w-full"] (stepIndicator step title prevUrl >> content)


notifChannelsWithUrls :: Text -> Text -> Projects.ProjectId -> Text -> V.Vector Text -> Bool -> Bool -> Html ()
notifChannelsWithUrls slackUrl discordUrl pid phone emails hasDiscord hasSlack =
  onboardingStepWrapper_ 3 "How should we notify you about issues?" (stepUrl pid Survey) do
    div_ [class_ "flex-col w-full gap-8 flex mt-4"] do
      div_ [class_ "w-full gap-2 grid grid-cols-1 md:grid-cols-2"] do
        integrationCard "Slack" "/public/assets/svgs/slack.svg" hasSlack slackUrl
        integrationCard "Discord" "/public/assets/svgs/discord.svg" hasDiscord discordUrl
      form_
        [ class_ "flex flex-col gap-8"
        , hxPost_ $ urls.projects.onboardingPhoneEmailsPost pid
        , hxExt_ "json-enc"
        , hxVals_ "js:{phoneNumber: document.getElementById('phoneNumber').value , emails: window.getTagValues('#emails')}"
        , hxTarget_ "#inviteModalContainer"
        , hxSwap_ "innerHTML"
        , hxIndicator_ "#loadingIndicator"
        ]
        do
          formField_ FieldMd def{inputType = "tel", value = phone} "Notify phone number" "phoneNumber" False Nothing
          formField_ FieldMd def "Notify the following email address" "emails" False $ Just $ tagInput_ "emails" "" [data_ "tagify-initial" $ decodeUtf8 $ AE.encode emails]
          div_ [class_ "items-center gap-4 flex"] $ button_ [class_ "btn-primary px-8 py-3 text-xl rounded-xl cursor-pointer flex items-center"] "Proceed"
    div_ [id_ "inviteModalContainer"] pass
  where
    integrationCard :: Text -> Text -> Bool -> Text -> Html ()
    integrationCard serviceName iconPath isConnected connectUrl =
      div_ [class_ "px-3 py-2 rounded-xl border border-strokeWeak bg-fillWeak justify-between items-center flex"] $ do
        div_ [class_ "items-center gap-1.5 flex overflow-hidden"] $ do
          img_ [src_ iconPath]
          span_ [class_ "text-center text-textStrong text-xl"] $ toHtml serviceName
        if isConnected
          then connectionBadge_ True
          else a_ [target_ "_blank", class_ "border px-3 h-8 flex items-center shadow-xs border-[var(--brand-color)] rounded-lg text-textBrand ", href_ connectUrl] "Connect"


onboardingInfoBody :: Projects.ProjectId -> Text -> Text -> Text -> Text -> Text -> Html ()
onboardingInfoBody pid firstName lastName cName cSize fUsFrm =
  onboardingStepWrapper_ 1 "Tell us a little bit about you" ""
    $ form_ [class_ "flex-col w-full gap-8 flex", hxPost_ $ urls.projects.onboardingInfoPost pid, hxIndicator_ "#loadingIndicator"]
    $ do
      div_ [class_ "flex-col w-full gap-4 mt-4 flex"] $ do
        forM_ ([("First Name", "firstName", firstName), ("Last Name", "lastName", lastName), ("Company Name", "companyName", cName)] :: [(Text, Text, Text)]) \(label, name, val) ->
          formField_ FieldMd def{value = val} label name True Nothing
        let createSelectField selected label name opts = formSelectField_ FieldMd label name True $ options_ (Just selected) (("", "") : opts)
        createSelectField cSize "Company Size" "companySize" [("1 - 4", "1 to 4"), ("5 - 10", "5 to 10"), ("11 - 25", "11 to 25"), ("26+", "26 and above")]
        createSelectField fUsFrm "How Did You Hear About Us" "whereDidYouHearAboutUs" [("google", "Google"), ("twitter", "Twitter"), ("linkedin", "LinkedIn"), ("friend", "Friend"), ("other", "Other")]
      div_ [class_ "items-center gap-1 flex"] $ button_ [class_ "btn-primary px-6 py-4 text-xl rounded-lg cursor-pointer flex items-center"] "Proceed"


onboardingConfigBody :: Projects.ProjectId -> Text -> [Text] -> Html ()
onboardingConfigBody pid loca func =
  onboardingStepWrapper_ 2 "Let's configure your project" (stepUrl pid Info)
    $ form_ [class_ "flex-col w-full gap-8 flex", hxPost_ $ urls.projects.onboardingConfPost pid, hxIndicator_ "#loadingIndicator"]
    $ do
      div_ [class_ "flex-col w-full gap-14 mt-4 flex"] $ do
        formField_ FieldMd def "Where should your project be hosted?" "location" True $ Just $ div_ [class_ "pt-2 flex-col gap-4 flex"] do
          forM_ locations $ createBinaryField "radio" "location" [loca]
        formField_ FieldMd def "Which Monoscope features will you be using?" "functionality" True $ Just $ div_ [class_ "pt-2 flex-col gap-4 flex"] do
          forM_ functionalities $ createBinaryField "checkbox" "functionality" func
      div_ [class_ "items-center gap-1 flex"] $ button_ [class_ "btn-primary px-6 py-4 text-xl rounded-lg cursor-pointer flex items-center"] "Proceed"
  where
    locations :: [(Text, Text)]
    locations = [("usa", "USA"), ("eu", "EU"), ("asia", "Asia")]

    functionalities :: [(Text, Text)]
    functionalities =
      [ ("logs", "Logs, Metrics and Traces")
      , ("analytics", "API Analytics and Payload Monitoring")
      , ("healthchecks", "Website/API Healthchecks and Status Pages")
      , ("changeTracking", "API (Breaking) Change Tracking")
      , ("customDashboards", "Custom Dashboards")
      ]

    createBinaryField :: Text -> Text -> [Text] -> (Text, Text) -> Html ()
    createBinaryField kind name selectedValues (value, label) =
      div_ [class_ " items-center gap-3 inline-flex"] $ do
        input_ $ [class_ "w-6 h-6 rounded-sm", type_ kind, name_ name, value_ value, id_ value] <> [required_ "required" | kind == "radio"] <> [checked_ | value `elem` selectedValues]
        label_ [class_ " text-textStrong text-sm", Lucid.for_ value] $ toHtml label


cliQuickTestModal_ :: Text -> Text -> Text -> Html ()
cliQuickTestModal_ installId installCmd sendId =
  nativeDialog_ "telemetrygen-modal" "Quick Test with the CLI" "max-w-2xl" do
    p_ [class_ "mt-2 mb-6 text-textWeak leading-relaxed"] "Use the Monoscope CLI to send one test event and verify your setup is working."
    div_ [class_ "space-y-4"] do
      div_ [class_ "p-4 bg-fillWeak rounded-lg"] do
        div_ [class_ "text-textStrong font-medium mb-2 flex items-center gap-2"] do
          span_ [class_ "inline-flex items-center justify-center w-6 h-6 rounded-full bg-fillBrand-weak text-textBrand text-sm font-bold"] "1"
          span_ "Install & authenticate (if you haven't)"
        copyField_ installId installCmd
      div_ [class_ "p-4 bg-fillWeak rounded-lg"] do
        div_ [class_ "text-textStrong font-medium mb-2 flex items-center gap-2"] do
          span_ [class_ "inline-flex items-center justify-center w-6 h-6 rounded-full bg-fillBrand-weak text-textBrand text-sm font-bold"] "2"
          span_ "Send a test event"
        copyField_ sendId "monoscope send-event -m \"hello world\""
    div_ [class_ "mt-6"]
      $ callout_ SuccessBadge (Just "What happens next?") "After running the command, look for \"hello world\" in your dashboard. You can then proceed with the full SDK integration."
    div_ [class_ "modal-action"] $ button_ [type_ "button", [__|on click call (closest <dialog/>).close()|], class_ "btn"] "Close"


inviteTeamMemberModal :: Projects.ProjectId -> V.Vector Text -> Bool -> Html ()
inviteTeamMemberModal pid emails enableFreetier =
  div_ [id_ "invite-modal-container"] do
    nativeDialogWith_ [[__|init call me.showModal()|]] "inviteModal" "Test notification sent" "bg-bgRaised max-w-md space-y-2" do
      div_ [class_ "text-textWeak text-sm"] "No notification? Close this modal and verify your emails and channels."
      details_ [class_ "w-full border-t border-strokeWeak pt-3"] $ do
        summary_ [class_ "text-textBrand text-sm cursor-pointer"] "Invite team members"
        div_ [class_ "flex-col gap-3 flex pt-3"] $ do
          when enableFreetier $ callout_ BrandBadge Nothing "Only the project owner can access a Free project. Invited members remain disabled until you upgrade."
          div_ [class_ "w-full gap-2 flex items-center"] $ do
            input_ [class_ "input input-sm w-full", placeholder_ "email@example.com", type_ "email", id_ "add-member-input"]
            button_
              [ type_ "button"
              , class_ "btn-primary rounded-xl px-4 py-2 text-white text-sm cursor-pointer whitespace-nowrap"
              , [__|on click
                  set email to #add-member-input.value
                  if email is empty exit end
                  set node to #member-template.cloneNode(true)
                  remove @id from node then remove .hidden from node
                  set inp to first <input/> in node then set inp.value to email then set inp.name to 'emails'
                  set sp to first <span/> in node then set sp.textContent to email
                  call #members-container.appendChild(node)
                  set #add-member-input.value to ''|]
              ]
              "Invite"
          form_
            [ class_ "flex-col flex"
            , id_ "members-container"
            , hxPost_ $ urls.projects.membersManagePost pid (Just "true")
            , hxIndicator_ "#loadingIndicator"
            ]
            $ do
              inviteMemberItem Nothing
              forM_ emails (inviteMemberItem . Just)
      div_ [class_ "modal-action w-full flex items-center justify-start gap-4"] do
        button_ [class_ "btn-primary px-8 py-2 text-lg rounded-xl cursor-pointer flex items-center", type_ "submit", term "form" "members-container"] "Proceed"
        button_ [type_ "button", [__|on click call (closest <dialog/>).close()|], class_ "text-textWeak text-sm underline cursor-pointer"] "Close"
  where
    inviteMemberItem :: Maybe Text -> Html ()
    inviteMemberItem emailM = do
      let (email, isTemplate) = (fromMaybe "" emailM, isNothing emailM)
      div_ (class_ ("flex  py-1 w-full justify-between items-center border-b border-strokeWeak " <> bool "" "hidden" isTemplate) : [id_ "member-template" | isTemplate]) do
        div_ [class_ "pr-6 py-1  w-full justify-start items-center inline-flex"] do
          input_ ([type_ "hidden", value_ email] <> [name_ "emails" | not isTemplate])
          span_ [class_ "text-textStrong text-sm font-normal"] $ toHtml email
        select_ [name_ "permissions", class_ "select select-xs"] $ roleOptions_ Nothing
        button_
          [ [__|on click remove closest <div/>|]
          , class_ "text-textBrand ml-4 text-sm underline"
          , type_ "button"
          ]
          "remove"


stepIndicator :: Int -> Text -> Text -> Html ()
stepIndicator = stepIndicatorOf 5


stepIndicatorOf :: Int -> Int -> Text -> Text -> Html ()
stepIndicatorOf total step title prevUrl = do
  -- Sleek top indeterminate progress bar (replaces the clunky floating dots overlay)
  div_ [id_ "loadingIndicator", class_ "htmx-indicator fixed top-0 inset-x-0 z-50 h-0.5 overflow-hidden pointer-events-none bg-fillBrand-weak"]
    $ div_ [class_ "h-full w-2/5 bg-fillBrand-strong animate-[ob-progress_1s_ease-in-out_infinite]"] mempty
  style_ "@keyframes ob-progress{0%{transform:translateX(-100%)}100%{transform:translateX(350%)}}#loadingIndicator.ob-navigating{opacity:1!important}"
  script_
    [text|
      (function(){
        if (window.__obNavBound) return;
        window.__obNavBound = true;
        document.addEventListener('click', function(e) {
          var a = e.target.closest('a[href*="/onboarding"]');
          if (a && !e.metaKey && !e.ctrlKey && !e.shiftKey && !a.target) {
            var bar = document.getElementById('loadingIndicator');
            if (bar) bar.classList.add('ob-navigating');
          }
        });
      })();
    |]
  div_ [class_ "flex-col gap-2 md:gap-4 flex w-full"] $ do
    a_ [href_ "/", class_ "absolute top-4 left-4 md:top-10 md:left-10 py-2 pr-2 rounded-xs"] $ brandLogo_ "h-7"
    div_ [class_ "flex-col gap-1.5 md:gap-2 flex w-full"] $ do
      headerRow_ [] do
        div_ [class_ "text-textStrong text-sm md:text-base"] $ "Step " <> show step <> " of " <> show total
        when (step > 1)
          $ a_ [class_ "flex items-center gap-1.5 text-textBrand text-sm md:hidden", href_ prevUrl] do
            faSprite_ "arrow-left" "regular" "h-3.5 w-3.5"
            span_ "Back"
      div_ [class_ $ "grid w-full gap-1 " <> case total of { 3 -> "grid-cols-3"; 4 -> "grid-cols-4"; _ -> "grid-cols-5" }] $ do
        forM_ [1 .. total] $ \i -> div_ [class_ $ "h-1.5 md:h-2 w-full rounded-sm " <> if step >= i then "btn-primary rounded-sm" else " bg-fillWeak shadow-sm border border-strokeWeak"] pass
      when (step > 1)
        $ a_ [class_ "max-md:hidden flex items-center gap-3 text-textBrand w-full mt-2", href_ prevUrl] do
          faSprite_ "arrow-left" "regular" "h-4 w-4"
          span_ "Back"
    span_ [class_ "text-textStrong text-xl md:text-4xl mt-1 md:mt-4"] $ toHtml title


-- | The SDK guides the onboarding pages embed, and nothing else: this route is public.
proxyLandingH :: (Error ServerError :> es, HTTP :> es, State.State HXRedirectDest :> es, State.State HXReswap :> es, State.State TriggerEvents :> es, State.State XWidgetJSON :> es) => [Text] -> Eff es (RespHeaders ProxiedPage)
proxyLandingH = \case
  path@("docs" : "sdks" : guide) | T.intercalate "/" guide `elem` [fw.docsPath | g <- integrationGroups, l <- g.languages, fw <- l.frameworks] -> do
    -- The trailing slash is the docs site's canonical form; without it the site answers 308 and redirects aren't followed.
    response <- trySync $ W.getWith (W.defaults & Wreq.redirects L..~ 0) $ toString $ "https://monoscopehq.com/" <> T.intercalate "/" path <> "/"
    either (const $ throwError err502) (addRespHeaders . ProxiedPage . decodeUtf8 . L.view W.responseBody) response
  _ -> throwError err404
