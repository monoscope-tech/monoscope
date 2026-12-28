module Pages.Settings (
  billingUrl,
  -- Audit log
  auditLogGetH,
  auditLogCsvGetH,
  AuditLogGet (..),
  -- S3
  bringS3GetH,
  brings3PostH,
  brings3RemoveH,
  StorageGet (..),
  -- Api
  apiGetH,
  apiPostH,
  apiActivateH,
  apiRestrictH,
  apiDeleteH,
  GenerateAPIKeyForm (..),
  ApiGet (..),
  ApiKeySettings (..),
  ApiMut (..),
  ApiKeyNotFound (..),
  -- Prometheus
  prometheusGetH,
  prometheusPostH,
  prometheusUpdateH,
  prometheusTestH,
  ScrapeProbe (..),
  prometheusDeleteH,
  prometheusToggleH,
  PrometheusForm (..),
  PrometheusGet (..),
  PrometheusMut (..),
  PrometheusSettings (..),
  ScrapeRejection (..),
  safeScrapeUrl,
  parseLabelsText,
  -- Integrations
  TestForm (..),
  TestChannel (..),
  TestStatus (..),
  TestOutcome (..),
  notificationsTestPostH,
  notificationsTestHistoryGetH,
  TestHistory (..),
  NotificationTestHistoryGet (..),
  -- LemonSqueezy
  webhookPostH,
  WebhookData (..),
  DataVals (..),
  MetaData (..),
  CustomData (..),
  Attributes (..),
  lsCheckoutUrl,
  lsCheckoutSig,
  FirstSubItem (..),
  manageBillingGetH,
  BillingGet (..),
  BillingData (..),
  BillingCycle (..),
  billingPage,
  -- Stripe
  stripeWebhookPostH,
  createStripeCheckoutSession,
  createStripePortalSession,
  cancelProjectSubscription,
  lemonSqueezyOpts,
  verifyLemonSqueezySignature,
  notifyPlanChange,
) where

import Control.Lens ((.~), (?~), (^.))
import Data.Aeson qualified as AE
import Data.Aeson.Types (parseMaybe)
import Data.ByteString qualified as BS
import Data.Cache qualified as Cache
import Data.CaseInsensitive qualified as CI
import Data.Default
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Notify qualified as Notify
import Data.List (lookup)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), addDays, addUTCTime, diffUTCTime, nominalDay, utc, utcToZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Vector qualified as V
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, IOE, (:>))
import Effectful.Error.Static (throwError)
import Hasql.Interpolate qualified as HI
import System.Logging qualified as Log
import "base16-bytestring" Data.ByteString.Base16 qualified as B16
import "ram" Data.ByteArray qualified as BA

import BackgroundJobs (errorTrendChartUrl, notifyPlanChange)
import BackgroundJobs qualified as BJ
import BackgroundJobs.Types qualified as Jobs
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as AEKM
import Data.Effectful.UUID qualified as UUIDEff
import Data.Effectful.Wreq qualified as W
import Data.Text.Display (Display, display)
import Effectful.Exception (throwIO, try, trySync)
import Effectful.Reader.Static (ask, asks)
import Effectful.Time qualified as Time
import Lucid
import Lucid.Aria qualified as Aria
import Lucid.Htmx (hxConfirm_, hxDelete_, hxGet_, hxIndicator_, hxPatch_, hxPost_, hxSwapOob_, hxSwap_, hxTarget_)
import Lucid.Hyperscript (__)
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Apis.Investigations qualified as Investigations
import Models.Apis.PrometheusScrapeConfigs (safeScrapeUrl)
import Models.Apis.PrometheusScrapeConfigs qualified as PromCfg
import Models.Projects.Activation qualified as Activation
import Models.Projects.ApiKeyScope (ApiKeyScope (..))
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.ProjectMembers (Team (..), getTeamsById, resolveTeamEmails)
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Network.Minio qualified as Minio
import Network.Wreq qualified as Wreq
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), mkPageCtx, settingsContentTarget)
import Pages.Components (BadgeColor (..), EmptyStateCfg (..), EmptyStateSize (..), FieldCfg (..), FieldSize (..), ResourceRow (..), callout_, connectionBadge_, copyField_, copySourceAttr_, dangerAction_, dialogTrigger_, disclosure_, emptyState_, formField_, formSelectFieldWith_, grantsTrial, headerRow_, keyboardActivateAttr_, localTimeFmt_, nativeDialog_, options_, paymentPlanPicker, resourceList_, sectionLabel_, settingsH2_, settingsSection_, tonePill_)
import Pkg.Components.Table qualified as Table
import Pkg.DeriveUtils (UUIDId (..), WrappedEnumSC (..))
import Pkg.EmailTemplates qualified as ET
import Pkg.Mail (NotificationAlerts (..), sampleAlertByIssueTypeText, sendDiscordAlert, sendPagerdutyAlertToService, sendRenderedEmail, sendSlackAlert, sendWhatsAppAlert)
import Pkg.Minio qualified as Storage
import Pkg.Prometheus qualified as Prom
import Relude hiding (ask, asks)
import Servant (FromHttpApiData (..), Header, Headers, addHeader, err400, err503, errBody)
import System.Config
import System.Types (ATAuthCtx, ATBaseCtx, ActionResult, Done, Outcome (..), Refusal (..), RespHeaders, Says (..), act, addErrorToast, addRespHeaders, addReswap, addSuccessToast, addTriggerEvent, done, successToast)
import Utils (LoadingSize (..), calculateCycleStartDate, constEqText, countNoun, faSprite_, fmtDate, fmtInt, formatBytes, formatFixedCommas, formatUTC, freshWebhookTimestamp, hmacSha256, hmacSha256Hex, hostPath, htmxIndicator_, uiToggle_)
import Web.FormUrlEncoded (FromForm)
import Web.Links


----------------------------------------------------------------------
-- S3
----------------------------------------------------------------------

-- | Turn a minio-hs error into something a user can act on, instead of leaking
-- the library's raw @Show@ (e.g. @MErrValidation (MErrVRegionNotSupported "EU")@).
--
-- The humanized message must never expose the library constructor and must
-- steer the user to a valid region:
--
-- >>> let msg = humanizeMinioErr (Minio.MErrValidation (Minio.MErrVRegionNotSupported "EU"))
-- >>> ("MErrV" `T.isInfixOf` msg, "us-east-1" `T.isInfixOf` msg)
-- (False,True)
humanizeMinioErr :: Minio.MinioErr -> Text
humanizeMinioErr = \case
  Minio.MErrValidation (Minio.MErrVRegionNotSupported r) ->
    "\"" <> r <> "\" isn't a valid AWS region. Use a region code like us-east-1 or eu-west-1. For MinIO, DigitalOcean Spaces, Cloudflare R2 or other S3-compatible providers, set the Custom Endpoint below — then any region your provider expects is accepted."
  Minio.MErrValidation (Minio.MErrVInvalidBucketName b) -> "\"" <> b <> "\" isn't a valid bucket name."
  Minio.MErrValidation Minio.MErrVMissingCredentials -> "Access Key ID and Secret Access Key are required."
  Minio.MErrValidation _ -> "Couldn't validate the S3 settings. Double-check the region, bucket name and endpoint."
  Minio.MErrService Minio.NoSuchBucket -> "That bucket doesn't exist for these credentials in this region."
  Minio.MErrService Minio.InvalidBucketName -> "The bucket name is invalid."
  Minio.MErrService (Minio.ServiceErr code msg)
    | code `elem` ["AccessDenied", "InvalidAccessKeyId", "SignatureDoesNotMatch", "InvalidSecurity"] ->
        "Access denied — check that the Access Key ID and Secret Access Key are correct and can access this bucket."
    | otherwise -> "S3 rejected the request (" <> code <> "): " <> msg
  Minio.MErrService _ -> "S3 rejected the request. Check your credentials and bucket permissions."
  Minio.MErrHTTP _ -> "Couldn't reach the S3 endpoint. Check the Custom Endpoint URL, region and bucket name, then try again."
  Minio.MErrIO _ -> "Network error while reaching S3. Check your connection and endpoint, then try again."


data StorageGet = StorageGet
  { projectId :: Projects.ProjectId
  , savedBucket :: Maybe Projects.ProjectS3Bucket
  , rejected :: Maybe (Projects.ProjectS3Bucket, Text)
  , permission :: Maybe ProjectMembers.Permissions
  }
  deriving stock (Generic)


storagePage :: Projects.ProjectId -> ATAuthCtx (PageCtx StorageGet)
storagePage pid = do
  (session, project, bw) <- mkPageCtx pid
  permission <- ProjectMembers.getSessionPermission pid session.user.id
  pure $ PageCtx bw{pageTitle = "Storage", isSettingsPage = True} $ StorageGet pid project.s3Bucket Nothing permission


brings3PostH :: Projects.ProjectId -> Projects.ProjectS3Bucket -> ATAuthCtx (RespHeaders StorageGet)
brings3PostH pid submitted = do
  -- ...AtLeastMember: probes a tenant S3 endpoint and stores creds; keep the demo guest out.
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  ctx <- ask @AuthContext
  page <- storagePage pid
  -- The page never shows the saved secret: left blank, it is kept for the same key and endpoint.
  let s3Form = case page.content.savedBucket of
        Just saved | T.null submitted.secretKey && (saved.accessKey, saved.endpointUrl) == (submitted.accessKey, submitted.endpointUrl) -> submitted{Projects.secretKey = saved.secretKey}
        _ -> submitted
      endpoint = s3Form.endpointUrl
      connectInfo =
        Minio.setCreds (Minio.CredentialValue (Minio.AccessKey s3Form.accessKey) (fromString $ toString s3Form.secretKey) Nothing)
          $ Minio.setRegion s3Form.region
          $ bool (fromString $ toString endpoint) Minio.awsCI (T.null endpoint)
      validationFailed msg = addRespHeaders page.content{rejected = Just (s3Form, msg)}
  res <-
    -- In Dev only the server's own storage endpoint (a local MinIO) skips the public-https rule.
    if T.null endpoint || (ctx.config.environment == Dev && endpoint == ctx.config.s3Endpoint) || ("https://" `T.isPrefixOf` T.toLower endpoint && safeScrapeUrl endpoint)
      then first humanizeMinioErr <$> liftIO (Storage.runMinio ctx.tenantManager connectInfo $ Minio.bucketExists s3Form.bucket)
      else pure $ Left "The custom endpoint must be a public https:// URL."
  case res of
    Left msg -> validationFailed msg
    Right False -> validationFailed "Bucket does not exist"
    Right True -> do
      void $ Projects.updateProjectS3Bucket pid $ Just s3Form
      Projects.logAuditS pid Projects.AES3Configured sess Nothing
      addSuccessToast "Connected successfully" Nothing
      addRespHeaders page.content{savedBucket = Just s3Form}


brings3RemoveH :: Projects.ProjectId -> ATAuthCtx (RespHeaders StorageGet)
brings3RemoveH pid = do
  -- An admin, as for the plan: without its own bucket a project falls under its plan's retention, which deletes.
  (sess, _) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PAdmin pid
  page <- storagePage pid
  void $ Projects.updateProjectS3Bucket pid Nothing
  Projects.logAuditS pid Projects.AES3Removed sess Nothing
  addSuccessToast "Removed S3 bucket" Nothing
  addRespHeaders page.content{savedBucket = Nothing}


bringS3GetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders (PageCtx StorageGet))
bringS3GetH pid = ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PView pid *> (addRespHeaders =<< storagePage pid)


instance ToHtml StorageGet where
  toHtml page = toHtml @(Html ()) $ div_ [id_ "storage-connection-content", class_ "h-full"] $ settingsSection_ do
    headerRow_ [] do
      settingsH2_ "Storage"
      div_ [id_ "connectedInd"] $ connectionBadge_ (isJust page.savedBucket)
    if not canEdit
      then do
        p_ [class_ "text-sm text-textWeak"] "A project editor can configure storage."
        whenJust page.savedBucket \bucket -> dl_ [class_ "grid gap-4 sm:grid-cols-2"] $ forM_ ([("Bucket", bucket.bucket), ("Region", bucket.region), ("Endpoint", if T.null bucket.endpointUrl then "AWS S3" else bucket.endpointUrl)] :: [(Text, Text)]) \(label, value) -> div_ [class_ "space-y-1 min-w-0"] do
          dt_ [class_ "text-xs text-textWeak"] $ toHtml @Text label
          dd_ [class_ "text-sm text-textStrong break-all"] $ toHtml value
      else do
        whenJust page.rejected \(_, message) -> div_ [role_ "alert", class_ "rounded-lg bg-fillError-weak p-3 space-y-1"] do
          p_ [class_ "text-sm text-textError"] $ toHtml message
          when (isJust page.savedBucket) $ p_ [class_ "text-sm text-textStrong"] "The saved connection is unchanged."
        p_ [class_ "text-sm text-textWeak max-w-2xl"] "Connect your own S3-compatible bucket to store telemetry in your infrastructure. Validate the connection before saving."

        form_ [class_ "space-y-4", hxPost_ (urls.bringS3Post pid), hxSwap_ "outerHTML", hxTarget_ "#storage-connection-content", hxIndicator_ "#indicator"] do
          div_ [class_ "grid grid-cols-1 gap-3 md:grid-cols-2"] do
            formField_ FieldSm def{value = form.accessKey, placeholder = "Access Key ID"} "Access Key ID" "accessKey" True Nothing
            formField_ FieldSm def{inputType = "password", placeholder = "Secret Access Key", hint = "Leave blank to keep the saved key." <$ page.savedBucket} "Secret Access Key" "secretKey" (isNothing page.savedBucket) Nothing
            formField_ FieldSm def{value = form.region, placeholder = "us-east-1", extraAttrs = [term "list" "aws-regions"]} "Region" "region" True Nothing
            formField_ FieldSm def{value = form.bucket, placeholder = "Bucket Name"} "Bucket Name" "bucket" True Nothing
          datalist_ [id_ "aws-regions"] $ options_ Nothing awsRegions
          formField_ FieldSm def{value = form.endpointUrl, placeholder = "https://s3.example.com", extraAttrs = [pattern_ "https?://.*"], hint = Just "Leave blank for AWS S3. For S3-compatible providers (MinIO, DigitalOcean Spaces, Cloudflare R2, Backblaze, OVH), set the endpoint URL and enter the region your provider expects — e.g. auto for R2, nyc3 for DigitalOcean, or us-east-1 for MinIO."} "Custom Endpoint" "endpointUrl" False Nothing

          div_ [class_ "flex items-center justify-between pt-2"] do
            div_ [class_ "flex items-center gap-3"] do
              button_ [type_ "submit", class_ "btn btn-sm btn-primary gap-1"] do
                "Validate & Save"
                htmxIndicator_ "indicator" LdXS
            when (isJust page.savedBucket && page.permission == Just ProjectMembers.PAdmin) $ dangerAction_ "remove-modal" "trash" "Remove" "Remove bucket?" "This will disconnect your S3 bucket. Data already stored will remain in your bucket. If your plan limits retention, telemetry older than that is then deleted from Monoscope." [hxDelete_ (urls.bringS3Remove pid), hxSwap_ "outerHTML", hxTarget_ "#storage-connection-content"] "Remove bucket"
    where
      pid = page.projectId
      canEdit = maybe False (>= ProjectMembers.PEdit) page.permission
      form = maybe (fromMaybe (Projects.ProjectS3Bucket "" "" "us-east-1" "" "") page.savedBucket) fst page.rejected
      -- Suggestions only: free text stays allowed so S3-compatible providers (which
      -- ignore the region) can pass anything.
      awsRegions :: [(Text, Text)]
      awsRegions =
        [ ("us-east-1", "US East (N. Virginia)")
        , ("us-east-2", "US East (Ohio)")
        , ("us-west-1", "US West (N. California)")
        , ("us-west-2", "US West (Oregon)")
        , ("ca-central-1", "Canada (Central)")
        , ("eu-west-1", "Europe (Ireland)")
        , ("eu-west-2", "Europe (London)")
        , ("eu-west-3", "Europe (Paris)")
        , ("eu-central-1", "Europe (Frankfurt)")
        , ("eu-north-1", "Europe (Stockholm)")
        , ("ap-south-1", "Asia Pacific (Mumbai)")
        , ("ap-southeast-1", "Asia Pacific (Singapore)")
        , ("ap-southeast-2", "Asia Pacific (Sydney)")
        , ("ap-northeast-1", "Asia Pacific (Tokyo)")
        , ("sa-east-1", "South America (São Paulo)")
        ]
  toHtmlRaw = toHtml


----------------------------------------------------------------------
-- Api Keys
----------------------------------------------------------------------

data GenerateAPIKeyForm = GenerateAPIKeyForm
  { title :: Text
  , from :: Maybe Text
  , scope :: Maybe ApiKeyScope
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


apiPostH :: Projects.ProjectId -> GenerateAPIKeyForm -> ATAuthCtx (RespHeaders (Done ApiMut))
apiPostH pid apiKeyForm = do
  sess <- fst <$> ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  authCtx <- ask @AuthContext
  projectKeyUUID <- UUIDEff.genUUID
  encryptedKeyB64 <- ProjectApiKeys.encodeApiKeyB64 authCtx.config.apiKeyEncryptionSecretKey projectKeyUUID
  pApiKey <- ProjectApiKeys.newProjectApiKeys pid projectKeyUUID apiKeyForm.title (fromMaybe ScopeIngest apiKeyForm.scope) encryptedKeyB64
  ProjectApiKeys.insertProjectApiKey pApiKey
  apiKeys <- apiKeysForProject pid
  Projects.logAuditS pid Projects.AEApiKeyCreated sess
    $ Just
    $ AE.object ["key_title" AE..= apiKeyForm.title]
  addTriggerEvent "closeModal" ""
  let newKey = (pApiKey, encryptedKeyB64)
  done $ maybe (ApiPost pid apiKeys (Just newKey)) (const $ ApiPostCopy newKey) apiKeyForm.from


apiDeleteH :: Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATAuthCtx (ActionResult ApiKeyNotFound ApiMut)
apiDeleteH pid = apiKeySetActive pid RevokeApiKey


apiActivateH :: Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATAuthCtx (ActionResult ApiKeyNotFound ApiMut)
apiActivateH pid = apiKeySetActive pid ActivateApiKey


apiRestrictH :: Projects.ProjectId -> ProjectApiKeys.ProjectApiKeyId -> ATAuthCtx (ActionResult ApiKeyNotFound ApiMut)
apiRestrictH pid = apiKeySetActive pid RestrictToIngest


data ApiKeyMutation = ActivateApiKey | RevokeApiKey | RestrictToIngest


data ApiKeyNotFound = ApiKeyNotFound
  deriving stock (Eq, Generic, Show)
  deriving (Refusal) via Says "API key not found" ApiKeyNotFound


apiKeySetActive :: Projects.ProjectId -> ApiKeyMutation -> ProjectApiKeys.ProjectApiKeyId -> ATAuthCtx (ActionResult ApiKeyNotFound ApiMut)
apiKeySetActive pid mutation keyid = act do
  sess <- fst <$> ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  currentKeys <- ProjectApiKeys.projectApiKeysByProjectId pid
  let ownedKey = find ((== keyid) . (.id)) currentKeys
      (apply, event, cached) = case mutation of
        ActivateApiKey -> (ProjectApiKeys.activateApiKey, Projects.AEApiKeyActivated, \key -> Just (pid, key.keyScope))
        RevokeApiKey -> (ProjectApiKeys.revokeApiKey, Projects.AEApiKeyRevoked, const Nothing)
        RestrictToIngest -> (ProjectApiKeys.restrictToIngest, Projects.AEApiKeyRestricted, const $ Just (pid, ScopeIngest))
  res <- maybe (pure 0) (const $ apply keyid) ownedKey
  if res > 0
    then do
      appCtx <- ask @AuthContext
      whenJust ownedKey \key -> liftIO $ Cache.insert appCtx.projectKeyCache key.keyPrefix (cached key)
      Projects.logAuditS pid event sess Nothing
      Right . ApiKeyToggled mutation pid <$> apiKeysForProject pid
    else pure $ Left ApiKeyNotFound


data ApiMut
  = ApiPost Projects.ProjectId (V.Vector ProjectApiKeys.ProjectApiKey) (Maybe (ProjectApiKeys.ProjectApiKey, Text))
  | ApiPostCopy (ProjectApiKeys.ProjectApiKey, Text)
  | ApiKeyToggled ApiKeyMutation Projects.ProjectId (V.Vector ProjectApiKeys.ProjectApiKey)


instance ToHtml ApiMut where
  toHtml (ApiPost pid apiKeys m) = toHtml $ apiMainContent pid True apiKeys m
  toHtml (ApiPostCopy k) = toHtml $ copyNewApiKey True k
  toHtml (ApiKeyToggled _ pid apiKeys) = toHtml $ apiMainContent pid True apiKeys Nothing
  toHtmlRaw = toHtml


instance Outcome ApiMut where
  outcomeBody = toHtml
  outcomeToast =
    Just . \case
      ApiPost{}; ApiPostCopy _ -> "Created API Key successfully"
      ApiKeyToggled ActivateApiKey _ _ -> "Activated API Key Successfully"
      ApiKeyToggled RevokeApiKey _ _ -> "Revoked API Key Successfully"
      ApiKeyToggled RestrictToIngest _ _ -> "Restricted the API key to ingest"


-- | apiGetH renders the api keys list page which includes a modal for creating the apikeys.
apiGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders ApiGet)
apiGetH pid = do
  (session, _, bw) <- mkPageCtx pid
  apiKeys <- apiKeysForProject pid
  -- The public demo guest edits the sandbox but never sees its credentials.
  permission <- if Projects.isDemoGuest session.user then pure Nothing else ProjectMembers.getSessionPermission pid session.user.id
  addRespHeaders $ ApiGet $ PageCtx bw{pageTitle = "API Keys", isSettingsPage = True} (ApiKeySettings pid apiKeys permission)


apiKeysForProject :: Projects.ProjectId -> ATAuthCtx (V.Vector ProjectApiKeys.ProjectApiKey)
apiKeysForProject = fmap V.fromList . ProjectApiKeys.projectApiKeysByProjectId


data ApiKeySettings = ApiKeySettings
  { projectId :: Projects.ProjectId
  , keys :: V.Vector ProjectApiKeys.ProjectApiKey
  , permission :: Maybe ProjectMembers.Permissions
  }


newtype ApiGet = ApiGet (PageCtx ApiKeySettings)


instance ToHtml ApiGet where
  toHtml (ApiGet (PageCtx bwconf settings)) = toHtml $ PageCtx bwconf $ apiKeysPage settings
  toHtmlRaw = toHtml


apiKeysPage :: ApiKeySettings -> Html ()
apiKeysPage settings = do
  settingsSection_ do
    headerRow_ [] do
      settingsH2_ "API Keys"
      when canEdit do
        dialogTrigger_ "apikey-modal" [class_ "btn btn-sm btn-primary gap-1.5"] $ faSprite_ "plus" "regular" "w-3 h-3" >> "New Key"
        nativeDialog_ "apikey-modal" "Generate an API key" "w-full max-w-md p-6" do
          p_ [class_ "mt-1 text-sm text-textWeak text-pretty"] "Keys authenticate the telemetry your services send to this project."
          form_ [hxPost_ $ urls.apiPost pid, class_ "flex flex-col gap-6 pt-4", hxTarget_ settingsContentTarget] do
            formField_ FieldMd def{placeholder = "Production collector", hint = Just "Name it after the service or environment that uses it.", inputId = Just "api-key-title", extraAttrs = [maxlength_ "100", autocomplete_ "off"]} "Key title" "title" True Nothing
            fieldset_ [class_ "flex flex-col gap-2"] do
              legend_ [class_ "mb-1 text-sm font-medium text-textStrong"] "Access"
              forM_ [minBound .. maxBound] \scope -> label_ [class_ "flex cursor-pointer items-start gap-3 rounded-lg border border-strokeWeak p-3 has-[:checked]:border-strokeBrand-strong"] do
                input_ $ [type_ "radio", name_ "scope", value_ (display scope), class_ "radio radio-sm mt-0.5"] <> [checked_ | scope == ScopeIngest]
                span_ [class_ "flex flex-col"] do
                  span_ [class_ "text-sm text-textStrong"] $ toHtml $ fst $ scopeText scope
                  span_ [class_ "text-xs text-textWeak text-pretty"] $ toHtml $ snd $ scopeText scope
            div_ [class_ "mt-3 flex justify-end gap-2"] do
              button_ [type_ "button", class_ "btn", onclick_ "this.closest('dialog').close()"] "Cancel"
              button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Create key"
    unless canEdit $ p_ [class_ "text-sm text-textWeak mb-4"] "A project editor can create, reveal, and manage API keys."
    apiMainContent pid canEdit settings.keys Nothing
  where
    pid = settings.projectId
    canEdit = maybe False (>= ProjectMembers.PEdit) settings.permission


-- | A scope's name and what a key with it may do, as the key form and list show them.
scopeText :: ApiKeyScope -> (Text, Text)
scopeText = \case
  ScopeIngest -> ("Ingest only", "Sends telemetry and session replays. Use it in services and browser SDKs.")
  ScopeRead -> ("Read only", "Queries telemetry through the API, CLI, or MCP. Cannot change anything.")
  ScopeFull -> ("Full access", "Reads and changes monitors, dashboards, and settings. Keep it out of apps.")


apiMainContent :: Projects.ProjectId -> Bool -> V.Vector ProjectApiKeys.ProjectApiKey -> Maybe (ProjectApiKeys.ProjectApiKey, Text) -> Html ()
apiMainContent pid canEdit apiKeys newKeyM = section_ [] do
  whenJust newKeyM $ copyNewApiKey False
  let (activeKeys, revokedKeys) = V.partition (.active) apiKeys
  -- DaisyUI radio tabs: each input and the panel it reveals are adjacent
  -- siblings, so which tab is open is DOM state that CSS reads directly.
  div_ [role_ "tablist", class_ "tabs tabs-border mb-6"] $ forM_
    ([("active_content", "Active keys", activeKeys, True), ("revoked_content", "Archived keys", revokedKeys, False)] :: [(Text, Text, V.Vector ProjectApiKeys.ProjectApiKey, Bool)])
    \(elemId, lbl, keys, isActive) -> do
      input_ $ [type_ "radio", name_ "api-key-tabs", role_ "tab", class_ "tab", term "aria-label" $ lbl <> " (" <> show (V.length keys) <> ")"] <> [checked_ | isActive]
      div_ [class_ "tab-content pt-4"] $ toHtml $ makeApiKeysTable pid canEdit keys elemId


makeApiKeysTable :: Projects.ProjectId -> Bool -> V.Vector ProjectApiKeys.ProjectApiKey -> Text -> Table.Table ProjectApiKeys.ProjectApiKey
makeApiKeysTable pid canEdit apiKeys elemId =
  Table.Table
    { config = def{Table.elemID = elemId, Table.renderAsTable = True}
    , columns = apiKeyColumns
    , rows = apiKeys
    , features = def{Table.rowAttrs = Just $ const [class_ "group/row hover:bg-fillWeaker"], Table.zeroState = Just Table.ZeroState{icon = "key", title = "No API keys", description = "Create an API key to start integrating with your project.", action = Table.ESNone}}
    }
  where
    apiKeyColumns :: [Table.Column ProjectApiKeys.ProjectApiKey]
    apiKeyColumns =
      [ Table.col "Title" \apiKey ->
          span_ [class_ "text-textStrong font-semibold text-sm truncate min-w-0 block max-w-48"] $ toHtml apiKey.title
      , Table.col "Access" \apiKey -> span_ [class_ "text-sm text-textWeak whitespace-nowrap"] $ toHtml $ fst $ scopeText apiKey.keyScope
      , -- A full key that never called the API only ingests: offer to narrow it, saying since when.
        Table.col "Last used" \apiKey -> div_ [class_ "flex flex-col gap-1 text-xs text-textWeak whitespace-nowrap"] do
          forM_ ([("Ingest ", apiKey.lastIngestAt), ("API ", apiKey.lastApiAt)] :: [(Text, Maybe UTCTime)]) \(use, at) -> span_ $ toHtml use >> maybe "never" (localTimeFmt_ "MMM d") at
          when (canEdit && apiKey.active && apiKey.keyScope == ScopeFull && isNothing apiKey.lastApiAt)
            $ button_
              [ type_ "button"
              , class_ "btn btn-xs btn-ghost w-fit px-1 text-textBrand"
              , hxPost_ $ urls.apiRestrict pid apiKey.id
              , hxConfirm_ $ "Restrict " <> apiKey.title <> " to ingest? It will no longer read telemetry or change settings."
              , hxTarget_ settingsContentTarget
              , title_ $ "No API use recorded since " <> fmtDate "%b %-e, %Y" apiKey.usageSince
              ]
              "Restrict to ingest"
      , -- Titles repeat (two "js-sdk2"); the creation date is what tells such keys apart.
        Table.col "Created" \apiKey -> span_ [class_ "text-sm text-textWeak tabular-nums whitespace-nowrap"] $ localTimeFmt_ "MMM d, yyyy" apiKey.createdAt
      , Table.col "Key" \apiKey ->
          if canEdit
            then do
              -- Reveal is pure CSS: the sr-only checkbox flips both spans and both eye labels
              -- via `group-has-[:checked]` on the row container (no hyperscript, survives morph).
              -- Keyed by key id, not row index — the active and archived tables both index from 0.
              let revealId = "reveal-key-" <> apiKey.id.toText
              div_ [class_ "group whitespace-nowrap w-full flex items-center gap-2 text-sm text-textWeak"] do
                uiToggle_ [id_ revealId, class_ "hidden"]
                span_ [class_ "min-w-0 font-mono group-has-[:checked]:hidden"] do
                  span_ [class_ "text-textStrong"] $ toHtml $ T.take 8 apiKey.keyPrefix
                  span_ [class_ "text-textDisabled", Aria.hidden_ "true"] "••••••••"
                span_ [id_ ("key-value-" <> apiKey.id.toText), class_ "min-w-0 font-mono text-textStrong hidden group-has-[:checked]:inline"] $ toHtml apiKey.keyPrefix
                div_ [class_ "flex items-center gap-1.5 shrink-0 ml-auto"] do
                  -- Wrappers carry the toggle: .tap-target's display (custom layer) outranks `hidden`.
                  let eyeLabel verb =
                        label_ [Lucid.for_ revealId, role_ "button", tabindex_ "0", Aria.label_ $ verb <> " value for " <> apiKey.title, class_ "p-1 rounded hover:bg-fillWeaker cursor-pointer tooltip tooltip-left tap-target focus-visible:outline-2 focus-visible:outline-offset-2", data_ "tip" (verb <> " key"), keyboardActivateAttr_]
                          $ faSprite_ "eye" "regular" "h-3.5 w-3.5 text-iconNeutral"
                  span_ [class_ "group-has-[:checked]:hidden"] $ eyeLabel "Show"
                  span_ [class_ "hidden group-has-[:checked]:inline"] $ eyeLabel "Hide"
                  button_
                    [ class_ "p-1 rounded hover:bg-fillWeaker cursor-pointer tooltip tooltip-left tap-target"
                    , type_ "button"
                    , Aria.label_ $ "Copy " <> apiKey.title
                    , copySourceAttr_ ("document.getElementById('key-value-" <> apiKey.id.toText <> "')")
                    , data_ "tip" "Copy key"
                    ]
                    $ faSprite_ "clipboard-copy" "regular" "h-3.5 w-3.5 text-iconNeutral"
                  let (hxMethod, tip, icon, iconCls) =
                        if apiKey.active
                          then (hxDelete_, "Revoke key", "circle-xmark", "group-hover/act:text-iconError")
                          else (hxPatch_, "Activate key", "circle-check", "group-hover/act:text-iconSuccess")
                      confirmMsg = "Are you sure you want to " <> bool "activate " "revoke " apiKey.active <> apiKey.title <> " API key?"
                  button_
                    [ class_ $ "group/act p-1 rounded cursor-pointer tooltip tooltip-left tap-target " <> bool "hover:bg-fillSuccess-weak" "hover:bg-fillError-weak" apiKey.active
                    , type_ "button"
                    , Aria.label_ $ bool "Activate " "Revoke " apiKey.active <> apiKey.title
                    , hxMethod $ bool urls.apiPatch urls.apiDelete apiKey.active pid apiKey.id
                    , hxConfirm_ confirmMsg
                    , hxTarget_ settingsContentTarget
                    , data_ "tip" tip
                    ]
                    $ faSprite_ icon "regular"
                    $ "h-3.5 w-3.5 text-iconNeutral "
                    <> iconCls
            else span_ [class_ "font-mono text-sm text-textWeak"] $ toHtml $ T.take 8 apiKey.keyPrefix <> "••••••••"
      ]


copyNewApiKey :: Bool -> (ProjectApiKeys.ProjectApiKey, Text) -> Html ()
copyNewApiKey hasNext (_, newKey) =
  div_ [id_ "apiFeedbackSection", class_ "pb-8"] do
    callout_ SuccessBadge (Just "API Key was generated successfully") $ div_ [class_ "mt-2 space-y-2"] do
      copyField_ "newKey" newKey
      if hasNext
        then button_ [type_ "button", class_ "btn btn-sm btn-ghost text-textBrand", onclick_ "window.location.reload()"] "Next"
        else button_ [type_ "button", class_ "btn btn-sm btn-ghost", [__|on click remove #apiFeedbackSection|]] "Dismiss"


----------------------------------------------------------------------
-- Prometheus scrape targets
----------------------------------------------------------------------

data PrometheusForm = PrometheusForm
  { name :: Text
  , url :: Text
  , scrapeInterval :: Maybe Int
  , authHeader :: Maybe Text
  , extraLabels :: Maybe Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)


data PrometheusSettings = PrometheusSettings
  { projectId :: Projects.ProjectId
  , configs :: V.Vector PromCfg.PrometheusScrapeConfig
  , permission :: Maybe ProjectMembers.Permissions
  }


newtype PrometheusGet = PrometheusGet (PageCtx PrometheusSettings)


instance ToHtml PrometheusGet where
  toHtml (PrometheusGet (PageCtx bwconf settings)) = toHtml $ PageCtx bwconf $ prometheusPage settings
  toHtmlRaw = toHtml


data PrometheusMut = PrometheusMut PrometheusSettings | PrometheusRejected ScrapeRejection


data ScrapeRejection = ScrapeUrlRequired | ScrapeUrlNotPublic | ScrapeNameRequired | ScrapeTargetGone | ScrapeNameTaken Text | ScrapeSecretMoved | ScrapeLimitReached Int
  deriving stock (Eq, Show)


instance Refusal ScrapeRejection where
  refusalMessage = \case
    ScrapeUrlRequired -> "A /metrics URL is required"
    ScrapeUrlNotPublic -> "URL must be a public http:// or https:// endpoint"
    ScrapeNameRequired -> "A name is required — it groups the scraped metrics under service.name"
    ScrapeTargetGone -> "That Prometheus target no longer exists"
    ScrapeNameTaken name -> "A target named “" <> name <> "” already exists"
    ScrapeSecretMoved -> "Re-enter the authorization header to send it to a different host"
    ScrapeLimitReached n -> PromCfg.checkLimitMessage PromCfg.CKPrometheus n


instance ToHtml PrometheusMut where
  toHtml (PrometheusMut settings) = toHtml $ prometheusTargetsList settings
  toHtml (PrometheusRejected rejection) = div_ [hxSwapOob_ "innerHTML target:'dialog[open] .prom-save-result'"] $ div_ [role_ "alert", class_ "rounded-lg border border-strokeError-weak bg-fillError-weak p-3 text-sm text-textError break-words"] $ toHtml $ refusalMessage rejection
  toHtmlRaw = toHtml


prometheusGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders PrometheusGet)
prometheusGetH pid = do
  (session, _, bw) <- mkPageCtx pid
  cfgs <- PromCfg.configsByProjectId pid PromCfg.CKPrometheus
  permission <- ProjectMembers.getSessionPermission pid session.user.id
  addRespHeaders $ PrometheusGet $ PageCtx bw{pageTitle = "Prometheus", isSettingsPage = True} (PrometheusSettings pid cfgs permission)


-- Audit log

newtype AuditLogGet = AuditLogGet (PageCtx (Projects.ProjectId, Maybe Projects.ActivitySource, Maybe Text, [Projects.ActivityEntry]))


instance ToHtml AuditLogGet where
  toHtml (AuditLogGet (PageCtx bwconf (pid, sourceM, actorM, entries))) = toHtml $ PageCtx bwconf $ auditLogPage_ pid sourceM actorM entries
  toHtmlRaw = toHtml


-- | Who did what in this project: people's changes, issue lifecycle, and AI agent operations, newest first.
auditLogGetH :: Projects.ProjectId -> Maybe Projects.ActivitySource -> Maybe Text -> Maybe UTCTime -> ATAuthCtx (RespHeaders AuditLogGet)
auditLogGetH pid sourceM actorM beforeM = do
  (sess, _, bw) <- mkPageCtx pid
  entries <- viewerActivity pid sess.user.id sourceM actorM beforeM 100
  addRespHeaders $ AuditLogGet $ PageCtx bw{pageTitle = "Audit log", isSettingsPage = True} (pid, sourceM, actorM, entries)


auditLogCsvGetH :: Projects.ProjectId -> Maybe Projects.ActivitySource -> Maybe Text -> ATAuthCtx (Headers '[Header "Content-Disposition" Text] Text)
auditLogCsvGetH pid sourceM actorM = do
  (sess, _) <- Projects.sessionAndProject pid
  entries <- viewerActivity pid sess.user.id sourceM actorM Nothing 10000
  let row = T.intercalate "," . map (\t -> "\"" <> T.replace "\"" "\"\"" t <> "\"")
      rows = row ["time", "source", "actor_kind", "actor", "event", "target_kind", "target", "target_id"] : [row [formatUTC e.at, display e.source, display e.actorKind, fold e.actor, e.event, fold e.targetKind, fold e.targetTitle, fold e.targetId] | e <- entries]
  pure $ addHeader ("attachment; filename=\"audit-log-" <> pid.toText <> ".csv\"") $ unlines rows


viewerActivity :: Projects.ProjectId -> Projects.UserId -> Maybe Projects.ActivitySource -> Maybe Text -> Maybe UTCTime -> Int -> ATAuthCtx [Projects.ActivityEntry]
viewerActivity pid uid sourceM actorM beforeM limit = do
  role <- fromMaybe ProjectMembers.PView <$> ProjectMembers.getSessionPermission pid uid
  visible <- Investigations.visibleConversationIds pid role (Investigations.MemberViewer uid)
  Projects.projectActivity pid visible sourceM actorM beforeM limit


auditLogPage_ :: Projects.ProjectId -> Maybe Projects.ActivitySource -> Maybe Text -> [Projects.ActivityEntry] -> Html ()
auditLogPage_ pid sourceM actorM entries = settingsSection_ do
  div_ [class_ "flex flex-wrap items-end justify-between gap-3"] do
    div_ [class_ "flex flex-col gap-1"] do
      settingsH2_ "Audit log"
      p_ [class_ "text-sm text-textWeak text-pretty"] "Every change people, AI agents and Monoscope made in this project: settings, members, keys, dashboards, monitors, routines and issue status."
    a_ [href_ $ urls.auditLogCsvGet pid sourceM actorM, download_ "", class_ "btn btn-sm"] "Export CSV"
  form_ [method_ "get", action_ $ urls.auditLogGet pid Nothing Nothing Nothing, class_ "flex flex-wrap items-end gap-2"] do
    label_ [class_ "flex flex-col gap-1 text-xs text-textWeak"] do
      "Source"
      select_ [name_ "source", class_ "select select-sm"] do
        option_ ([value_ ""] <> [selected_ "" | isNothing sourceM]) "Everything"
        forM_ [minBound .. maxBound] \src -> option_ ([value_ $ display src] <> [selected_ "" | Just src == sourceM]) $ toHtml $ sourceLabel src
    label_ [class_ "flex flex-col gap-1 text-xs text-textWeak"] do
      "Actor"
      input_ [type_ "search", name_ "actor", value_ (fold actorM), placeholder_ "name@company.com", class_ "input input-sm w-56"]
    button_ [type_ "submit", class_ "btn btn-sm btn-primary"] "Filter"
  toHtml
    Table.Table
      { config = def{Table.elemID = "audit-log", Table.renderAsTable = True}
      , rows = V.fromList entries
      , features = def{Table.zeroState = Just Table.ZeroState{icon = "clock-rotate-left", title = "No activity yet", description = "Changes to settings, members, dashboards, monitors and routines appear here as they happen.", action = Table.ESNone}}
      , columns =
          [ Table.col "Time" \e -> span_ [class_ "whitespace-nowrap text-textWeak tabular-nums"] $ localTimeFmt_ "MMM dd, HH:mm:ss" e.at
          , Table.col "Actor" \e -> do
              div_ [class_ "flex items-center gap-1.5"] do
                faSprite_ (actorIcon e.actorKind) "regular" "w-3.5 h-3.5 shrink-0 text-iconNeutral"
                span_ [class_ "text-textStrong break-words"] $ toHtml $ fromMaybe (actorLabel e.actorKind) e.actor
              when (e.actorKind == Projects.AKAgent) $ span_ [class_ "text-xs text-textWeak"] "AI agent, on their behalf"
          , Table.col "Event" $ span_ [class_ "text-textStrong"] . toHtml . humanize . (.event)
          , Table.col "Target" \e -> span_ [class_ "text-textWeak"] $ toHtml $ T.intercalate ": " $ catMaybes [humanize <$> e.targetKind, e.targetTitle]
          ]
      }
  whenJust (guarded ((>= 100) . length) entries >>= viaNonEmpty last) \lastE ->
    a_ [href_ $ urls.auditLogGet pid sourceM actorM (Just lastE.at), class_ "self-start text-sm text-textBrand hover:underline"] "Show older activity"
  where
    humanize t = T.toUpper (T.take 1 h) <> T.drop 1 h where h = T.replace "_" " " t
    sourceLabel = \case
      Projects.ASAudit -> "People and settings"
      Projects.ASIssue -> "Issues"
      Projects.ASAgent -> "AI agents"
    actorIcon = \case
      Projects.AKUser -> "user"
      Projects.AKAgent -> "sparkles"
      Projects.AKSystem -> "gear"
      Projects.AKApi -> "key"
    actorLabel = \case
      Projects.AKUser -> "Unknown user"
      Projects.AKAgent -> "AI agent"
      Projects.AKSystem -> "Monoscope"
      Projects.AKApi -> "API"


requireSettingsWrite :: Projects.ProjectId -> ATAuthCtx Projects.Session
requireSettingsWrite = fmap fst . ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit


-- | A 'PrometheusForm' that passed validation: trimmed, SSRF-checked, interval floored.
data ScrapeTarget = ScrapeTarget
  { name :: Text
  , url :: Text
  , interval :: Int
  , authHeader :: Maybe Text
  , labels :: AE.Value
  }


-- | The URL guards shared by save-validation and the Test handler: non-empty + SSRF floor.
-- Returns the stripped URL so callers don't re-strip or re-check.
validateScrapeUrl :: Text -> Either ScrapeRejection Text
validateScrapeUrl raw
  | T.null url = Left ScrapeUrlRequired
  | not (safeScrapeUrl url) = Left ScrapeUrlNotPublic
  | otherwise = Right url
  where
    url = T.strip raw


prometheusPostH :: Projects.ProjectId -> PrometheusForm -> ATAuthCtx (RespHeaders PrometheusMut)
prometheusPostH pid form = promSave pid form "Added" \t ->
  PromCfg.checkLimitBreach pid PromCfg.CKPrometheus
    >>= maybe (Right <$> PromCfg.insertConfig pid PromCfg.CKPrometheus t.name t.url t.interval t.authHeader t.labels Nothing) (pure . Left . ScrapeLimitReached)


prometheusUpdateH :: Projects.ProjectId -> PromCfg.PrometheusScrapeConfigId -> PrometheusForm -> ATAuthCtx (RespHeaders PrometheusMut)
prometheusUpdateH pid cid form = promSave pid form "Updated" \t -> do
  stored <- PromCfg.getConfigByProject pid PromCfg.CKPrometheus cid
  if any (\s -> PromCfg.movesMaskedSecret s t.url (toList t.authHeader)) stored
    then pure $ Left ScrapeSecretMoved
    else Right <$> PromCfg.updateConfig pid cid t.name t.url t.interval (PromCfg.unmask (stored >>= (.authHeader)) =<< t.authHeader) t.labels


-- | Shared create/edit flow. The DB UNIQUE(project_id, name) constraint (migration 0103)
-- is the real guard: catching its violation here — rather than a pre-check scan that two
-- concurrent saves can both pass before either inserts — closes the race, saves a roundtrip,
-- and still turns the collision into a friendly message.
promSave :: Projects.ProjectId -> PrometheusForm -> Text -> (ScrapeTarget -> ATAuthCtx (Either ScrapeRejection Int64)) -> ATAuthCtx (RespHeaders PrometheusMut)
promSave pid form verb persist = do
  void $ requireSettingsWrite pid
  case validatePrometheusForm of
    Left err -> rejected err
    Right target ->
      try (persist target) >>= \case
        -- 0 rows means the edit targeted a row that no longer matches (concurrently deleted,
        -- or a cid that isn't this project's) — don't claim success for a write that did nothing.
        Right (Left e) -> rejected e
        Right (Right 0) -> rejected ScrapeTargetGone
        Right (Right _) -> do
          addSuccessToast (verb <> " Prometheus target") Nothing
          addTriggerEvent "closeModal" ""
          prometheusMut pid
        Left e
          | Hasql.isUniqueViolation e -> rejected (ScrapeNameTaken target.name)
          | otherwise -> throwIO e
  where
    rejected e = addReswap "none" >> addRespHeaders (PrometheusRejected e)
    -- Validate + normalise the form. Name is required because it becomes the
    -- @service.name@ the scraped metrics are grouped under — blank names would silently
    -- collide multiple targets into one series namespace.
    validatePrometheusForm :: Either ScrapeRejection ScrapeTarget
    validatePrometheusForm = do
      url <- validateScrapeUrl form.url
      when (T.null name) $ Left ScrapeNameRequired
      Right
        ScrapeTarget
          { name
          , url
          , interval = max 60 (fromMaybe 60 form.scrapeInterval) -- floor at the 60s dispatcher cadence
          , authHeader = mfilter (not . T.null) (T.strip <$> form.authHeader)
          , labels = parseLabelsText (fromMaybe "" form.extraLabels)
          }
      where
        name = T.strip form.name


-- | One-shot scrape used by the form's Test button: fetch + parse, no DB write, no ingest.
-- Reports sample count + latency, or a (truncated) error, so a user validates a target
-- before saving instead of saving blind and squinting at last_status a minute later.
prometheusTestH :: Projects.ProjectId -> PrometheusForm -> ATAuthCtx (RespHeaders (Done ScrapeProbe))
prometheusTestH pid form = do
  void $ requireSettingsWrite pid
  done =<< case validateScrapeUrl form.url of
    Left err -> pure $ ProbeRefused err
    Right url -> do
      mgr <- asks @AuthContext (.scrapeManager)
      -- An unedited saved token arrives as the mask; Test has no target id to look it up by.
      let opts = PromCfg.prometheusScrapeOpts mgr (mfilter (`notElem` ["", PromCfg.mask]) (T.strip <$> form.authHeader))
      t0 <- Time.currentTime
      res <- trySync (W.getWith opts (toString url))
      t1 <- Time.currentTime
      let ms = round (realToFrac (diffUTCTime t1 t0) * 1000 :: Double) :: Int
      pure $ case res of
        Left e -> ProbeFailed (T.take 300 (show e))
        Right resp ->
          -- Count only the samples ingestScrapedBody would store (shared isFiniteSample).
          let finite = filter Prom.isFiniteSample (Prom.parsePrometheus (decodeUtf8 (resp ^. Wreq.responseBody)))
           in ProbeScraped{samples = length finite, latencyMs = ms}


-- | A scrape test's result, shown in the form beside the endpoint it tested.
data ScrapeProbe = ProbeRefused ScrapeRejection | ProbeFailed Text | ProbeScraped {samples :: Int, latencyMs :: Int}
  deriving stock (Eq, Show)


instance Outcome ScrapeProbe where outcomeBody = prometheusTestResult . Just


prometheusDeleteH :: Projects.ProjectId -> PromCfg.PrometheusScrapeConfigId -> ATAuthCtx (RespHeaders PrometheusMut)
prometheusDeleteH pid cid = do
  void $ requireSettingsWrite pid
  void $ PromCfg.deleteConfig pid PromCfg.CKPrometheus cid
  addSuccessToast "Removed Prometheus target" Nothing
  prometheusMut pid


prometheusToggleH :: Projects.ProjectId -> PromCfg.PrometheusScrapeConfigId -> ATAuthCtx (RespHeaders PrometheusMut)
prometheusToggleH pid cid = do
  void $ requireSettingsWrite pid
  void $ PromCfg.toggleEnabled pid PromCfg.CKPrometheus cid
  prometheusMut pid


prometheusMut :: Projects.ProjectId -> ATAuthCtx (RespHeaders PrometheusMut)
prometheusMut pid = do
  (session, _) <- Projects.sessionAndProject pid
  permission <- ProjectMembers.getSessionPermission pid session.user.id
  cfgs <- PromCfg.configsByProjectId pid PromCfg.CKPrometheus
  addRespHeaders $ PrometheusMut (PrometheusSettings pid cfgs permission)


-- | Parse @k=v, k2=v2@ static-label text into a JSON object, trimming whitespace and
-- dropping pairs with an empty key or empty value (so @"env= "@ is dropped, not stored blank).
--
-- >>> parseLabelsText "env = prod "
-- Object (fromList [("env",String "prod")])
-- >>> parseLabelsText "env= , =orphan"
-- Object (fromList [])
parseLabelsText :: Text -> AE.Value
parseLabelsText t =
  AE.object
    [ (AEK.fromText k', AE.String v')
    | pair <- T.splitOn "," t
    , let (k, rest) = T.breakOn "=" pair
    , let k' = T.strip k
    , not (T.null k')
    , Just v' <- [T.strip <$> T.stripPrefix "=" rest] -- explicit "skip the =", drops valueless keys
    , not (T.null v')
    ]


prometheusPage :: PrometheusSettings -> Html ()
prometheusPage settings = settingsSection_ do
  headerRow_ [] do
    settingsH2_ "Prometheus targets"
    when canEdit $ promTargetModal_ settings.projectId Nothing
  unless canEdit $ p_ [class_ "text-sm text-textWeak"] "A project editor can configure Prometheus targets."
  prometheusTargetsList settings
  where
    canEdit = maybe False (>= ProjectMembers.PEdit) settings.permission


-- | The saved config determines the dialog identity and save endpoint.
promTargetModal_ :: Projects.ProjectId -> Maybe PromCfg.PrometheusScrapeConfig -> Html ()
promTargetModal_ pid mcfg = do
  dialogTrigger_ modalId [class_ (if isNothing mcfg then "btn btn-sm btn-primary gap-1.5" else "btn btn-xs btn-ghost")] do
    when (isNothing mcfg) $ faSprite_ "plus" "regular" "w-3 h-3"
    toHtml (if isNothing mcfg then "Add target" else "Edit" :: Text)
  nativeDialog_ modalId heading "w-full max-w-2xl p-4 sm:p-6 flex flex-col gap-5" do
    p_ [class_ "text-sm text-textWeak -mt-3"] $ toHtml desc
    form_
      [ hxPost_ action
      , class_ "flex flex-col gap-4"
      , hxTarget_ "#prometheus-targets"
      , hxSwap_ "outerMorph"
      ]
      do
        field_ "name" "Name" True def{placeholder = "api-gateway", value = maybe "" (.name) mcfg, extraAttrs = [autofocus_]}
        field_ "url" "Metrics URL" True def{inputType = "url", placeholder = "http://service:9090/metrics", value = maybe "" (.url) mcfg, hint = Just "Must be reachable from Monoscope and return the Prometheus text exposition format."}
        -- No sub-minute options: the dispatcher ticks once per minute, so a shorter
        -- interval can't be honoured. Always include the config's current value (even if
        -- off-list) so editing an unrelated field never silently rewrites the interval.
        let cur = maybe 60 (.scrapeIntervalSeconds) mcfg
            presets = [(60, "1 minute"), (300, "5 minutes"), (900, "15 minutes"), (3600, "1 hour")] :: [(Int, Text)]
            opts = if any ((== cur) . fst) presets then presets else sortWith fst ((cur, show cur <> "s") : presets)
        formSelectFieldWith_ FieldMd def{inputId = Just (modalId <> "-scrapeInterval")} "Scrape interval" "scrapeInterval" False $ options_ (Just $ show cur) [(show v, l) | (v, l) <- opts]
        -- Optional fields stay collapsed until needed; auto-expanded when editing a target
        -- that already has them set, so existing values are never hidden behind the toggle.
        let hasAdvanced = maybe False (\c -> isJust c.authHeader || not (T.null (labelsToText c.extraLabels))) mcfg
        disclosure_ [open_ "" | hasAdvanced] "text-sm text-textWeak" "Advanced"
          $ div_ [class_ "flex flex-col gap-3 mt-3"] do
            -- Never echo the saved token into the HTML (page source, proxy caches): a saved one shows
            -- as the mask, which saves back as "keep it"; a cleared field removes it.
            let hasToken = maybe False (isJust . (.authHeader)) mcfg
            field_ "authHeader" "Authorization header" False def{inputType = "password", placeholder = "Bearer <token>", value = bool "" PromCfg.mask hasToken, hint = Just $ bool "Sent as the Authorization header on every scrape." "A token is saved. Replace it, or clear the field to remove it." hasToken}
            field_ "extraLabels" "Static labels" False def{placeholder = "env=prod, team=core", value = maybe "" (labelsToText . (.extraLabels)) mcfg, hint = Just "Comma-separated key=value pairs, added to every series from this target."}
        div_ [class_ "prom-save-result"] ""
        div_ [class_ "flex flex-wrap items-center gap-3 border-t border-strokeWeak pt-4"] do
          button_
            [ type_ "button"
            , class_ "btn btn-ghost gap-1.5"
            , hxPost_ (urls.prometheusSettingsTest pid)
            , term "hx-include" "closest form"
            , hxTarget_ "next .prom-test-result"
            , hxSwap_ "outerHTML"
            ]
            $ do faSprite_ "circle-play" "regular" "w-3.5 h-3.5"; "Test connection"
          div_ [class_ "ml-auto flex items-center gap-2"] do
            button_ [type_ "button", class_ "btn btn-ghost", onclick_ "this.closest('dialog').close()"] "Cancel"
            button_ [type_ "submit", class_ "btn btn-primary"] (toHtml submitLabel)
        prometheusTestResult Nothing
  where
    modalId, heading, desc, action, submitLabel :: Text
    (modalId, heading, desc, action, submitLabel) = case mcfg of
      Nothing -> ("prometheus-modal", "Scrape a Prometheus endpoint", "We poll this endpoint on your schedule, parse the metrics exposition format, and ingest the samples as series you can chart and alert on.", urls.prometheusSettingsPost pid, "Add scrape target")
      Just cfg -> ("prom-edit-" <> cfg.id.toText, "Edit Prometheus target", "Update how Monoscope scrapes this endpoint. Changes take effect on the next scrape.", urls.prometheusSettingsEdit pid cfg.id, "Save changes")
    -- Inverse of 'parseLabelsText', to prefill the edit form.
    labelsToText :: AE.Value -> Text
    labelsToText (AE.Object o) = T.intercalate ", " [AEK.toText k <> "=" <> v | (k, AE.String v) <- AEKM.toList o]
    labelsToText _ = ""
    -- One modal per target plus the add modal share a page, so ids are scoped to the modal.
    field_ :: Text -> Text -> Bool -> FieldCfg -> Html ()
    field_ nm lbl req cfg = formField_ FieldSm cfg{inputId = Just (modalId <> "-" <> nm)} lbl nm req Nothing


-- | @Nothing@ is the not-yet-tested placeholder the form renders on first paint.
prometheusTestResult :: Maybe ScrapeProbe -> Html ()
prometheusTestResult res = div_ [class_ "prom-test-result text-sm"] $ whenJust res \case
  ProbeScraped{samples, latencyMs} -> statusBadge_ True $ toHtml ("Scraped " <> countNoun samples "sample" <> " · " <> fmtInt latencyMs <> "ms")
  ProbeRefused err -> failed $ refusalMessage err
  ProbeFailed err -> failed err
  where
    failed err = statusBadge_ False $ span_ [class_ "break-all"] (toHtml err)


-- | Success/error pill; the icon repeats the state so colour is never the only signal.
statusBadge_ :: Bool -> Html () -> Html ()
statusBadge_ ok = span_ [class_ $ "cbadge-sm inline-flex items-center gap-1 max-w-full " <> bool "badge-error" "badge-success" ok] . (faSprite_ (bool "circle-exclamation" "circle-check" ok) "solid" "w-3 h-3 shrink-0" <>)


prometheusTargetsList :: PrometheusSettings -> Html ()
prometheusTargetsList settings =
  div_ [id_ "prometheus-targets", class_ "mt-4"]
    $ resourceList_ "prometheus-targets" (Just "Filter targets…") (emptyState_ def{icon = Just "objects-column"} "Scrape your Prometheus endpoints" $ if canEdit then "Add a /metrics endpoint to collect metrics on a schedule. Targets are grouped under the name you give them." else "A project editor can add a /metrics endpoint to collect metrics on a schedule.")
    $ map targetRow (V.toList settings.configs)
  where
    canEdit = maybe False (>= ProjectMembers.PEdit) settings.permission
    pid = settings.projectId
    targetRow cfg =
      ResourceRow
        { -- From last_status ("ok: …" / "error: …"), apart from on/off, so an enabled-but-failing target never shows green.
          health = case T.toLower . T.strip <$> cfg.lastStatus of
            Just st | "ok" `T.isPrefixOf` st -> (SuccessBadge, "circle-check", "healthy")
            Just st | "error" `T.isPrefixOf` st -> (ErrorBadge, "circle-exclamation", "failing")
            _ -> (NeutralBadge, "clock", "pending")
        , title = do
            span_ [class_ "text-textStrong font-medium"] $ toHtml cfg.name
            unless cfg.enabled $ span_ [class_ "cbadge-sm badge-neutral"] "paused"
            when (isJust cfg.authHeader) $ faSprite_ "lock" "solid" "w-3 h-3 text-iconNeutral"
        , details =
            [ toHtml cfg.url
            , div_ [class_ "flex items-center gap-1.5 flex-wrap"] do
                toHtml ("every " <> show cfg.scrapeIntervalSeconds <> "s" :: Text)
                whenJust cfg.lastScrapedAt \t -> span_ [] $ "· scraped " >> localTimeFmt_ "MMM dd, HH:mm" t
                whenJust cfg.lastStatus \st -> span_ [class_ "truncate max-w-xs", title_ st] $ toHtml ("· " <> st)
            ]
        , actions = do
            -- The metrics explorer filtered to this target's series (metric_source is the config name).
            a_ [class_ "btn btn-xs btn-ghost", href_ $ (urls.traces pid).metricsOVGetH Nothing Nothing Nothing Nothing (Just cfg.name) Nothing Nothing Nothing Nothing Nothing Nothing] "View metrics"
            let swapList = [hxTarget_ "#prometheus-targets", hxSwap_ "outerHTML"]
            when canEdit do
              promTargetModal_ pid (Just cfg)
              button_ ([class_ "btn btn-xs btn-ghost", hxPatch_ $ urls.prometheusSettingsToggle pid cfg.id] <> swapList) $ toHtml (bool "Resume" "Pause" cfg.enabled :: Text)
              button_ ([class_ "btn btn-xs btn-ghost text-textError", hxDelete_ $ urls.prometheusSettingsDelete pid cfg.id, hxConfirm_ "Remove this Prometheus target?"] <> swapList) "Delete"
        }


----------------------------------------------------------------------
-- Integrations
----------------------------------------------------------------------

-- | Which channel a test notification targets. @TCAll@ is the "no filter"
-- sentinel the form posts; it fans out to every other constructor.
--
-- >>> map (display @TestChannel) [minBound .. maxBound]
-- ["all","email","slack","discord","whatsapp","pagerduty"]
-- >>> parseUrlPiece "sms" :: Either Text TestChannel
-- Left "Invalid value: sms"
data TestChannel = TCAll | TCEmail | TCSlack | TCDiscord | TCWhatsapp | TCPagerduty
  deriving (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.ToJSON, Display, FromHttpApiData, HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "TC" TestChannel


-- | Outcome recorded in @apis.notification_test_history.status@.
--
-- >>> map (display @TestStatus) [TSSent, TSSkipped]
-- ["sent","skipped"]
-- >>> parseUrlPiece "delivered" :: Either Text TestStatus
-- Left "Invalid value: delivered"
data TestStatus = TSSent | TSSkipped
  deriving (Eq, Generic, Read, Show)
  deriving (AE.ToJSON, Display, FromHttpApiData, HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "TS" TestStatus


data TestForm = TestForm
  { issueType :: Text
  , channel :: TestChannel
  , teamId :: Maybe ProjectMembers.TeamId
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


data TestHistory = TestHistory
  { id :: UUIDId "test_history"
  , projectId :: Projects.ProjectId
  , issueType :: Text
  , channel :: TestChannel
  , target :: Text
  , status :: TestStatus
  , error :: Maybe Text
  , createdAt :: UTCTime
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (HI.DecodeRow)


newtype NotificationTestHistoryGet = NotificationTestHistoryGet {tests :: [TestHistory]}
  deriving stock (Eq, Generic, Show)


instance ToHtml NotificationTestHistoryGet where
  toHtml (NotificationTestHistoryGet tests) = toHtml $ historyHtml_ tests
  toHtmlRaw = toHtml


-- | A test send that reached its channel, or the reason it was skipped (recorded in the history either way).
data TestOutcome = TestSent TestChannel | TestSkipped Text
  deriving stock (Eq, Show)


instance Outcome TestOutcome where
  outcomeToast = \case
    TestSent channel -> Just $ successToast $ bool ("Test " <> display channel <> " notification sent!") "Test notification sent to all channels!" (channel == TCAll)
    TestSkipped _ -> Nothing


notificationsTestPostH :: Projects.ProjectId -> TestForm -> ATAuthCtx (RespHeaders (Done TestOutcome))
notificationsTestPostH pid TestForm{..} = do
  -- Sends through operator accounts, so Editors only and never the demo guest.
  (_, project) <- ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  -- Rate limit: check if test was sent in last 60 seconds
  now <- Time.currentTime
  recentCount <- fromMaybe (0 :: Int) <$> Hasql.interpOne [HI.sql|SELECT COUNT(*)::BIGINT FROM apis.notification_test_history WHERE project_id = #{pid} AND created_at > #{now}::timestamptz - interval '60 seconds'|]
  when (recentCount > 0)
    $ throwError err400{errBody = "Rate limit: Please wait 60 seconds between test notifications"}

  let baseAlert = sampleAlertByIssueTypeText issueType project.title
  -- Build a real signed widget URL so the test exercises the same image path
  -- as production alerts (webhook transport lifts it into attachments.image_url).
  -- The chart may be empty for the sample hash; what matters is that signing,
  -- URL length, and the webhook flatten/lift logic are all on the critical path.
  appCtx <- ask @AuthContext
  alert <- case baseAlert of
    RuntimeErrorAlert{errorData} -> do
      let errHash = (errorData :: ErrorPatterns.ATError).hash
      chartUrlM <- errorTrendChartUrl appCtx pid errHash (addUTCTime (-3600) now) now
      pure baseAlert{chartUrl = chartUrlM}
    (EndpointAlert{}; ShapeAlert; RoutineReportAlert{}; MonitorsAlert{}; LogPatternAlert{}; LogPatternRateChangeAlert{}; MonitorsRecoveryAlert{}) -> pure baseAlert

  Log.logTrace "Sending test notification" (channel, pid, issueType)

  let projectUrl = urls.homeGet pid
      issuesUrl = hostPath appCtx.config.hostUrl $ (urls.issues pid).listGet Nothing Nothing Nothing Nothing Nothing Nothing Nothing [] []
      testTemplate
        | Just mk <- lookup issueType [("runtime_exception", ET.runtimeErrorsEmail), ("escalating_errors", ET.escalatingErrorsEmail), ("regressed_errors", ET.regressedErrorsEmail), ("error_spike", ET.errorSpikesEmail)] =
            mk project.title (hostPath appCtx.config.hostUrl projectUrl) issuesUrl [] Nothing Nothing Nothing
        | otherwise = ET.anomalyEndpointEmail "Test User" project.title issuesUrl [ET.EndpointAlertRow "GET /api/v1/test" (Just "api.example.com") (Just "api-service") (Just "production")]
      sendTestEmail email = let (subj, html) = testTemplate; subj' = "[Test] " <> subj in sendRenderedEmail email subj' (ET.renderEmail subj' html)

  -- The @everyone team is the single source of truth for project notification settings,
  -- so tests always resolve against a team — the provided one, or @everyone when omitted.
  let targetTeam = maybe (ProjectMembers.getEveryoneTeam pid) (\tid -> listToMaybe <$> getTeamsById pid (V.singleton tid)) teamId
      countingSend mChKey run =
        targetTeam >>= \case
          Nothing -> pure (0 :: Int, Just "no_team")
          Just t | Just chKey <- mChKey, not (ProjectMembers.isChannelEnabled chKey t) -> pure (0, Just "channel_disabled")
          Just t -> (,Nothing) <$> run t
      -- per-channel attempt counts; TCAll has no sender of its own, it fans out over the rest
      senderFor :: TestChannel -> Maybe (Maybe ProjectMembers.NotificationChannel, Team -> ATAuthCtx Int)
      senderFor = \case
        TCAll -> Nothing
        TCEmail ->
          Just
            ( Nothing
            , \t -> do
                emails <- Projects.projectEmailRecipients pid $ map CI.original (resolveTeamEmails t)
                forM_ emails sendTestEmail $> length emails
            )
        TCSlack -> Just (Just ProjectMembers.Slack, \t -> forM_ t.slack_channels (sendSlackAlert Nothing alert pid project.title . Just) $> V.length t.slack_channels)
        TCDiscord -> Just (Just ProjectMembers.Discord, \t -> forM_ t.discord_channels (sendDiscordAlert Nothing alert pid project.title . Just) $> V.length t.discord_channels)
        TCWhatsapp ->
          Just
            ( Just ProjectMembers.Phone
            , \t -> do
                phones <- Projects.projectPhoneRecipients pid (V.toList t.phone_numbers)
                if null phones then pure 0 else sendWhatsAppAlert alert pid project.title (V.fromList phones) $> length phones
            )
        TCPagerduty -> Just (Just ProjectMembers.Pagerduty, \t -> forM_ t.pagerduty_services (\k -> sendPagerdutyAlertToService k alert project.title projectUrl) $> V.length t.pagerduty_services)

  (attempts, skipReason) <- case senderFor channel of
    Nothing -> countingSend Nothing \t -> sum <$> traverse (\(_, run) -> run t) (mapMaybe senderFor [minBound .. maxBound])
    Just (chKey, run) -> countingSend chKey run

  let (status, err) = case (attempts, skipReason) of
        (_, Just r) -> (TSSkipped, Just r)
        (0, _) -> (TSSkipped, Just "no_targets")
        _ -> (TSSent, Nothing)
  void
    $ Hasql.interpExecute
      [HI.sql|INSERT INTO apis.notification_test_history (project_id, issue_type, channel, target, status, error) VALUES (#{pid}, #{issueType}, #{channel}, #{("" :: Text)}, #{status}, #{err})|]

  when (status == TSSent) $ Activation.recordActivationMilestone pid Activation.NotificationTestSent

  Log.logTrace "Test notification complete" (channel, pid, status, attempts)
  done =<< case status of
    TSSent -> pure $ TestSent channel
    TSSkipped -> let reason = fromMaybe "unknown" err in TestSkipped reason <$ addErrorToast ("Test skipped: " <> reason) Nothing


notificationsTestHistoryGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders NotificationTestHistoryGet)
notificationsTestHistoryGetH pid = do
  _ <- Projects.sessionAndProject pid
  -- Columns spelled out (not @SELECT *@) so an ADD COLUMN can't shift TestHistory's
  -- positional decode; the list matches its field order.
  tests <- Hasql.interp [HI.sql|SELECT id, project_id, issue_type, channel, target, status, error, created_at FROM apis.notification_test_history WHERE project_id = #{pid} ORDER BY created_at DESC LIMIT 20|]
  addRespHeaders $ NotificationTestHistoryGet tests


historyHtml_ :: [TestHistory] -> Html ()
historyHtml_ tests =
  toHtml
    Table.Table
      { config = def{Table.elemID = "notification-test-history", Table.renderAsTable = True, Table.zeroStateSize = ESCompact, Table.thClasses = "text-xs text-left text-textStrong font-semibold uppercase bg-fillWeaker border-b border-strokeWeak p-3 whitespace-nowrap"}
      , rows = V.fromList tests
      , features = def{Table.rowAttrs = Just $ const [class_ "hover-only:hover:bg-fillWeaker transition-colors"], Table.zeroState = Just Table.ZeroState{icon = "", title = "No test notifications sent yet", description = "Test your integrations to see results here", action = Table.ESNone}}
      , columns =
          [ Table.col "Status" (\t -> case t.status of TSSent -> statusBadge_ True "Sent"; TSSkipped -> statusBadge_ False "Failed") & Table.withAttrs [class_ "p-3"]
          , Table.col "Channel" (\t -> toHtml $ if t.channel == TCAll then "All channels" else display t.channel) & Table.withAttrs [class_ "p-3 capitalize font-medium"]
          , Table.col "Alert Type" (toHtml . T.replace "_" " " . (.issueType)) & Table.withAttrs [class_ "p-3 text-textWeak"]
          , Table.col "Time" (localTimeFmt_ "MMM dd, HH:mm" . (.createdAt)) & Table.withAttrs [class_ "p-3 text-right tabular-nums text-textWeak"]
          ]
      }


----------------------------------------------------------------------
-- LemonSqueezy
----------------------------------------------------------------------

data FirstSubItem = FirstSubItem
  { id :: Int
  , subscriptionId :: Int
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake FirstSubItem


data CustomData = CustomData
  { projectId :: Maybe Text
  , projectSig :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake CustomData


data MetaData = MetaData
  {customData :: Maybe CustomData, eventName :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake MetaData


-- | LemonSqueezy @meta.event_name@ values the webhook acts on. Parsed from 'MetaData''s raw
-- text so events we ignore (orders, license keys) still decode and get a 200.
--
-- >>> parseUrlPiece @LSEvent "subscription_payment_failed"
-- Right LSSubscriptionPaymentFailed
-- >>> isLeft (parseUrlPiece @LSEvent "order_created")
-- True
data LSEvent
  = LSSubscriptionCreated
  | LSSubscriptionCancelled
  | LSSubscriptionExpired
  | LSSubscriptionPaymentFailed
  | LSSubscriptionPaused
  | LSSubscriptionPaymentRefunded
  | LSSubscriptionResumed
  | LSSubscriptionUnpaused
  | LSSubscriptionPaymentSuccess
  | LSSubscriptionPaymentRecovered
  | LSSubscriptionPlanChanged
  | LSSubscriptionUpdated
  deriving stock (Read, Show)
  deriving (FromHttpApiData) via WrappedEnumSC 'Nothing "LS" LSEvent


-- | Subscription objects carry the item, plan and order (an expiry may null the item and order);
-- invoice objects carry only @subscription_id@.
data Attributes = Attributes
  { firstSubscriptionItem :: Maybe FirstSubItem
  , subscriptionId :: Maybe Int
  , productName :: Maybe Text
  , orderId :: Maybe Int
  , userEmail :: Text
  , status :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Attributes


data DataVals = DataVals
  { id :: Text
  , attributes :: Attributes
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake DataVals


data WebhookData = WebhookData
  { dataVal :: DataVals
  , meta :: MetaData
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier (DAE.Rename "dataVal" "data")] WebhookData


-- | LS signs a hex-encoded HMAC-SHA256 of the raw body in the X-Signature header.
--
-- >>> import "monoscope" Pages.Settings qualified as PS
-- >>> import "monoscope" Utils qualified as U
-- >>> let body = "{\"event\":\"x\"}" :: ByteString
-- >>> let secret = "s3cret" :: ByteString
-- >>> let sig = U.hmacSha256Hex "s3cret" body
-- >>> PS.verifyLemonSqueezySignature sig body secret
-- True
-- >>> PS.verifyLemonSqueezySignature sig body "wrong"
-- False
-- >>> PS.verifyLemonSqueezySignature sig "tampered" secret
-- False
-- >>> PS.verifyLemonSqueezySignature "not-hex!" body secret
-- False
-- >>> PS.verifyLemonSqueezySignature "" body secret
-- False
verifyLemonSqueezySignature :: Text -> ByteString -> ByteString -> Bool
verifyLemonSqueezySignature sigHeader payload secret =
  maybe False (BA.constEq (hmacSha256 secret payload)) $ rightToMaybe $ B16.decode $ encodeUtf8 sigHeader


-- | A checkout for @pid@. The buyer can edit its custom data, so the webhook binds the project only
-- under 'lsCheckoutSig', which no one without the webhook secret can produce for another project.
lsCheckoutUrl :: EnvConfig -> Text -> Projects.ProjectId -> Text
lsCheckoutUrl env base pid = base <> "&checkout[custom][project_id]=" <> pid.toText <> "&checkout[custom][project_sig]=" <> lsCheckoutSig env.lemonSqueezyWebhookSecret pid


lsCheckoutSig :: Text -> Projects.ProjectId -> Text
lsCheckoutSig secret pid = hmacSha256Hex secret ("checkout:" <> encodeUtf8 pid.toText)


-- | An HMAC under the empty key is anyone's to compute: an unset secret refuses every event.
requireWebhookSecret :: Text -> Text -> ATBaseCtx ()
requireWebhookSecret provider secret = when (T.null secret) do
  Log.logAttention "Billing webhook signing secret unset; refusing event" provider
  throwError err503


webhookPostH :: Maybe Text -> ByteString -> ATBaseCtx (Html ())
webhookPostH sigHeaderM rawBody = do
  envConfig <- asks @AuthContext (.config)
  requireWebhookSecret "lemon_squeezy" envConfig.lemonSqueezyWebhookSecret
  let secret = encodeUtf8 envConfig.lemonSqueezyWebhookSecret
      sigValid = maybe False (\h -> verifyLemonSqueezySignature h rawBody secret) sigHeaderM
  unless sigValid $ Log.logAttention "ls_webhook_sig_mismatch" (T.take 8 <$> sigHeaderM, BS.length rawBody)
  when (envConfig.lsWebhookSigEnforce && not sigValid)
    $ throwError err400{errBody = bool "invalid signature" "missing signature" (isNothing sigHeaderM)}
  dat <- case AE.eitherDecodeStrict rawBody :: Either String WebhookData of
    Right d -> pure d
    Left err -> do
      Log.logAttention "LS webhook invalid JSON" (err, decodeUtf8 @Text (BS.take 256 rawBody))
      throwError err400{errBody = "invalid json"}
  let attrs = dat.dataVal.attributes
      orderIdM = attrs.orderId
      subItemM = attrs.firstSubscriptionItem
      -- A subscription object's own id is the subscription id.
      subIdM = (.subscriptionId) <$> subItemM <|> attrs.subscriptionId <|> readMaybe (toString dat.dataVal.id)
      -- Found by order when the event names one, else by subscription.
      target =
        ((\o -> (Projects.projectByOrderId (show o), Projects.downgradeToFree o)) <$> orderIdM)
          <|> ((\s -> (Projects.projectBySubId (show s), Projects.downgradeToFreeBySubId (show s))) <$> subIdM)
      ids = (show orderIdM :: Text, show subIdM :: Text)
      targetProject = maybe (pure Nothing) fst target
      downgrade reason = do
        case target of
          Just (_, transition) -> do
            rows <- Jobs.queuePlanChange (transition reason)
            when (rows == 0) $ Log.logInfo "LS downgrade made no plan transition" (ids, reason)
            when (rows > 1) $ Log.logAttention "LS downgrade touched multiple rows" (ids, rows)
          Nothing -> Log.logAttention "LS downgrade: event names no order or subscription" (dat.meta.eventName, reason)
        pure "downgraded"
      -- Created and upgrade events need the subscription object's item, order and plan.
      withSubscription apply = case (subItemM, orderIdM, attrs.productName) of
        (Just subItem, Just orderId, Just plan) -> apply subItem orderId plan
        _ -> "" <$ Log.logInfo "LS event without its subscription's item, order or plan; nothing to apply" (dat.meta.eventName, ids)
  case parseUrlPiece dat.meta.eventName of
    Right LSSubscriptionCreated -> withSubscription \subItem orderId plan -> do
      currentTime <- utcToZonedTime utc <$> Time.currentTime
      subId <- Projects.LemonSubId <$> UUIDEff.genUUID
      -- Unsigned, the subscription is stored unbound: pricingUpdateH still attaches it for the buyer.
      let signedPid = do
            CustomData{projectId = Just p, projectSig = Just sig} <- dat.meta.customData
            pid <- Projects.projectIdFromText p
            pid <$ guard (constEqText sig $ lsCheckoutSig envConfig.lemonSqueezyWebhookSecret pid)
          projectId = maybe "" (.toText) signedPid
          sub =
            Projects.LemonSub
              { id = subId
              , createdAt = currentTime
              , updatedAt = currentTime
              , projectId = projectId
              , subscriptionId = subItem.subscriptionId
              , orderId
              , firstSubId = subItem.id
              , productName = plan
              , userEmail = dat.dataVal.attributes.userEmail
              }
      _ <- Projects.addSubscription sub
      -- Safety net: update project billing if frontend checkout callback failed
      when (isNothing signedPid) $ Log.logAttention "LS subscription_created without a valid checkout signature; stored unbound" (dat.meta.customData, subItem.id)
      whenJust signedPid \pid -> ifM ((== Projects.HeldElsewhere) <$> Projects.subItemHolder pid (show subItem.id)) (Log.logAttention "LS subscription_created: subscription already bills another project" (pid, subItem.id)) do
        void $ Projects.updateProjectBilling pid (Projects.PlanName plan) (Projects.SubId $ show subItem.subscriptionId) (Projects.SubItemId $ show subItem.id) (Projects.OrderId $ show orderId)
        whenJustM (Projects.projectById pid) \project ->
          Notify.runNotifyProduction $ notifyPlanChange envConfig project (ET.planUpgradedEmail plan)
      pure "subscription created"
    Right LSSubscriptionCancelled -> downgrade Projects.SubscriptionCancelled
    Right LSSubscriptionExpired -> downgrade Projects.SubscriptionExpired
    -- Dunning retry: notify only, don't downgrade. Mirrors Stripe's invoice.payment_failed policy.
    -- subscription_expired/_cancelled will downgrade if retries ultimately fail.
    Right LSSubscriptionPaymentFailed -> do
      whenJustM targetProject \project ->
        Notify.runNotifyProduction $ notifyPlanChange envConfig project ET.paymentFailedEmail
      Log.logAttention "LS subscription_payment_failed (no downgrade)" ids
      pure "payment failed notified"
    Right LSSubscriptionPaused -> downgrade Projects.SubscriptionPaused
    Right LSSubscriptionPaymentRefunded -> downgrade Projects.PaymentRefunded
    Right (LSSubscriptionResumed; LSSubscriptionUnpaused; LSSubscriptionPaymentSuccess; LSSubscriptionPaymentRecovered; LSSubscriptionPlanChanged) -> withSubscription \subItem orderId plan -> do
      rows <- Jobs.queuePlanChange $ Projects.upgradeToPaid orderId subItem.subscriptionId subItem.id (Projects.PlanName plan)
      when (rows == 0) $ Log.logInfo "LS upgrade made no plan transition" (show orderId :: Text, subItem.subscriptionId, plan)
      when (rows > 1) $ Log.logAttention "LS upgrade touched multiple rows" (show orderId :: Text, rows)
      pure "upgraded"
    -- Failed dunning ends here, at status unpaid; Lemon Squeezy sends no cancellation or expiry for it.
    Right LSSubscriptionUpdated | attrs.status == Just "unpaid" -> downgrade Projects.SubscriptionUnpaid
    Right LSSubscriptionUpdated -> do
      Log.logInfo "LS subscription_updated (no-op)" (ids, attrs.productName)
      pure "updated"
    Left _ -> do
      Log.logInfo "LS webhook unhandled event" dat.meta.eventName
      pure ""


data BillingData = BillingData
  { pid :: Projects.ProjectId
  , totalReqs :: Int64
  , totalBytes :: Int64
  , aiInputTokens :: Int64
  , aiOutputTokens :: Int64
  , aiCostMicrousd :: Int64
  , aiInputRate :: AIPrice
  , aiOutputRate :: AIPrice
  , lastReported :: Text
  , lemonUrl :: Text
  , critical :: Text
  , paymentPlan :: Text
  , enableFreetier :: Bool
  , basicAuthEnabled :: Bool
  , trialEligible :: Bool
  , provider :: Projects.BillingProvider
  , dailyUsage :: [Projects.DailyUsage]
  -- ^ (day, total_requests, metrics, eventBytes, metricBytes); events = total_requests - metrics
  , cycleStart :: Day
  , cycleEnd :: Maybe Day
  -- ^ End of the current cycle. Known only when Stripe told us — we don't
  -- project a renewal date we can't stand behind.
  , currentInvoice :: Maybe BJ.StripeInvoice
  -- ^ Stripe's own invoice for the cycle in flight, once it has cut one. Its
  -- total is what the customer will be charged, so it wins over our estimate.
  , pastCycles :: [BillingCycle]
  -- ^ Newest first.
  }


-- | One closed billing cycle. `invoice` is present for Stripe-billed cycles and
-- carries what Stripe actually charged, plus where the customer can read it.
data BillingCycle = BillingCycle
  { start :: Day
  , end :: Day
  -- ^ Exclusive.
  , requests :: Int64
  , bytes :: Int64
  , aiCostMicrousd :: Int64
  , invoice :: Maybe BJ.StripeInvoice
  }


newtype BillingGet = BillingGet (PageCtx BillingData)


instance ToHtml BillingGet where
  toHtml (BillingGet (PageCtx bwconf d)) = toHtml $ PageCtx bwconf $ billingPage d
  toHtmlRaw = toHtml


manageBillingGetH :: Projects.ProjectId -> ATAuthCtx (RespHeaders BillingGet)
manageBillingGetH pid = do
  (sess, project, bw) <- mkPageCtx pid
  billing <- Projects.userBilling sess.user.id
  let dat = fromMaybe project.createdAt project.billingDay
      envCfg = bw.config
  currentTime <- Time.currentTime
  stripeM <- stripeBillingPeriods envCfg project
  let cycleStart = maybe (calculateCycleStartDate dat currentTime) (.periodStart) stripeM
      cycleEnd = utctDay . (.periodEnd) <$> stripeM
      -- Closed invoices only: a draft covers the cycle in flight, and a void one
      -- was never charged. Both would read as a past cycle that isn't one.
      -- Stripe also issues a zero-length invoice at subscription start (the $0
      -- trial opener, period_start == period_end); it bills no window, and its
      -- exclusive-end label would render as a backwards date range.
      billed = [i | i <- foldMap (.invoices) stripeM, i.status `notElem` ["draft", "void"], i.periodEnd > i.periodStart, epochDay i.periodEnd <= utctDay cycleStart]
      thirtyDaysAgo = addUTCTime (negate $ 30 * 86400) currentTime
      -- Walk cycle anchors backwards: each previous boundary is calculated by
      -- evaluating the cycle that ended 1s before the current one started.
      prevCycleStart cs = calculateCycleStartDate dat (addUTCTime (-1) cs)
      pastCycleCount = 6 :: Int
      pastBoundaries = take (pastCycleCount + 1) $ iterate prevCycleStart cycleStart
      historyStart = foldl' min (fromMaybe cycleStart (viaNonEmpty last pastBoundaries)) $ map (posixSecondsToUTCTime . fromIntegral . (.periodStart)) billed
      breakdownStart = min cycleStart thirtyDaysAgo
      fetchStart = min breakdownStart historyStart
  (totalRequests, totalBytes) <- Projects.getTotalUsage pid cycleStart
  allDaily <- Projects.getDailyUsageBreakdown pid fetchStart
  let breakdownDay = utctDay breakdownStart
      dailyUsage = filter ((>= breakdownDay) . (.day)) allDaily
      usageIn s e = let rows = filter (\u -> u.day >= s && u.day < e) allDaily in (sum (map (.requests) rows), sum [u.eventBytes + u.metricBytes | u <- rows], sum (map (.aiCostMicrousd) rows), not (null rows))
      -- Stripe's invoice periods define the cycles when we have them: an estimate
      -- computed over a window Stripe never billed is a number the customer's
      -- invoice will never match. Otherwise pair each locally-derived cycle's
      -- start with the next-newer boundary (pastBoundaries is newest-first).
      windows = case stripeM of
        Just _ -> [(epochDay inv.periodStart, epochDay inv.periodEnd, Just inv) | inv <- billed]
        Nothing -> [(utctDay cStart, utctDay cEnd, Nothing) | (cEnd, cStart) <- zip pastBoundaries (drop 1 pastBoundaries)]
      pastCycles =
        [ BillingCycle{start, end, requests, bytes, aiCostMicrousd = pastAICost, invoice}
        | (start, end, invoice) <- windows
        , let (requests, bytes, pastAICost, hasRows) = usageIn start end
        , hasRows || isJust invoice
        ]
      currentInvoice = find (\i -> i.status /= "void" && epochDay i.periodEnd > utctDay cycleStart) $ foldMap (.invoices) stripeM
      cycleRows = filter ((>= utctDay cycleStart) . (.day)) allDaily
      aiInputTokens = sum $ map (.aiInputTokens) cycleRows
      aiOutputTokens = sum $ map (.aiOutputTokens) cycleRows
      aiCostMicrousd = sum $ map (.aiCostMicrousd) cycleRows
  let lastReported = fmtDate "%b %-d" project.usageLastReported
      bwconf = bw{pageTitle = "Billing", isSettingsPage = True}
      lemonUrl = lsCheckoutUrl envCfg envCfg.lemonSqueezyUrl pid
      critical = lsCheckoutUrl envCfg envCfg.lemonSqueezyCriticalUrl pid
      provider = Projects.projectProvider project
  addRespHeaders $ BillingGet $ PageCtx bwconf BillingData{pid, totalReqs = totalRequests, totalBytes, aiInputTokens, aiOutputTokens, aiCostMicrousd, aiInputRate = envCfg.aiInputMicrousdPerMillionTokens, aiOutputRate = envCfg.aiOutputMicrousdPerMillionTokens, lastReported, lemonUrl, critical, paymentPlan = project.paymentPlan, enableFreetier = envCfg.enableFreetier, basicAuthEnabled = envCfg.basicAuthEnabled, trialEligible = not billing.hasSubscribedBefore, provider, dailyUsage, cycleStart = utctDay cycleStart, cycleEnd, currentInvoice, pastCycles}
  where
    epochDay :: Int -> Day
    epochDay = utctDay . posixSecondsToUTCTime . fromIntegral


-- | Stripe's own view of a project's billing: the window it is currently billing
-- and the invoices it has issued. Present only for a paid, Stripe-billed project
-- whose subscription Stripe actually answered for — the billing page falls back
-- to locally-derived cycles for everything else, so an outage degrades the page
-- rather than failing it.
data StripePeriods = StripePeriods
  { periodStart :: UTCTime
  , periodEnd :: UTCTime
  , invoices :: [BJ.StripeInvoice]
  }


stripeBillingPeriods :: (IOE :> es, Log.Log :> es, W.HTTP :> es) => EnvConfig -> Projects.Project -> Eff es (Maybe StripePeriods)
stripeBillingPeriods envCfg project
  | Projects.isFreeTier project.paymentPlan || project.id == Projects.demoProjectId = pure Nothing
  | Projects.projectProvider project /= Projects.StripeProvider = pure Nothing
  | otherwise = case mfilter (not . T.null) project.subId of
      Nothing -> pure Nothing
      Just subId -> do
        subM <- BJ.getStripeSubDetails envCfg.stripeSecretKey subId
        case (,) <$> (subM >>= (.currentPeriodStart)) <*> (subM >>= (.currentPeriodEnd)) of
          Nothing -> do
            -- The cycle the customer is shown silently stops matching Stripe's, so
            -- this can't be a quiet miss.
            Log.logAttention "Billing page: Stripe period unavailable, falling back to local cycle" (project.id.toText, subId)
            pure Nothing
          Just (start, end) -> do
            invoices <-
              BJ.getStripeInvoices envCfg.stripeSecretKey BJ.RecentInvoices subId
                >>= either
                  (\err -> Log.logAttention "Billing page: Stripe invoice lookup failed" (project.id.toText, err) $> [])
                  pure
            pure $ Just StripePeriods{periodStart = posixSecondsToUTCTime (fromIntegral start), periodEnd = posixSecondsToUTCTime (fromIntegral end), invoices}


billingPage :: BillingData -> Html ()
billingPage d = div_ [] do
  let reqs = d.totalReqs
      isFree = Projects.isFreeTier d.paymentPlan
      basePriceNum =
        if
          | isFree -> 0
          | Projects.isByosPlan d.paymentPlan -> 199
          | otherwise -> 29 :: Int64
      overageNum = overageReqs reqs
      overageCost = fromIntegral overageNum / 1_000_000 :: Double
      aiCost = fromIntegral d.aiCostMicrousd / 1_000_000 :: Double
      -- Once Stripe has cut the invoice for this cycle, its total is the charge —
      -- quote it instead of re-deriving a number that can only disagree.
      estCost = case (isFree, d.currentInvoice) of
        (True, _) -> "$0"
        (_, Just inv) -> usdCents inv.total
        _ -> usd (fromIntegral basePriceNum + overageCost + aiCost)
      cycleStartText = fmtDate "%b %-d" d.cycleStart
  settingsSection_ do
    settingsH2_ "Billing"

    -- Current plan row
    headerRow_ [] do
      div_ [class_ "flex items-center gap-3"] do
        span_ [class_ "text-sm font-medium text-textStrong"] $ toHtml d.paymentPlan
        tonePill_ NeutralBadge "Active"
      div_ [class_ "flex items-baseline gap-0.5"] do
        span_ [class_ "text-2xl text-textStrong font-bold tabular-nums"] $ toHtml $ "$" <> fmtInt basePriceNum
        span_ [class_ "text-textWeak text-sm"] "/mo"

    -- Usage section
    div_ [class_ "border-t border-strokeWeak pt-6 space-y-4"] do
      sectionLabel_ $ maybe ("Billing cycle (since " <> cycleStartText <> ")") (\e -> "Billing cycle (" <> cycleStartText <> " – " <> fmtDate "%b %-d" (addDays (-1) e) <> ")") d.cycleEnd
      -- Estimated cost as the primary stat; requests as supporting context
      div_ [] do
        div_ [class_ "text-2xl font-bold text-textStrong tabular-nums"] $ toHtml estCost
        div_ [class_ "text-sm text-textWeak mt-0.5"] $ maybe "Estimated this cycle" (const "Stripe's current invoice total") d.currentInvoice
        let bytesSuffix = bool "" (" · " <> formatBytes d.totalBytes) (d.totalBytes > 0)
            usageLine =
              countNoun reqs "request"
                <> bytesSuffix
                <> bool "" (" · " <> fmtInt (d.aiInputTokens + d.aiOutputTokens) <> " estimated AI tokens") (d.aiInputTokens + d.aiOutputTokens > 0)
        div_ [class_ "text-xs text-textWeak mt-1 tabular-nums"] $ toHtml usageLine
        when (d.aiInputTokens + d.aiOutputTokens > 0) $ div_ [class_ "mt-3 grid grid-cols-2 gap-x-6 gap-y-1 max-w-md text-xs"] do
          span_ [class_ "text-textWeak"] "AI input / output"
          span_ [class_ "text-right text-textStrong tabular-nums"] $ toHtml $ fmtInt d.aiInputTokens <> " / " <> fmtInt d.aiOutputTokens
          span_ [class_ "text-textWeak"] "AI usage charge"
          span_ [class_ "text-right text-textStrong tabular-nums"] $ toHtml $ bool (usd aiCost) "$0.00 on Free" isFree
      unless (T.null d.lastReported)
        $ div_ [class_ "text-xs text-textWeak"]
        $ toHtml ("Last reported " <> d.lastReported)

    -- Actions (kept above the breakdown so they remain near the headline numbers)
    div_ [class_ "border-t border-strokeWeak pt-6 flex items-center gap-3"] do
      dialogTrigger_ "pricing-modal" [class_ "btn btn-sm btn-primary cursor-pointer"] "Change plan"
      when (d.provider /= Projects.NoBillingProvider)
        $ a_ [class_ "btn btn-sm btn-ghost text-textBrand", term "hx-preload" "false", hxGet_ $ urls.projects.manageSubscriptionGet d.pid] "Manage subscription"

    -- Daily breakdown
    dailyUsageBreakdown_ isFree d.cycleStart d.aiInputRate d.aiOutputRate d.dailyUsage

    -- Past cycles
    pastCyclesSection_ isFree basePriceNum d.pastCycles

  nativeDialog_ "pricing-modal" "Compare Plans" "w-full max-w-6xl p-4 sm:p-8 lg:px-16 lg:py-12" do
    p_ [class_ "mt-1 mb-4 text-sm text-textWeak"] "Drag the slider to estimate costs at different usage levels."
    -- Free upgrades use Stripe; billing recovery keeps the existing provider.
    paymentPlanPicker d.pid d.lemonUrl d.critical d.paymentPlan d.enableFreetier d.basicAuthEnabled d.trialEligible False (bool d.provider Projects.NoBillingProvider isFree)


usd :: Double -> Text
usd n = "$" <> formatFixedCommas (Just 2) n


-- | Stripe reports money in the currency's minor unit.
usdCents :: Int -> Text
usdCents = usd . (/ 100) . fromIntegral


-- | Requests past the 20M included in the paid plan (billed at $1 per 1M).
overageReqs :: Int64 -> Int64
overageReqs n = max 0 (n - 20_000_000)


-- | Sticky table header cell: opaque background so scrolled rows can't show through.
-- | A billing table: 'Table.Table' with a sticky header inside @scroll@ (the grid's y overflow).
usageTable :: Text -> Text -> [Table.Column a] -> [a] -> (a -> [Attribute]) -> Table.Table a
usageTable elemID scroll columns rows rowAttrs =
  Table.Table
    { config = def{Table.renderAsTable = True, Table.elemID, Table.noSurface = True, Table.gridClasses = "border border-strokeWeak rounded-md " <> scroll, Table.tableClasses = "w-full text-sm tabular-nums border-separate border-spacing-0", Table.thClasses = "font-medium px-3 py-2 sticky top-0 z-10 bg-fillWeak border-b border-strokeWeak text-textWeak text-xs uppercase tracking-wide", Table.containerClasses = "w-full"}
    , columns
    , rows = V.fromList rows
    , features = def{Table.rowAttrs = Just rowAttrs}
    }


usageCol :: Text -> Text -> (a -> Html ()) -> Table.Column a
usageCol cls name = Table.withAttrs [class_ $ "px-3 py-2 " <> cls] . Table.col name


-- | Per-day usage table for the last 30 days. Cost shown is the marginal
-- contribution past the 20M-included tier ($1 per 1M), assuming chronological
-- accumulation across the cycle. Days entirely below the threshold show "—".
dailyUsageBreakdown_ :: Bool -> Day -> AIPrice -> AIPrice -> [Projects.DailyUsage] -> Html ()
dailyUsageBreakdown_ isFree cycleStartDay inputRate outputRate rows = div_ [class_ "border-t border-strokeWeak pt-6 space-y-3"] do
  -- Header total is scoped to current cycle so it matches the headline
  -- "Estimated this cycle" figure. Pre-cycle rows are still rendered (dimmed)
  -- below for context, but excluded from the totals.
  let cycleRows = filter ((>= cycleStartDay) . (.day)) rows
      totalReqs = sum (map (.requests) cycleRows)
      totalBytes = sum [u.eventBytes + u.metricBytes | u <- cycleRows]
      totalAITokens = sum [u.aiInputTokens + u.aiOutputTokens | u <- cycleRows]
      summaryRight = countNoun totalReqs "row" <> bool "" (" · " <> formatBytes totalBytes) (totalBytes > 0) <> bool "" (" · " <> fmtInt totalAITokens <> " AI tokens") (totalAITokens > 0)
  div_ [class_ "flex items-baseline justify-between"] do
    sectionLabel_ "Daily breakdown"
    span_ [class_ "text-xs text-textWeak tabular-nums"] $ toHtml @Text summaryRight
  if null rows
    then emptyState_ def{size = ESCompact} "No usage recorded yet this cycle." ""
    else do
      let activeDays = length rows
          cycleStartText = fmtDate "%b %-d" cycleStartDay
          maxDay = foldr (max . (.requests)) 1 rows
          hasMetrics = any ((> 0) . (.metrics)) rows
          -- Newest first, each row paired with the cumulative requests before/after it.
          -- The cumulative resets at cycleStartDay so pre-cycle context rows can't
          -- inflate the included-tier counter and skew "Est. cost".
          withRunning = reverse $ snd $ mapAccumL (\acc u -> let acc' = bool acc 0 (u.day < cycleStartDay) + u.requests in (acc', (u, acc' - u.requests, acc'))) (0 :: Int64) (sortWith (.day) rows)
      unless hasMetrics
        $ callout_ NeutralBadge (Just "No metric ingestion this cycle.") "Only logs and traces have been ingested."
      let countCell :: Bool -> (Int64, Int64) -> Html ()
          countCell strong (bytes, n0) = do
            div_ [class_ (bool "text-textWeak" "text-textStrong" strong)] $ toHtml @Text $ bool (fmtInt n0) "—" (n0 <= 0)
            when (bytes > 0) $ div_ [class_ "text-2xs text-textWeak/80 leading-tight"] $ toHtml @Text (formatBytes bytes)
          num = usageCol "text-right whitespace-nowrap"
      toHtml
        $ usageTable
          "daily-usage"
          "max-h-96 overflow-y-auto"
          [ usageCol "text-left" "Date" \(u, _, _) -> span_ [class_ $ bool "text-textStrong" "text-textWeak" (u.day < cycleStartDay)] $ toHtml $ fmtDate "%a %b %e" u.day
          , num "Events" \(u, _, _) -> countCell True (u.eventBytes, max 0 (u.requests - u.metrics))
          , num "Metrics" \(u, _, _) -> countCell False (u.metricBytes, u.metrics)
          , num "AI tokens" \(u, _, _) -> countCell False (0, u.aiInputTokens + u.aiOutputTokens)
          , usageCol "w-1/4" "" \(u, _, _) -> div_ [class_ "h-1.5 bg-fillWeak rounded-full overflow-hidden"] $ div_ [class_ "h-full bg-fillBrand-strong", style_ ("width: " <> show (max 1 $ min 100 $ (u.requests * 100) `div` maxDay) <> "%")] mempty
          , usageCol "text-right text-textWeak" "Est. cost" \(u, prev, cur) -> toHtml $ if isFree then "—" else usd (fromIntegral (overageReqs cur - overageReqs prev) / 1_000_000 + fromIntegral u.aiCostMicrousd / 1_000_000)
          ]
          withRunning
          (\(u, _, _) -> let preCycle = u.day < cycleStartDay in [class_ $ "align-top" <> bool "" " opacity-50" preCycle, title_ $ bool "" "Previous cycle — shown for context" preCycle])
      when (activeDays < 30) $ div_ [class_ "text-xs text-textWeak"] $ toHtml $ countNoun activeDays "day" <> " with activity since " <> cycleStartText <> "."
      div_ [class_ "text-xs text-textWeak"] do
        if isFree
          then "Free plan — usage shown for reference only."
          else -- Each dimension has its own included tier and its own rate, so
          -- state all three rather than letting the 20M read as covering
          -- everything. Mirrors the graduated Stripe prices exactly.
            toHtml
              $ "Cycle started "
              <> cycleStartText
              <> ". First 20M requests are included in the $29 plan price. Overage is $1 per 1M requests. "
              <> "Also included: 20M metric datapoints (then $1 per 10M) and 2,000 session replays (then $1 per 1,000)."
              <> aiRateCopy
  where
    aiRateCopy
      | aiPriceMicrousd inputRate == 0 && aiPriceMicrousd outputRate == 0 = " AI usage is tracked and currently included at no extra charge."
      | otherwise = " AI is billed at " <> rate inputRate <> " per 1M estimated input tokens and " <> rate outputRate <> " per 1M estimated output tokens."
    rate = usd . (/ 1_000_000) . fromIntegral . aiPriceMicrousd


-- | Past billing cycles, newest first. A Stripe-billed cycle shows what Stripe
-- actually charged, linked to the invoice. Without an invoice the cost is
-- estimated from the /current/ plan's pricing (we don't snapshot the plan at
-- cycle close), so it's an approximation when the plan has changed.
pastCyclesSection_ :: Bool -> Int64 -> [BillingCycle] -> Html ()
pastCyclesSection_ _ _ [] = mempty
pastCyclesSection_ isFree basePrice cycles = div_ [class_ "border-t border-strokeWeak pt-6 space-y-3"] do
  let invoiced = any (isJust . (.invoice)) cycles
  div_ [class_ "flex items-baseline justify-between"] do
    sectionLabel_ "Past cycles"
    span_ [class_ "text-xs text-textWeak"] $ toHtml $ countNoun (length cycles) "cycle"
  -- end is exclusive; subtract 1 day for the human-facing label.
  toHtml
    $ usageTable
      "past-cycles"
      "overflow-y-hidden"
      [ usageCol "text-left text-textStrong" "Cycle" \c -> toHtml @Text (fmtDate "%b %-d, %Y" c.start <> " – " <> fmtDate "%b %-d" (addDays (-1) c.end))
      , usageCol "text-right text-textStrong" "Requests" \c -> toHtml @Text (fmtInt c.requests)
      , usageCol "text-right text-textWeak" "Volume" \c -> toHtml @Text (bool "—" (formatBytes c.bytes) (c.bytes > 0))
      , usageCol "text-right text-textWeak" (bool "Est. cost" "Charged" invoiced) \c -> case c.invoice of
          -- The amount is the link: an invoice the customer can open is the
          -- only way to settle "why was I charged this".
          Just inv ->
            let amount = toHtml (usdCents inv.total)
             in maybe amount (\u -> a_ [class_ "link text-textBrand inline-flex items-center gap-1", href_ u, target_ "_blank", rel_ "noopener", title_ $ maybe "View this invoice on Stripe" ("Stripe invoice " <>) inv.number] $ amount <> faSprite_ "arrow-up-right-from-square" "regular" "w-3 h-3") inv.hostedUrl
          Nothing -> toHtml $ bool (usd (fromIntegral basePrice + fromIntegral (overageReqs c.requests) / 1_000_000 + fromIntegral c.aiCostMicrousd / 1_000_000)) "—" isFree
      ]
      cycles
      (const [])
  unless isFree
    $ div_ [class_ "text-xs text-textWeak"]
    $ bool
      "Estimated cost uses the current plan's pricing; actual invoiced amounts may differ if your plan changed."
      "Amounts and cycle dates come from Stripe. Requests and volume are what we recorded over each invoice's period."
      invoiced


----------------------------------------------------------------------
-- Stripe
----------------------------------------------------------------------

stripeOpts :: Text -> Wreq.Options
stripeOpts apiKey =
  Wreq.defaults
    & (Wreq.header "Authorization" .~ ["Bearer " <> encodeUtf8 apiKey])
    -- Managed Payments requires API version 2025-03-31.basil or later.
    & (Wreq.header "Stripe-Version" .~ ["2025-03-31.basil"])


-- | POST a session-creating request; Stripe answers with the hosted page's @url@.
stripeSessionUrl :: W.HTTP :> es => Text -> Text -> [(ByteString, ByteString)] -> Eff es (Maybe Text)
stripeSessionUrl apiKey endpoint params = do
  resp <- W.postWith (stripeOpts apiKey) ("https://api.stripe.com/v1/" <> toString endpoint) params
  pure $ AE.decode @AE.Value (resp ^. Wreq.responseBody) >>= jsonField "url"


-- | `trialEligible` grants a 30-day trial at checkout. Callers should pass True only
-- for first-time upgrades on GraduatedPricing (not plan switches / migrations / BYOS),
-- to avoid giving repeat trials to already-paying or returning customers.
--
-- `customerM` is the buyer's existing Stripe customer, when they have one. Omitting
-- it makes Stripe mint a fresh Customer per session, so one person upgrading a second
-- project became a second unrelated customer on the same card.
--
-- `debts` are open invoices of the project's lapsed subscription: each becomes a
-- one-time line on the first payment, and 'handleStripeCheckout' marks them paid.
createStripeCheckoutSession :: W.HTTP :> es => Bool -> Maybe Text -> [BJ.StripeInvoice] -> Text -> Text -> Projects.ProjectId -> Text -> Text -> Text -> Text -> Eff es (Maybe Text)
createStripeCheckoutSession trialEligible customerM debts apiKey hostUrl pid plan priceIdGraduated priceIdOverage priceIdBYOS = do
  let basePrice = case plan of
        "SystemsPricing" -> priceIdBYOS
        _ -> priceIdGraduated
      prices =
        [ ("line_items[0][price]", encodeUtf8 basePrice)
        , ("line_items[0][quantity]", "1")
        , ("line_items[1][price]", encodeUtf8 priceIdOverage)
        ]
      trialParams = [("subscription_data[trial_period_days]", "30") | grantsTrial trialEligible plan]
      -- Stripe Managed Payments (MoR): Stripe becomes merchant of record and handles
      -- tax/address collection itself, so the automatic_tax + tax_id params are disallowed.
      managedPaymentsParams = [("managed_payments[enabled]", "true")]
      debtParams =
        concat
          [ [ (item "[price_data][currency]", encodeUtf8 inv.currency)
            , (item "[price_data][unit_amount]", show inv.amountRemaining)
            , (item "[price_data][product_data][name]", encodeUtf8 $ "Outstanding balance" <> foldMap (", invoice " <>) inv.number)
            , (item "[price_data][product_data][tax_code]", "txcd_10103001")
            , (item "[quantity]", "1")
            ]
          | (i, inv) <- zip [2 :: Int ..] debts
          , let item k = "line_items[" <> show i <> "]" <> k
          ]
          <> [("metadata[settles_invoices]", encodeUtf8 $ T.intercalate "," $ map (.invoiceId) debts) | not (null debts)]
      params =
        prices
          <> debtParams
          <> trialParams
          <> managedPaymentsParams
          <> [("customer", encodeUtf8 c) | c <- maybeToList customerM]
          <> [ ("mode", "subscription")
             , ("allow_promotion_codes", "true")
             , ("client_reference_id", encodeUtf8 pid.toText)
             , ("metadata[project_id]", encodeUtf8 pid.toText)
             , ("metadata[plan]", encodeUtf8 plan)
             , ("success_url", encodeUtf8 $ billingUrl hostUrl pid <> "?stripe_success=1")
             , ("cancel_url", encodeUtf8 $ billingUrl hostUrl pid)
             ]
  stripeSessionUrl apiKey "checkout/sessions" params


createStripePortalSession :: W.HTTP :> es => Text -> Text -> Text -> Eff es (Maybe Text)
createStripePortalSession apiKey customerId returnUrl =
  stripeSessionUrl apiKey "billing_portal/sessions" [("customer", encodeUtf8 customerId), ("return_url", encodeUtf8 returnUrl)]


lemonSqueezyOpts :: Text -> Wreq.Options
lemonSqueezyOpts apiKey =
  Wreq.defaults
    & (Wreq.header "Authorization" .~ ["Bearer " <> encodeUtf8 apiKey])
    & (Wreq.header "Content-Type" .~ ["application/vnd.api+json"])


-- | Cancel a project's subscription with whichever provider owns it. Deleting a
-- project must do this: a subscription that outlives its project keeps billing the
-- customer for something they can no longer see, and the next signup starts a
-- second subscription on its own fresh trial. Best-effort — a provider outage must
-- not block the deletion the user asked for, so failures are logged, not thrown.
cancelProjectSubscription :: (Log.Log :> es, W.HTTP :> es) => EnvConfig -> Projects.Project -> Eff es ()
cancelProjectSubscription envConfig project = whenJust target \(opts, url) -> do
  res <- trySync $ W.deleteWith (opts & Wreq.checkResponse ?~ \_ _ -> pass) url
  case (^. Wreq.responseStatus . Wreq.statusCode) <$> res of
    -- A sub that already ended (e.g. cancelled by dunning) 404s: nothing left to stop.
    Right 404 -> Log.logInfo "Subscription already ended; nothing to cancel" (project.id.toText, project.subId)
    Right code | code < 300 -> pass
    failure -> Log.logAttention "Subscription cancellation failed; subscription may still be billing" (project.id.toText, project.subId, either (toText . displayException) (("HTTP " <>) . show @Text) failure)
  where
    target = do
      subId <- mfilter (not . T.null) project.subId
      case Projects.projectProvider project of
        Projects.StripeProvider -> Just (stripeOpts envConfig.stripeSecretKey, "https://api.stripe.com/v1/subscriptions/" <> toString subId)
        Projects.LemonSqueezyProvider -> Just (lemonSqueezyOpts envConfig.lemonSqueezyApiKey, "https://api.lemonsqueezy.com/v1/subscriptions/" <> toString subId)
        Projects.NoBillingProvider -> Nothing


-- Extract a field from a JSON value (safe, returns Nothing for non-objects)
jsonField :: AE.FromJSON a => AE.Key -> AE.Value -> Maybe a
jsonField k = parseMaybe (AE.withObject "" (AE..: k))


stripeWebhookPostH :: Maybe Text -> ByteString -> ATBaseCtx (Html ())
stripeWebhookPostH sigHeaderM rawBody = do
  envConfig <- asks @AuthContext (.config)
  requireWebhookSecret "stripe" envConfig.stripeWebhookSecret
  now <- Time.currentTime
  case sigHeaderM of
    Nothing -> do
      Log.logAttention "Stripe webhook missing signature header" ()
      throwError err400{errBody = "missing signature"}
    Just sigHeader
      | not (verifyStripeSignature now sigHeader (encodeUtf8 envConfig.stripeWebhookSecret)) -> do
          Log.logAttention "Stripe webhook invalid signature" ()
          throwError err400{errBody = "invalid signature"}
    Just _ -> case AE.eitherDecodeStrict rawBody of
      Left err -> do
        Log.logAttention "Stripe webhook invalid JSON" err
        throwError err400{errBody = "invalid json"}
      Right event -> do
        let eventType = jsonField "type" event :: Maybe Text
            sessionObj = jsonField "data" event >>= jsonField "object" :: Maybe AE.Value
            handlers =
              [ ("checkout.session.completed", handleStripeCheckout envConfig)
              , ("checkout.session.async_payment_succeeded", handleStripeCheckout envConfig)
              , ("customer.subscription.deleted", handleStripeDowngrade "subscription.deleted" Projects.SubscriptionCancelled)
              , ("customer.subscription.updated", handleStripeSubUpdated envConfig)
              , ("invoice.payment_failed", handleStripePaymentFailed envConfig)
              , ("invoice.paid", handleStripeInvoicePaid envConfig)
              ]
        case (,) <$> (eventType >>= flip lookup handlers) <*> sessionObj of
          Just (handle, obj) -> handle obj
          Nothing -> do
            Log.logInfo "Stripe webhook unhandled event" (eventType, isJust sessionObj)
            pure ""
  where
    -- @t=<epoch>,v1=<hex hmac>[,v1=…]@ over @"<t>.<body>"@, accepted within 5 minutes.
    verifyStripeSignature :: UTCTime -> Text -> ByteString -> Bool
    verifyStripeSignature now sigHeader secret = fromMaybe False do
      let parts = T.splitOn "," sigHeader
      ts <- listToMaybe $ mapMaybe (T.stripPrefix "t=") parts
      guard $ freshWebhookTimestamp now ts
      let expected = hmacSha256 secret (encodeUtf8 ts <> "." <> rawBody)
      pure $ any (BA.constEq expected) (rights $ B16.decode . encodeUtf8 <$> mapMaybe (T.stripPrefix "v1=") parts)


handleStripeCheckout :: EnvConfig -> AE.Value -> ATBaseCtx (Html ())
handleStripeCheckout envConfig obj = do
  let pidM = jsonField "client_reference_id" obj :: Maybe Text
      subIdM = jsonField "subscription" obj :: Maybe Text
      customerIdM = jsonField "customer" obj :: Maybe Text
      metadata = jsonField "metadata" obj :: Maybe AE.Value
      planFromMetadata = metadata >>= jsonField "plan" :: Maybe Text
      settledInvoices = maybe [] (T.splitOn ",") (metadata >>= jsonField "settles_invoices")
  case (pidM >>= Projects.projectIdFromText, subIdM, customerIdM) of
    _ | not (null settledInvoices) && jsonField @Text "payment_status" obj /= Just "paid" -> pure "awaiting payment"
    (Just pid, Just subId, Just customerId) -> do
      let plan = fromMaybe "GraduatedPricing" planFromMetadata
      projectM <- Projects.projectById pid
      -- Idempotency: skip if this subscription is already set on the project. Settling runs
      -- on both paths, so a retry after a crash past the sub_id write still settles; it runs
      -- after that write so the invoice.paid it triggers no longer matches the project.
      res <-
        if maybe False (\p -> p.subId == Just subId) projectM
          then pure "already processed"
          else do
            -- Cancel whatever subscription the project held before this checkout — a
            -- LemonSqueezy one (auto-migration) or an older Stripe one. The idempotency
            -- guard above means project.subId is never the sub we just created, and the
            -- row is about to be overwritten with the new sub, so anything left running
            -- here bills the customer twice with nothing left pointing at it.
            whenJust projectM $ cancelProjectSubscription envConfig
            subDetails <- BJ.getStripeSubDetails envConfig.stripeSecretKey subId
            when (isNothing subDetails) $ Log.logAttention "Stripe sub fetch failed after checkout" (pid.toText, subId)
            now <- Time.currentTime
            let subItemId = maybe "" (.subItemId) subDetails
                -- Unread, it counts as the trial this checkout may have granted until subscription.updated tells.
                unreadTrialEnd = addUTCTime (30 * nominalDay) now <$ guard (grantsTrial (null settledInvoices) plan)
                trialEnd = maybe unreadTrialEnd (fmap (posixSecondsToUTCTime . fromIntegral) . (.trialEnd)) subDetails
            void $ Projects.updateStripeProjectBilling pid (Projects.PlanName plan) (Projects.SubId subId) (Projects.SubItemId subItemId) (Projects.CustomerId customerId) trialEnd
            void $ ProjectMembers.activateAllMembers pid
            case subDetails of
              Just BJ.StripeSubDetails{trialEnd = Just epoch} -> BJ.scheduleTrialReminders pid epoch
              Just BJ.StripeSubDetails{status = "trialing"} -> Log.logAttention "Stripe sub trialing but trial_end missing; no reminders scheduled" (pid.toText, subId)
              _ -> pass
            whenJust projectM \project ->
              Notify.runNotifyProduction $ notifyPlanChange envConfig project (ET.planUpgradedEmail plan)
            pure "checkout processed"
      forM_ settledInvoices \invId -> do
        let url = "https://api.stripe.com/v1/invoices/" <> toString invId
            opts = stripeOpts envConfig.stripeSecretKey
        settled <- trySync do
          invoice <- W.getWith opts url
          let status = AE.decode @AE.Value (invoice ^. Wreq.responseBody) >>= jsonField @Text "status"
          unless (status == Just "paid") $ void $ W.postWith opts (url <> "/pay") ([("paid_out_of_band", "true")] :: [(ByteString, ByteString)])
        whenLeft_ settled \_ -> do
          Log.logAttention "Stripe checkout invoice settlement failed; requesting webhook retry" (pid.toText, invId)
          throwError err503{errBody = "Invoice settlement failed. Please retry."}
      pure res
    _ -> do
      Log.logAttention "Stripe checkout missing project/sub/customer" (pidM, subIdM, customerIdM)
      pure "missing fields"


-- | Commit a stored subscription's downgrade and its notice together.
handleStripeDowngrade :: Text -> Projects.DowngradeReason -> AE.Value -> ATBaseCtx (Html ())
handleStripeDowngrade event reason obj =
  case jsonField "id" obj :: Maybe Text of
    Just subId -> do
      rows <- Jobs.queuePlanChange $ Projects.downgradeToFreeBySubId subId reason
      when (rows == 0) $ Log.logInfo ("Stripe " <> event <> ": no plan transition") subId
      when (rows > 1) $ Log.logAttention ("Stripe " <> event <> " touched multiple rows") (subId, rows)
      pure $ toHtml $ T.replace "." " " event
    Nothing -> do
      Log.logAttention ("Stripe " <> event <> ": missing sub id") ()
      pure "missing sub id"


-- | Keeps the item id current and mirrors the sub's status onto the plan: dunning that ends at
-- @unpaid@ (or a pause) downgrades, and paying the invoice by any route returns the same sub to
-- @active@, which restores the plan its price maps to. Guarded on the current plan so repeat
-- updates don't re-notify.
handleStripeSubUpdated :: EnvConfig -> AE.Value -> ATBaseCtx (Html ())
handleStripeSubUpdated envConfig obj = do
  let item0 = (jsonField "items" obj >>= jsonField "data" :: Maybe [AE.Value]) >>= listToMaybe
      itemIdM = item0 >>= jsonField "id" :: Maybe Text
  case (jsonField "id" obj :: Maybe Text, itemIdM) of
    (Just subId, Just itemId) -> do
      void $ Projects.updateSubscriptionBySubId itemId (posixSecondsToUTCTime . fromIntegral <$> jsonField @Int "trial_end" obj) subId
      case jsonField "status" obj :: Maybe Text of
        Just "unpaid" -> void $ handleStripeDowngrade "subscription.unpaid" Projects.SubscriptionUnpaid obj
        Just "paused" -> void $ handleStripeDowngrade "subscription.paused" Projects.SubscriptionPaused obj
        Just status | status `elem` ["active", "trialing"] -> do
          let plan = Projects.PlanName $ bool "GraduatedPricing" "SystemsPricing" ((item0 >>= jsonField "price" >>= jsonField "id") == Just envConfig.stripePriceIdByos)
          void $ Jobs.queuePlanChange $ Projects.setPlanBySubId plan (Projects.SubItemId itemId) (Projects.SubId subId)
        _ -> pass
    ids -> Log.logAttention "Stripe subscription.updated missing sub_id or item_id" ids
  pure "subscription updated"


-- | A cancelled sub can't be revived, so paying its leftover invoice outside our checkout
-- (hosted link, email, portal) leaves the project on Free: point the payer at checkout.
-- An @unpaid@ sub's revival arrives as customer.subscription.updated instead.
handleStripeInvoicePaid :: EnvConfig -> AE.Value -> ATBaseCtx (Html ())
handleStripeInvoicePaid envConfig obj = do
  let subIdM = (jsonField "parent" obj >>= jsonField "subscription_details" >>= jsonField "subscription") <|> jsonField "subscription" obj :: Maybe Text
  whenJust subIdM \subId -> whenJustM (Projects.projectBySubId subId) \project ->
    when (Projects.isFreeTier project.paymentPlan) $ BJ.getStripeSubDetails envConfig.stripeSecretKey subId >>= \case
      Just BJ.StripeSubDetails{status = "canceled"} -> do
        Log.logInfo "Stripe invoice paid on a cancelled subscription; asking the payer to reactivate" (project.id.toText, subId)
        Notify.runNotifyProduction $ notifyPlanChange envConfig project ET.invoiceSettledEmail
      Just _ -> pass
      Nothing -> Log.logAttention "Stripe invoice.paid: sub fetch failed; a lapsed payer may not be told to reactivate" (project.id.toText, subId)
  pure "invoice paid handled"


-- Notification only — Stripe retries payments automatically over its dunning period.
-- Downgrade happens when Stripe gives up: subscription.deleted, or .updated to unpaid.
handleStripePaymentFailed :: EnvConfig -> AE.Value -> ATBaseCtx (Html ())
handleStripePaymentFailed envConfig obj = do
  let attemptCount = jsonField "attempt_count" obj :: Maybe Int
      nextAttempt = jsonField "next_payment_attempt" obj :: Maybe Int
  whenJust (jsonField "customer" obj :: Maybe Text) \customerId ->
    whenJustM (Projects.projectByCustomerId customerId) \project -> do
      Log.logAttention "Stripe invoice.payment_failed" (project.id, attemptCount, nextAttempt)
      Notify.runNotifyProduction $ notifyPlanChange envConfig project ET.paymentFailedEmail
  pure "payment failed handled"


billingUrl :: Text -> Projects.ProjectId -> Text
billingUrl hostUrl = hostPath hostUrl . urls.manageBillingGet
