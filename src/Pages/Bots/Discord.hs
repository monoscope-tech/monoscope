module Pages.Bots.Discord (startInstallGetH, linkDiscordGetH, discordInteractionsH, getDiscordChannels, DiscordInteraction) where

import Control.Lens ((^.), (^?))
import Data.Aeson qualified as AE
import Data.Aeson.Lens qualified as AEL
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.Default (Default (def))
import Data.Effectful.Notify qualified as Notify
import Data.Effectful.UUID qualified as UUID
import Data.Effectful.Wreq (HTTP, defaults, getWith, postWith, responseBody)
import Data.List qualified as L
import Data.Text qualified as T
import Deriving.Aeson qualified as DAE
import Effectful (Eff, type (:>))
import Effectful.Error.Static (throwError)
import Effectful.Ki qualified as Ki
import Effectful.Reader.Static (asks)
import Effectful.Time qualified as Time
import Models.Apis.Integrations (DiscordData (..), getDashboardsForDiscord, getDiscordChannels, getDiscordData, insertDiscordData)
import Models.Apis.Issues qualified as Issues
import Models.Projects.Dashboards (Dashboard (..))
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Types (renderSimpleQuery, statusIsSuccessful)
import Network.Wreq qualified as Wreq
import Network.Wreq.Types (FormParam)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..))
import Pages.Bots.Utils (BotEmoji (..), BotErrorType (..), BotResponse (..), BotType (..), authHeader, botEmoji, botReplyPayload, contentTypeHeader, dcContainer, dcGallery, dcLinkButton, dcText, formatBotError, installedResponse, parseInstallState, runBotQueryWithTools, withBotThread, withDashboardTemplate)
import Pkg.AI qualified as AI
import Pkg.Components.Widget (Widget (..), widgetPngUrl)
import Pkg.DeriveUtils (idFromText)
import Pkg.Mail (arr)
import Relude hiding (ask, asks)
import Servant.API (Header)
import Servant.API qualified as Servant
import Servant.API.ResponseHeaders (Headers, addHeader)
import Servant.Server (ServerError (errBody), err400, err401, err404)
import System.Config (AuthContext (config), EnvConfig (..))
import System.Logging qualified as Log
import System.Types (ATAuthCtx, ATBaseCtx)
import Utils (constEqText, freshWebhookTimestamp, hostPath)
import Web.Auth (standaloneSession)
import Web.Cookie (SetCookie (..), defaultSetCookie, parseCookies, sameSiteLax)
import Web.Links (CookieProtectedRoutes (..), urls)
import "base16-bytestring" Data.ByteString.Base16 qualified as Base16
import "cryptonite" Crypto.Error qualified as Crypto
import "cryptonite" Crypto.PubKey.Ed25519 qualified as Ed25519


-- | An editor starts the install here: a fresh nonce rides in the OAuth @state@ and in a cookie
-- on this browser, which 'linkDiscordGetH' requires back.
startInstallGetH :: Projects.ProjectId -> Bool -> ATAuthCtx (Headers '[Header "Location" Text, Header "Set-Cookie" SetCookie] Servant.NoContent)
startInstallGetH pid onboarding = do
  void $ ProjectMembers.sessionAndProjectAtLeastMember ProjectMembers.PEdit pid
  nonce <- UUID.toText <$> UUID.genUUID
  envCfg <- asks @AuthContext (.config)
  let oauthState = T.intercalate "__" $ [pid.toText] <> ["onboarding" | onboarding] <> [nonce]
      params = [("response_type", "code"), ("client_id", envCfg.discordClientId), ("permissions", "277025392640"), ("integration_type", "0"), ("scope", "bot applications.commands"), ("state", oauthState), ("redirect_uri", envCfg.discordRedirectUri)]
      cookie = defaultSetCookie{setCookieName = discordStateCookie, setCookieValue = encodeUtf8 oauthState, setCookiePath = Just "/discord", setCookieHttpOnly = True, setCookieSecure = True, setCookieSameSite = Just sameSiteLax, setCookieMaxAge = Just 600}
  pure $ addHeader ("https://discord.com/oauth2/authorize" <> decodeUtf8 (renderSimpleQuery True $ map (bimap encodeUtf8 encodeUtf8) params)) $ addHeader cookie Servant.NoContent


discordStateCookie :: ByteString
discordStateCookie = "monoscope_discord_state"


-- | Anyone who knew a project's UUID could put it in @state@ and bind their own guild to it:
-- answer its alerts in their channel and query its telemetry from Discord. The browser
-- finishing the install must be the one that started it ('startInstallGetH'), carry the session
-- of an editor of that project, and the guild must be the one Discord issued the code for.
linkDiscordGetH :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe ByteString -> ATBaseCtx (Headers '[Header "Location" Text] BotResponse)
linkDiscordGetH pidM' codeM guildIdM cookieM = do
  envCfg <- asks @AuthContext (.config)
  let (pidM, isOnboarding) = parseInstallState pidM'
      bwconf = (def :: BWConfig){sessM = Nothing, currProject = Nothing, pageTitle = "Discord app installed", config = envCfg}
      discordErr = addHeader "" $ DiscordError $ PageCtx def ()
      cookies = maybe [] parseCookies cookieM
  installer <- runMaybeT do
    guard $ or $ liftA2 constEqText pidM' (decodeUtf8 <$> L.lookup discordStateCookie cookies)
    sess <- MaybeT . standaloneSession envCfg =<< hoistMaybe (Projects.sessionIdFromCookies cookies)
    -- The demo guest's session id is public, so a scripted request could carry it.
    guard $ not $ Projects.isDemoGuest sess.user.getUser
    pid <- hoistMaybe pidM
    guard . any (>= ProjectMembers.PEdit) =<< lift (ProjectMembers.getSessionPermission pid sess.userId)
  case (pidM, codeM, guildIdM, installer) of
    (_, _, _, Nothing) -> Log.logAttention "Discord install not started by this browser, or without an editor session for the project" (AE.object ["state" AE..= pidM']) $> discordErr
    (Just pid, Just code, Just guildId, Just ()) -> do
      let body :: [FormParam]
          body =
            [ "client_id" Wreq.:= envCfg.discordClientId
            , "client_secret" Wreq.:= envCfg.discordClientSecret
            , "grant_type" Wreq.:= ("authorization_code" :: Text)
            , "code" Wreq.:= code
            , "redirect_uri" Wreq.:= envCfg.discordRedirectUri
            ]
      res <- postWith (defaults & contentTypeHeader "application/x-www-form-urlencoded") "https://discord.com/api/oauth2/token" body
      let grantedGuild = res ^? Wreq.responseBody . AEL.key "guild" . AEL.key "id" . AEL._String
      -- A code minted without the bot scope carries no guild; the query's guild_id alone proves nothing.
      if not (statusIsSuccessful (res ^. Wreq.responseStatus)) || grantedGuild /= Just guildId
        then pure discordErr
        else do
          _ <- insertDiscordData pid guildId
          registerDiscordCommands envCfg.discordClientId envCfg.discordBotToken guildId
          pure $ installedResponse "Discord" pid isOnboarding bwconf
    _ -> pure discordErr
  where
    registerDiscordCommands :: HTTP :> es => Text -> Text -> Text -> Eff es ()
    registerDiscordCommands appId botToken guildId =
      for_
        [ cmd "monoscope" "Ask about your project or get reports" ["options" AE..= arr [AE.object ["name" AE..= ("question" :: Text), "description" AE..= ("Your question in natural language" :: Text), "type" AE..= (3 :: Int), "required" AE..= True]]]
        , cmd "here" "Channel for monoscope to send notifications" ["default_member_permissions" AE..= ("32" :: Text)]
        , cmd "dashboard" "Select and share dashboard widget" []
        ]
        $ discordJsonPost botToken ("https://discord.com/api/v10/applications/" <> appId <> "/guilds/" <> guildId <> "/commands")
      where
        cmd :: Text -> Text -> [(AE.Key, AE.Value)] -> AE.Value
        cmd name description extra = AE.object $ ["name" AE..= name, "description" AE..= description, "type" AE..= (1 :: Int)] <> extra


-- | Discord interaction type. Discord sends 1 for PING; every other numeric type
-- (application command, message component, …) is dispatched down the same path.
data InteractionType = Ping | ApplicationCommand
  deriving (Eq, Show)


instance AE.FromJSON InteractionType where
  parseJSON = AE.withScientific "InteractionType" \n -> pure $ bool ApplicationCommand Ping (round n == (1 :: Int))


data DiscordInteraction = Interaction
  { interaction_type :: InteractionType
  , id :: Text
  , token :: Text
  , data_i :: Maybe InteractionData
  , channel_id :: Maybe Text
  , guild_id :: Maybe Text
  , channel :: Maybe DiscordThreadChannel
  , member :: Maybe DiscordMember
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "interaction_type" "type", DAE.Rename "data_i" "data"]] DiscordInteraction


-- | Whether the invoking guild member holds Manage Server (1 << 5) or Administrator (1 << 3),
-- from the resolved permissions Discord sends with the interaction. Rerouting a project's
-- alerts used to be open to any member of the guild, including one who joined a minute ago.
--
-- >>> map (canManageGuild . Just . DiscordMember) ["32", "8", "2048"]
-- [True,True,False]
canManageGuild :: Maybe DiscordMember -> Bool
canManageGuild member = any ((/= 0) . (.&. 0x28)) (readMaybe @Integer . toString . (.permissions) =<< member)


-- | The invoking guild member; Discord sends its resolved permissions as a decimal bit set.
newtype DiscordMember = DiscordMember {permissions :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)


data DiscordThreadChannel = DiscordThreadChannel
  { id :: Text
  , type_ :: Int
  , guild_id :: Maybe Text
  , parent_id :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.StripSuffix "_"]] DiscordThreadChannel


data InteractionOption = InteractionOption
  { name :: Text
  , value :: AE.Value
  }
  deriving (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data InteractionData
  = CommandData
      { name :: Text
      , options :: Maybe [InteractionOption]
      }
  | MessageComponentData
      { component_type :: Int
      , custom_id :: Text
      , values :: [Text]
      }
  deriving (Generic, Show)
  deriving anyclass (AE.ToJSON)


instance AE.FromJSON InteractionData where
  parseJSON = AE.withObject "InteractionData" \v ->
    v AE..:? "component_type" >>= \case
      Just (3 :: Int) -> MessageComponentData <$> v AE..: "component_type" <*> v AE..: "custom_id" <*> v AE..: "values"
      _ -> CommandData <$> v AE..: "name" <*> v AE..:? "options"


data DiscordRefusal = InvalidInteraction | InvalidSignature | NoCommandData | MissingGuild
  deriving stock (Eq, Show)


refuse :: DiscordRefusal -> ATBaseCtx a
refuse e = throwError status{errBody = body}
  where
    (status, body) = case e of
      InvalidInteraction -> (err404, "Invalid interaction data")
      InvalidSignature -> (err401, "Invalid or missing signature")
      NoCommandData -> (err400, "No command data provided")
      MissingGuild -> (err400, "Missing guild_id in interaction")


discordInteractionsH :: Maybe AI.ProjectTools -> BS.ByteString -> Maybe BS.ByteString -> Maybe BS.ByteString -> ATBaseCtx AE.Value
discordInteractionsH projectTools rawBody signatureM timestampM = do
  envCfg <- asks @AuthContext (.config)
  now <- Time.currentTime
  validateSignature envCfg signatureM (guarded (freshWebhookTimestamp now . decodeUtf8) =<< timestampM) rawBody
  interaction <- either (const $ refuse InvalidInteraction) pure $ AE.eitherDecode (fromStrict rawBody)
  Log.logTrace ("Discord interaction received" :: Text) $ AE.object ["type" AE..= show interaction.interaction_type, "guild_id" AE..= interaction.guild_id, "channel_id" AE..= interaction.channel_id, "data" AE..= interaction.data_i]

  case interaction.interaction_type of
    Ping -> pure $ AE.object ["type" AE..= (1 :: Int)]
    ApplicationCommand -> handleApplicationCommand interaction envCfg
  where
    validateSignature envCfg sigM tmeM body = do
      valid <- maybe (pure False) (\(sig, tme) -> verifyDiscordSignature (encodeUtf8 envCfg.discordPublicKey) sig tme body) ((,) <$> sigM <*> tmeM)
      unless valid $ refuse InvalidSignature

    handleApplicationCommand :: DiscordInteraction -> EnvConfig -> ATBaseCtx AE.Value
    handleApplicationCommand interaction envCfg = do
      cmdData <- maybe (refuse NoCommandData) pure interaction.data_i
      guildId <- maybe (refuse MissingGuild) pure $ maybe interaction.guild_id (.guild_id) interaction.channel
      maybe (pure $ reply $ formatBotError Discord ServiceError) (handleCommand cmdData interaction envCfg) =<< getDiscordData guildId

    handleCommand :: InteractionData -> DiscordInteraction -> EnvConfig -> DiscordData -> ATBaseCtx AE.Value
    handleCommand cmdData interaction envCfg discordData = case cmdData of
      CommandData name options -> case name of
        "monoscope" -> AE.object [] <$ handleAskCommand options interaction envCfg discordData
        -- The guild is implicit: `discordData` was resolved from interaction.guild_id above,
        -- so discordData.projectId IS this guild's project. We only need the channel used.
        "here" -> case interaction.channel_id of
          _ | not (canManageGuild interaction.member) -> pure $ contentResponse "Only members with Manage Server can choose where Monoscope sends alerts."
          Just channelId -> hereSuccess <$ ProjectMembers.addDiscordChannelToEveryoneTeam discordData.projectId channelId
          Nothing -> pure $ contentResponse "No channel ID provided"
        "dashboard" -> do
          deferAck envCfg interaction
          dashboards <- getDashboardsForDiscord (fromMaybe "" interaction.guild_id)
          AE.object [] <$ followup envCfg interaction (discordSelectContent dashboards "dashboard-select" "Select a dashboard")
        _ -> pure $ contentResponse "The command is not recognized"
      MessageComponentData{custom_id, values} -> do
        let selected = fromMaybe "" $ viaNonEmpty head values
        case custom_id of
          "dashboard-select" -> do
            deferAck envCfg interaction
            withDashboardTemplate discordData.projectId selected \dashboard -> do
              let widgets = (\w -> let t = fromMaybe "Untitled-" w.title in (t, t <> "___" <> selected)) <$> dashboard.widgets
              followup envCfg interaction $ discordSelectContent widgets "widget-select" "Select a widget"
          "widget-select" -> do
            deferAck envCfg interaction
            case T.splitOn "___" selected of
              [widget, dashboardId] | Just did <- idFromText dashboardId -> withDashboardTemplate discordData.projectId dashboardId \dashboard ->
                whenJust (find (\w -> fromMaybe "Untitled-" w.title == widget) dashboard.widgets) \w -> do
                  chartUrl <- widgetPngUrl envCfg.apiKeyEncryptionSecretKey envCfg.hostUrl discordData.projectId w Nothing Nothing Nothing
                  followup envCfg interaction $ sharedWidgetContent widget chartUrl (hostPath envCfg.hostUrl $ urls.dashboardsGet discordData.projectId did Nothing Nothing Nothing Nothing [])
              _ -> pass
          _ -> pass
        pure $ AE.object []

    handleAskCommand :: Maybe [InteractionOption] -> DiscordInteraction -> EnvConfig -> DiscordData -> ATBaseCtx ()
    handleAskCommand options interaction envCfg discordData = do
      deferAck envCfg interaction
      let resolveThread = case interaction.channel of
            Just DiscordThreadChannel{type_ = 11, id = threadId} ->
              Just
                <$> withBotThread
                  Discord
                  discordData.projectId
                  (Issues.textToConversationId threadId)
                  Issues.CTDiscordThread
                  (AE.object ["channel_id" AE..= interaction.channel_id, "guild_id" AE..= interaction.guild_id])
                  (fmap (map \m -> (if m.author.username `elem` ["APItoolkit", "Monoscope"] then Issues.ChatAssistant else Issues.ChatUser, m.content)) <$> getThreadStarterMessage interaction envCfg.discordBotToken)
            _ -> pure Nothing
      let question = case options of
            Just (InteractionOption{value = AE.String q} : _) -> q
            _ -> ""
      void $ runBotQueryWithTools (AI.viewerProjectTools <$> projectTools) AI.InteractiveReadOnly Discord (followup envCfg interaction . botReplyPayload) envCfg AI.ServiceAccess discordData.projectId question resolveThread

    -- Interaction response type 4: CHANNEL_MESSAGE_WITH_SOURCE.
    reply d = AE.object ["type" AE..= (4 :: Int), "data" AE..= d]
    contentResponse msg = reply $ AE.object ["content" AE..= msg]
    hereSuccess =
      reply
        $ dcContainer
          5763719 -- Green accent
          [ dcText $ botEmoji EmojiSuccess <> " **Notification channel set**"
          , dcText "This channel will now receive:"
          , dcText $ "• " <> botEmoji EmojiError <> " Error alerts\n• " <> botEmoji EmojiChart <> " AI routine results\n• " <> botEmoji EmojiWarning <> " Anomaly detections"
          ]
    sharedWidgetContent widgetTitle chartUrl dashboardUrl =
      dcContainer 26879
        $ [dcText $ botEmoji EmojiChart <> " **" <> widgetTitle <> "**"]
        <> dcGallery [(chartUrl, "Dashboard widget: " <> widgetTitle)]
        <> [dcLinkButton "Open dashboard" dashboardUrl]
    discordSelectContent :: [(Text, Text)] -> Text -> Text -> AE.Value
    discordSelectContent choices sId placeholder =
      AE.object ["flags" AE..= (64 :: Int), "components" AE..= arr [AE.object ["type" AE..= (1 :: Int), "components" AE..= arr [AE.object ["type" AE..= (3 :: Int), "custom_id" AE..= sId, "placeholder" AE..= placeholder, "options" AE..= map (\(t, v) -> AE.object ["label" AE..= t, "value" AE..= v]) choices]]]]]

    verifyDiscordSignature :: Log.Log :> es => ByteString -> ByteString -> ByteString -> ByteString -> Eff es Bool
    verifyDiscordSignature publicKey signatureHex timestamp rawBody' =
      either (\err -> False <$ Log.logTrace ("Discord signature verification failed: " <> toText err) ()) pure result
      where
        result = do
          sig <- first show . Crypto.eitherCryptoError . Ed25519.signature =<< first show (Base16.decode signatureHex)
          pk <- first show . Crypto.eitherCryptoError . Ed25519.publicKey =<< first show (Base16.decode publicKey)
          pure $ Ed25519.verify pk (timestamp <> rawBody') sig

    getThreadStarterMessage :: (HTTP :> es, Ki.StructuredConcurrency :> es, Log.Log :> es) => DiscordInteraction -> Text -> Eff es (Maybe [DiscordMessage])
    getThreadStarterMessage interaction botToken = case (interaction.channel_id, interaction.channel) of
      (Just channelId, Just DiscordThreadChannel{type_ = 11, parent_id = Just pId}) -> do
        let baseUrl = "https://discord.com/api/v10/channels/"
            opts = defaults & authHeader "Bot" botToken & contentTypeHeader "application/json"
        -- Plain Ki.fork (not forkWithCtx): Data.Effectful.Wreq.getWith is not
        -- OTel-instrumented, so the child fibers emit no spans — there is
        -- nothing to parent and propagation would only add IOE constraint
        -- noise to this signature.
        (response, response') <- Ki.scoped \scope -> do
          t1 <- Ki.fork scope $ getWith opts (toString $ baseUrl <> channelId <> "/messages?limit=50")
          t2 <- Ki.fork scope $ getWith opts (toString $ baseUrl <> pId <> "/messages/" <> channelId)
          liftA2 (,) (Ki.atomically $ Ki.await t1) (Ki.atomically $ Ki.await t2)
        case AE.eitherDecode (response ^. responseBody) of
          Left err -> Nothing <$ Log.logAttention ("Error decoding Discord thread messages: " <> toText err) ()
          Right messages -> pure $ Just $ messages <> maybeToList (rightToMaybe (AE.eitherDecode (response' ^. responseBody)) :: Maybe DiscordMessage)
      _ -> pure Nothing


discordJsonPost :: HTTP :> es => Text -> Text -> AE.Value -> Eff es ()
discordJsonPost botToken url payload = void $ postWith (defaults & authHeader "Bot" botToken & contentTypeHeader "application/json") (toString url) payload


-- | ACK the interaction within Discord's 3s window so the real answer can be sent as a followup.
deferAck :: HTTP :> es => EnvConfig -> DiscordInteraction -> Eff es ()
deferAck envCfg i = discordJsonPost envCfg.discordBotToken ("https://discord.com/api/v10/interactions/" <> i.id <> "/" <> i.token <> "/callback") (AE.object ["type" AE..= (5 :: Int)])


followup :: (HTTP :> es, Log.Log :> es) => EnvConfig -> DiscordInteraction -> AE.Value -> Eff es ()
followup envCfg i content = do
  Log.logTrace ("Discord followup response" :: Text) content
  discordJsonPost envCfg.discordBotToken ("https://discord.com/api/v10/webhooks/" <> envCfg.discordClientId <> "/" <> i.token) (Notify.discordNoMentions content)


newtype DiscordUser = DiscordUser
  { username :: Text
  }
  deriving (Generic, Show)
  deriving anyclass (AE.FromJSON)


data DiscordMessage = DiscordMessage
  { content :: Text
  , author :: DiscordUser
  }
  deriving (Generic, Show)
  deriving anyclass (AE.FromJSON)
