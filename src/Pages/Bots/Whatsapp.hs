module Pages.Bots.Whatsapp (whatsappIncomingPostH, twilioSignature, TwilioWhatsAppMessage (..), BodyType (..), parseWhatsappBody, getWhatsappList) where

import Control.Lens ((.~), (?~), (^?))
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as KEYM
import Data.Aeson.Lens qualified as AEL
import Data.ByteArray qualified as BA
import Data.Effectful.Wreq qualified as Wreq
import Data.HashMap.Strict qualified as HM
import Data.Text qualified as T
import Data.Vector qualified as V
import Effectful.Error.Static (throwError)
import Effectful.Reader.Static qualified
import Effectful.Time qualified as Time
import Models.Apis.Integrations (getProjectDashboards)
import Models.Projects.Dashboards (Dashboard (..))
import Models.Projects.Projects qualified as Projects
import Network.Wreq
import Pages.Bots.Utils (BotReply (..), BotType (..), runBotQueryWithTools, withDashboardTemplate)
import Pkg.AI qualified as AI
import Pkg.Components.Widget (Widget (..))
import Relude
import Servant.Server (ServerError (errBody), err400, err403)
import System.Config (AuthContext (backgroundScope))
import System.Config qualified as Config
import System.Logging qualified as Log
import System.Tracing (forkBackground)
import System.Types (ATBaseCtx)
import Utils (constEqText, hostPath, toUriStr)
import Web.Internal.FormUrlEncoded
import "base64" Data.Base64.Types qualified as B64
import "base64" Data.ByteString.Base64 qualified as B64
import "cryptonite" Crypto.Hash (SHA1)
import "cryptonite" Crypto.MAC.HMAC qualified as HMAC


joiner :: Text
joiner = "___"


-- | Twilio's request signature: base64 HMAC-SHA1, keyed by the auth token, of the webhook URL
-- followed by every POST parameter name and value, sorted by name.
--
-- >>> twilioSignature "tok" "https://app.example.com/whatsapp/incoming" (Form $ HM.fromList [("From", ["whatsapp:+15550001"]), ("Body", ["hi"])])
-- "Jw51FmvSIRHu7gCm41+iUsQCvto="
twilioSignature :: Text -> Text -> Form -> Text
twilioSignature token url form =
  let signed = url <> foldMap (\(k, vs) -> foldMap (k <>) vs) (sortWith fst $ HM.toList $ unForm form)
   in B64.extractBase64 $ B64.encodeBase64 $ BA.convert (HMAC.hmac (encodeUtf8 token :: ByteString) (encodeUtf8 signed :: ByteString) :: HMAC.HMAC SHA1)


-- | Unsigned, anyone could post as any registered number: run the paid agent on that
-- project's telemetry and make Monoscope's sender message the number's owner. Only Twilio,
-- for this account, may.
whatsappIncomingPostH :: Maybe AI.ProjectTools -> Maybe Text -> Form -> ATBaseCtx AE.Value
whatsappIncomingPostH projectTools sigM form = do
  authCtx <- Effectful.Reader.Static.ask @AuthContext
  let envCfg = authCtx.config
      expected = twilioSignature envCfg.twilioAuthToken (hostPath envCfg.hostUrl "whatsapp/incoming") form
  unless (not (T.null envCfg.twilioAuthToken) && any (constEqText expected) sigM) do
    Log.logAttention "WhatsApp webhook rejected: bad or missing X-Twilio-Signature" $ AE.object ["hasSignature" AE..= isJust sigM]
    throwError err403
  val <- either (\e -> throwError err400{errBody = encodeUtf8 e}) pure $ fromForm @TwilioWhatsAppMessage form
  when (val.accountSid /= envCfg.twilioAccountSid) $ throwError err403
  Log.logTrace ("WhatsApp interaction received" :: Text) $ AE.object ["from" AE..= val.from, "body" AE..= val.body]
  let
    fromN = T.dropWhile (/= '+') val.from
    -- Plain-text template (Body) vs chart template (ContentVariables).
    send = \case
      ReplyText v -> sendWhatsappResponse (AE.object []) val.from envCfg.whatsappBotText (v ^? AEL.key "body" . AEL._String)
      ReplyChart v -> sendWhatsappResponse v val.from envCfg.whatsappBotChart Nothing
    reply = sendWhatsappResponse (AE.object []) val.from envCfg.whatsappBotText . Just
  claims <- Projects.getProjectsByPhoneNumber fromN
  Log.logTrace ("WhatsApp project lookup" :: Text) $ AE.object ["fromN" AE..= fromN, "found" AE..= length claims]
  -- Any editor can list a number, so the number's owner picks the project: Twilio signed this From.
  case (claims, T.stripPrefix "link " (T.toLower $ T.strip val.body) >>= Projects.projectIdFromText . T.strip) of
    ([], _) -> pass
    (_, Just pid) ->
      Projects.linkPhoneNumber fromN pid
        >>= reply
        . bool "That project does not list this number. Add it in the project's notification settings, then send the link message again." "Linked: this number now answers for that project."
    (ps@(_ : _ : _), Nothing) -> do
      Log.logAttention "WhatsApp sender asked to link: their number is listed by several projects" (AE.object ["projects" AE..= map (.id) ps])
      reply "This number is listed by several Monoscope projects. Reply \"link <project id>\", with the id from your project's URL, to choose the one that answers."
    ([p], Nothing) -> case parseWhatsappBody val.body of
      DashboardLoad skip -> do
        dashboards <- V.fromList . map (second (("dash" <> joiner) <>)) <$> getProjectDashboards p.id
        sendWhatsappResponse (getWhatsappList "dashboard" "Please select a dashboard" dashboards skip) val.from envCfg.whatsappDashboardList Nothing
      WidgetsLoad dashboardId skip -> withDashboardTemplate p.id dashboardId \dashboard -> do
        let widgets = V.fromList $ (\w -> let t = fromMaybe "Untitled-" w.title in (t, "widg" <> joiner <> t <> joiner <> dashboardId)) <$> dashboard.widgets
        sendWhatsappResponse (getWhatsappList ("widget" <> joiner <> dashboardId) "Please select a widget" widgets skip) val.from envCfg.whatsappDashboardList Nothing
      WidgetSelect widget dashboardId -> withDashboardTemplate p.id dashboardId \dashboard ->
        whenJust (find (\w -> fromMaybe "Untitled-" w.title == widget) dashboard.widgets) \w -> do
          now <- Time.currentTime
          -- Same Twilio chart template as an AI chart reply: "3" is the query
          -- string appended to the chart endpoint, "4" the host-relative link.
          let opts = "time=" <> toUriStr (show now) <> "&p=" <> p.id.toText <> "&widget=" <> toUriStr (decodeUtf8 @Text $ AE.encode w)
          sendWhatsappResponse (AE.object ["1" AE..= ("*" <> val.body <> "*"), "2" AE..= ("`" <> widget <> "`"), "3" AE..= opts, "4" AE..= (p.id.toText <> "/dashboards")]) val.from envCfg.whatsappBotChart Nothing
      Prompt -> forkBackground authCtx.backgroundScope ("WhatsApp prompt (" <> val.from <> ")") $ void $ runBotQueryWithTools (AI.viewerProjectTools <$> projectTools) AI.InteractiveReadOnly WhatsApp send envCfg AI.ServiceAccess p.id val.body (pure Nothing)
  pure $ AE.object []


data BodyType
  = WidgetsLoad Text Int
  | WidgetSelect Text Text
  | DashboardLoad Int
  | Prompt


parseWhatsappBody :: Text -> BodyType
parseWhatsappBody "/dashboard" = DashboardLoad 0
parseWhatsappBody body = case T.splitOn joiner body of
  ["dashboard", skip] -> DashboardLoad (readInt0 skip)
  ["dash", dashboardId] -> WidgetsLoad dashboardId 0
  ["dash", dashboardId, _] -> WidgetsLoad dashboardId 0
  ["widget", dashboardId, skip] -> WidgetsLoad dashboardId (readInt0 skip)
  ["widg", widgetTitle, dashboardId] -> WidgetSelect widgetTitle dashboardId
  ["widg", widgetTitle, dashboardId, _] -> WidgetSelect widgetTitle dashboardId
  _ -> Prompt
  where
    readInt0 = fromMaybe 0 . readMaybe . toString


-- | Twilio content-template variables: "1" is the prompt, then alternating label/payload
-- pairs from "2" on, with "6"/"7" reserved for the Load More button when the list overflows.
getWhatsappList :: Text -> Text -> V.Vector (Text, Text) -> Int -> AE.Value
getWhatsappList typ body vals' skip = AE.object $ ("1" AE..= body) : buttons <> loadMore
  where
    vals = V.map (first (T.take 24)) (V.drop skip vals')
    missing = 3 - V.length vals
    -- Twilio rejects templates with unfilled variables, so pad short lists with suffixed copies.
    padded
      | missing <= 0 = vals
      | otherwise = vals <> V.imap (\i (k, v) -> (k <> " " <> show (i + 1), v <> joiner <> show (i + 1))) (V.take missing $ V.concat $ replicate missing vals)
    overflow = V.length vals > 3
    buttons = concat $ V.toList $ V.imap (\i (k, v) -> [key (2 * i + 2) AE..= k, key (2 * i + 3) AE..= v]) (if overflow then V.take 2 padded else padded)
    loadMore
      | overflow = ["6" AE..= ("Load More" :: Text), "7" AE..= (typ <> joiner <> show (skip + 2))]
      | otherwise = []
    key :: Int -> AE.Key
    key = KEYM.fromText . show


data TwilioWhatsAppMessage = TwilioWhatsAppMessage
  { messageSid :: Text
  , smsSid :: Text
  , smsMessageSid :: Text
  , accountSid :: Text
  , messagingServiceSid :: Maybe Text
  , from :: Text
  , to :: Text
  , body :: Text
  , numMedia :: Int
  , numSegments :: Int
  , profileName :: Maybe Text
  , waId :: Maybe Text
  , forwarded :: Maybe Bool
  , frequentlyForwarded :: Maybe Bool
  , buttonText :: Maybe Text
  }
  deriving (Eq, Generic, Show)


instance FromForm TwilioWhatsAppMessage where
  fromForm f =
    TwilioWhatsAppMessage
      <$> req "MessageSid"
      <*> req "SmsSid"
      <*> req "SmsMessageSid"
      <*> req "AccountSid"
      <*> opt "MessagingServiceSid"
      <*> req "From"
      <*> req "To"
      <*> req "Body"
      <*> num "NumMedia" 0
      <*> num "NumSegments" 1
      <*> opt "ProfileName"
      <*> opt "WaId"
      <*> flag "Forwarded"
      <*> flag "FrequentlyForwarded"
      <*> opt "ButtonText"
    where
      raw k = lookupMaybe k f
      req k = raw k >>= maybe (fail $ "Missing field: " <> toString k) pure
      opt k = pure $ fromRight Nothing (raw k)
      num k d = maybe d (fromMaybe d . readMaybe . toString) <$> raw k
      flag k = fmap (== "true") <$> raw k


sendWhatsappResponse :: AE.Value -> Text -> Text -> Maybe Text -> ATBaseCtx ()
sendWhatsappResponse contentVariables to template bodyM = do
  Log.logTrace ("WhatsApp response" :: Text) $ AE.object ["to" AE..= to, "template" AE..= template, "body" AE..= bodyM, "contentVariables" AE..= contentVariables]
  appCtx <- Effectful.Reader.Static.ask @AuthContext
  let accountSid = appCtx.config.twilioAccountSid
      opts = defaults & header "Content-Type" .~ ["application/x-www-form-urlencoded"] & auth ?~ basicAuth (encodeUtf8 accountSid) (encodeUtf8 appCtx.config.twilioAuthToken)
      url = toString $ "https://api.twilio.com/2010-04-01/Accounts/" <> accountSid <> "/Messages.json"
      payload :: [FormParam]
      payload =
        ["To" := to, "From" := ("whatsapp:" <> appCtx.config.whatsappFromNumber)]
          <> maybe ["ContentSid" := template, "ContentVariables" := toStrict (AE.encode contentVariables)] (\x -> ["Body" := x]) bodyM
  void $ Wreq.postWith opts url payload
