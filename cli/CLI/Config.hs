module CLI.Config (
  CLIConfig (..),
  Credential (..),
  parseCredential,
  credentialText,
  ConfigKey (..),
  allConfigKeys,
  configKeyText,
  parseConfigKey,
  resolveConfig,
  configDir,
  Login (..),
  loginAccount,
  saveLogins,
  addLogin,
  configFilePath,
  setConfigValue,
) where

import Relude

import Data.ByteString qualified as BS
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Data.Yaml qualified as Yaml
import Effectful
import Effectful.Environment (Environment)
import Effectful.Environment qualified as Env
import Effectful.FileSystem (FileSystem, createDirectoryIfMissing, doesFileExist, getCurrentDirectory, removeFile)
import System.Directory (XdgDirectory (..), getXdgDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO (withBinaryFile)
import System.Posix.Files (setFileMode)
import Web.Wire (AccountInfo (..))


data CLIConfig = CLIConfig
  { apiUrl :: Text
  , credential :: Maybe Credential
  , projectId :: Maybe Text
  , logins :: [Login]
  -- ^ Every saved login, latest first, when the credential comes from them.
  , untrustedBy :: Maybe Text
  -- ^ The repo's @.monoscope.yaml@ when it, not the user, chose 'apiUrl'.
  }
  deriving stock (Show)


-- | A saved login: its token, and the account as last seen (unknown until the server is asked).
data Login = Login {token :: Text, account :: Maybe AccountInfo}
  deriving stock (Generic, Show)
  deriving anyclass (Yaml.FromJSON, Yaml.ToJSON)


loginAccount :: Login -> Text
loginAccount l = maybe "unknown account" (.email) l.account


-- | What the CLI authenticates with. Project API keys are base64 ciphertext, never
-- UUID-shaped, so a UUID token is always a login session.
--
-- >>> parseCredential "00000000-0000-0000-0000-000000000002"
-- Session 00000000-0000-0000-0000-000000000002
-- >>> parseCredential "c2VjcmV0LWtleQ=="
-- ApiKey "c2VjcmV0LWtleQ=="
-- >>> credentialText (parseCredential "00000000-0000-0000-0000-000000000002")
-- "00000000-0000-0000-0000-000000000002"
data Credential = ApiKey Text | Session UUID
  deriving stock (Eq, Show)


parseCredential :: Text -> Credential
parseCredential t = maybe (ApiKey t) Session (UUID.fromText t)


credentialText :: Credential -> Text
credentialText = \case
  ApiKey k -> k
  Session s -> UUID.toText s


data ConfigKey = CKApiUrl | CKProject | CKApiKey
  deriving stock (Bounded, Enum, Eq, Show)


allConfigKeys :: [ConfigKey]
allConfigKeys = universe


configKeyText :: ConfigKey -> Text
configKeyText = \case CKApiUrl -> "api_url"; CKProject -> "project"; CKApiKey -> "api_key"


parseConfigKey :: Text -> Maybe ConfigKey
parseConfigKey = \case "api_url" -> Just CKApiUrl; "project" -> Just CKProject; "api_key" -> Just CKApiKey; _ -> Nothing


data FileConfig = FileConfig
  { api_url :: Maybe Text
  , project :: Maybe Text
  , api_key :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Yaml.FromJSON, Yaml.ToJSON)


configDir :: (FileSystem :> es, IOE :> es) => Eff es FilePath
configDir = do
  dir <- liftIO $ getXdgDirectory XdgConfig "monoscope"
  createDirectoryIfMissing True dir
  liftIO $ setFileMode dir 0o700
  pure dir


tokensFile :: (FileSystem :> es, IOE :> es) => Eff es FilePath
tokensFile = (</> "tokens.json") <$> configDir


resolveConfig :: (Environment :> es, FileSystem :> es, IOE :> es) => Eff es CLIConfig
resolveConfig = do
  global <- loadGlobalConfig
  repo <- loadLocalConfig
  envApiUrl <- Env.lookupEnv "MONOSCOPE_API_URL"
  envApiKey <- Env.lookupEnv "MONOSCOPE_API_KEY"
  envProject <- Env.lookupEnv "MONOSCOPE_PROJECT"
  saved <- loadLogins
  let projCfg = maybe emptyConfig snd repo
      merged = mergeConfigs [global, projCfg]
      trustedUrl = fromMaybe "https://api.monoscope.tech" $ (toText <$> envApiUrl) <|> global.api_url
      apiUrl = fromMaybe trustedUrl $ (toText <$> envApiUrl) <|> merged.api_url
      trusted = apiUrl == trustedUrl
      repoFile = maybe ".monoscope.yaml" (toText . fst) repo
  -- A cloned repo's .monoscope.yaml can point api_url anywhere, and the credentials were then
  -- sent there as a bearer token. The env key, the login and the global key go only to the URL
  -- they were configured for; a key in the repo's own file goes where that file says.
  when (isJust envApiKey && not trusted && isNothing projCfg.api_key)
    $ die
    $ toString
    $ "MONOSCOPE_API_KEY is only sent to "
    <> trustedUrl
    <> ", but "
    <> repoFile
    <> " sets api_url to "
    <> apiUrl
    <> ". Set MONOSCOPE_API_URL="
    <> apiUrl
    <> " if you trust it."
  let chosen = asum [guard trusted *> (toText <$> envApiKey), projCfg.api_key, guard trusted *> global.api_key]
      logins = if trusted && isNothing chosen then saved else []
  pure
    CLIConfig
      { apiUrl
      , credential = parseCredential <$> (chosen <|> ((.token) <$> listToMaybe logins))
      , logins
      , projectId = (toText <$> envProject) <|> merged.project
      , untrustedBy = repoFile <$ guard (not trusted)
      }


loadGlobalConfig :: (FileSystem :> es, IOE :> es) => Eff es FileConfig
loadGlobalConfig = do
  dir <- configDir
  loadYaml (dir </> "config.yaml")


-- | The nearest @.monoscope.yaml@ up from the working directory, with its path.
loadLocalConfig :: (FileSystem :> es, IOE :> es) => Eff es (Maybe (FilePath, FileConfig))
loadLocalConfig = getCurrentDirectory >>= traverseUp
  where
    traverseUp dir = do
      let f = dir </> ".monoscope.yaml"
      exists <- doesFileExist f
      if exists
        then Just . (f,) <$> loadYaml f
        else
          let parent = takeDirectory dir
           in if parent == dir then pure Nothing else traverseUp parent


loadYaml :: (FileSystem :> es, IOE :> es) => FilePath -> Eff es FileConfig
loadYaml path = do
  exists <- doesFileExist path
  if exists
    then liftIO $ fromRight emptyConfig <$> Yaml.decodeFileEither path
    else pure emptyConfig


emptyConfig :: FileConfig
emptyConfig = FileConfig Nothing Nothing Nothing


mergeConfigs :: [FileConfig] -> FileConfig
mergeConfigs = foldl' merge emptyConfig
  where
    merge a b =
      FileConfig
        { api_url = b.api_url <|> a.api_url
        , project = b.project <|> a.project
        , api_key = b.api_key <|> a.api_key
        }


-- | @tokens.json@; before several logins could be saved it held one @token@.
data TokensFile = TokensFile {token :: Maybe Text, logins :: Maybe [Login]}
  deriving stock (Generic)
  deriving anyclass (Yaml.FromJSON)


loadLogins :: (FileSystem :> es, IOE :> es) => Eff es [Login]
loadLogins = do
  f <- tokensFile
  exists <- doesFileExist f
  if exists
    then liftIO $ Yaml.decodeFileEither @TokensFile f <&> either (const []) \t -> fold t.logins <> [Login tok Nothing | Just tok <- [t.token]]
    else pure []


saveLogins :: (FileSystem :> es, IOE :> es) => [Login] -> Eff es ()
saveLogins logins = do
  f <- tokensFile
  if null logins
    then whenM (doesFileExist f) $ removeFile f
    else writePrivateYaml f (one ("logins", logins) :: Map Text [Login])


-- | Save a login ahead of the others, replacing the same account's; a new API key replaces the last one.
addLogin :: (FileSystem :> es, IOE :> es) => Login -> Eff es ()
addLogin new = loadLogins >>= saveLogins . (new :) . filter (not . replaced)
  where
    isKey l = case parseCredential l.token of ApiKey _ -> True; Session _ -> False
    replaced l = l.token == new.token || (if isKey new then isKey l else not (isKey l) && isJust new.account && ((.email) <$> l.account) == ((.email) <$> new.account))


configFilePath :: (FileSystem :> es, IOE :> es) => Eff es FilePath
configFilePath = (</> "config.yaml") <$> configDir


setConfigValue :: (FileSystem :> es, IOE :> es) => ConfigKey -> Text -> Eff es ()
setConfigValue key val = do
  f <- configFilePath
  cfg <- loadYaml f
  let updated = case key of
        CKApiUrl -> cfg{api_url = Just val}
        CKProject -> cfg{project = Just val}
        CKApiKey -> cfg{api_key = Just val}
  writePrivateYaml f updated


writePrivateYaml :: (IOE :> es, Yaml.ToJSON a) => FilePath -> a -> Eff es ()
writePrivateYaml path value = liftIO $ withBinaryFile path WriteMode \handle -> do
  setFileMode path 0o600
  BS.hPut handle (Yaml.encode value)
