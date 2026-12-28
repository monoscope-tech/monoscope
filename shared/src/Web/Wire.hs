-- | Wire types shared verbatim between the server and the @monoscope-cli@
-- package. They live here — away from "Web.ApiTypes" / "Web.Auth" /
-- "Pkg.SchemaLearning.Catalog", each of which drags in the DB stack — so the
-- CLI can compile the same declarations without linking libpq. The owning
-- modules re-export them, so server-side call sites are unchanged.
module Web.Wire (
  ApiProblem (..),
  ApiProblemBody (..),
  ProblemCode (..),
  DeviceCodeResponse (..),
  DeviceTokenResponse (..),
  FacetValue (..),
  Paged (..),
  ProjectInfo (..),
  AccountInfo (..),
  projectNamed,
  IngestionKey (..),
  AnswerToJudge (..),
  AnswerVerdict (..),
) where

import Data.Aeson qualified as AE
import Data.Char (isAlphaNum)
import Data.OpenApi (ToSchema)
import Data.Text qualified as T
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAES
import Pkg.Deriving (CamelSchema (..), SnakeSchema (..), WrappedEnumSC (..))
import Relude


-- | Why an @/api/v1@ request was refused. The snake_case tag (@not_found@, @unknown_field@, …)
-- is the wire contract the CLI and agents branch on, so renaming a constructor is a breaking change.
--
-- >>> import Data.Aeson qualified as AE
-- >>> import Relude
-- >>> all (\c -> AE.eitherDecode (AE.encode c) == Right c) (universe @ProblemCode)
-- True
-- >>> (AE.toJSON PNotFound, AE.toJSON PUnknownField, AE.toJSON PNoActiveIngestionKey)
-- (String "not_found",String "unknown_field",String "no_active_ingestion_key")
data ProblemCode
  = PNotFound
  | PNoActiveIngestionKey
  | PUserNotCreated
  | PUnknownBulkAction
  | PNonPositiveTimeWindow
  | PRequired
  | PInvalidValue
  | PEveryoneTeamNotUpdatable
  | PEveryoneTeamNotDeletable
  | PDashboardReadOnly
  | PReservedHandle
  | PHandleInUse
  | PMemberIdentityMissing
  | PAuthenticationRequired
  | PProjectInactive
  | PUnauthorized
  | PInvalidRequest
  | PInvalidQuery
  | PUnknownField
  | PQueryFailed
  | PSessionExpired
  | PAccountDeactivated
  | PAiAllowanceSpent
  | PModelUnavailable
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, ToSchema) via WrappedEnumSC 'Nothing "P" ProblemCode


-- | The body of every @/api/v1@ refusal.
data ApiProblem = ApiProblem
  { code :: ProblemCode
  , message :: Text
  , field :: Maybe Text
  , suggestion :: Maybe Text
  , details :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)
  deriving (ToSchema) via CamelSchema ApiProblem
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] ApiProblem


-- | Wire shape: @{"error": ApiProblem}@.
newtype ApiProblemBody = ApiProblemBody {error :: ApiProblem}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, ToSchema)


newtype IngestionKey = IngestionKey {key :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
  deriving (ToSchema) via CamelSchema IngestionKey


-- | One of a dataset's answers, for a model to check.
data AnswerToJudge = AnswerToJudge {question :: Text, answer :: Text, expected :: Text}
  deriving stock (Generic)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake AnswerToJudge
  deriving (ToSchema) via SnakeSchema AnswerToJudge


-- | 'passed' is missing when the model could not tell; 'likelihood' is its probability that the answer is right.
data AnswerVerdict = AnswerVerdict {passed :: Maybe Bool, likelihood :: Double}
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake AnswerVerdict
  deriving (ToSchema) via SnakeSchema AnswerVerdict


-- | Envelope every paginated @/api/v1@ listing returns.
data Paged a = Paged
  { items :: [a]
  , totalCount :: Int
  , page :: Int
  , perPage :: Int
  , hasMore :: Bool
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake (Paged a)


deriving via SnakeSchema (Paged a) instance (ToSchema [a], Typeable a) => ToSchema (Paged a)


-- | One value of a faceted field plus how often it was seen.
data FacetValue = FacetValue
  { value :: Text
  , count :: Int
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake FacetValue


-- OAuth-style device authorization grant, used by @monoscope auth login@.

data DeviceCodeResponse = DeviceCodeResponse
  { deviceCode :: Text
  , userCode :: Text
  , verificationUri :: Text
  , expiresIn :: Int
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake DeviceCodeResponse


data ProjectInfo = ProjectInfo {id :: Text, name :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] ProjectInfo


-- | A signed-in account and the projects it reaches.
data AccountInfo = AccountInfo {email :: Text, projects :: [ProjectInfo]}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake AccountInfo


-- | The project a person means: its id, its name ignoring case and punctuation, or a part of
-- only one project's name.
--
-- >>> import Relude
-- >>> let ps = [ProjectInfo "id-1" "Past-3", ProjectInfo "id-2" "Talstack", ProjectInfo "id-3" "Talstack Staging", ProjectInfo "id-4" "Acme"]
-- >>> map (fmap (.id) . (`projectNamed` ps)) ["id-4", "past3", "talstack", "staging"]
-- [Right "id-4",Right "id-1",Right "id-2",Right "id-3"]
-- >>> map (fmap (.id) . (`projectNamed` ps)) ["tal", "nope", " - "]
-- [Left "\"tal\" matches several projects: Talstack (id-2), Talstack Staging (id-3)",Left "No project matches \"nope\". Yours: Past-3 (id-1), Talstack (id-2), Talstack Staging (id-3), Acme (id-4)",Left "No project matches \" - \". Yours: Past-3 (id-1), Talstack (id-2), Talstack Staging (id-3), Acme (id-4)"]
projectNamed :: Text -> [ProjectInfo] -> Either Text ProjectInfo
projectNamed wanted projects = case find (not . null) [filter ((== T.toLower (T.strip wanted)) . T.toLower . (.id)) projects, named (==), named T.isInfixOf] of
  Just [p] -> Right p
  Just ps -> Left $ show wanted <> " matches several projects: " <> listed ps
  Nothing -> Left $ "No project matches " <> show wanted <> ". Yours: " <> listed projects
  where
    letters = T.toLower . T.filter isAlphaNum
    named match = [p | not (T.null (letters wanted)), p <- projects, letters wanted `match` letters p.name]
    listed ps = T.intercalate ", " [p.name <> " (" <> p.id <> ")" | p <- take 20 ps] <> bool "" ", …" (length ps > 20)


data DeviceTokenResponse = DeviceTokenResponse
  { sessionId :: Maybe Text
  , projects :: Maybe [ProjectInfo]
  , err :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields, DAE.FieldLabelModifier '[DAE.Rename "err" "error"]] DeviceTokenResponse
