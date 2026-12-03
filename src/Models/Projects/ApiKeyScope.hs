-- | What an API key may do on @/api/v1@. The scope travels on the 'ApiKeyScope'-carrying
-- 'APIKey' principal and is enforced in 'Web.Auth.principalRefusal'. Existing keys are
-- 'ScopeFull' (today's behaviour); new projects' default keys and keys made in Settings start
-- 'ScopeIngest', so a leaked SDK key can neither read telemetry nor write monitors/dashboards.
module Models.Projects.ApiKeyScope (ApiKeyScope (..), KeyUse (..)) where

import Data.Aeson qualified as AE
import Data.OpenApi (ToSchema)
import Data.Text.Display (Display)
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.ToField (ToField)
import Hasql.Interpolate qualified as HI
import Pkg.DeriveUtils (WrappedEnumSC (..))
import Relude
import Web.HttpApiData (FromHttpApiData)


-- | What a key was just used for, recorded so a full key that only ever ingests can be narrowed.
data KeyUse = UsedToIngest | UsedForApi
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Hashable)


data ApiKeyScope = ScopeFull | ScopeRead | ScopeIngest
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToField, ToSchema) via WrappedEnumSC 'Nothing "Scope" ApiKeyScope
