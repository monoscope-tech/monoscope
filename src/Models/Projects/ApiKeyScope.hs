-- | What an API key may do on @/api/v1@. The scope travels on the 'ApiKeyScope'-carrying
-- 'APIKey' principal and is enforced in 'Web.Auth.principalRefusal'. Default is 'ScopeFull'
-- (today's behaviour), so existing keys are unaffected; a browser-published SDK key can be
-- minted 'ScopeIngest' so it can neither read telemetry nor write monitors/dashboards.
module Models.Projects.ApiKeyScope (ApiKeyScope (..)) where

import Data.Aeson qualified as AE
import Data.OpenApi (ToSchema)
import Data.Text.Display (Display)
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.ToField (ToField)
import Hasql.Interpolate qualified as HI
import Pkg.DeriveUtils (WrappedEnumSC (..))
import Relude
import Web.HttpApiData (FromHttpApiData)


data ApiKeyScope = ScopeFull | ScopeRead | ScopeIngest
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToField, ToSchema) via WrappedEnumSC 'Nothing "Scope" ApiKeyScope
