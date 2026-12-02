-- | The secret-free patch retained by an instrumentation publication job.
module Models.Projects.OnboardingInstrument.Types (PatchFile (..), PatchPlan (..)) where

import Data.Aeson qualified as AE
import Relude


data PatchFile = PatchFile
  { path :: Text
  , content :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data PatchPlan = PatchPlan
  { stack :: Text
  , summary :: Text
  , files :: [PatchFile]
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
