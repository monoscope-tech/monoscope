module Data.Effectful.GitPublication.Types (Installation (..), Stage (..), Failure (..), Authorization (..), Receipt (..), Visibility (..), PullState (..)) where

import Data.Aeson qualified as AE
import Data.Effectful.CodeReview.Types (Revision)
import Pkg.DeriveUtils (UUIDId, WrappedEnumSC (..))
import Pkg.Git (PullState (..), Visibility (..))
import Relude


-- | The App installation's token, which opens every fix's pull request.
newtype Installation = Installation {token :: Text}


data Stage = Prepare | Discover | Branch | Create | Complete
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" Stage


data Failure = InvalidRequest | IdentityChanged | AccessRevoked | PathChanged | NativeUnavailable | SourceChanged | VisibilityChanged | PullRequestChanged | StateChanged | GitHubFailure | PushFailed | NotConfigured | ProtocolFailure | DeadlineExceeded | InvalidReceipt
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Authorization = Authorization
  { projectId :: UUIDId "project"
  , runId :: UUIDId "issue_fix"
  , head :: Revision
  , source :: Text
  , mediaSha256 :: Text
  , branch :: Text
  , targetBranch :: Text
  , repo :: Text
  , visibility :: Visibility
  , title :: Text
  , description :: Text
  , labels :: [Text]
  , revisionOf :: Maybe (Word64, Revision, Text)
  , stage :: Stage
  }
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Receipt = Receipt {number :: Word64, url :: Text, head :: Revision, source :: Text, mediaSha256 :: Text, draft :: Bool, state :: PullState}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
