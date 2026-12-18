{-# LANGUAGE OrPatterns #-}

module Data.Effectful.GitPublication (GitPublication (..), Request, requestFor, publication, Credential (..), credentialToken, personalCredential, Visibility (..), Stage (..), Failure (..), Authorization (..), PullState (..), Receipt (..), PublishedFix, publicationReceipt, publishFix, runGitPublicationReal, runGitPublicationTest) where

import Data.Aeson qualified as AE
import Data.Char (isAlphaNum, isAscii)
import Data.Effectful.AgentArtifacts qualified as Artifacts
import Data.Effectful.CodeReview qualified as Agent
import Data.Effectful.CodeReview.Artifacts (ArtifactStore)
import Data.Effectful.CodeReview.Types (revisionText)
import Data.Effectful.GitPublication.Native qualified as Native
import Data.Effectful.GitPublication.Types
import Data.Effectful.Wreq qualified as HTTP
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.IssueFixes (CompletedFix, Feedback (..), completedFeedback, completedFixContents)
import Network.HTTP.Client (Manager)
import Pkg.Git qualified as Git
import Relude
import UnliftIO.Exception (tryAny)
import UnliftIO.Timeout qualified as Timeout
import "cryptonite" Crypto.Hash (Digest, SHA256, hashlazy)


-- No Generic/FromJSON or exported fields: only an authorized completed DB read
-- can supply the capability needed to prepare a publication request.
data Request = Request {artifacts :: Agent.ArtifactRequest, explanation :: Agent.Explanation, target :: Text, visibility :: Visibility, description :: Text, repo :: Text, issue :: Artifacts.FixedIssue, feedback :: Maybe Feedback}


instance AE.ToJSON Request where
  toJSON Request{artifacts, explanation, target, visibility, description} = AE.object ["artifacts" AE..= artifacts, "explanation" AE..= explanation, "targetBranch" AE..= target, "visibility" AE..= visibility, "description" AE..= description]


requestFor :: Artifacts.FixedIssue -> CompletedFix -> Text -> Visibility -> Text -> Either Failure Request
requestFor issue completed target visibility origin = do
  let (artifacts, explanation) = completedFixContents completed
  unless (not (T.null $ T.strip target) && T.length target <= 200) $ Left InvalidRequest
  repo <- maybeToRight InvalidRequest $ T.stripPrefix "https://github.com/" artifacts.repository >>= T.stripSuffix ".git"
  description <- first (const InvalidRequest) $ Artifacts.publicationDescription issue artifacts.result explanation origin
  case T.splitOn "/" repo of
    [owner, name] | all (\part -> not (T.null part) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ['-', '_', '.'])) part) [owner, name] -> pure Request{artifacts, explanation, target, visibility, description, repo, issue, feedback = completedFeedback completed}
    _ -> Left InvalidRequest


personalCredential :: GitSync.GitCreds -> Either Failure Credential
personalCredential = \case
  GitSync.PersonalToken token | not (T.null $ T.strip token) -> Right $ Personal token
  (GitSync.PersonalToken{}; GitSync.AppInstallation{}) -> Left NativeUnavailable


newtype PublishedFix = PublishedFix Receipt


publicationReceipt :: PublishedFix -> Receipt
publicationReceipt (PublishedFix receipt) = receipt


data GitPublication :: Effect where
  PublishFix :: Request -> Credential -> (Stage -> m (Either Failure ())) -> (Receipt -> m (Either Failure ())) -> GitPublication m (Either Failure PublishedFix)


type instance DispatchOf GitPublication = 'Dynamic


makeEffect ''GitPublication


runGitPublicationReal :: (HTTP.HTTP :> es, IOE :> es) => Manager -> Maybe ArtifactStore -> Maybe FilePath -> Eff (GitPublication ': es) a -> Eff es a
runGitPublicationReal manager store githubCli = interpret \env -> \case
  PublishFix request@Request{artifacts, explanation} credential authorize validate -> localSeqUnlift env \unlift -> withSeqEffToIO \runInIO -> case (store, githubCli) of
    (Just configured, Just github) -> do
      outcome <- tryAny $ Timeout.timeout (480 * 1000000) $ do
        published <- Native.publish configured github credential artifacts explanation (contextFor request Prepare) (runInIO . unlift . authorize)
        case published of
          Left failure -> pure $ Left failure
          Right receipt | validReceipt request receipt -> runInIO $ runExceptT do
            ExceptT $ confirmRemote request credential receipt
            ExceptT $ unlift $ validate receipt
            pure $ PublishedFix receipt
          _ -> pure $ Left InvalidReceipt
      pure $ case outcome of Left _ -> Left ProtocolFailure; Right Nothing -> Left DeadlineExceeded; Right (Just result) -> result
    _ -> pure $ Left NotConfigured
  where
    confirmRemote :: HTTP.HTTP :> es => Request -> Credential -> Receipt -> Eff es (Either Failure ())
    confirmRemote request@Request{artifacts, target, visibility, repo = slug} credential receipt = runExceptT do
      let (token, installation) = (credentialToken credential, case credential of Installation _ -> True; Personal _ -> False)
      conn <- hoistEither $ first (const InvalidRequest) $ Git.mkGitConn manager Git.GitHub Nothing token
      repo <- hoistEither $ case T.splitOn "/" slug of
        [owner, name] -> Right $ Git.RepoRef owner name target
        _ -> Left InvalidRequest
      access <- ExceptT $ first (const GitHubFailure) <$> Git.getRepositoryAccess conn repo
      unless (access.visibility == visibility) $ hoistEither $ Left VisibilityChanged
      -- An App installation token is reported no repository role; see Native.publish.
      unless (access.permissions.push || installation) $ hoistEither $ Left AccessRevoked
      remote <- ExceptT $ first (const GitHubFailure) <$> Git.getPublicationPullRequest conn repo receipt.number
      let context = publication request
          sameRepo = (== T.toCaseFold slug) . T.toCaseFold
      unless
        ( all sameRepo [access.fullName, remote.head.repo.fullName, remote.base.repo.fullName]
            && remote.number
            == receipt.number
            && T.toCaseFold remote.htmlUrl
            == T.toCaseFold receipt.url
            && remote.head.ref
            == context.branch
            && remote.base.ref
            == target
            && remote.state
            == receipt.state
            && remote.draft
            == receipt.draft
            && (remote.state == Open || remote.merged == Just True)
        )
        $ hoistEither
        $ Left PullRequestChanged
      forward <- if remote.merged == Just True then pure True else ExceptT $ first (const GitHubFailure) <$> Git.descends conn repo (revisionText artifacts.result.base) remote.base.sha
      unless (remote.head.sha == revisionText artifacts.result.head && forward) $ hoistEither $ Left SourceChanged
      unless (Artifacts.ownsBody context.description (fromMaybe "" remote.body)) $ hoistEither $ Left InvalidReceipt


runGitPublicationTest :: (Request -> Either Failure Receipt) -> Eff (GitPublication ': es) a -> Eff es a
runGitPublicationTest respond = interpret \env -> \case
  PublishFix request _ authorize validate -> localSeqUnlift env \unlift -> runExceptT do
    receipt <- hoistEither $ respond request
    ExceptT $ unlift $ authorize Prepare
    unless (validReceipt request receipt) $ hoistEither $ Left InvalidReceipt
    ExceptT $ unlift $ authorize Complete
    ExceptT $ unlift $ validate receipt
    pure $ PublishedFix receipt


-- | The pull request a request publishes: its branch, title, labels, and the body Monoscope owns, below which
-- other tools may only append.
publication :: Request -> Authorization
publication request = contextFor request Complete


contextFor :: Request -> Stage -> Authorization
contextFor Request{artifacts, explanation, target, visibility, description, repo, issue, feedback} stage =
  let result = artifacts.result
   in Authorization result.projectId result.runId result.head explanation.source (show (hashlazy (AE.encode $ Map.toAscList explanation.files) :: Digest SHA256)) (maybe (Artifacts.fixBranch result) (.branch) feedback) target repo visibility (Artifacts.publicationTitle issue.service result.summary) (T.strip $ T.replace "\r\n" "\n" description) [Artifacts.severityLabel issue] ((\f -> (fromIntegral f.number, f.head, f.marker)) <$> feedback) stage


validReceipt :: Request -> Receipt -> Bool
validReceipt request receipt =
  let context = publication request
   in receipt.number > 0 && receipt.head == context.head && receipt.source == context.source && receipt.mediaSha256 == context.mediaSha256 && T.toLower receipt.url == T.toLower ("https://github.com/" <> context.repo <> "/pull/" <> show receipt.number)
