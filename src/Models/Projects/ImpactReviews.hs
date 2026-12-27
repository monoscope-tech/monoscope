module Models.Projects.ImpactReviews (
  ReviewState (..),
  ReviewId,
  ReviewRun (..),
  ReviewSettings (..),
  ProofCheck (..),
  ReviewSettingsForm (..),
  ReviewTrigger (..),
  defaultReviewTrigger,
  PullRequestState (..),
  pullRequestEvent,
  askedFor,
  Reception (..),
  answered,
  PullRequestEvent (..),
  Ask (..),
  Command (..),
  CommentRequest (..),
  receiveEvent,
  reviewingProject,
  pendingReviews,
  installationLinked,
  receiveWithComment,
  parsePullRequest,
  decodeEvent,
  decodeComment,
  parseAsk,
  mentions,
  EventDecodeError (..),
  recordFailure,
  getRun,
  workspaceNeeded,
  baseWorkspaceNeeded,
  pendingBuilds,
  liveFixes,
  claimRun,
  Lease,
  leasedRun,
  reviewClaim,
  routineMissingError,
  retryRoutineBlockedRuns,
  announceReviewWorker,
  reviewWorkerRunning,
  currentRun,
  ownsRun,
  saveResult,
  finishRun,
  releaseRun,
  repositorySettings,
  runSettings,
  updateSettings,
  latestRuns,
  retryRun,
  queueSetupRun,
  markSetupTried,
  setupOnly,
  setupTarget,
  workspaceBase,
  proofRequested,
  supersedeRun,
  startAttempt,
  recordUsage,
  UsageTotals (..),
  usageTotals,
  UsageCost (..),
  ProjectUsage (..),
  customerUsage,
  recordCheck,
  checkShape,
  ProofEnvironment (..),
  proofEnvironments,
  enlargeChecks,
  parseTestCredentials,
  CredentialsError (..),
  credentialsErrorText,
  setTestCredentials,
  testCredentials,
  RecordedCheck (..),
  latestChecks,
  KnowledgeEntry (..),
  priorKnowledge,
  priorRepositoryKnowledge,
  KnowledgeSource (..),
  ProofSide (..),
  ProofFormat (..),
  ProofFile (..),
  ProofAsset (..),
  proofSignedPath,
  Rating (..),
  ratingSignedPath,
  rateRun,
  setDismissal,
  saveProofs,
  trustedAssociations,
  ProofRecipe (..),
  setupDefect,
  SetupReuse (..),
  proofRecipe,
  setupVerified,
  claimOutcomesBefore,
  setupsToRecheck,
  setupSources,
  SetupTrigger (..),
  recordSetupFailure,
  PriorReview (..),
  priorReview,
  unverifiedClaims,
  carriedKey,
  proofSides,
  proofFile,
  ClaimState (..),
  ClaimProgress (..),
  advance,
  recordProgress,
  progressComment,
  lastPublished,
  setChangedPaths,
  repositoryProofs,
  regressionScript,
  DeploymentCheck (..),
  dueDeploymentCheck,
  checkAuthorized,
  recordDeploymentCheck,
  Deployment (..),
  proofSpeed,
  setProgressComment,
) where

import BackgroundJobs.Types qualified as Jobs
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isAlphaNum, isAsciiUpper, isDigit)
import Data.Effectful.AgentArtifacts qualified as Artifacts
import Data.Effectful.AgentWorkspace qualified as Workspace (Medians, Slots (..), VmShape (..))
import Data.Effectful.CodeReview qualified as Agent
import Data.Effectful.CodeReview.Types qualified as Agent (ProofMedia (..), reviewSeconds)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID qualified as UUIDEff
import Data.List (lookup)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Database.PostgreSQL.Simple.ToField (ToField)
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, (:>))
import Hasql.Interpolate qualified as HI
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Models.Apis.Issues qualified as Issues
import Models.Ids (ProjectId)
import Models.Projects.AgentUsage (ProjectUsage (..), UsageCost (..), UsageTotals (..), customerUsage)
import Models.Projects.AgentUsage qualified as Usage
import Models.Projects.ProjectApiKeys (SecretError, decryptSecret, encryptSecret)
import Pkg.DeriveUtils (UUIDId (..), WrappedEnumSC (..))
import Pkg.Git qualified as Git
import Relude hiding (Down)
import System.Types (DB)
import Web.FormUrlEncoded (FromForm)
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData (..))


-- $setup
-- >>> import Relude
-- >>> import Data.Aeson qualified as AE
-- >>> import Data.Text qualified as T
-- >>> import Data.Effectful.CodeReview qualified as Agent


data ReviewState = Queued | Reviewing | Completed | Incomplete | Superseded
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "" ReviewState


type ReviewId = UUIDId "pr_review"


data ReviewRun = ReviewRun
  { id :: ReviewId
  , threadId :: UUIDId "pr_review_thread"
  , projectId :: ProjectId
  , owner :: Text
  , repo :: Text
  , number :: Int
  , revision :: Text
  , state :: ReviewState
  , result :: Maybe AE.Value
  , error :: Maybe Text
  , commentId :: Maybe Int64
  , latestRevision :: Text
  , createdAt :: UTCTime
  , request :: Maybe Ask
  , base :: Maybe Text
  , rating :: Maybe Rating
  , dismissedBy :: Maybe Text
  , reviewUrl :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, HI.DecodeRow)


-- | Which pull requests are reviewed without being asked. Every mode accepts an ask.
data ReviewTrigger = ReadyPullRequests | AllPullRequests | WhenAsked
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToHttpApiData) via WrappedEnumSC 'Nothing "" ReviewTrigger


defaultReviewTrigger :: ReviewTrigger
defaultReviewTrigger = AllPullRequests


data ProofCheck = CheckOff | CheckReport | CheckRequired
  deriving stock (Eq, Generic, Read, Show)
  deriving (FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToHttpApiData) via WrappedEnumSC 'Nothing "Check" ProofCheck


-- | @trustedBots@: lowercase GitHub App logins (@name[bot]@) whose pull request comments steer reviews as members' do.
data ReviewSettings = ReviewSettings {owner :: Text, repo :: Text, trigger :: ReviewTrigger, includeEvidence :: Bool, trustedBots :: V.Vector Text, proofCheck :: Maybe ProofCheck, maintainFixes :: Maybe Bool, recheckProofs :: Maybe Bool}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | The settings form: the settings plus the repository's test credentials, which are write-only. An empty
-- credentials field keeps the saved ones.
data ReviewSettingsForm = ReviewSettingsForm {owner :: Text, repo :: Text, trigger :: ReviewTrigger, includeEvidence :: Bool, credentials :: Maybe Text, removeCredentials :: Maybe Bool, trustedBots :: Maybe Text, proofCheck :: Maybe ProofCheck, maintainFixes :: Maybe Bool, recheckProofs :: Maybe Bool}
  deriving stock (Generic, Show)
  deriving anyclass (FromForm)


-- | What a delivery did: queued a review, joined one already queued or running, or neither
-- (closed, not linked to any project, or a mode that waits to be asked). 'Unmapped': a connected
-- repository without a code mapping, which reviews nothing until it gets one.
data Reception = RunQueued | JoinedRun | NotReviewable | Unmapped
  deriving stock (Eq, Generic, Read, Show)
  deriving (HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "" Reception


answered :: Reception -> Bool
answered = \case RunQueued -> True; JoinedRun -> True; NotReviewable -> False; Unmapped -> False


data PullRequestState = Open | Draft | Closed
  deriving stock (Eq, Generic, Read, Show)
  deriving (HI.EncodeValue) via WrappedEnumSC 'Nothing "" PullRequestState


data Merge = Merge {commit :: Agent.Revision, branch :: Maybe Text, at :: UTCTime}
  deriving stock (Show)


-- Every delivery advances the thread, so a newer head or a closure invalidates an
-- in-flight publication even when that delivery queues nothing.
data PullRequestEvent = PullRequestEvent
  { owner :: Text
  , repo :: Text
  , installationId :: Int64
  , number :: Int
  , revision :: Text
  , base :: Text
  , updatedAt :: UTCTime
  , state :: PullRequestState
  , merge :: Maybe Merge
  -- ^ Set when the pull request closed by merging: the commit the next pull requests branch from.
  , retargeted :: Bool
  -- ^ Its base branch changed under the same head, so a verdict on that head no longer holds.
  }
  deriving stock (Generic, Show)


-- | Setup: a setup-only run that builds the repository's proof setup and leaves the pull request's review alone.
-- Dismiss and Restore set the latest finished review's proof aside, or take it back, without a new run.
data Command = Update | Review | Prove | Setup | Dismiss | Restore | Help
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" Command


-- | A request for a review: a member's @\@monoscope@ comment, or Monoscope's own for the fix pull requests
-- it opens. Its focus is untrusted guidance for the agent.
data Ask = Ask {login :: Text, command :: Command, focus :: Maybe Text, source :: Maybe Git.CommentTarget, setupRevision :: Maybe Agent.Revision}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
  deriving (HI.DecodeValue, HI.EncodeValue) via Aeson Ask


-- | A verified ask whose head revision is still unknown: comment deliveries carry no PR head.
data CommentRequest = CommentRequest {owner :: Text, repo :: Text, installationId :: Int64, number :: Int, target :: Git.CommentTarget, ask :: Ask}


newtype Repository = Repository {fullName :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake Repository


data GitHubEvent = GitHubEvent {action :: Text, repository :: Repository, installation :: Git.GitHubObjectId, number :: Int, pullRequest :: Git.PullRequest, changes :: Maybe AE.Object}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake GitHubEvent


data EventDecodeError = UnsupportedAction | InvalidPayload | NotAnAsk | UntrustedAuthor
  deriving stock (Generic, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" EventDecodeError


-- | Decode the supported wire shape and refine its coordinates at the boundary.
--
-- >>> map AE.toJSON [UnsupportedAction, InvalidPayload, NotAnAsk, UntrustedAuthor]
-- [String "unsupported_action",String "invalid_payload",String "not_an_ask",String "untrusted_author"]
--
-- >>> let body = "{\"action\":\"opened\",\"number\":1,\"installation\":{\"id\":1},\"repository\":{\"full_name\":\"acme/service\"},\"pull_request\":{\"state\":\"open\",\"draft\":false,\"changed_files\":1,\"updated_at\":\"2025-01-01T00:00:00Z\",\"base\":{\"sha\":\"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\"},\"head\":{\"sha\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\"}}}" :: Text
-- >>> fmap (\e -> (e.number, e.state)) $ decodeEvent $ encodeUtf8 body
-- Right (1,Open)
-- >>> fmap (.state) $ decodeEvent $ encodeUtf8 $ T.replace "\"draft\":false" "\"draft\":true" body
-- Right Draft
-- >>> let fixDraft headRepo = fmap (.state) $ decodeEvent $ encodeUtf8 $ T.replace "\"base\":{" "\"base\":{\"repo\":{\"full_name\":\"acme/service\"}," $ T.replace "\"head\":{" ("\"head\":{\"ref\":\"monoscope/fix/p/r/c\",\"repo\":{\"full_name\":\"" <> headRepo <> "\"},") $ T.replace "\"draft\":false" "\"draft\":true" body
-- >>> map fixDraft ["acme/service", "fork/service"]
-- [Right Open,Right Draft]
-- >>> let reject before after = either (show @Text) (const "accepted") $ decodeEvent $ encodeUtf8 $ T.replace before after body
-- >>> map (uncurry reject) [("\"number\":1", "\"number\":0"), ("\"number\":1", "\"number\":-1"), ("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "a"), ("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz"), ("acme/service", "acme")]
-- ["InvalidPayload","InvalidPayload","InvalidPayload","InvalidPayload","InvalidPayload"]
-- >>> reject "opened" "edited"
-- "UnsupportedAction"
-- >>> fmap (.retargeted) $ decodeEvent $ encodeUtf8 $ T.replace "\"action\":\"opened\"" "\"action\":\"edited\",\"changes\":{\"base\":{}}" body
-- Right True
decodeEvent :: ByteString -> Either EventDecodeError PullRequestEvent
decodeEvent body = do
  event <- first (const InvalidPayload) $ AE.eitherDecodeStrict @GitHubEvent body
  let retargeted = event.action == "edited" && any (KM.member "base") event.changes
  unless (retargeted || event.action `elem` ["opened", "synchronize", "reopened", "ready_for_review", "closed", "converted_to_draft"]) $ Left UnsupportedAction
  (owner, repo) <- repositoryName event.repository
  unless (event.number > 0) $ Left InvalidPayload
  let pr = event.pullRequest
  unless (T.length pr.head.revision == T.length pr.base.revision && all (isRight . Agent.mkRevision) [pr.head.revision, pr.base.revision]) $ Left InvalidPayload
  pure (pullRequestEvent owner repo event.installation.id event.number event.pullRequest){retargeted}


-- | The event a fetched pull request implies, as if GitHub had just delivered it. A pull request Monoscope
-- opened for a verified fix, from a branch of the same repository, is ready for review as a draft.
pullRequestEvent :: Text -> Text -> Int64 -> Int -> Git.PullRequest -> PullRequestEvent
pullRequestEvent owner repo installationId number pr = PullRequestEvent{owner, repo, installationId, number, revision = T.toLower pr.head.revision, base = T.toLower pr.base.revision, updatedAt = pr.updatedAt, state = if pr.state /= "open" then Closed else if pr.draft && not fixBranch then Draft else Open, merge, retargeted = False}
  where
    merge = do
      guard $ pr.merged == Just True
      commit <- pr.mergeCommitSha >>= rightToMaybe . Agent.mkRevision
      pure $ Merge commit pr.base.ref (fromMaybe pr.updatedAt pr.mergedAt)
    fixBranch = any (Artifacts.fixBranchPrefix `T.isPrefixOf`) pr.head.ref && isJust pr.head.repo && pr.head.repo == pr.base.repo


repositoryName :: Repository -> Either EventDecodeError (Text, Text)
repositoryName repository = case T.splitOn "/" repository.fullName of
  [owner, repo] | not (T.null owner || T.null repo) -> pure (T.toLower owner, T.toLower repo)
  _ -> Left InvalidPayload


-- | The repository and number a member names a GitHub pull request by: its URL, or @owner\/repo#number@.
--
-- >>> map parsePullRequest ["https://github.com/Acme/Shop/pull/7", " github.com/acme/shop/pull/7/files?w=1#diff ", "Acme/Shop#7"]
-- [Just ("acme","shop",7),Just ("acme","shop",7),Just ("acme","shop",7)]
-- >>> mapMaybe parsePullRequest ["7", "shop#7", "acme/shop", "acme/shop#0", "acme/shop#x", "a/b/c#7", "acme/shop?x#7", "https://github.com/acme/shop/issues/7", "https://example.com/acme/shop/pull/7"]
-- []
parsePullRequest :: Text -> Maybe (Text, Text, Int)
parsePullRequest (T.toLower . T.strip -> text) = do
  let schemeless = fromMaybe text $ asum $ map (`T.stripPrefix` text) ["https://", "http://"]
  (owner, repo, number) <- case T.splitOn "/" <$> T.stripPrefix "github.com/" schemeless of
    Just (owner : repo : "pull" : number : _) -> Just (owner, repo, T.takeWhile isDigit number)
    Just _ -> Nothing
    Nothing | (path, number) <- T.breakOn "#" text, [owner, repo] <- T.splitOn "/" path -> Just (owner, repo, T.drop 1 number)
    Nothing -> Nothing
  let name part = not (T.null part) && T.all (\c -> isAlphaNum c || c `elem` ("-_." :: String)) part
  guard $ name owner && name repo && T.length number <= 9 && T.all isDigit number
  (owner,repo,) <$> mfilter (> 0) (readMaybe $ toString number)


data CommentUser = CommentUser {login :: Text, type_ :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "type_" "type"]] CommentUser


data Comment = Comment {id :: Int64, body :: Maybe Text, path :: Maybe Text, line :: Maybe Int, user :: CommentUser}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake Comment


data CommentIssue = CommentIssue {number :: Int, pullRequest :: Maybe AE.Value}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake CommentIssue


data CommentEvent = CommentEvent {action :: Text, repository :: Repository, installation :: Git.GitHubObjectId, issue :: Maybe CommentIssue, pullRequest :: Maybe CommentIssue, comment :: Maybe Comment, review :: Maybe Comment}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake CommentEvent


-- | GitHub can label even an admin CONTRIBUTOR in a webhook. `requestReview` checks current write access.
-- Bots are ignored, so a review that quotes the command cannot trigger itself.
--
-- >>> let body = "{\"action\":\"created\",\"installation\":{\"id\":7},\"repository\":{\"full_name\":\"Acme/Service\"},\"issue\":{\"number\":4,\"pull_request\":{}},\"comment\":{\"id\":9,\"body\":\"@monoscope prove it\",\"author_association\":\"MEMBER\",\"user\":{\"login\":\"ada\",\"type\":\"User\"}}}" :: Text
-- >>> fmap (\r -> (r.owner, r.number, r.ask.command)) $ decodeComment $ encodeUtf8 body
-- Right ("acme",4,Prove)
-- >>> let reject before after = either (show @Text) (const "accepted") $ decodeComment $ encodeUtf8 $ T.replace before after body
-- >>> map (uncurry reject) [("\"User\"", "\"Bot\""), ("@monoscope prove it", "hello"), ("\"pull_request\":{}", "\"pull_request\":null"), ("created", "edited")]
-- ["UntrustedAuthor","NotAnAsk","NotAnAsk","UnsupportedAction"]
-- >>> let inline = T.replace "\"issue\":{\"number\":4,\"pull_request\":{}}" "\"pull_request\":{\"number\":4}" $ T.replace "\"id\":9," "\"id\":9,\"path\":\"src/Goals.hs\",\"line\":null," body
-- >>> map (\t -> fmap (\r -> (r.target, r.ask.command, r.ask.focus)) $ decodeComment $ encodeUtf8 $ T.replace "@monoscope prove it" t inline) ["solve this via sql instead\\r\\n@monoscope update at call site", "Thanks @monoscope, looks good"]
-- [Right (Comment Inline 9,Update,Just "src/Goals.hs\nsolve this via sql instead\r\n@monoscope update at call site"),Left NotAnAsk]
decodeComment :: ByteString -> Either EventDecodeError CommentRequest
decodeComment body = do
  event <- first (const InvalidPayload) $ AE.eitherDecodeStrict @CommentEvent body
  (owner, repo) <- repositoryName event.repository
  (number, comment, target) <- case (event.issue, event.pullRequest, event.comment, event.review) of
    (Just issue, Nothing, Just c, Nothing) -> do
      unless (isJust issue.pullRequest) $ Left NotAnAsk
      pure (issue.number, c, Git.Comment Git.Conversation c.id)
    (Nothing, Just pr, Just c, Nothing) -> pure (pr.number, c, Git.Comment Git.Inline c.id)
    (Nothing, Just pr, Nothing, Just c) -> pure (pr.number, c, Git.SubmittedReview c.id)
    _ -> Left InvalidPayload
  unless (number > 0) $ Left InvalidPayload
  unless (event.action == case target of Git.SubmittedReview{} -> "submitted"; _ -> "created") $ Left UnsupportedAction
  unless (comment.user.type_ == "User") $ Left UntrustedAuthor
  bodyText <- maybeToRight NotAnAsk comment.body
  (command, note) <- maybeToRight NotAnAsk $ parseAsk bodyText <|> ((Help, Nothing) <$ afterMention (T.stripStart bodyText))
  let location = foldMap (\path -> path <> foldMap ((":" <>) . show) comment.line <> "\n") comment.path
      -- Fences cannot trigger an ask, but may contain the exact example to prove.
      focus
        | command == Update || command == Prove && (isJust comment.path || any (`T.isInfixOf` bodyText) ["```", "~~~"]) = Just $ T.take 8000 $ location <> bodyText
        | otherwise = note
  pure CommentRequest{owner, repo, installationId = event.installation.id, number, target, ask = Ask{login = comment.user.login, command, focus, source = Just target, setupRevision = Nothing}}


-- | Associations allowed to supply unsolicited review context.
trustedAssociations :: [Text]
trustedAssociations = ["OWNER", "MEMBER", "COLLABORATOR"]


afterMention :: Text -> Maybe Text
afterMention text = do
  let (name, suffix) = T.break (`elem` (" ,:\t\r\n" :: String)) text
  guard $ T.toLower name `elem` ["@monoscope", "@monoscope-bot", "@monoscope-bot[bot]"]
  pure suffix


-- | The first @\@monoscope@ command in a comment, and any focus written after it.
--
-- >>> map parseAsk ["@monoscope review", "@Monoscope TEST", "Thanks! @monoscope prove it, and check the empty state on mobile", "@monoscope prove", "email me@monoscope.dev", "@monoscope reviewer", "@monoscope setup"]
-- [Just (Review,Nothing),Just (Prove,Nothing),Just (Prove,Just "and check the empty state on mobile"),Just (Prove,Nothing),Nothing,Nothing,Just (Setup,Nothing)]
-- >>> map parseAsk ["@Monoscope, can you prove it?", "@monoscope-bot[bot] please verify this", "@monoscope-botany prove", "@monoscope update at call site"]
-- [Just (Prove,Nothing),Just (Prove,Nothing),Nothing,Just (Update,Just "at call site")]
-- >>> map (fmap fst . parseAsk) ["@Monoscope this could be simpler", "@monoscope can you please simplify this?", "@monoscope this could be a bug", "> @monoscope simplify this", "@monoscope-botany refactor"]
-- [Just Update,Just Update,Nothing,Nothing,Nothing]
-- >>> map parseAsk ["@monoscope dismiss: the base was broken", "@monoscope restore", "@monoscope restore this proof"]
-- [Just (Dismiss,Just "the base was broken"),Just (Restore,Nothing),Just (Restore,Just "this proof")]
parseAsk :: Text -> Maybe (Command, Maybe Text)
parseAsk = listToMaybe . mapMaybe command . mentions
  where
    command (before, suffix) = do
      let next = T.dropWhile (`elem` (" ,:.!?\t\r\n" :: String))
          word = T.break (`elem` (" ,:.!?\t\r\n" :: String)) . next
          (firstWord, following) = word suffix
          (secondWord, afterSecond) = word following
          (action, trailing)
            | T.toLower firstWord `elem` ["can", "could", "would"] && T.toLower secondWord == "you" = word afterSecond
            | otherwise = (firstWord, following)
          (verb, rest) = if T.toLower action == "please" then word trailing else (action, trailing)
          suggestion = case words $ T.toLower $ T.takeWhile (`notElem` (",.!?\n" :: String)) $ next suffix of
            "this" : modal : "be" : change -> modal `elem` ["can", "could", "should"] && change `elem` [["more", "concise"], ["simpler"], ["simplified"], ["shorter"]]
            _ -> False
          updates = ["update", "fix", "change", "apply", "implement", "address", "revise", "simplify", "refactor", "replace", "rename"]
      c <-
        if T.toLower verb `elem` updates || (T.null (T.strip before) && suggestion)
          then Just Update
          else lookup (T.toLower verb) [("review", Review), ("test", Prove), ("prove", Prove), ("proof", Prove), ("verify", Prove), ("setup", Setup), ("dismiss", Dismiss), ("restore", Restore)]
      let (pronoun, more) = word rest
          note = if c == Prove && T.toLower pronoun `elem` ["it", "this"] then more else rest
      pure (c, guarded (not . T.null) $ T.take 500 $ T.strip $ next note)


-- | Each @\@monoscope@ mention in a comment's prose (not quotes or fences): the text before it and after it.
--
-- >>> map (length . mentions) ["Thanks @monoscope, looks good", "email me@monoscope.dev", "> @monoscope prove it", "```\n@monoscope prove it\n```", "@monoscope-botany prove"]
-- [1,0,0,0,0]
mentions :: Text -> [(Text, Text)]
mentions body = [(before, suffix) | (before, after) <- T.breakOnAll "@" $ unlines $ prose Nothing $ lines body, T.null before || T.last before `elem` [' ', '\n', '\t', '('], Just suffix <- [afterMention after]]
  where
    prose _ [] = []
    prose fence (row : rest)
      | Just close <- fence = prose (if close `T.isPrefixOf` trimmed then Nothing else fence) rest
      | Just start <- find (`T.isPrefixOf` trimmed) ["```", "~~~"] = prose (Just start) rest
      | ">" `T.isPrefixOf` trimmed = prose Nothing rest
      | otherwise = row : prose Nothing rest
      where
        trimmed = T.stripStart row


-- | Grant resolution, receipt, and odd-job insertion are one statement. An
-- out-of-order delivery cannot replace a newer head, and duplicates queue once.
-- A closure supersedes the revision's run unless a merge closed it under an ask; a draft in a mode that skips drafts supersedes it unless it was asked for;
-- an ask queues in every mode, replaces a finished run of the same revision and joins a queued one.
-- A queued review queues its workspace build unless one for the same project, repository and base waits;
-- a merge queues a build of its merge commit, the base of the pull requests that follow.
receiveEvent :: DB es => Maybe Ask -> PullRequestEvent -> Eff es Reception
receiveEvent request event = fst <$> receiveWithComment Nothing request event


-- | A project that has reviewed the event's pull request.
reviewingProject :: DB es => PullRequestEvent -> Eff es (Maybe ProjectId)
reviewingProject event = fmap (\(HI.OneColumn pid) -> pid) <$> Hasql.interpOne [HI.sql| SELECT project_id FROM projects.pr_review_threads WHERE owner = #{event.owner} AND repo = #{event.repo} AND number = #{event.number} ORDER BY event_at DESC LIMIT 1 |]


-- | Whether any project connected the installation. GitHub signs deliveries for every one, connected or not.
installationLinked :: DB es => Int64 -> Eff es Bool
installationLinked installationId =
  fromMaybe False <$> Hasql.interpScalar [HI.sql| SELECT EXISTS (SELECT 1 FROM projects.git_credentials WHERE host = 'github' AND api_base IS NULL AND installation_id = #{installationId}) |]


-- | The reviews a pull request's current head waits for.
pendingReviews :: DB es => PullRequestEvent -> Eff es [ReviewRun]
pendingReviews event =
  Hasql.interp @[HI.OneColumn ReviewId]
    [HI.sql| SELECT r.id FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
      WHERE t.owner = #{event.owner} AND t.repo = #{event.repo} AND t.number = #{event.number} AND r.revision = #{event.revision} AND r.state IN (#{Queued}, #{Reviewing}) |]
    >>= fmap catMaybes
    . traverse (getRun . HI.getOneColumn)


-- | 'receiveEvent' with the comment that will show the result. @only@ keeps the event to one of the projects that map the repository.
receiveWithComment :: DB es => Maybe ProjectId -> Maybe Ask -> PullRequestEvent -> Eff es (Reception, Maybe Int64)
receiveWithComment only request event =
  fromMaybe (NotReviewable, Nothing)
    <$> Hasql.interpOne
      ( [HI.sql|WITH eligible AS (
    SELECT DISTINCT m.project_id, CASE WHEN s.enabled IS FALSE THEN #{WhenAsked} ELSE coalesce(s.trigger, #{defaultReviewTrigger}) END AS trigger FROM projects.code_mappings m
    JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = m.project_id
    LEFT JOIN projects.pr_review_settings s ON s.project_id = m.project_id AND s.owner = lower(m.owner) AND s.repo = lower(m.repo)
    WHERE c.host = 'github' AND c.api_base IS NULL AND c.installation_id = #{event.installationId}
      AND lower(m.owner) = #{event.owner} AND lower(m.repo) = #{event.repo}
      AND (#{only}::uuid IS NULL OR m.project_id = #{only})
  ), threads AS (
    INSERT INTO projects.pr_review_threads AS t (project_id, owner, repo, number, latest_revision, event_at, merge_commit, merge_branch, merged_at)
    SELECT project_id, #{event.owner}, #{event.repo}, #{event.number}, #{event.revision}, #{event.updatedAt}, #{commit}, #{branch}, #{mergedAt} FROM eligible
    ON CONFLICT (project_id, owner, repo, number) DO UPDATE
      SET latest_revision = EXCLUDED.latest_revision, event_at = EXCLUDED.event_at,
          merge_commit = coalesce(EXCLUDED.merge_commit, t.merge_commit), merge_branch = coalesce(EXCLUDED.merge_branch, t.merge_branch),
          merged_at = coalesce(EXCLUDED.merged_at, t.merged_at)
      WHERE t.event_at <= EXCLUDED.event_at
    RETURNING id, project_id, owner, repo, comment_id
  ), decided AS (
    SELECT t.id,
      #{event.state} = #{Closed} OR (#{event.state} = #{Draft} AND e.trigger = #{ReadyPullRequests} AND #{request}::jsonb IS NULL) AS stop,
      #{event.state} <> #{Closed} AND (#{request}::jsonb IS NOT NULL OR (#{event.state} = #{Open} AND e.trigger <> #{WhenAsked}) OR e.trigger = #{AllPullRequests} OR (#{event.retargeted} AND EXISTS (
        SELECT 1 FROM projects.pr_review_runs r WHERE r.thread_id = t.id AND r.revision = #{event.revision} AND r.state <> #{Superseded}))) AS queue
    FROM threads t JOIN eligible e ON e.project_id = t.project_id
  ), runs AS (
    INSERT INTO projects.pr_review_runs (thread_id, revision, state, request, base)
    SELECT id, #{event.revision}, CASE WHEN queue THEN #{Queued} ELSE #{Superseded} END, #{request}, #{event.base} FROM decided WHERE stop OR queue
    ON CONFLICT (thread_id, revision) DO UPDATE SET request = coalesce(EXCLUDED.request, CASE WHEN projects.pr_review_runs.request->>'command' <> 'setup' THEN projects.pr_review_runs.request END), base = CASE WHEN EXCLUDED.state = #{Superseded} THEN projects.pr_review_runs.base ELSE EXCLUDED.base END,
      -- An ask on a running review only waits in its request: releaseRun reruns the review for it once it finishes.
      state = CASE WHEN projects.pr_review_runs.state = #{Reviewing} AND EXCLUDED.state = #{Queued} THEN #{Reviewing} ELSE EXCLUDED.state END,
      -- A setup-only run leaves the pull request's review and its comment as they were. A review of another base is not reused.
      result = CASE WHEN projects.pr_review_runs.state = #{Reviewing} OR EXCLUDED.request->>'command' = 'setup'
        OR (EXCLUDED.request IS NULL AND (EXCLUDED.state = #{Superseded} OR projects.pr_review_runs.base IS NOT DISTINCT FROM EXCLUDED.base)) THEN projects.pr_review_runs.result END, error = NULL
    WHERE (EXCLUDED.state = #{Superseded} AND (projects.pr_review_runs.request IS NULL OR (#{event.state} = #{Closed} AND #{commit}::text IS NULL))) OR projects.pr_review_runs.state = #{Superseded}
      OR (EXCLUDED.request IS NOT NULL AND projects.pr_review_runs.state IN (#{Queued}, #{Reviewing}, #{Completed}, #{Incomplete}))
      OR (#{event.retargeted} AND EXCLUDED.state = #{Queued} AND projects.pr_review_runs.base IS DISTINCT FROM EXCLUDED.base)
    RETURNING id, state, thread_id, base, progress_comment_id
  ), prior AS (
    SELECT r.id FROM projects.pr_review_runs r JOIN decided d ON d.id = r.thread_id
    WHERE r.revision = #{event.revision} AND r.state = #{Queued}
  ), queued AS (
    SELECT r.id, t.project_id, t.owner, t.repo, r.base FROM runs r JOIN threads t ON t.id = r.thread_id WHERE r.state = #{Queued} AND r.id NOT IN (SELECT id FROM prior)
  )|]
          <> reviewBuilds
          <> [HI.sql|, heads AS (^{branchHeads event.owner event.repo}), merged AS (
    SELECT t.project_id FROM threads t
    WHERE #{commit}::text IS NOT NULL AND NOT EXISTS (
      SELECT 1 FROM heads h WHERE h.project_id = t.project_id AND h.merge_branch IS NOT DISTINCT FROM #{branch}::text
        AND (h.merge_commit = #{commit}::text OR (h.merged_at, h.number) > (#{mergedAt}::timestamptz, #{event.number})))
  ), superseded_base_builds AS (
    DELETE FROM background_jobs_long j USING merged e
    WHERE j.payload->>'tag' = 'PrepareBaseWorkspace' AND j.status IN ('queued', 'retry')
      AND j.payload->'contents'->>0 = e.project_id::text AND j.payload->'contents'->>1 = #{event.owner} AND j.payload->'contents'->>2 = #{event.repo}
      AND j.payload->'contents'->>3 <> #{commit}::text
      AND NOT EXISTS (SELECT 1 FROM heads h WHERE h.project_id = e.project_id AND h.merge_branch IS DISTINCT FROM #{branch}::text
        AND h.merge_commit = j.payload->'contents'->>3)
      AND NOT EXISTS (SELECT 1 FROM (^{workspaceUsers}) w
        WHERE (w.project_id, w.owner, w.repo, w.base) = (e.project_id, #{event.owner}, #{event.repo}, j.payload->'contents'->>3))
  ), base_builds AS (
    -- A merge moves the branch the next pull requests start from: build its head now, so the first of
    -- them does not wait for that build. Only repositories reviewed this week, so idle ones cost nothing.
    -- Owners, repositories and revisions are lowercased where they enter, so the payload compares verbatim.
    INSERT INTO background_jobs_long (run_at, status, payload)
    SELECT now(), 'queued', jsonb_build_object('tag', 'PrepareBaseWorkspace', 'contents', jsonb_build_array(e.project_id, #{event.owner}, #{event.repo}, #{commit}::text))
    FROM merged e
    WHERE EXISTS (SELECT 1 FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
        WHERE t.project_id = e.project_id AND t.owner = #{event.owner} AND t.repo = #{event.repo} AND r.created_at > now() - interval '7 days')
      AND NOT EXISTS (SELECT 1 FROM background_jobs_long j WHERE j.payload->>'tag' = 'PrepareBaseWorkspace' AND j.status IN ('queued', 'retry', 'locked')
        AND j.payload->'contents' = jsonb_build_array(e.project_id, #{event.owner}, #{event.repo}, #{commit}::text))
  ), jobs AS (
    INSERT INTO background_jobs_long (run_at, status, payload)
    SELECT now(), 'queued', jsonb_build_object('tag', 'ReviewPullRequest', 'contents', id) FROM queued RETURNING 1
  ) SELECT CASE WHEN EXISTS (SELECT 1 FROM jobs) THEN #{RunQueued} WHEN EXISTS (SELECT 1 FROM decided WHERE queue) THEN #{JoinedRun}
    WHEN NOT EXISTS (SELECT 1 FROM eligible) AND EXISTS (SELECT 1 FROM projects.repositories r JOIN projects.git_credentials c ON c.id = r.credential_id AND c.project_id = r.project_id
      WHERE c.host = 'github' AND c.api_base IS NULL AND c.installation_id = #{event.installationId} AND lower(r.owner) = #{event.owner} AND lower(r.repo) = #{event.repo}) THEN #{Unmapped}
    ELSE #{NotReviewable} END,
    (SELECT max(coalesce(r.progress_comment_id, t.comment_id)) FROM runs r JOIN threads t ON t.id = r.thread_id)|]
      )
  where
    commit = (.commit) <$> event.merge
    branch = event.merge >>= (.branch)
    mergedAt = (.at) <$> event.merge


-- A late webhook or a partial build can arrive after a newer merge on the same branch.
branchHeads :: Text -> Text -> HI.Sql
branchHeads owner repo =
  [HI.sql|SELECT DISTINCT ON (project_id, merge_branch) project_id, merge_branch, merge_commit, merged_at, number
    FROM projects.pr_review_threads WHERE owner = #{owner} AND repo = #{repo} AND merged_at IS NOT NULL
    ORDER BY project_id, merge_branch, merged_at DESC, number DESC|]


liveFixes :: HI.Sql
liveFixes =
  [HI.sql|SELECT f.id, f.project_id, f.setup FROM projects.issue_fix_runs f
    JOIN projects.issue_fix_jobs j ON j.run_id = f.id
    JOIN projects.issue_fix_run_access a ON a.run_id = f.id AND a.user_id = j.requested_by
    JOIN apis.ai_routine_runs r ON r.id = j.agent_run_id
    WHERE j.finished_at IS NULL AND r.status = #{Issues.RunRunning} AND r.policy_limit = #{Issues.Autonomous}|]


-- A setup recheck borrows a review's authorization, never its checkout after a merge.
setupTarget :: ReviewRun -> Maybe Agent.Revision
setupTarget run = case run.request of
  Just Ask{login = "monoscope", command = Setup, source = Nothing, setupRevision} -> setupRevision
  _ -> Nothing


workspaceBase :: ReviewRun -> Maybe Text
workspaceBase run = (Agent.revisionText <$> setupTarget run) <|> run.base


setupHead :: ReviewRun -> Text
setupHead run = maybe run.revision Agent.revisionText (setupTarget run)


workspaceBaseSql :: HI.Sql
workspaceBaseSql = [HI.sql|coalesce(r.request->>'setupRevision', r.base)|]


-- | Jobs preparing the same workspace can serve reviews and fixes. Keep repository
-- spelling exact, as it is part of the cache key. Only fixes pin a guest image.
pendingBuilds :: HI.Sql
pendingBuilds =
  -- Check a fresh build quickly, then double the polling interval up to half a minute.
  [HI.sql|SELECT *, greatest(2, least(30, extract(epoch FROM app_now() - created_at)::int)) AS delay FROM (
    SELECT t.project_id::text AS project, t.owner, t.repo, ^{workspaceBaseSql} AS base, NULL::text AS image, j.created_at,
      CASE WHEN j.status <> 'locked' THEN r.id END AS queued_review
    FROM background_jobs_long j JOIN projects.pr_review_runs r ON r.id::text = j.payload->>'contents'
    JOIN projects.pr_review_threads t ON t.id = r.thread_id
    WHERE j.payload->>'tag' = 'PrepareReviewWorkspace' AND j.status IN ('queued', 'retry', 'locked')
    UNION ALL
    SELECT payload->'contents'->>0, payload->'contents'->>1, payload->'contents'->>2, payload->'contents'->>3, NULL, created_at, NULL
    FROM background_jobs_long WHERE payload->>'tag' = 'PrepareBaseWorkspace' AND status IN ('queued', 'retry', 'locked')
    UNION ALL
    SELECT f.project_id::text, f.setup->>'owner', f.setup->>'repo', f.setup->>'base', f.setup->>'imageBuildId', j.created_at, NULL
    FROM background_jobs_long j JOIN (^{liveFixes}) f ON f.id::text = j.payload->'contents'->>1
    WHERE j.payload->>'tag' = 'PrepareFixWorkspace' AND j.status IN ('queued', 'retry', 'locked')) builds|]


reviewBuilds :: HI.Sql
reviewBuilds =
  [HI.sql|, builds AS (
    INSERT INTO background_jobs_long (run_at, status, payload)
    SELECT DISTINCT ON (q.project_id, q.owner, q.repo, coalesce(q.base, q.id::text))
      now(), 'queued', jsonb_build_object('tag', 'PrepareReviewWorkspace', 'contents', q.id) FROM queued q
    WHERE NOT EXISTS (SELECT 1 FROM (^{pendingBuilds}) b
      WHERE b.queued_review = q.id OR (b.project, b.owner, b.repo, b.base) = (q.project_id::text, q.owner, q.repo, q.base))
  )|]


-- A retry can outlive its prepared base, especially across a worker upgrade.
requeueJobs :: HI.Sql
requeueJobs =
  [HI.sql|, queued AS (
    SELECT r.id, t.project_id, t.owner, t.repo, r.base FROM resumed r JOIN projects.pr_review_threads t ON t.id = r.thread_id
  )|]
    <> reviewBuilds
    <> [HI.sql|
  INSERT INTO background_jobs_long (run_at, status, payload)
  SELECT now(), 'queued', jsonb_build_object('tag', 'ReviewPullRequest', 'contents', id) FROM queued|]


-- | Whether a review of the pull request was ever asked for, by a member or by Monoscope for its fix.
askedFor :: DB es => ProjectId -> Text -> Text -> Int -> Text -> Eff es Bool
askedFor pid owner repo number revision =
  Hasql.interpScalar
    [HI.sql|SELECT EXISTS (SELECT 1 FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
    WHERE t.owner = #{owner} AND t.repo = #{repo} AND t.number = #{number} AND t.project_id = #{pid} AND r.revision = #{revision} AND r.request IS NOT NULL)|]


getRun :: DB es => ReviewId -> Eff es (Maybe ReviewRun)
getRun rid = listToMaybe <$> selectRuns [HI.sql|r.id = #{rid}|]


-- A queued build can outlive its original review and still serve a review or a fix.
workspaceUsers :: HI.Sql
workspaceUsers =
  [HI.sql|SELECT r.id, t.project_id, t.owner, t.repo, ^{workspaceBaseSql} AS base
    FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
    WHERE r.state = #{Queued} AND r.revision = t.latest_revision
    UNION ALL SELECT NULL, project_id, setup->>'owner', setup->>'repo', setup->>'base' FROM (^{liveFixes}) f|]


workspaceNeeded :: DB es => ReviewRun -> Eff es Bool
workspaceNeeded run =
  Hasql.interpScalar
    [HI.sql|SELECT EXISTS (SELECT 1 FROM (^{workspaceUsers}) w
      WHERE w.project_id = #{run.projectId} AND w.owner = #{run.owner} AND w.repo = #{run.repo}
        AND (w.id = #{run.id} OR w.base = #{workspaceBase run}))|]


baseWorkspaceNeeded :: DB es => ProjectId -> Text -> Text -> Text -> Eff es Bool
baseWorkspaceNeeded pid owner repo revision =
  Hasql.interpScalar
    [HI.sql|SELECT coalesce(bool_or(merge_commit = #{revision}), true) OR EXISTS (
      SELECT 1 FROM (^{workspaceUsers}) w
      WHERE (w.project_id, w.owner, w.repo, w.base) = (#{pid}, #{owner}, #{repo}, #{revision}))
    FROM (^{branchHeads owner repo}) h WHERE project_id = #{pid}|]


selectRuns :: DB es => HI.Sql -> Eff es [ReviewRun]
selectRuns predicate =
  Hasql.interp
    [HI.sql|SELECT r.id, t.id, t.project_id, t.owner, t.repo, t.number::bigint, r.revision,
    r.state, r.result, r.error, t.comment_id, t.latest_revision, r.created_at, r.request, r.base, r.rating, r.dismissed_by, r.review_url
    FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
    WHERE ^{predicate}
    ORDER BY r.created_at DESC LIMIT 20|]


-- | Called every minute by a node with agent slots, so readiness can tell a queued review will run.
announceReviewWorker :: DB es => UTCTime -> Workspace.Slots -> Eff es ()
announceReviewWorker now slots =
  Hasql.interpExecute_
    [HI.sql| INSERT INTO projects.review_workers (node, agents, seen_at) VALUES (#{slots.node}, #{fromIntegral @Int @Int32 slots.agents}, #{now})
      ON CONFLICT (node) DO UPDATE SET agents = EXCLUDED.agents, seen_at = EXCLUDED.seen_at |]


-- | A worker with agent slots checked in within three minutes.
reviewWorkerRunning :: DB es => UTCTime -> Eff es Bool
reviewWorkerRunning now = Hasql.interpScalar [HI.sql| SELECT EXISTS (SELECT 1 FROM projects.review_workers WHERE agents > 0 AND seen_at > #{now} - interval '3 minutes') |]


-- | One acquisition of a review's lease, distinct from the review it executes.
data Lease = Lease ReviewRun (UUIDId "review_lease")


leasedRun :: Lease -> ReviewRun
leasedRun (Lease run _) = run


-- | Bind the worker's captured acquisition, rather than whichever claim exists at lookup time.
reviewClaim :: Lease -> Issues.EventRun -> Issues.RunClaim
reviewClaim (Lease run owner) execution = Issues.ReviewClaim run.id execution.id execution.startedAt owner


-- Keep the ownership check and its writes under the same lock as a replacement claim.
withLease :: DB es => Lease -> Tx.Transaction a -> Eff es (Maybe a)
withLease (Lease run owner) action = Hasql.transaction TxS.ReadCommitted TxS.Write do
  held <-
    Hasql.queryTx @(Maybe (HI.OneColumn Bool))
      [HI.sql|SELECT true FROM projects.pr_review_threads
      WHERE id = #{run.threadId} AND lease_owner = #{run.id} AND lease_token = #{owner} FOR UPDATE|]
  traverse (const action) held


withCurrentRun :: DB es => Lease -> Tx.Transaction a -> Eff es (Maybe a)
withCurrentRun lease@(Lease run owner) action =
  join <$> withLease lease do
    current <- Hasql.oneTx @Bool $ [HI.sql|SELECT EXISTS (|] <> Issues.currentReviewSql run.id owner <> [HI.sql|)|]
    if current then Just <$> action else pure Nothing


-- | Waiting spends no review budget. A GitHub request can take a third project slot only
-- when it leaves a spare agent on this node. Read the current ask under the admission lock.
claimRun :: DB es => Workspace.Slots -> ReviewRun -> Eff es (Maybe Lease)
claimRun slots run = Hasql.transaction TxS.ReadCommitted TxS.Write do
  let payload = Aeson $ AE.toJSON $ Jobs.ReviewPullRequest run.id
  -- Concurrent claims would each count the others' leases as free; the lock makes them take turns,
  -- and read committed gives the counting statement a snapshot taken after the lock.
  void $ Hasql.queryTx @[Text] [HI.sql|SELECT pg_advisory_xact_lock(hashtextextended('pr_review_admission', 0))::text|]
  -- An ask can replace the queued request between the job lookup and this claim.
  fmap (\(token, request, result) -> Lease run{request, result} token)
    <$> Hasql.queryTx @(Maybe (UUIDId "review_lease", Maybe Ask, Maybe AE.Value))
      [HI.sql|WITH capacity AS (
    SELECT count(*) FILTER (WHERE o.project_id = #{run.projectId}) AS active,
      #{fromIntegral @Int @Int64 slots.agents}::bigint - count(*) FILTER (WHERE o.lease_node = #{slots.node}) AS available
    FROM projects.pr_review_threads o WHERE o.id <> #{run.threadId} AND o.lease_until > now()
  ), busy AS (
    SELECT available <= 0 OR active >= CASE WHEN available > 1 AND EXISTS (
      SELECT 1 FROM projects.pr_review_runs r WHERE r.id = #{run.id}
        AND r.request->>'command' IN ('prove', 'review') AND r.request->>'source' IS NOT NULL
    ) THEN 3 ELSE 2 END AS saturated FROM capacity
  ), building AS (
    -- Proofs run in the base's prepared workspace, so a review waits while that build is pending.
    SELECT min(b.delay) AS delay FROM (^{pendingBuilds}) b
    JOIN projects.pr_review_runs r ON r.id = #{run.id}
    WHERE #{slots.prepares} AND (b.project, b.owner, b.repo, b.base) = (#{run.projectId.toText}, #{run.owner}, #{run.repo}, ^{workspaceBaseSql})
  ), leased AS (
    UPDATE projects.pr_review_threads t SET lease_owner = #{run.id}, lease_token = gen_random_uuid(), lease_node = #{slots.node}, lease_until = now() + make_interval(secs => #{fromIntegral @Int @Int32 (Agent.reviewSeconds + 300)})
    WHERE t.id = #{run.threadId} AND t.latest_revision = #{run.revision}
      AND (t.lease_until IS NULL OR t.lease_until < now()) AND NOT (SELECT saturated FROM busy) AND (SELECT delay FROM building) IS NULL
      AND EXISTS (SELECT 1 FROM projects.pr_review_runs r WHERE r.id = #{run.id} AND r.state IN (#{Queued}, #{Reviewing}, #{Incomplete}))
    RETURNING t.id, t.lease_token
  ), claimed AS (
    UPDATE projects.pr_review_runs SET state = #{Reviewing}, error = NULL
    WHERE id = #{run.id} AND thread_id IN (SELECT id FROM leased) RETURNING request, result
  ), deferred AS (
    INSERT INTO background_jobs_long (run_at, status, payload)
    -- Another run's lease is rechecked each minute: a superseded or finished holder releases it early.
    SELECT CASE WHEN t.lease_until > now() AND t.lease_owner <> r.id THEN least(t.lease_until, now() + interval '1 minute') + interval '1 second'
      WHEN t.lease_until > now() THEN now() + interval '1 second' ELSE now() + make_interval(secs => coalesce((SELECT delay FROM building), 15)) END, 'queued', #{payload}
    FROM projects.pr_review_threads t JOIN projects.pr_review_runs r ON r.thread_id = t.id
    WHERE r.id = #{run.id} AND t.latest_revision = r.revision AND (t.lease_until > now() OR (SELECT saturated FROM busy) OR (SELECT delay FROM building) IS NOT NULL)
      AND r.state IN (#{Queued}, #{Reviewing}, #{Incomplete}) AND NOT EXISTS (SELECT 1 FROM claimed)
    RETURNING id
  ) SELECT lease_token, request, result FROM leased CROSS JOIN claimed|]


currentRun :: DB es => Lease -> Eff es Bool
currentRun lease = isJust <$> withCurrentRun lease pass


-- | Cleanup still belongs to an expired or revoked claim until a replacement takes it.
ownsRun :: DB es => Lease -> Eff es Bool
ownsRun lease = isJust <$> withLease lease pass


saveResult :: (AE.ToJSON a, DB es) => Lease -> a -> Eff es ()
saveResult lease@(Lease run _) result = void $ withCurrentRun lease $ Hasql.executeTx [HI.sql|UPDATE projects.pr_review_runs SET result = #{Aeson $ AE.toJSON result} WHERE id = #{run.id}|]


-- | Completes a run with the comment it published and the full review's address, which a later
-- dismissal needs to redraw the same comment.
finishRun :: DB es => Lease -> Maybe (Int64, Text) -> Eff es ()
finishRun lease@(Lease run owner) published =
  void
    $ withCurrentRun lease
    $ Hasql.executeTx
      [HI.sql|WITH finished AS (UPDATE projects.pr_review_runs SET state = #{Completed},
      finished_at = CASE WHEN #{setupOnly run} AND result IS NOT NULL THEN finished_at ELSE now() END,
      setup_finished_at = CASE WHEN #{setupOnly run} THEN now() ELSE setup_finished_at END,
      review_url = CASE WHEN #{setupOnly run} THEN review_url ELSE #{snd <$> published} END,
      review_request = CASE WHEN #{setupOnly run} THEN review_request ELSE #{run.request} END
    WHERE id = #{run.id} AND state = #{Reviewing} RETURNING id, thread_id, revision, CASE WHEN NOT #{setupOnly run} THEN result END AS result),
    remembered AS (
      INSERT INTO projects.pr_review_knowledge
        (run_id, project_id, owner, repo, service, revision, summary, evidence_keys, window_start, window_end, evidence)
      SELECT f.id, t.project_id, t.owner, t.repo, note->>'service', f.revision, note->>'summary',
        ARRAY(SELECT jsonb_array_elements_text(note->'evidenceKeys')),
        (f.result->>'windowStart')::timestamptz, (f.result->>'windowEnd')::timestamptz,
        coalesce((SELECT jsonb_agg(e #- '{queryResult,dataset}') FROM jsonb_array_elements(f.result->'evidence') e
          WHERE e->>'key' IN (SELECT jsonb_array_elements_text(note->'evidenceKeys'))), '[]'::jsonb)
      FROM finished f JOIN projects.pr_review_threads t ON t.id = f.thread_id,
        LATERAL jsonb_array_elements(CASE WHEN jsonb_typeof(f.result->'knowledge') = 'array'
          THEN f.result->'knowledge' ELSE '[]'::jsonb END) note
      WHERE NOT EXISTS (SELECT 1 FROM projects.pr_review_knowledge k
        WHERE k.run_id = f.id AND k.service = note->>'service' AND k.summary = note->>'summary'
          AND k.window_end = (f.result->>'windowEnd')::timestamptz)
    )
    UPDATE projects.pr_review_threads SET comment_id = coalesce(#{fst <$> published}, comment_id)
    WHERE id IN (SELECT thread_id FROM finished) AND lease_owner = #{run.id} AND lease_token = #{owner}|]


recordFailure :: DB es => Lease -> Text -> Eff es ()
recordFailure lease@(Lease run _) err = void $ withLease lease $ Hasql.executeTx [HI.sql|UPDATE projects.pr_review_runs SET error = #{err} WHERE id = #{run.id}|]


releaseRun :: DB es => Lease -> Eff es ()
releaseRun lease@(Lease run _) = void $ withLease lease do
  Hasql.executeTx
    [HI.sql|WITH released AS (UPDATE projects.pr_review_threads SET lease_owner = NULL, lease_token = NULL, lease_until = NULL
    WHERE id = #{run.threadId} RETURNING latest_revision)
    UPDATE projects.pr_review_runs SET state = CASE
      WHEN revision <> (SELECT latest_revision FROM released) THEN #{Superseded}
      WHEN state = #{Reviewing} THEN #{Incomplete} ELSE state END,
      error = coalesce(error, CASE WHEN state = #{Reviewing} THEN 'Review interrupted before publication; rerun when ready' ELSE NULL END)
    WHERE id = #{run.id}|]
  -- A new request or base may have joined an attempt that failed. Only the worker releasing this lease can queue it.
  Hasql.executeTx
    $ [HI.sql|WITH resumed AS (
      UPDATE projects.pr_review_runs SET state = #{Queued}, error = NULL,
        result = CASE WHEN request->>'command' = 'setup' THEN result END
      WHERE id = #{run.id} AND state IN (#{Completed}, #{Incomplete})
        AND ((request IS NOT NULL AND jsonb_strip_nulls(request) IS DISTINCT FROM jsonb_strip_nulls(#{run.request}::jsonb)) OR base IS DISTINCT FROM #{run.base}) RETURNING id, thread_id, base
    )|]
    <> requeueJobs
  -- A joined ask is queued above and takes precedence over the retained request.
  when (setupOnly run)
    $ Hasql.executeTx
      [HI.sql|UPDATE projects.pr_review_runs SET request = review_request
      WHERE id = #{run.id} AND state = #{Completed} AND result IS NOT NULL AND request->>'command' = 'setup'
        AND NOT EXISTS (SELECT 1 FROM apis.ai_routine_runs r
          WHERE r.project_id = #{run.projectId} AND r.source = #{Issues.TriggeredRun $ Issues.PullRequestReview run.id}
            AND r.status = #{Issues.RunRunning})|]


repositorySettings :: DB es => ProjectId -> Eff es [ReviewSettings]
repositorySettings pid =
  Hasql.interp
    -- Unsaved evidence follows visibility: a private repository's readers already have access,
    -- so its comments carry production aggregates. A public one gets links only, whatever was
    -- saved while it was private: its comments are readable by anyone.
    [HI.sql|SELECT DISTINCT lower(m.owner), lower(m.repo), CASE WHEN s.enabled IS FALSE THEN #{WhenAsked} ELSE coalesce(s.trigger, #{defaultReviewTrigger}) END,
      coalesce(s.include_evidence, bool_or(r.private) OVER w, false) AND bool_or(r.private) OVER w IS NOT FALSE, coalesce(s.trusted_bots, '{}'), s.proof_check, s.maintain_fixes, s.recheck_proofs
    FROM projects.code_mappings m JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = m.project_id
    LEFT JOIN projects.pr_review_settings s ON s.project_id = m.project_id AND s.owner = lower(m.owner) AND s.repo = lower(m.repo)
    LEFT JOIN projects.repositories r ON r.project_id = m.project_id AND r.host = c.host AND r.api_base IS NOT DISTINCT FROM c.api_base AND lower(r.owner) = lower(m.owner) AND lower(r.repo) = lower(m.repo)
    WHERE m.project_id = #{pid} AND c.host = 'github' AND c.api_base IS NULL AND c.installation_id IS NOT NULL
    WINDOW w AS (PARTITION BY lower(m.owner), lower(m.repo))
    ORDER BY lower(m.owner), lower(m.repo)|]


-- | The settings of the repository @run@ reviews, when it still has a mapping.
runSettings :: DB es => ReviewRun -> Eff es (Maybe ReviewSettings)
runSettings run = find (\s -> s.owner == run.owner && s.repo == run.repo) <$> repositorySettings run.projectId


updateSettings :: DB es => ProjectId -> ReviewSettings -> Eff es ()
updateSettings pid settings =
  Hasql.interpExecute_
    [HI.sql|INSERT INTO projects.pr_review_settings (project_id, owner, repo, trigger, enabled, include_evidence, trusted_bots, proof_check, maintain_fixes, recheck_proofs)
    SELECT #{pid}, #{settings.owner}, #{settings.repo}, #{settings.trigger}, #{settings.trigger /= WhenAsked}, #{settings.includeEvidence}, #{settings.trustedBots}, coalesce(#{settings.proofCheck}, #{CheckOff}), coalesce(#{settings.maintainFixes}, false), coalesce(#{settings.recheckProofs}, false)
    WHERE EXISTS (SELECT 1 FROM projects.code_mappings WHERE project_id = #{pid} AND lower(owner) = #{settings.owner} AND lower(repo) = #{settings.repo})
    ON CONFLICT (project_id, owner, repo) DO UPDATE SET trigger = EXCLUDED.trigger, enabled = EXCLUDED.enabled, include_evidence = EXCLUDED.include_evidence, trusted_bots = EXCLUDED.trusted_bots, proof_check = coalesce(#{settings.proofCheck}, pr_review_settings.proof_check), maintain_fixes = coalesce(#{settings.maintainFixes}, pr_review_settings.maintain_fixes), recheck_proofs = coalesce(#{settings.recheckProofs}, pr_review_settings.recheck_proofs)|]


latestRuns :: DB es => ProjectId -> Eff es [ReviewRun]
latestRuns pid = selectRuns [HI.sql|t.project_id = #{pid}|]


retryRun :: DB es => ProjectId -> ReviewId -> Eff es ()
retryRun pid rid =
  Hasql.interpExecute_
    $ [HI.sql|WITH resumed AS (UPDATE projects.pr_review_runs r SET state = #{Queued}, result = NULL, error = NULL, rating = NULL, rated_at = NULL,
      request = CASE WHEN r.request->>'command' = 'setup' THEN r.review_request ELSE r.request END
      FROM projects.pr_review_threads t WHERE r.id = #{rid} AND r.thread_id = t.id AND t.project_id = #{pid}
        AND r.revision = t.latest_revision AND (t.lease_until IS NULL OR t.lease_until < now())
      RETURNING r.id, r.thread_id, r.base)|]
    <> requeueJobs


-- Repository-wide proofs run without service access and cannot save a shared setup.
setupRepositories :: HI.Sql
setupRepositories =
  [HI.sql|SELECT m.project_id, lower(m.owner), lower(m.repo)
    FROM projects.code_mappings m JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = m.project_id
    WHERE m.service IS NOT NULL AND c.host = 'github' AND c.api_base IS NULL AND c.installation_id IS NOT NULL|]


setupSources :: DB es => ProjectId -> Text -> Text -> Eff es [ReviewRun]
setupSources pid owner repo =
  selectRuns
    [HI.sql|
  t.project_id = #{pid} AND t.owner = #{owner} AND t.repo = #{repo}
  AND r.revision = t.latest_revision AND r.state = #{Completed}
  AND (t.lease_until IS NULL OR t.lease_until < now())
  AND (t.project_id, t.owner, t.repo) IN (^{setupRepositories})|]


data SetupTrigger = AfterReview | AfterMerge Agent.Revision | WorkerUpgrade Text Agent.Revision


-- A saved browser setup that could not be revalidated gets another attempt the next day.
workerRecheck :: Maybe Text -> HI.Sql
workerRecheck worker =
  [HI.sql|(stage >= 3 OR good_setup IS NOT NULL) AND good_worker IS DISTINCT FROM #{worker}
    AND (rechecked_worker IS DISTINCT FROM #{worker} OR good_setup IS NOT NULL AND setup_tried_at < now() - interval '24 hours')|]


-- Mark a worker attempt in the same statement as its jobs.
queueSetupRun :: DB es => SetupTrigger -> ReviewRun -> Eff es ()
queueSetupRun trigger run = do
  let (worker, target) = case trigger of
        AfterReview -> (Nothing, Nothing)
        AfterMerge commit -> (Nothing, Just commit)
        WorkerUpgrade version commit -> (Just version, Just commit)
      revalidate = isJust target
  Hasql.interpExecute_
    $ [HI.sql|WITH needed AS (
      SELECT 1 WHERE (#{run.projectId}, #{run.owner}, #{run.repo}) IN (^{setupRepositories})
        AND (#{target}::text IS NULL OR #{worker}::text IS NOT NULL OR EXISTS (SELECT 1 FROM (^{branchHeads run.owner run.repo}) h
          WHERE h.project_id = #{run.projectId} AND h.merge_commit = #{target}))
        AND (#{revalidate} OR EXISTS (SELECT 1 FROM projects.pr_review_proof_recipes
          WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo}
            AND (failure IS NOT NULL OR stage < 4 AND (setup_tried_at IS NULL OR setup_tried_at < updated_at)))
        OR (EXISTS (SELECT 1 FROM projects.pr_review_proofs WHERE run_id = #{run.id})
          AND NOT EXISTS (SELECT 1 FROM projects.pr_review_proof_recipes WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo})))
        AND NOT EXISTS (SELECT 1 FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
          WHERE t.project_id = #{run.projectId} AND t.owner = #{run.owner} AND t.repo = #{run.repo}
            AND (r.request->>'command' = 'setup' AND r.state IN (#{Queued}, #{Reviewing})
              OR NOT #{revalidate} AND r.setup_finished_at > now() - interval '24 hours'))
        AND (#{worker}::text IS NULL OR EXISTS (SELECT 1 FROM projects.pr_review_proof_recipes
          WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo}
            AND ^{workerRecheck worker} FOR UPDATE))
    ), resumed AS (
      UPDATE projects.pr_review_runs SET state = #{Queued}, request = #{Ask "monoscope" Setup Nothing Nothing target}, error = NULL
      -- A request that changed since @run@ was read is a joined ask, which releaseRun answers instead.
      WHERE id = #{run.id} AND state = #{Completed} AND jsonb_strip_nulls(request) IS NOT DISTINCT FROM jsonb_strip_nulls(#{run.request}::jsonb) AND EXISTS (SELECT 1 FROM needed) RETURNING id, thread_id, coalesce(#{target}::text, base) AS base
    ), marked AS (
      UPDATE projects.pr_review_proof_recipes SET rechecked_worker = #{worker}, setup_tried_at = now()
      WHERE #{worker}::text IS NOT NULL AND project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo}
        AND EXISTS (SELECT 1 FROM resumed)
    )|]
    <> requeueJobs


markSetupTried :: DB es => Lease -> Eff es ()
markSetupTried lease@(Lease run _) = void $ withCurrentRun lease $ Hasql.executeTx [HI.sql|UPDATE projects.pr_review_proof_recipes SET setup_tried_at = now() WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo}|]


-- | A setup-only run: it builds the repository's proof setup and publishes nothing to the pull request.
setupOnly :: ReviewRun -> Bool
setupOnly run = ((.command) <$> run.request) == Just Setup


proofRequested :: ReviewRun -> Bool
proofRequested run = ((.command) <$> run.request) == Just Prove


-- | Why a review stopped before starting: its project had no active review routine.
routineMissingError :: Text
routineMissingError = "Activate or resume Production impact review in AI routines."


-- | Reviews that stopped only for want of the routine, on their pull request's latest commit, run
-- once it exists, so a pull request opened before the routine was installed still gets reviewed.
retryRoutineBlockedRuns :: DB es => ProjectId -> Eff es ()
retryRoutineBlockedRuns pid =
  Hasql.interp @[HI.OneColumn ReviewId]
    [HI.sql| SELECT r.id FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
      WHERE t.project_id = #{pid} AND r.revision = t.latest_revision AND r.state = #{Incomplete} AND r.error = #{routineMissingError} |]
    >>= traverse_ (retryRun pid . HI.getOneColumn)


supersedeRun :: DB es => ReviewRun -> Eff es ()
supersedeRun run = Hasql.interpExecute_ [HI.sql|UPDATE projects.pr_review_runs SET state = #{Superseded}, finished_at = now() WHERE id = #{run.id}|]


startAttempt :: DB es => Lease -> (ReviewId -> Usage.Run "pr_review") -> Text -> Text -> Eff es (Maybe (UUIDId "agent_attempt"))
startAttempt lease@(Lease run _) kind provider modelSpec = do
  authorized <- withCurrentRun lease $ unless (setupOnly run) $ Hasql.executeTx [HI.sql|UPDATE projects.pr_review_runs SET proof_progress = '[]' WHERE id = #{run.id}|]
  if isJust authorized then Usage.startAttempt run.projectId (kind run.id) provider modelSpec else pure Nothing


recordUsage :: DB es => ReviewRun -> Agent.ModelUsage -> Eff es Bool
recordUsage run = Usage.recordUsage run.projectId (Usage.Review run.id)


recordCheck :: DB es => ReviewRun -> Agent.CheckReceipt -> Eff es Bool
recordCheck run = Usage.recordCheck run.projectId (Usage.Review run.id)


-- | The repository's check VM size: 'Workspace.Large' once one of its checks ran out of memory.
checkShape :: DB es => ProjectId -> Text -> Text -> Eff es Workspace.VmShape
checkShape pid owner repo =
  bool Workspace.Standard Workspace.Large
    . maybe False HI.getOneColumn
    <$> Hasql.interpOne [HI.sql|SELECT vm_shape = 'large' FROM projects.pr_review_environments WHERE project_id = #{pid} AND owner = lower(#{owner}) AND repo = lower(#{repo})|]


-- | A repository's proof environment as setup runs and reviews left it: how far its learned setup got
-- (0 failed … 4 a browser proof passed), how fast, at which revision, its last error, and whether its
-- checks run in the large VM.
data ProofEnvironment = ProofEnvironment {owner :: Text, repo :: Text, stage :: Maybe Int16, setupSeconds :: Maybe Int32, revision :: Maybe Text, failure :: Maybe Text, large :: Bool, credentials :: Bool}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


proofEnvironments :: DB es => ProjectId -> Eff es [ProofEnvironment]
proofEnvironments pid =
  Hasql.interp
    [HI.sql|SELECT lower(coalesce(r.owner, e.owner)), lower(coalesce(r.repo, e.repo)), r.stage, r.setup_seconds, r.revision, r.failure, coalesce(e.vm_shape = 'large', false), e.test_credentials IS NOT NULL
    FROM (SELECT * FROM projects.pr_review_proof_recipes WHERE project_id = #{pid}) r
    FULL JOIN (SELECT * FROM projects.pr_review_environments WHERE project_id = #{pid}) e ON e.owner = lower(r.owner) AND e.repo = lower(r.repo)|]


-- | Test-mode credentials a repository's proofs export to their setup (a Stripe test key, a sandbox Auth0
-- tenant): one @KEY=value@ per line, keys as environment variable names. Values are encrypted at rest, reach
-- only the proof VMs of pull requests from the repository itself, and are redacted from the setup logs the agent reads.
--
-- >>> parseTestCredentials "STRIPE_KEY=sk_test_1\n\n AUTH0_DOMAIN = dev.example.com\n"
-- Right [("STRIPE_KEY","sk_test_1"),("AUTH0_DOMAIN","dev.example.com")]
-- >>> map (first credentialsErrorText . parseTestCredentials) ["lower=1", "KEY", T.unlines (replicate 21 "A=1")]
-- [Left "Line 1: use KEY=value with an upper-case variable name",Left "Line 1: use KEY=value with an upper-case variable name",Left "Enter at most 20 credentials"]
parseTestCredentials :: Text -> Either CredentialsError [(Text, Text)]
parseTestCredentials raw = do
  pairs <- traverse line $ filter (not . T.null . T.strip . snd) $ zip [1 ..] $ lines raw
  if length pairs > 20 then Left TooManyCredentials else Right pairs
  where
    line (n, text) = case T.breakOn "=" text of
      (key, value)
        | Just v <- T.stripPrefix "=" value, let k = T.strip key, T.all (\c -> isAsciiUpper c || isDigit c || c == '_') k, maybe False (not . isDigit . fst) (T.uncons k), T.length v <= 4096 -> Right (k, T.strip v)
      _ -> Left $ MalformedLine n


data CredentialsError = MalformedLine Int | TooManyCredentials | Unsealable SecretError | Unreadable Text
  deriving stock (Eq, Show)


credentialsErrorText :: CredentialsError -> Text
credentialsErrorText = \case
  MalformedLine n -> "Line " <> show n <> ": use KEY=value with an upper-case variable name"
  TooManyCredentials -> "Enter at most 20 credentials"
  Unsealable err -> "Credentials could not be encrypted: " <> show err
  Unreadable err -> "Saved credentials could not be decrypted: " <> err


-- | Replaces a repository's test credentials; 'Nothing' removes them.
setTestCredentials :: (DB es, UUIDEff.UUIDEff :> es) => ByteString -> ProjectId -> Text -> Text -> Maybe [(Text, Text)] -> Eff es (Either CredentialsError ())
setTestCredentials key pid owner repo credentials =
  traverse (encryptSecret key . toStrict . AE.encode) credentials >>= \sealing -> case sequence sealing of
    Left err -> pure $ Left $ Unsealable err
    Right sealed ->
      Right
        <$> Hasql.interpExecute_
          [HI.sql|INSERT INTO projects.pr_review_environments (project_id, owner, repo, test_credentials) VALUES (#{pid}, lower(#{owner}), lower(#{repo}), #{sealed})
          ON CONFLICT (project_id, owner, repo) DO UPDATE SET test_credentials = EXCLUDED.test_credentials|]


testCredentials :: DB es => ByteString -> ProjectId -> Text -> Text -> Eff es (Either CredentialsError [(Text, Text)])
testCredentials key pid owner repo =
  maybe (Right []) open
    . (>>= HI.getOneColumn)
    <$> Hasql.interpOne [HI.sql|SELECT test_credentials FROM projects.pr_review_environments WHERE project_id = #{pid} AND owner = lower(#{owner}) AND repo = lower(#{repo})|]
  where
    open sealed = first (Unreadable . show) (decryptSecret key sealed) >>= first (Unreadable . toText) . AE.eitherDecodeStrict


-- | What a repository's checks learned: one ran out of memory, so later ones get the large VM.
enlargeChecks :: DB es => ProjectId -> Text -> Text -> Eff es ()
enlargeChecks pid owner repo =
  Hasql.interpExecute_
    [HI.sql|INSERT INTO projects.pr_review_environments (project_id, owner, repo, vm_shape) VALUES (#{pid}, lower(#{owner}), lower(#{repo}), 'large')
    ON CONFLICT (project_id, owner, repo) DO UPDATE SET vm_shape = 'large'|]


usageTotals :: DB es => ProjectId -> Eff es [UsageTotals "pr_review"]
usageTotals = Usage.usageTotals Usage.Reviews


data Deployment = Deployment {claim :: Text, traces :: Int64, fault :: Agent.ProofFault}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)
  deriving (HI.DecodeValue) via Aeson Deployment


data RecordedCheck = RecordedCheck {runId :: ReviewId, receipt :: Aeson Agent.CheckReceipt, deployment :: Maybe Deployment}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


latestChecks :: DB es => ProjectId -> Eff es [RecordedCheck]
latestChecks pid =
  Hasql.interp
    [HI.sql|
  SELECT c.run_id, c.receipt,
      CASE WHEN p.recheck_id IS NOT NULL THEN jsonb_build_object('claim',p.script->>'claim','traces',p.recheck_traces,'fault',p.recheck_fault) END
  FROM projects.pr_review_checks c LEFT JOIN projects.pr_review_proofs p ON p.recheck_id = c.id AND p.run_id = c.run_id
  WHERE c.project_id = #{pid} AND c.run_id IN (
    SELECT r.id FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
    WHERE t.project_id = #{pid} ORDER BY r.created_at DESC LIMIT 20)
  ORDER BY c.created_at, c.id
|]


data KnowledgeSource = ReviewSource ReviewId | FixSource (UUIDId "issue_fix")
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
  deriving (HI.DecodeValue) via Aeson KnowledgeSource


data KnowledgeEntry = KnowledgeEntry
  { source :: KnowledgeSource
  , revision :: Text
  , service :: Text
  , summary :: Text
  , evidenceKeys :: V.Vector Text
  , windowStart :: UTCTime
  , windowEnd :: UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON, HI.DecodeRow)


-- Evidence snapshots survive reruns replacing the original review result.
priorKnowledge :: DB es => ReviewRun -> Text -> Eff es [KnowledgeEntry]
priorKnowledge run = priorRepositoryKnowledge run.projectId (Git.RepoRef run.owner run.repo run.revision)


priorRepositoryKnowledge :: DB es => ProjectId -> Git.RepoRef -> Text -> Eff es [KnowledgeEntry]
priorRepositoryKnowledge pid ref service =
  Hasql.interp
    [HI.sql|
  SELECT jsonb_build_object('tag', CASE WHEN run_id IS NULL THEN 'FixSource' ELSE 'ReviewSource' END, 'contents', coalesce(run_id, fix_run_id)), revision, service, summary, evidence_keys, window_start, window_end
  FROM projects.pr_review_knowledge
  WHERE project_id = #{pid} AND owner = #{ref.owner} AND repo = #{ref.repo} AND service = #{service}
  ORDER BY created_at DESC, id LIMIT 20
|]


-- | Metadata of one recorded side; the media stays in the database until a viewer asks. Each
-- screenshot carries its label and pixel width, read from its PNG header.
data ProofSide = ProofSide {key :: Text, side :: Agent.RevisionSide, revision :: Text, exitCode :: Maybe Int32, fault :: Maybe Agent.ProofFault, timing :: Maybe (Aeson Workspace.Medians), browser :: Bool, chapters :: Aeson [(Double, Text)], shots :: Aeson [(Text, Maybe Int)]}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


data ProofFormat = Gif | Mp4 | Cast
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (FromHttpApiData, HI.EncodeValue, ToHttpApiData) via WrappedEnumSC 'Nothing "" ProofFormat


-- | A side's recording in one format, or one of its numbered screenshots.
data ProofAsset = Recording ProofFormat | Screenshot Int16
  deriving stock (Eq, Show)


-- | One recorded side of a proof, named like @proof-2-head.mp4@, or a screenshot numbered from one
-- like @proof-2-head-1.png@.
--
-- >>> parseUrlPiece @ProofFile "proof-2-head.mp4" == Right (ProofFile "proof-2" Agent.Head (Recording Mp4))
-- True
-- >>> parseUrlPiece @ProofFile "proof-2-base-3.png" == Right (ProofFile "proof-2" Agent.Base (Screenshot 3))
-- True
-- >>> map toUrlPiece [ProofFile "proof-1" Agent.Base (Recording Gif), ProofFile "proof-1" Agent.Head (Screenshot 2)]
-- ["proof-1-base.gif","proof-1-head-2.png"]
-- >>> map (isLeft . parseUrlPiece @ProofFile) ["proof-1-side.gif", "proof-1-head.png", "proof-1-head-2.gif", "proof-1-head-5.png", "proof-x-head.gif", "proof-1"]
-- [True,True,True,True,True,True]
data ProofFile = ProofFile {key :: Text, side :: Agent.RevisionSide, asset :: ProofAsset}
  deriving stock (Eq, Show)


instance ToHttpApiData ProofFile where
  toUrlPiece file = file.key <> "-" <> toUrlPiece file.side <> case file.asset of Recording format -> "." <> toUrlPiece format; Screenshot n -> "-" <> show n <> ".png"


instance FromHttpApiData ProofFile where
  parseUrlPiece piece = do
    let (stem, extension) = first (T.dropEnd 1) $ T.breakOnEnd "." piece
    (n, side, asset) <- case (T.splitOn "-" stem, extension) of
      (["proof", n, side], _) -> (n,side,) . Recording <$> parseUrlPiece extension
      (["proof", n, side, shot], "png") -> (n,side,) . Screenshot <$> parseUrlPiece shot
      _ -> Left "Not a proof file"
    unless (not (T.null n) && T.all isDigit n && case asset of Screenshot i -> i `elem` [1 .. 4]; Recording _ -> True) $ Left "Not a proof file"
    ProofFile ("proof-" <> n) <$> parseUrlPiece side <*> pure asset


-- | Whether a proof's setup replayed the repository's saved recipe byte for byte, the measure of
-- how deterministic proofs are.
data SetupReuse = NoSetup | Reused | Changed
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.ToJSON, HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "" SetupReuse


-- | Stores one proof's recordings, all sides or none, under the run's next unused key. Only the run
-- holding the review lease can record, so a superseded attempt cannot add media. When @learns@, the setup
-- behind a successful head recording becomes the repository's saved recipe.
saveProofs :: DB es => Lease -> UUIDId "agent_attempt" -> Bool -> Text -> Agent.ProofScript -> Agent.ProofFault -> NonEmpty Agent.ProofMedia -> Eff es (Either Text (Text, SetupReuse))
saveProofs lease@(Lease run _) attempt learns worker script fault sides =
  fromMaybe (Left "Review authorization is no longer available") <$> withCurrentRun lease do
    (used :: Int64, charged :: Int64, free :: Int64, prior :: Maybe Text) <-
      Hasql.oneTx
        [HI.sql|SELECT count(DISTINCT key), count(DISTINCT key) FILTER (WHERE attempt_id = #{attempt} AND fault IS DISTINCT FROM 'ours'),
          count(DISTINCT key) FILTER (WHERE attempt_id = #{attempt} AND fault = 'ours'),
          (SELECT setup FROM projects.pr_review_proof_recipes WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo})
          FROM projects.pr_review_proofs WHERE run_id = #{run.id}|]
    let key = "proof-" <> show (used + 1)
        -- Proofs Monoscope's environment could not run are not charged, up to setupRepairs per attempt.
        full = charged >= fromIntegral Agent.proofBudget && (fault /= Agent.Ours || free >= fromIntegral Agent.setupRepairs)
    stored <-
      if full
        then pure []
        else forM (toList sides) \proof ->
          Hasql.queryTx @(Maybe (HI.OneColumn Bool))
            [HI.sql|WITH saved AS (INSERT INTO projects.pr_review_proofs (run_id, attempt_id, key, side, revision, exit_code, fault, cast_bytes, gif, mp4, browser, chapters, script)
        VALUES (#{run.id}, #{attempt}, #{key}, #{proof.side}, #{proof.revision}, #{fromIntegral @Int @Int32 <$> proof.exitCode}, #{fault}, #{proof.cast}, #{proof.gif}, #{proof.mp4}, #{proof.browser}, #{Aeson proof.chapters}, #{Aeson script})
        ON CONFLICT (run_id, key, side) DO NOTHING RETURNING run_id, key, side
      ), shots AS (
        INSERT INTO projects.pr_review_proof_shots (run_id, key, side, n, label, png)
        SELECT saved.run_id, saved.key, saved.side, shot.n, shot.label, shot.png
        FROM saved, unnest(#{V.fromList (map fst proof.shots)}::text[], #{V.fromList (map snd proof.shots)}::bytea[]) WITH ORDINALITY AS shot(label, png, n)
      ) SELECT true FROM saved|]
    let setup = guard learns *> script.setup
        reachOf wanted = find ((== wanted) . (.side)) (toList sides) >>= (.setup)
        -- Older guests print no stage; a head that passed still proves the setup ran.
        headStage = maybe (bool Agent.SetupFailed Agent.SetupRan $ any (\p -> p.side == Agent.Head && p.exitCode == Just 0) sides) (.stage) (reachOf Agent.Head)
        -- The base runs on the prepared build, so its time is the setup's own cost rather than the PR's rebuild.
        seconds = (\h -> maybe h.seconds (.seconds) (mfilter ((== h.stage) . (.stage)) (reachOf Agent.Base))) <$> reachOf Agent.Head
        stage = fromIntegral @Int @Int16 $ fromEnum headStage
        -- A setup that reached the browser is the repository's last known good, with the worker build that verified it.
        verified = headStage == Agent.BrowserReady
        -- Skipping a rebuild can make a broken recipe faster than its verified repair.
        repair = verified && isJust (prior >>= setupDefect) && isNothing (setup >>= setupDefect)
    if
      | full -> Left "Proof budget exhausted; cite the proofs already recorded" <$ Tx.condemn
      | all isJust stored ->
          Right
            . (key,)
            . HI.getOneColumn
            <$> Hasql.oneTx
              [HI.sql|WITH saved AS (
          INSERT INTO projects.pr_review_proof_recipes (project_id, owner, repo, setup, revision, run_id, stage, setup_seconds, good_setup, good_worker, good_at)
          SELECT #{run.projectId}, #{run.owner}, #{run.repo}, #{setup}, #{setupHead run}, #{run.id}, #{stage}, #{fromIntegral @Int @Int32 <$> seconds},
            CASE WHEN #{verified} THEN #{setup} END, CASE WHEN #{verified} THEN #{worker} END, CASE WHEN #{verified} THEN now() END
          WHERE #{setup}::text IS NOT NULL AND #{headStage > Agent.SetupFailed}
          ON CONFLICT (project_id, owner, repo) DO UPDATE SET setup = EXCLUDED.setup, revision = EXCLUDED.revision, run_id = EXCLUDED.run_id, stage = EXCLUDED.stage, setup_seconds = EXCLUDED.setup_seconds, failure = NULL, updated_at = now(),
            good_setup = coalesce(EXCLUDED.good_setup, projects.pr_review_proof_recipes.good_setup), good_worker = coalesce(EXCLUDED.good_worker, projects.pr_review_proof_recipes.good_worker), good_at = coalesce(EXCLUDED.good_at, projects.pr_review_proof_recipes.good_at)
          -- A setup that got further wins; once both start the app, the faster one does. Below that, a trivial
          -- terminal setup must not displace a full app recipe, and a browser proof's setup carries the app.
          -- A saved setup that last failed yields to any that works: it may reach further on paper (Monoscope's
          -- prebuilt-server recipe once the guest stopped shipping that server) but no longer runs.
          WHERE EXCLUDED.stage > projects.pr_review_proof_recipes.stage
            OR (EXCLUDED.good_worker IS NOT NULL AND projects.pr_review_proof_recipes.good_worker IS DISTINCT FROM EXCLUDED.good_worker)
            OR (#{repair} AND projects.pr_review_proof_recipes.setup = #{prior})
            OR (projects.pr_review_proof_recipes.failure IS NOT NULL AND EXCLUDED.setup <> projects.pr_review_proof_recipes.setup)
            OR (EXCLUDED.stage = projects.pr_review_proof_recipes.stage AND CASE WHEN EXCLUDED.stage >= 2
              THEN EXCLUDED.setup_seconds < coalesce(projects.pr_review_proof_recipes.setup_seconds, 2147483647)
              ELSE #{any (.browser) sides} OR length(EXCLUDED.setup) >= length(projects.pr_review_proof_recipes.setup) END)
          RETURNING 1
        ), healed AS (
          -- The saved setup working again clears the error kept for its repair.
          UPDATE projects.pr_review_proof_recipes SET failure = NULL,
            revision = CASE WHEN #{verified && setupOnly run} THEN #{setupHead run} ELSE revision END,
            good_setup = CASE WHEN #{verified} THEN setup ELSE good_setup END, good_worker = CASE WHEN #{verified} THEN #{worker} ELSE good_worker END, good_at = CASE WHEN #{verified} THEN now() ELSE good_at END
          WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo} AND setup = #{setup}
            AND #{headStage > Agent.SetupFailed} AND NOT EXISTS (SELECT 1 FROM saved)
        ) SELECT CASE WHEN #{setup}::text IS NULL THEN #{NoSetup} WHEN #{prior}::text = #{setup} THEN #{Reused} ELSE #{Changed} END|]
      | otherwise -> Left ("Proof " <> key <> " was already recorded; record the proof again") <$ Tx.condemn


-- | What breaks a setup whatever the app, both found in Talstack's on 2026-12-12: a warm workspace is never
-- guaranteed, so @--offline@ misses a git dependency; and stub variables must be exported and outlive the app's
-- env file, whose empty placeholders otherwise send logins to a relative 404.
--
-- >>> setupDefect "set -a; eval \"$(proof-stub workos)\"; set +a\n./app"
-- Nothing
-- >>> setupDefect "set -a; . .env; set +a\nset -a; eval \"$(proof-stub workos)\"; set +a\n. .venv/bin/activate\n./app"
-- Nothing
-- >>> isJust $ setupDefect "cabal build --offline"
-- True
-- >>> isJust $ setupDefect "eval \"$(proof-stub workos)\"\n./app"
-- True
-- >>> isJust $ setupDefect "set -a; eval \"$(proof-stub workos)\"; set +a\nset -a\n. /tmp/proof/env\nset +a\n./app"
-- True
--
-- A setup that runs the prepared workspace's binary without building runs the base's code on the head side, and
-- nothing at all on a base no one prepared (the Talstack mirror's learned setup, 2026-12-18):
--
-- >>> map (isJust . setupDefect) ["\"$(cabal list-bin exe:app)\" &", "cabal build exe:app\n\"$(cabal list-bin exe:app)\" &"]
-- [True,False]
setupDefect :: Text -> Maybe Text
setupDefect setup
  | "--offline" `T.isInfixOf` setup = Just "It builds with --offline, which needs a warm cache a fresh VM does not have; drop it, package registries and GitHub are reachable."
  | "cabal list-bin" `T.isInfixOf` setup && not ("cabal build" `T.isInfixOf` setup) = Just "It runs the prepared workspace's binary without building it, so the head side runs the base's code; run `cabal build` for that executable first (incremental on the prepared build, seconds when only the pull request's modules changed)."
  | T.null stub = Nothing
  | lastAt "set -a" <= lastAt "set +a" = Just "It evals proof-stub outside set -a, so the app never sees the stub's variables; use `set -a; eval \"$(proof-stub …)\"; set +a`."
  | any sourced (drop 1 $ lines stub) = Just "It loads an env file after proof-stub, so that file's values (often empty placeholders) replace the stub's; load env files first, then `set -a; eval \"$(proof-stub …)\"; set +a` just before starting the app."
  | otherwise = Nothing
  where
    (before, stub) = T.breakOn "proof-stub" setup
    lastAt marker = T.length $ fst $ T.breakOnEnd marker before
    sourced line = any (`T.isPrefixOf` T.stripStart line) [". ", "source "] && not ("activate" `T.isInfixOf` line)


-- | A repository's best setup so far: how far it got, how long it took on the prepared build, and its last error.
data ProofRecipe = ProofRecipe {setup :: Text, revision :: Text, stage :: Int16, setupSeconds :: Maybe Int32, failure :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- | The latest earlier review of this pull request: its claims (not blocked ones, which report our VM rather than
-- the pull request), the scripts whose head recording passed, so a review of a new push re-proves them the same way,
-- and its recorded proofs, which a claim whose code did not change carries over. Their keys gain @\@<revision>@ ('carriedKey'), so they never collide with this review's own.
data PriorReview = PriorReview {revision :: Text, base :: Maybe Text, claims :: AE.Value, scripts :: AE.Value, proofs :: AE.Value}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- | A proof key as a later review cites it; one carried before keeps the revision it was recorded at.
--
-- >>> map (carriedKey "abcdef0123") ["proof-1", "proof-2@1234abcd"]
-- ["proof-1@abcdef01","proof-2@1234abcd"]
carriedKey :: Text -> Text -> Text
carriedKey revision key = if "@" `T.isInfixOf` key then key else key <> "@" <> T.take 8 revision


-- A focused retry can omit earlier claims. Only a new verdict for the same title replaces one.
latestClaims :: ProjectId -> HI.Sql -> HI.Sql
latestClaims pid source =
  [HI.sql|SELECT DISTINCT ON (claim->>'title') claim->>'title' AS title, claim->>'status' AS status, claim, a.started_at, a.finished_at
    FROM apis.ai_routine_runs a
    CROSS JOIN LATERAL jsonb_array_elements(CASE WHEN jsonb_typeof(a.findings->'claims') = 'array' THEN a.findings->'claims' END) claim
    WHERE a.project_id = #{pid} AND a.source = ^{source}
      AND a.status IN (#{Issues.RunSucceeded}, #{Issues.RunNoFindings}) AND claim->>'status' <> 'skipped'
    ORDER BY claim->>'title', a.started_at DESC, a.id DESC|]


-- A blocked claim reports our VM, not the pull request, so a retry never re-proves it under that title (Talstack #840).
unverifiedClaims :: DB es => ReviewRun -> Eff es [(Text, Text)]
unverifiedClaims run =
  let source = [HI.sql|#{Issues.TriggeredRun $ Issues.PullRequestReview run.id}|]
   in Hasql.interp
        [HI.sql|SELECT title, left(coalesce(claim->>'summary', ''), 400) FROM (^{latestClaims run.projectId source}) latest
          WHERE status = 'unverified' AND char_length(title) BETWEEN 1 AND 120 ORDER BY started_at DESC, title LIMIT 12|]


priorReview :: DB es => ReviewRun -> Eff es (Maybe PriorReview)
priorReview run =
  Hasql.interpOne
    [HI.sql|SELECT p.revision, p.base,
      coalesce((SELECT jsonb_agg(jsonb_set(c, '{proofKeys}', coalesce((SELECT jsonb_agg(CASE WHEN k LIKE '%@%' THEN k ELSE k || '@' || left(p.revision, 8) END) FROM jsonb_array_elements_text(CASE WHEN jsonb_typeof(c->'proofKeys') = 'array' THEN c->'proofKeys' ELSE '[]' END) k), '[]')))
        FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p.result->'claims') = 'array' THEN p.result->'claims' ELSE '[]' END) c WHERE c->>'status' IS DISTINCT FROM 'blocked'), '[]'),
      coalesce((SELECT jsonb_agg(DISTINCT s.script) FROM projects.pr_review_proofs s WHERE s.run_id = p.id AND s.revision = p.revision AND s.side = 'head' AND s.exit_code = 0 AND s.script IS NOT NULL), '[]'),
      CASE WHEN p.dismissed_by IS NULL AND jsonb_typeof(p.result->'proofs') = 'array' THEN p.result->'proofs' ELSE '[]' END
    FROM projects.pr_review_runs p JOIN projects.pr_review_runs r ON r.id = #{run.id}
    WHERE p.thread_id = r.thread_id AND p.revision <> r.revision AND p.created_at < r.created_at
      AND (jsonb_typeof(p.result->'claims') = 'array' OR EXISTS (SELECT 1 FROM projects.pr_review_proofs s WHERE s.run_id = p.id AND s.revision = p.revision AND s.script IS NOT NULL))
    ORDER BY p.created_at DESC LIMIT 1|]


-- | Recheck previously working browser setups even if the latest repair only starts the app.
setupsToRecheck :: DB es => Text -> Eff es [(ProjectId, Text, Text)]
setupsToRecheck worker =
  Hasql.interp
    [HI.sql|SELECT project_id, owner, repo FROM projects.pr_review_proof_recipes
      WHERE ^{workerRecheck (Just worker)}
        AND (project_id, owner, repo) IN (^{setupRepositories})|]


-- | (proven, blocked) claims in this repository's two latest earlier finished reviews that made claims, newest
-- first: proven is matches and differs, blocked is claims Monoscope's proof environment could not run.
claimOutcomesBefore :: DB es => ReviewRun -> Eff es [(Int64, Int64)]
claimOutcomesBefore run =
  Hasql.interp
    [HI.sql|SELECT (SELECT count(*) FROM jsonb_array_elements(r.result->'claims') c WHERE c->>'status' IN ('matches', 'differs')),
        (SELECT count(*) FROM jsonb_array_elements(r.result->'claims') c WHERE c->>'status' = 'blocked')
        FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
        WHERE t.project_id = #{run.projectId} AND t.owner = #{run.owner} AND t.repo = #{run.repo} AND r.id <> #{run.id} AND r.state = #{Completed}
          AND r.result->'claims' @> '[{}]'
        ORDER BY r.finished_at DESC NULLS LAST LIMIT 2|]


-- Require a successful recording from this run. A previously working browser setup also needs
-- a browser receipt from this worker, even when the revision did not change.
setupVerified :: DB es => ReviewRun -> UTCTime -> Text -> Eff es Bool
setupVerified run started worker =
  Hasql.interpScalar
    [HI.sql|SELECT EXISTS (
      SELECT 1 FROM projects.pr_review_proofs p JOIN projects.pr_review_proof_recipes r ON r.setup = p.script->>'setup'
      WHERE p.run_id = #{run.id} AND p.side = 'head' AND p.revision = #{setupHead run} AND p.created_at >= #{started} AND p.exit_code = 0
        AND r.project_id = #{run.projectId} AND r.owner = #{run.owner} AND r.repo = #{run.repo} AND r.failure IS NULL
        AND (r.good_setup IS NULL AND r.stage IN (1, 3)
          OR r.stage = 4 AND r.good_worker = #{worker} AND r.good_at >= p.created_at AND r.revision = p.revision))|]


proofRecipe :: DB es => ReviewRun -> Eff es (Maybe ProofRecipe)
proofRecipe run = Hasql.interpOne [HI.sql|SELECT setup, revision, stage, setup_seconds, failure FROM projects.pr_review_proof_recipes WHERE project_id = #{run.projectId} AND owner = #{run.owner} AND repo = #{run.repo}|]


-- | Keeps a failed setup's error for the next attempt to repair: on the saved setup itself, or, before any
-- setup has worked, as the starting point the next review fixes rather than rewrites. A saved setup that fails
-- while a different one last reached the browser falls back to that one, at stage 3 so its next browser proof
-- re-checks it; if that one fails too, its error is kept.
recordSetupFailure :: DB es => Lease -> Text -> Text -> Eff es ()
recordSetupFailure lease@(Lease run _) setup failure =
  void
    $ withCurrentRun lease
    $ Hasql.executeTx
      [HI.sql|INSERT INTO projects.pr_review_proof_recipes AS r (project_id, owner, repo, setup, revision, run_id, stage, failure)
    VALUES (#{run.projectId}, #{run.owner}, #{run.repo}, #{setup}, #{setupHead run}, #{run.id}, 0, #{T.takeEnd 4000 failure})
    ON CONFLICT (project_id, owner, repo) DO UPDATE SET
      failure = CASE WHEN r.good_setup IS NOT NULL AND r.good_setup <> EXCLUDED.setup AND r.setup = EXCLUDED.setup THEN NULL ELSE EXCLUDED.failure END,
      stage = CASE WHEN r.good_setup IS NOT NULL AND r.good_setup <> EXCLUDED.setup AND r.setup = EXCLUDED.setup THEN 3 ELSE r.stage END,
      setup = CASE WHEN r.good_setup IS NOT NULL AND r.good_setup <> EXCLUDED.setup AND r.setup = EXCLUDED.setup THEN r.good_setup ELSE EXCLUDED.setup END,
      revision = EXCLUDED.revision, run_id = EXCLUDED.run_id, updated_at = now()
    WHERE r.setup = EXCLUDED.setup OR r.stage = 0|]


proofSides :: DB es => ReviewRun -> UUIDId "agent_attempt" -> Eff es [ProofSide]
proofSides run attempt =
  Hasql.interp
    [HI.sql|SELECT key, side, revision, exit_code, fault, script->'timing', browser, chapters,
      coalesce((SELECT jsonb_agg(jsonb_build_array(s.label, CASE WHEN length(s.png) >= 24 THEN (get_byte(s.png, 16) << 24) + (get_byte(s.png, 17) << 16) + (get_byte(s.png, 18) << 8) + get_byte(s.png, 19) END) ORDER BY s.n) FROM projects.pr_review_proof_shots s WHERE s.run_id = p.run_id AND s.key = p.key AND s.side = p.side), '[]')
    FROM projects.pr_review_proofs p WHERE run_id = #{run.id} AND attempt_id = #{attempt} ORDER BY key, side|]


-- | How far one planned claim has got: waiting, being recorded, recorded under a proof key, or failed.
data ClaimState = Pending | Running | Proved Text | Unrecorded
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ClaimProgress = ClaimProgress {claim :: Text, state :: ClaimState}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | A plan keeps the state of the claims it repeats; a claim recorded outside the plan joins the end.
--
-- >>> let plan = advance (Agent.Planned ("A" :| ["B"])) []
-- >>> plan
-- [ClaimProgress {claim = "A", state = Pending},ClaimProgress {claim = "B", state = Pending}]
-- >>> advance (Agent.Recorded ("C" :| []) "proof-1") (advance (Agent.Started ("A" :| [])) plan)
-- [ClaimProgress {claim = "A", state = Running},ClaimProgress {claim = "B", state = Pending},ClaimProgress {claim = "C", state = Proved "proof-1"}]
-- >>> map (.state) $ advance (Agent.Recorded ("A" :| ["B"]) "proof-2") plan
-- [Proved "proof-2",Proved "proof-2"]
-- >>> advance (Agent.Planned ("B" :| ["A"])) (advance (Agent.Started ("A" :| [])) plan)
-- [ClaimProgress {claim = "B", state = Pending},ClaimProgress {claim = "A", state = Running}]
advance :: Agent.ProofProgress -> [ClaimProgress] -> [ClaimProgress]
advance event claims = case event of
  Agent.Planned planned -> [fromMaybe (ClaimProgress c Pending) (find ((== c) . (.claim)) claims) | c <- toList planned]
  Agent.Started covered -> mark covered Running
  Agent.Recorded covered key -> mark covered (Proved key)
  Agent.Unproved covered -> mark covered Unrecorded
  where
    mark covered next = [ClaimProgress p.claim (if p.claim `elem` covered then next else p.state) | p <- claims] <> [ClaimProgress c next | c <- toList covered, c `notElem` map (.claim) claims]


-- | Serializes the active claim's plan updates; a retired claim returns Nothing.
recordProgress :: DB es => Lease -> Agent.ProofProgress -> Eff es (Maybe [ClaimProgress])
recordProgress lease@(Lease run _) event =
  withCurrentRun lease do
    HI.OneColumn (Aeson current) <- Hasql.oneTx [HI.sql|SELECT proof_progress FROM projects.pr_review_runs WHERE id = #{run.id}|]
    let next = advance event current
    next <$ Hasql.executeTx [HI.sql|UPDATE projects.pr_review_runs SET proof_progress = #{Aeson next} WHERE id = #{run.id}|]


-- | Only verified same-repository heads contribute paths and scripts to future reviews.
setChangedPaths :: DB es => ReviewRun -> [Text] -> Eff es ()
setChangedPaths run paths = Hasql.interpExecute_ [HI.sql|UPDATE projects.pr_review_runs SET changed_paths = #{V.fromList paths} WHERE id = #{run.id}|]


-- Only same-repository reviews have changed paths. Autofix has no path filter
-- but must never learn commands from a fork.
passingScripts :: ProjectId -> Text -> Text -> Maybe (UUIDId "pr_review_thread") -> Maybe Text -> HI.Sql
passingScripts pid owner repo excludeThread wanted =
  let source = [HI.sql|jsonb_build_object('tag', 'TriggeredRun', 'contents', jsonb_build_object('tag', 'PullRequestReview', 'contents', r.id))|]
      token = [HI.sql|r.id::text || '/' || p.key|]
   in [HI.sql|WITH eligible AS (
        SELECT r.id, r.changed_paths, r.result->'claims' AS claims, p.key, p.created_at, p.script - 'setup' AS script,
          ^{publishedMatch} AS cited, CASE WHEN ^{pairedProof} THEN ^{token} END AS token
        FROM projects.pr_review_proofs p JOIN projects.pr_review_runs r ON r.id = p.run_id JOIN projects.pr_review_threads t ON t.id = r.thread_id
        WHERE t.project_id = #{pid} AND t.owner = #{owner} AND t.repo = #{repo}
          AND (#{excludeThread}::uuid IS NULL OR r.thread_id <> #{excludeThread})
          AND (#{wanted}::text IS NULL OR ^{token} = #{wanted}) AND ^{passingScript}
      ), history AS MATERIALIZED (
        SELECT r.id, latest.* FROM (SELECT DISTINCT id FROM eligible WHERE token IS NOT NULL AND cited IS NOT TRUE) r
        CROSS JOIN LATERAL (^{latestClaims pid source}) latest WHERE status = 'matches'
      )
      SELECT script, created_at, changed_paths,
        CASE WHEN cited OR EXISTS (SELECT 1 FROM history WHERE id = p.id AND claim->'proofKeys' @> jsonb_build_array(p.key)
          AND p.created_at BETWEEN started_at AND finished_at
          AND NOT coalesce(p.claims @> jsonb_build_array(jsonb_build_object('title', title)), false)) THEN token END AS regression
      FROM eligible p|]


passingScript :: HI.Sql
passingScript =
  [HI.sql|cardinality(r.changed_paths) > 0 AND r.dismissed_by IS NULL AND r.rating IS DISTINCT FROM #{Down}
      AND r.revision = p.revision AND p.side = 'head' AND p.exit_code = 0 AND p.fault = 'pull_request' AND p.script IS NOT NULL|]


-- A passing command is a hint. Replaying a regression also requires a paired
-- recording cited by a matching claim and a pinned blob for injected tests.
pairedProof :: HI.Sql
pairedProof =
  [HI.sql|r.state IN (#{Completed}, #{Superseded})
    AND (p.script->>'testPath' IS NULL OR p.script->>'testBlob' IS NOT NULL)
    AND EXISTS (SELECT 1 FROM projects.pr_review_proofs b WHERE b.run_id = p.run_id AND b.key = p.key
      AND b.side = 'base' AND b.attempt_id = p.attempt_id AND b.revision = r.base
      AND b.exit_code IS NOT NULL AND b.fault = 'pull_request' AND b.script = p.script)|]


publishedMatch :: HI.Sql
publishedMatch = [HI.sql|r.result->'claims' @> jsonb_build_array(jsonb_build_object('status', 'matches', 'proofKeys', jsonb_build_array(p.key)))|]


data DeploymentCheck = DeploymentCheck
  { runId :: ReviewId
  , key :: Text
  , owner :: Text
  , repo :: Text
  , branch :: Text
  , commit :: Text
  , revision :: Text
  , mergedAt :: UTCTime
  , checkedAt :: UTCTime
  , script :: Aeson Agent.ProofScript
  }
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


eligibleDeployment :: ProjectId -> HI.Sql
eligibleDeployment pid =
  [HI.sql|FROM projects.pr_review_proofs p JOIN projects.pr_review_runs r ON r.id = p.run_id JOIN projects.pr_review_threads t ON t.id = r.thread_id
    JOIN projects.pr_review_settings s ON (s.project_id,s.owner,s.repo) = (t.project_id,t.owner,t.repo)
    WHERE t.project_id = #{pid} AND s.recheck_proofs AND t.latest_revision = r.revision AND t.merge_branch IS NOT NULL
      AND p.recheck_id IS NULL AND p.script->'benchmark' IS NULL AND ^{passingScript} AND ^{pairedProof} AND ^{publishedMatch}|]


-- Poll at most one proof per sweep. An abandoned reservation expires, and other proofs go first.
dueDeploymentCheck :: DB es => ProjectId -> UTCTime -> Eff es (Maybe DeploymentCheck)
dueDeploymentCheck pid now =
  Hasql.interpOne
    [HI.sql|WITH due AS (
      SELECT p.run_id, p.key, t.owner, t.repo, t.merge_branch, t.merge_commit, r.revision, t.merged_at ^{eligibleDeployment pid}
        AND t.merged_at BETWEEN #{now}::timestamptz - interval '7 days' AND #{now}
        AND (p.recheck_at IS NULL OR p.recheck_at <= #{now}::timestamptz - interval '1 hour')
      ORDER BY p.recheck_at NULLS FIRST, t.merged_at DESC, p.key LIMIT 1 FOR UPDATE OF p SKIP LOCKED)
    UPDATE projects.pr_review_proofs p SET recheck_at = #{now} FROM due d
    WHERE p.run_id = d.run_id AND p.key = d.key AND p.side = 'head'
    RETURNING p.run_id, p.key, d.owner, d.repo, d.merge_branch, d.merge_commit, d.revision, d.merged_at, p.recheck_at, p.script|]


checkAuthorized :: DB es => ProjectId -> DeploymentCheck -> Eff es Bool
checkAuthorized pid check =
  Hasql.interpScalar
    [HI.sql|SELECT EXISTS (SELECT 1 ^{eligibleDeployment pid} AND p.run_id = #{check.runId} AND p.key = #{check.key}
      AND p.recheck_at = #{check.checkedAt} AND r.revision = #{check.revision} AND t.merge_commit = #{check.commit} AND t.merge_branch = #{check.branch})|]


recordDeploymentCheck :: DB es => ProjectId -> DeploymentCheck -> Int64 -> Agent.CheckReceipt -> Agent.ProofFault -> Eff es Bool
recordDeploymentCheck pid check traces receipt fault = do
  stored <- Usage.recordCheck pid (Usage.Review check.runId) receipt
  if not stored
    then pure False
    else
      fromMaybe False
        <$> Hasql.interpOne
          [HI.sql|UPDATE projects.pr_review_proofs p SET recheck_id = #{receipt.id}, recheck_traces = #{traces}, recheck_fault = #{fault}
        WHERE p.run_id = #{check.runId} AND p.key = #{check.key} AND p.side = 'head' AND p.recheck_id IS NULL
          AND p.recheck_at = #{check.checkedAt} RETURNING TRUE|]


regressionScript :: DB es => ReviewRun -> Text -> Eff es (Maybe Agent.ProofScript)
regressionScript run token = do
  row <-
    Hasql.interpOne @(HI.OneColumn (Aeson Agent.ProofScript))
      [HI.sql|SELECT script FROM (^{passingScripts run.projectId run.owner run.repo (Just run.threadId) (Just token)}) s WHERE regression IS NOT NULL|]
  pure $ (\(HI.OneColumn (Aeson script)) -> script) <$> row


-- | Other pull requests' passing commands, closest directories first.
repositoryProofs :: DB es => ProjectId -> Text -> Text -> Maybe (UUIDId "pr_review_thread") -> [Text] -> Eff es [AE.Value]
repositoryProofs pid owner repo excludeThread paths =
  map HI.getOneColumn
    <$> Hasql.interp
      [HI.sql|WITH dirs AS (SELECT DISTINCT regexp_replace(f, '/[^/]*$', '') d FROM unnest(#{V.fromList paths}::text[]) f),
        candidates AS (SELECT script - 'testBlob' - 'timing' AS script, regression, created_at,
            (SELECT count(DISTINCT regexp_replace(f, '/[^/]*$', '')) FROM unnest(changed_paths) f WHERE regexp_replace(f, '/[^/]*$', '') IN (SELECT d FROM dirs)) AS overlap
          FROM (^{passingScripts pid owner repo excludeThread Nothing}) s
        ), passed AS (SELECT DISTINCT ON (script->>'command') * FROM candidates
          ORDER BY script->>'command', regression IS NULL, overlap DESC, created_at DESC)
      SELECT script || jsonb_strip_nulls(jsonb_build_object('regression', regression))
      FROM passed ORDER BY overlap DESC, regression IS NULL, created_at DESC LIMIT 6|]


-- | Seconds from the run's creation to its first agent attempt (admission wait) and to its first recorded proof, and
-- how many of its head proofs ran a command that had passed on another same-repository pull request ('repositoryProofs').
proofSpeed :: DB es => ReviewRun -> Eff es (Maybe Double, Maybe Double, Int64)
proofSpeed run =
  fromMaybe (Nothing, Nothing, 0)
    <$> Hasql.interpOne
      [HI.sql|SELECT (SELECT extract(epoch FROM min(a.started_at) - r.created_at)::float8 FROM projects.pr_review_attempts a WHERE a.run_id = r.id),
        extract(epoch FROM min(p.created_at) - r.created_at)::float8,
        count(DISTINCT p.script->>'command') FILTER (WHERE p.side = 'head' AND p.revision = r.revision AND EXISTS (
          SELECT 1 FROM projects.pr_review_proofs o JOIN projects.pr_review_runs orun ON orun.id = o.run_id
          WHERE orun.thread_id IN (SELECT t2.id FROM projects.pr_review_threads t1 JOIN projects.pr_review_threads t2 ON (t2.project_id, t2.owner, t2.repo) = (t1.project_id, t1.owner, t1.repo) WHERE t1.id = r.thread_id AND t2.id <> r.thread_id)
            AND cardinality(orun.changed_paths) > 0 AND o.revision = orun.revision AND o.side = 'head' AND o.exit_code = 0 AND o.fault = 'pull_request' AND o.script->>'command' = p.script->>'command'))
      FROM projects.pr_review_runs r LEFT JOIN projects.pr_review_proofs p ON p.run_id = r.id WHERE r.id = #{run.id} GROUP BY r.id|]


-- | The latest earlier finished review of this pull request with a result, which a stopped run's comment keeps showing.
lastPublished :: DB es => ReviewRun -> Eff es (Maybe ReviewRun)
lastPublished run =
  fmap join
    . traverse (getRun . HI.getOneColumn)
    =<< Hasql.interpOne
      [HI.sql|SELECT p.id FROM projects.pr_review_runs p WHERE p.thread_id = #{run.threadId} AND p.id <> #{run.id}
        AND p.state = #{Completed} AND p.result IS NOT NULL
        ORDER BY p.finished_at DESC NULLS LAST LIMIT 1|]


-- | The comment a run still owns: a newer run of the pull request takes it over by updating it or finishing.
progressComment :: DB es => ReviewRun -> Eff es (Maybe Int64)
progressComment run =
  (>>= HI.getOneColumn)
    <$> Hasql.interpOne
      [HI.sql|SELECT r.progress_comment_id FROM projects.pr_review_runs r WHERE r.id = #{run.id}
    AND NOT EXISTS (SELECT 1 FROM projects.pr_review_runs n WHERE n.thread_id = r.thread_id AND n.created_at > r.created_at
      AND (n.request->>'command' IS DISTINCT FROM 'setup' OR n.review_url IS NOT NULL) AND (n.progress_comment_id = r.progress_comment_id OR n.state = #{Completed}))|]


setProgressComment :: DB es => Lease -> Int64 -> Eff es ()
setProgressComment lease@(Lease run _) cid = void $ withCurrentRun lease $ Hasql.executeTx [HI.sql|UPDATE projects.pr_review_runs SET progress_comment_id = #{cid} WHERE id = #{run.id}|]


-- | The PR author's answer to "Did the proof get it right?".
data Rating = Up | Down
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.FromJSON, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToHttpApiData) via WrappedEnumSC 'Nothing "" Rating


ratingSignedPath :: ReviewId -> Rating -> Text
ratingSignedPath rid rating = "rating:" <> rid.toText <> "/" <> toUrlPiece rating


rateRun :: DB es => ProjectId -> ReviewId -> Rating -> Eff es Bool
rateRun pid rid rating =
  (> 0)
    <$> Hasql.interpExecute
      [HI.sql|UPDATE projects.pr_review_runs r SET rating = #{rating}, rated_at = now()
      FROM projects.pr_review_threads t WHERE r.id = #{rid} AND t.id = r.thread_id AND t.project_id = #{pid}|]


-- | Sets the pull request's latest finished review aside for a member (@Just login@) or takes it back
-- (@Nothing@), returning that run so its comment can be redrawn. A dismissal also rates the proof down,
-- as feedback that it got the change wrong; taking it back clears that rating. Only projects linked
-- through the comment's installation count, and a review already in the asked state is left alone, so a
-- restore never clears a rating that no dismissal set.
setDismissal :: DB es => CommentRequest -> Maybe Text -> Eff es (Maybe ReviewRun)
setDismissal request who = do
  updated <-
    Hasql.interpOne
      [HI.sql|UPDATE projects.pr_review_runs r SET dismissed_by = #{who}, rating = #{Down <$ who}, rated_at = now()
      WHERE r.id = (SELECT f.id FROM projects.pr_review_runs f JOIN projects.pr_review_threads t ON t.id = f.thread_id
        WHERE t.owner = #{request.owner} AND t.repo = #{request.repo} AND t.number = #{request.number} AND f.state = #{Completed} AND f.result IS NOT NULL
          AND t.project_id IN (SELECT m.project_id FROM projects.code_mappings m
            JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = m.project_id
            WHERE c.installation_id = #{request.installationId} AND lower(m.owner) = #{request.owner} AND lower(m.repo) = #{request.repo})
        ORDER BY f.finished_at DESC NULLS LAST LIMIT 1)
        AND (#{who}::text IS NULL) = (r.dismissed_by IS NOT NULL)
      RETURNING r.id|]
  join <$> traverse (getRun . HI.getOneColumn) updated


-- | What a proof media link signs; the prefix keeps it apart from widget signatures under the same key.
proofSignedPath :: ReviewId -> ProofFile -> Text
proofSignedPath rid file = "proof:" <> rid.toText <> "/" <> toUrlPiece file


proofFile :: DB es => ProjectId -> ReviewId -> ProofFile -> Eff es (Maybe ByteString)
proofFile pid rid file =
  fmap HI.getOneColumn
    <$> Hasql.interpOne
      [HI.sql|SELECT CASE #{format} WHEN 'gif' THEN p.gif WHEN 'mp4' THEN p.mp4 WHEN 'png' THEN s.png ELSE p.cast_bytes END
    FROM projects.pr_review_proofs p JOIN projects.pr_review_runs r ON r.id = p.run_id JOIN projects.pr_review_threads t ON t.id = r.thread_id
      LEFT JOIN projects.pr_review_proof_shots s ON s.run_id = p.run_id AND s.key = p.key AND s.side = p.side AND s.n = #{shot}
    WHERE t.project_id = #{pid} AND p.run_id = #{rid} AND p.key = #{file.key} AND p.side = #{file.side} AND (#{format} <> 'png' OR s.png IS NOT NULL)|]
  where
    (format, shot) = case file.asset of Recording f -> (toUrlPiece f, Nothing); Screenshot n -> ("png" :: Text, Just n)
