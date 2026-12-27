-- | Tickets in a project's own tracker, a Linear team or a GitHub repository, opened for Monoscope issues.
module Pkg.Tickets (Tracker (..), Target (..), Provider (..), Ticket (..), TicketError (..), LinearForm (..), GitHubForm (..), TrackerSettings (..), saveTrackerSettings, connectLinear, connectGitHub, disconnectTracker, getTracker, trackerProvider, providerLabel, issueTicket, fileTicket, fileFixTicket, updateTicket) where

import Control.Lens ((.~), (?~), (^.), (^?))
import Control.Monad.Trans.Except (throwE)
import Data.Aeson qualified as AE
import Data.Aeson.Lens (key, nth, _String)
import Data.Aeson.Types qualified as AET
import Data.Effectful.AgentArtifacts (plain)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID (UUIDEff)
import Data.Effectful.Wreq qualified as W
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Effectful
import Effectful.Exception (throwIO)
import Effectful.Log (Log)
import Effectful.Log qualified as Log
import Effectful.Reader.Static (Reader, ask)
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Models.Apis.Incidents qualified as Incidents
import Models.Apis.Issues qualified as Issues
import Models.Ids qualified as Projects
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.Projects (demoGuestEmail)
import Network.Wreq (checkResponse)
import Pkg.DeriveUtils (DB, UUIDId (..))
import Pkg.Git qualified as Git
import Relude hiding (Reader, ask, fix)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (Refusal (..))
import Utils (hostPath)
import Web.FormUrlEncoded (FromForm)
import Web.Links


data Provider = Linear | Github
  deriving stock (Eq, Show)


data Target = LinearTeam {teamId :: UUID.UUID, sealedKey :: Text} | GitHubRepository GitSync.RepositoryId


-- | Where a project's tickets go. @label@ is how its people know it: a team or repository name.
data Tracker = Tracker {label :: Text, target :: Target, closeOnResolve :: Bool}


trackerProvider :: Tracker -> Provider
trackerProvider t = case t.target of LinearTeam{} -> Linear; GitHubRepository{} -> Github


-- | The team or repository itself, whatever it is called now.
targetId :: Target -> UUID.UUID
targetId = \case LinearTeam{teamId} -> teamId; GitHubRepository rid -> rid.unUUIDId


providerLabel :: Provider -> Text
providerLabel = \case Linear -> "Linear"; Github -> "GitHub Issues"


-- | @openedIn@ is the 'targetId' of the tracker it was opened in.
data Ticket = Ticket {openedIn :: UUID.UUID, externalId :: Text, url :: Text}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (HI.DecodeRow)


data TicketError
  = NoTracker
  | IssueMissing
  | FilingInProgress
  | UnknownTeam Text
  | RepositoryDisconnected
  | PublicRepository
  | IssuesPermissionMissing
  | ProviderFailed Provider Text
  deriving stock (Eq, Show)
  deriving anyclass (Exception)


instance Refusal TicketError where
  refusalMessage = \case
    NoTracker -> "Connect Linear or GitHub Issues in Integrations first"
    IssueMissing -> "Issue not found"
    FilingInProgress -> "This ticket is already being created. Refresh in a moment."
    UnknownTeam team -> "This key can't see a Linear team with the identifier " <> team
    RepositoryDisconnected -> "That repository is no longer connected to this project"
    PublicRepository -> "Tickets can carry production data, so they can't go to a public repository"
    IssuesPermissionMissing -> "The Monoscope GitHub App can't write issues in this account yet. Approve its Issues permission on GitHub, then try again."
    ProviderFailed Linear _ -> "Linear didn't accept the request"
    ProviderFailed Github _ -> "GitHub didn't accept the request"
  refusalDetail = \case
    ProviderFailed _ reason -> Just reason
    _ -> Nothing


type Ticketing es = (DB es, Log :> es, Reader AuthContext :> es, Time :> es, W.HTTP :> es)


getTracker :: DB es => Projects.ProjectId -> Eff es (Maybe Tracker)
getTracker pid =
  Hasql.interpOne [HI.sql| SELECT label, linear_team_id, linear_key, repository_id, close_on_resolve FROM projects.issue_trackers WHERE project_id = #{pid} |] <&> \row -> do
    (label, teamM, keyM, repoM, closeOnResolve) <- row
    target <- LinearTeam <$> teamM <*> keyM <|> GitHubRepository <$> repoM
    pure Tracker{label, target, closeOnResolve}


saveTracker :: DB es => Projects.ProjectId -> Tracker -> Eff es ()
saveTracker pid tracker =
  Hasql.interpExecute_
    [HI.sql| INSERT INTO projects.issue_trackers (project_id, label, linear_team_id, linear_key, repository_id)
             VALUES (#{pid}, #{tracker.label}, #{teamM}, #{keyM}, #{repoM})
             ON CONFLICT (project_id) DO UPDATE SET label = EXCLUDED.label, linear_team_id = EXCLUDED.linear_team_id, linear_key = EXCLUDED.linear_key, repository_id = EXCLUDED.repository_id |]
  where
    (teamM, keyM, repoM) = case tracker.target of
      LinearTeam team sealed -> (Just team, Just sealed, Nothing)
      GitHubRepository rid -> (Nothing, Nothing, Just rid)


disconnectTracker :: DB es => Projects.ProjectId -> Eff es ()
disconnectTracker pid = Hasql.interpExecute_ [HI.sql| DELETE FROM projects.issue_trackers WHERE project_id = #{pid} |]


-- | An unchecked box is absent from the form.
newtype TrackerSettings = TrackerSettings {closeOnResolve :: Maybe Bool}
  deriving stock (Generic)
  deriving anyclass (FromForm)


saveTrackerSettings :: DB es => Projects.ProjectId -> TrackerSettings -> Eff es ()
saveTrackerSettings pid settings = Hasql.interpExecute_ [HI.sql| UPDATE projects.issue_trackers SET close_on_resolve = #{fromMaybe False settings.closeOnResolve} WHERE project_id = #{pid} |]


data LinearForm = LinearForm {apiKey :: Text, team :: Text}
  deriving stock (Generic)
  deriving anyclass (FromForm)


newtype GitHubForm = GitHubForm {repositoryId :: GitSync.RepositoryId}
  deriving stock (Generic)
  deriving anyclass (FromForm)


-- | @team@ is the identifier people see on their tickets, the ENG of ENG-123.
connectLinear :: (Ticketing es, UUIDEff :> es) => Projects.ProjectId -> LinearForm -> Eff es (Either TicketError Tracker)
connectLinear pid form = runExceptT do
  let identifier = T.toUpper $ T.strip form.team
      apiKey = T.strip form.apiKey
  found <- ExceptT $ linear apiKey "query($key: String!) { teams(filter: {key: {eq: $key}}) { nodes { id name } } }" ["key" AE..= identifier] \d ->
    d AE..: "teams" >>= (AE..: "nodes") >>= traverse \n -> (,) <$> n AE..: "id" <*> n AE..: "name"
  (teamId, name) <- hoistEither $ maybeToRight (UnknownTeam identifier) $ listToMaybe found
  cfg <- lift $ (.config) <$> ask @AuthContext
  sealedKey <- lift $ GitSync.encryptToken (encodeUtf8 cfg.apiKeyEncryptionSecretKey) apiKey
  let tracker = Tracker{label = name, target = LinearTeam{teamId, sealedKey}, closeOnResolve = False}
  lift $ tracker <$ saveTracker pid tracker


connectGitHub :: (IOE :> es, Ticketing es) => Projects.ProjectId -> GitHubForm -> Eff es (Either TicketError Tracker)
connectGitHub pid form = runExceptT do
  (_, ref) <- ExceptT $ openRepository pid form.repositoryId
  let tracker = Tracker{label = ref.owner <> "/" <> ref.repo, target = GitHubRepository form.repositoryId, closeOnResolve = False}
  lift $ tracker <$ saveTracker pid tracker


-- | A connected GitHub repository that may hold tickets: still private, and with its App allowed to write
-- issues. Checked on every use, since either can change on GitHub after connecting.
openRepository :: (IOE :> es, Ticketing es) => Projects.ProjectId -> GitSync.RepositoryId -> Eff es (Either TicketError (Git.GitConn, Git.RepoRef))
openRepository pid rid = runExceptT do
  ctx <- lift $ ask @AuthContext
  let cfg = ctx.config
      failed = ProviderFailed Github
  repository <- maybe (throwE RepositoryDisconnected) pure . mfilter ((== Git.GitHub) . (.host)) =<< lift (GitSync.getRepository pid rid)
  credential <- maybe (throwE RepositoryDisconnected) pure =<< lift (join <$> traverse (GitSync.getGitHubCredential (encodeUtf8 cfg.apiKeyEncryptionSecretKey) pid) repository.credentialId)
  creds <- hoistEither $ maybeToRight RepositoryDisconnected $ GitSync.credentialCreds credential
  case creds of
    GitSync.AppInstallation installation -> do
      granted <- ExceptT $ first failed <$> GitSync.getInstallation cfg.githubAppId cfg.githubAppPrivateKey installation
      when (Map.lookup "issues" granted.permissions /= Just "write") $ throwE IssuesPermissionMissing
    GitSync.PersonalToken{} -> pass
  token <- ExceptT $ first failed <$> GitSync.githubToken cfg.githubAppId cfg.githubAppPrivateKey creds
  conn <- hoistEither $ first (failed . Git.gitConnErrorMessage) $ Git.mkGitConn ctx.tenantManager Git.GitHub repository.apiBase token
  let ref = Git.RepoRef repository.owner repository.repo ""
  access <- ExceptT $ first failed <$> Git.getRepositoryAccess conn ref
  when (access.visibility == Git.Public) $ throwE PublicRepository
  pure (conn, ref)


issueTicket :: DB es => Issues.IssueId -> Eff es (Maybe Ticket)
issueTicket iid = Hasql.interpOne [HI.sql| SELECT opened_in, external_id, url FROM apis.issue_tickets WHERE issue_id = #{iid} AND url IS NOT NULL |]


-- | A draft pull request to show on the ticket.
data FixLink = FixLink {title :: Text, url :: Text}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


publishedFix :: DB es => Issues.IssueId -> Eff es (Maybe FixLink)
publishedFix iid =
  Hasql.interpOne
    [HI.sql| SELECT metadata->>'title', metadata->>'url' FROM apis.issue_activity_log
             WHERE issue_id = #{iid} AND event = #{Issues.IELinked} AND metadata->>'title' LIKE 'Draft fix PR #%' AND metadata->>'url' IS NOT NULL
             ORDER BY created_at DESC LIMIT 1 |]


-- | Whether the ticket was opened now or had been already.
data Filed = Opened Ticket | Existing Ticket


filedTicket :: Filed -> Ticket
filedTicket = \case Opened t -> t; Existing t -> t


-- | Open the issue's ticket, or return the one it has.
fileTicket :: (IOE :> es, Ticketing es) => Projects.ProjectId -> Issues.IssueId -> Maybe Projects.UserId -> Eff es (Either TicketError Ticket)
fileTicket pid iid by = fmap filedTicket <$> openTicket pid iid by Nothing


-- | Record a published fix on the issue's ticket, opening one if it has none. A failure is thrown so the job retries.
fileFixTicket :: (IOE :> es, Ticketing es) => Projects.ProjectId -> Issues.IssueId -> Text -> Text -> Eff es ()
fileFixTicket pid iid title url =
  openTicket pid iid Nothing (Just fix) >>= \case
    Left NoTracker -> pass
    Left err -> failed err
    Right filed -> attachFix filed >>= either failed pure
  where
    fix = FixLink{title, url}
    failed err = Log.logAttention "Fix pull request was not recorded on its ticket" (pid, iid, show @Text err) >> throwIO err
    attachFix filed =
      ticketTracker pid ticket >>= \case
        Nothing -> pure $ Right ()
        Just Tracker{target} -> case (target, filed) of
          -- Linear keys attachments by URL, so a repeat updates the same one.
          (LinearTeam{sealedKey}, _) -> runExceptT do
            apiKey <- ExceptT $ openKey sealedKey
            ExceptT $ linear apiKey "mutation($input: AttachmentCreateInput!) { attachmentCreate(input: $input) { success } }" ["input" AE..= AE.object ["issueId" AE..= ticket.externalId, "title" AE..= title, "url" AE..= url]] $ const pass
          -- A ticket opened just now already names the pull request in its body.
          (GitHubRepository{}, Opened _) -> pure $ Right ()
          (GitHubRepository{}, Existing _) -> commentOnTicket pid ticket target $ fixLine fix
      where
        ticket = filedTicket filed


-- | Where the ticket can still be written to: nowhere once the project's tracker has changed, which
-- leaves later changes recorded on the Monoscope issue alone.
ticketTracker :: DB es => Projects.ProjectId -> Ticket -> Eff es (Maybe Tracker)
ticketTracker pid ticket = mfilter ((== ticket.openedIn) . targetId . (.target)) <$> getTracker pid


-- | The repository and issue number behind a GitHub ticket.
githubTicket :: (IOE :> es, Ticketing es) => Projects.ProjectId -> Ticket -> GitSync.RepositoryId -> ExceptT TicketError (Eff es) (Git.GitConn, Git.RepoRef, Int)
githubTicket pid ticket rid = do
  (conn, ref) <- ExceptT $ openRepository pid rid
  number <- hoistEither $ maybeToRight (ProviderFailed Github "Unreadable issue number") $ readMaybe $ toString ticket.externalId
  pure (conn, ref, number)


commentOnTicket :: (IOE :> es, Ticketing es) => Projects.ProjectId -> Ticket -> Target -> Text -> Eff es (Either TicketError ())
commentOnTicket pid ticket target body = runExceptT case target of
  LinearTeam{sealedKey} -> do
    apiKey <- ExceptT $ openKey sealedKey
    ExceptT $ linear apiKey "mutation($input: CommentCreateInput!) { commentCreate(input: $input) { success } }" ["input" AE..= AE.object ["issueId" AE..= ticket.externalId, "body" AE..= body]] $ const pass
  GitHubRepository rid -> do
    (conn, ref, number) <- githubTicket pid ticket rid
    void $ ExceptT $ first (ProviderFailed Github) <$> Git.publishPullRequestComment conn ref number Nothing body


-- | Close the ticket, or open it again. In Linear a finished ticket stays as it is when closing, and only a
-- completed one reopens, so a ticket someone cancelled or is working on keeps its state.
setTicketClosed :: (IOE :> es, Ticketing es) => Projects.ProjectId -> Ticket -> Target -> Bool -> Eff es (Either TicketError ())
setTicketClosed pid ticket target closed = runExceptT case target of
  GitHubRepository rid -> do
    (conn, ref, number) <- githubTicket pid ticket rid
    ExceptT $ first (ProviderFailed Github) <$> Git.setIssueClosed conn ref number closed
  LinearTeam{sealedKey} -> do
    apiKey <- ExceptT $ openKey sealedKey
    (current, states) <- ExceptT $ linear apiKey "query($id: String!) { issue(id: $id) { state { type } team { states { nodes { id type position } } } } }" ["id" AE..= ticket.externalId] \d -> do
      issue <- d AE..: "issue"
      current <- issue AE..: "state" >>= (AE..: "type")
      states <- issue AE..: "team" >>= (AE..: "states") >>= (AE..: "nodes")
      pure (current :: Text, states :: [LinearState])
    when (if closed then current `notElem` ["completed", "canceled", "duplicate"] else current == "completed") do
      let wanted = if closed then ["completed"] else ["unstarted", "backlog"]
          candidates = [candidate | kind <- wanted, candidate <- sortOn (.position) states, candidate.type_ == kind]
      next <- hoistEither $ maybeToRight (ProviderFailed Linear "The team has no state to move this ticket to") $ listToMaybe candidates
      ExceptT $ linear apiKey "mutation($id: String!, $input: IssueUpdateInput!) { issueUpdate(id: $id, input: $input) { success } }" ["id" AE..= ticket.externalId, "input" AE..= AE.object ["stateId" AE..= next.id]] $ const pass


data LinearState = LinearState {id :: Text, type_ :: Text, position :: Double}


instance AE.FromJSON LinearState where
  parseJSON = AE.withObject "state" \o -> LinearState <$> o AE..: "id" <*> o AE..: "type" <*> o AE..: "position"


-- | Post a logged status change on the issue's ticket, unless a later one has replaced it. A failure
-- is thrown so the job retries; the comment goes last, so a retry cannot repeat it. The demo guest may
-- triage the demo's issues, but not write to its tracker.
updateTicket :: (IOE :> es, Ticketing es) => Int64 -> Eff es ()
updateTicket activity = do
  changeM <-
    Hasql.interpOne
      [HI.sql| SELECT i.project_id, a.event, ^{Incidents.displayName "u"}, t.opened_in, t.external_id, t.url
               FROM apis.issue_activity_log a
               JOIN apis.issues i ON i.id = a.issue_id
               JOIN apis.issue_tickets t ON t.issue_id = a.issue_id AND t.url IS NOT NULL
               LEFT JOIN users.users u ON u.id = a.created_by
               WHERE a.id = #{activity} AND u.email IS DISTINCT FROM #{demoGuestEmail} AND NOT EXISTS (
                 SELECT 1 FROM apis.issue_activity_log later
                 WHERE later.issue_id = a.issue_id AND later.id > a.id AND later.event = ANY(#{V.fromList statusEvents})) |]
  for_ changeM \(pid, event, actor, openedIn, externalId, url) -> for_ (statusLine actor event) \line -> do
    let ticket = Ticket{openedIn, externalId, url}
    ticketTracker pid ticket >>= traverse_ \tracker ->
      runExceptT (for_ (guard tracker.closeOnResolve *> ticketCloses event) (ExceptT . setTicketClosed pid ticket tracker.target) *> ExceptT (commentOnTicket pid ticket tracker.target line))
        >>= either (\err -> Log.logAttention "Issue update was not posted on its ticket" (pid, activity, show @Text err) >> throwIO err) pure
  where
    statusEvents = [e | e <- [minBound .. maxBound :: Issues.IssueEvent], isJust $ statusLine Nothing e]


-- | Whether an event closes the issue's ticket or, when the problem is back, opens it again.
ticketCloses :: Issues.IssueEvent -> Maybe Bool
ticketCloses event
  | event `elem` [Issues.IEResolved, Issues.IEAutoResolved] = Just True
  | event `elem` [Issues.IEReopened, Issues.IEUnarchived, Issues.IERegressed] = Just False
  | otherwise = Nothing


-- | What a ticket hears about an issue: where it stands, not who is looking at it.
--
-- >>> :set -XOverloadedStrings
-- >>> map (statusLine (Just "Ada")) [Issues.IEResolved, Issues.IEAutoResolved, Issues.IEAssigned]
-- [Just "**Resolved** in Monoscope by Ada",Just "**Resolved** in Monoscope automatically",Nothing]
-- >>> statusLine Nothing Issues.IEReopened
-- Just "**Reopened** in Monoscope"
statusLine :: Maybe Text -> Issues.IssueEvent -> Maybe Text
statusLine actor = \case
  Issues.IEResolved -> byActor "Resolved"
  Issues.IEAutoResolved -> Just "**Resolved** in Monoscope automatically"
  Issues.IEReopened -> byActor "Reopened"
  Issues.IERegressed -> Just "**Regressed**: Monoscope saw this again after it was resolved"
  Issues.IEEscalated -> Just "**Escalating**: this is happening more often, so Monoscope took it out of the archive"
  Issues.IEArchived -> byActor "Archived"
  Issues.IEUnarchived -> byActor "Moved back to the inbox"
  Issues.IEMerged -> byActor "Merged into another issue"
  Issues.IEUnmerged -> byActor "Unmerged from another issue"
  Issues.IESpam -> byActor "Marked as spam"
  Issues.IENotSpam -> byActor "Marked as not spam"
  (Issues.IECreated; Issues.IEAcknowledged; Issues.IEUnacknowledged; Issues.IEAckExpired; Issues.IEAssigned; Issues.IEUnassigned; Issues.IECommented; Issues.IEViewed; Issues.IELinked) -> Nothing
  where
    byActor what = Just $ "**" <> what <> "** in Monoscope" <> foldMap (" by " <>) actor


openTicket :: (IOE :> es, Ticketing es) => Projects.ProjectId -> Issues.IssueId -> Maybe Projects.UserId -> Maybe FixLink -> Eff es (Either TicketError Filed)
openTicket pid iid by fixM = runExceptT do
  tracker <- maybe (throwE NoTracker) pure =<< lift (getTracker pid)
  issue <- maybe (throwE IssueMissing) pure =<< lift (Issues.selectIssueById pid iid)
  -- A ticket opened by hand after the fix was published still names its pull request.
  published <- lift $ maybe (publishedFix iid) (pure . Just) fixM
  cfg <- lift $ (.config) <$> ask @AuthContext
  now <- lift Time.currentTime
  -- A claim older than two minutes belongs to a worker that died before the tracker answered.
  claimed <-
    lift
      $ Hasql.interpExecute
        [HI.sql| INSERT INTO apis.issue_tickets (issue_id, opened_in, claimed_at) VALUES (#{iid}, #{targetId tracker.target}, #{now})
                 ON CONFLICT (issue_id) DO UPDATE SET opened_in = EXCLUDED.opened_in, claimed_at = EXCLUDED.claimed_at
                   WHERE issue_tickets.url IS NULL AND issue_tickets.claimed_at < #{now}::timestamptz - interval '2 minutes' |]
  if claimed == 0
    then maybe (throwE FilingInProgress) (pure . Existing) =<< lift (issueTicket iid)
    else do
      let issueUrl = hostPath cfg.hostUrl $ (urls.issues pid).detailGet iid Nothing Nothing Nothing Nothing Nothing Nothing
          body = ticketBody issue issueUrl published
      ticket <-
        ExceptT
          $ create tracker issue body
          >>= either (\err -> Left err <$ Hasql.interpExecute_ [HI.sql| DELETE FROM apis.issue_tickets WHERE issue_id = #{iid} AND url IS NULL |]) (pure . Right)
      lift $ Hasql.interpExecute_ [HI.sql| UPDATE apis.issue_tickets SET external_id = #{ticket.externalId}, url = #{ticket.url} WHERE issue_id = #{iid} |]
      lift $ Issues.logIssueActivity pid iid Issues.IELinked by $ Just $ AE.object ["url" AE..= ticket.url, "title" AE..= (tracker.label <> " ticket")]
      pure $ Opened ticket
  where
    create tracker issue body = case tracker.target of
      GitHubRepository rid -> runExceptT do
        (conn, ref) <- ExceptT $ openRepository pid rid
        (number, url) <- ExceptT $ first (ProviderFailed Github) <$> Git.createIssue conn ref (ticketTitle issue) body
        pure Ticket{openedIn = targetId tracker.target, externalId = show number, url}
      LinearTeam{teamId, sealedKey} -> runExceptT do
        apiKey <- ExceptT $ openKey sealedKey
        -- The issue's own id is the ticket's, so a create whose answer was lost is found again, not repeated.
        let input = AE.object ["id" AE..= iid, "teamId" AE..= teamId, "title" AE..= ticketTitle issue, "description" AE..= body]
            fields = " { id url } "
            ticketAt k d = d AE..: k >>= \t -> Ticket teamId <$> t AE..: "id" <*> t AE..: "url"
        ExceptT
          $ linear apiKey ("mutation($input: IssueCreateInput!) { issueCreate(input: $input) { issue" <> fields <> "} }") ["input" AE..= input] (\d -> d AE..: "issueCreate" >>= ticketAt "issue")
          >>= \case
            Left err -> first (const err) <$> linear apiKey ("query($id: String!) { issue(id: $id)" <> fields <> "}") ["id" AE..= iid] (ticketAt "issue")
            Right ticket -> pure $ Right ticket


ticketTitle :: Issues.Issue -> Text
ticketTitle issue = T.take 250 $ unwords $ words issue.title


-- Everything but our own links is text its sender or a model wrote, so it is escaped.
ticketBody :: Issues.Issue -> Text -> Maybe FixLink -> Text
ticketBody issue issueUrl fixM =
  T.intercalate "\n\n"
    $ catMaybes
      [ guarded (not . T.null) $ T.intercalate " · " $ catMaybes [("Service: " <>) . plain <$> issue.service, ("Environment: " <>) . plain <$> issue.environment]
      , guarded (not . T.null) $ T.intercalate "\n" $ map plain $ lines $ T.strip issue.recommendedAction
      , fixLine <$> fixM
      , Just $ "[Open in Monoscope](" <> issueUrl <> ")"
      ]


fixLine :: FixLink -> Text
fixLine fix = "Monoscope opened a pull request for this: [" <> plain fix.title <> "](" <> fix.url <> ")"


openKey :: Reader AuthContext :> es => Text -> Eff es (Either TicketError Text)
openKey sealed = do
  cfg <- (.config) <$> ask @AuthContext
  pure $ first (const $ ProviderFailed Linear "The stored key could not be read. Connect Linear again.") $ GitSync.decryptToken (encodeUtf8 cfg.apiKeyEncryptionSecretKey) sealed


-- | One GraphQL call. Linear reports failures in an @errors@ array, whatever the HTTP status.
linear :: W.HTTP :> es => Text -> Text -> [AET.Pair] -> (AE.Object -> AET.Parser a) -> Eff es (Either TicketError a)
linear apiKey query variables parser =
  Git.tryHttp (W.postWith opts "https://api.linear.app/graphql" $ AE.object ["query" AE..= query, "variables" AE..= AE.object variables]) <&> first (ProviderFailed Linear) . (>>= answer . (^. W.responseBody))
  where
    -- A personal API key goes in bare; only OAuth tokens take "Bearer".
    opts = W.defaults & W.header "Authorization" .~ [encodeUtf8 apiKey] & checkResponse ?~ (\_ _ -> pass)
    answer body = case body ^? key "errors" . nth 0 of
      Just err -> Left $ fromMaybe "Unknown error" $ err ^? key "extensions" . key "userPresentableMessage" . _String <|> err ^? key "message" . _String
      Nothing -> first toText $ AE.eitherDecode body >>= AET.parseEither (AE.withObject "reply" (AE..: "data") >=> parser)
