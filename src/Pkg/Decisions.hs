-- | Every typed judgment Monoscope asks a System One model (TypeSafe's Jev), and the code that
-- turns its calibrated probabilities into decisions. The wording lives here so it can be read,
-- audited and changed in one place; the truth tables beside it are what decide.
module Pkg.Decisions (
  Settled (..),
  settle,
  settledAt,
  DecisionFailure (..),
  Judge,
  orElse,
  decide,
  nouls,
  topOption,

  -- * Pattern deduplication
  PatternKind (..),
  pairQuestions,
  mergedPairs,
  GroupKind (..),
  GroupPass (..),
  groupRequest,
  groupVerdict,

  -- * LLM conversation signals
  signalQuestions,
  signalReason,

  -- * Issue triage
  issueQuestions,
  IssueJudgement (..),
  issueJudgement,

  -- * Proof setups
  setupQuestions,
  setupRejection,

  -- * Onboarding, bots, search, discovery
  healthQuestions,
  issueReferenceQuestions,
  referencedIssue,
  facetQuestions,
  pinnedValues,
  probeQuestions,
) where

import Data.Aeson qualified as AE
import Data.ByteString.Lazy qualified as BSL
import Data.Effectful.LLM qualified as ELLM
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Effectful (Eff, (:>))
import Effectful.Log (Log)
import Effectful.Log qualified as Log
import Effectful.Time (Time)
import Models.Projects.Projects qualified as Projects
import Pkg.DeriveUtils (DB)
import Pkg.Drain qualified as Drain
import Pkg.GenAI qualified as GenAI
import Relude
import System.Config qualified as Config


-- | Where a probability lands against the 0.7 / 0.3 bands; between them the state does not settle it.
--
-- >>> map settle [0.9, 0.7, 0.5, 0.3, 0.1]
-- [Yes,Yes,Unsettled,No,No]
data Settled = Yes | Unsettled | No
  deriving stock (Eq, Show)


settle :: Double -> Settled
settle p
  | p >= 0.7 = Yes
  | p <= 0.3 = No
  | otherwise = Unsettled


-- | Why no answers came back. 'NotConfigured' is a deployment choice, not a fault.
data DecisionFailure = NotConfigured | AllowanceSpent | MissingAnswers | RequestFailed Text
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


type Judge es = AE.Value -> Map Text ELLM.Question -> Eff es (Either DecisionFailure (Map Text ELLM.Answer))


-- | The answers, or @fallback@ with the failure logged unless decisions are not configured.
orElse :: Log :> es => Text -> a -> Either DecisionFailure a -> Eff es a
orElse what fallback = either (\failure -> fallback <$ logged failure) pure
  where
    logged = \case
      NotConfigured -> pass
      AllowanceSpent -> Log.logInfo what AllowanceSpent
      MissingAnswers -> Log.logAttention what MissingAnswers
      failure@(RequestFailed _) -> Log.logAttention what failure


-- | One request against the project's AI allowance. Output tokens are free.
decide :: (DB es, ELLM.LLM :> es, Time :> es) => Config.EnvConfig -> Projects.ProjectId -> Projects.AIUsageSource -> Judge es
decide config pid source facts questions
  | null questions || T.null config.typesafeApiKey = fmap (.content) <$> decideUnmetered config facts questions
  | otherwise =
      maybe (Left AllowanceSpent) (fmap (.content))
        <$> Projects.meteredAI pid config.typesafeModel source estimate priced (decideUnmetered config facts questions)
  where
    estimate = fromIntegral (BSL.length (AE.encode (facts, questions)) + 3) `div` 4
    priced reply = let input = maybe estimate (round . (.input)) reply.usage in Projects.AIUsageTotals input (maybe 0 (round . (.output)) reply.usage) ((input * Config.aiPriceMicrousd config.decisionInputMicrousdPerMillionTokens + 999_999) `div` 1_000_000)


-- | An unset key, or a reply missing an answer, is an error: never a "no".
decideUnmetered :: ELLM.LLM :> es => Config.EnvConfig -> AE.Value -> Map Text ELLM.Question -> Eff es (Either DecisionFailure (ELLM.Reply (Map Text ELLM.Answer)))
decideUnmetered config facts questions
  | T.null config.typesafeApiKey = pure $ Left NotConfigured
  | null questions = pure $ Right $ ELLM.unmetered mempty
  | otherwise = (complete <=< first RequestFailed) <$> ELLM.decide config.typesafeApiKey (ELLM.Decision config.typesafeModel facts questions)
  where
    complete reply = bool (Left MissingAnswers) (Right reply) (Map.keysSet reply.content == Map.keysSet questions)


nouls :: Map Text ELLM.Answer -> Map Text Double
nouls = Map.mapMaybe \case
  ELLM.AnswerNoul p -> Just p
  ELLM.AnswerChoice _ -> Nothing
  ELLM.AnswerScore _ -> Nothing


settledAt :: Map Text ELLM.Answer -> Text -> Maybe Settled
settledAt answers k = settle <$> Map.lookup k (nouls answers)


-- | The most probable option of a Choice, or level of a Score.
topOption :: ELLM.Answer -> Maybe Text
topOption = \case
  ELLM.AnswerNoul _ -> Nothing
  ELLM.AnswerChoice ps -> best ps
  ELLM.AnswerScore ps -> best ps
  where
    best = fmap fst . viaNonEmpty head . sortOn (negate . snd) . Map.toList


noul :: Text -> Text -> Text -> ELLM.Question
noul instructions yes no = ELLM.Noul instructions (Just $ ELLM.NoulCriteria yes no)


-- | Zero-padded so the keys sort in question order.
indexed :: Text -> [a] -> [(Text, a)]
indexed prefix = zip [prefix <> T.justifyRight 4 '0' (show i) | i <- [0 :: Int ..]]


data PatternKind = ErrorPatterns | LogTemplates


-- | One question per candidate pair. Each pair is in its own question, so an answer cannot be
-- attributed to the wrong pair the way a batched, renumbered list could be.
pairQuestions :: PatternKind -> [(Text, Text)] -> (AE.Value, Map Text ELLM.Question)
pairQuestions kind pairs = (AE.String background, Map.fromList $ indexed "pair_" $ map pairQuestion pairs)
  where
    pairQuestion (a, b) = noul (question <> "\nA: " <> a <> "\nB: " <> b) yes no
    (background, question, yes, no) = case kind of
      ErrorPatterns ->
        ( "Error patterns from one application, compared in pairs to remove duplicates."
        , "Do A and B come from the same bug, differing only in runtime values such as ids, timestamps, hostnames, paths or line numbers?"
        , "Both report one failure with one root cause, such as a NullPointerException at Service.process reported from line 42 and from line 87."
        , "They report different failures, such as 'x is not a function' and 'Cannot read properties of undefined', even under one error type."
        )
      LogTemplates ->
        ( "Log templates from one application. Placeholders such as <*>, {uuid}, {integer}, {ipv4} and {hex} stand for runtime values; a different placeholder type is not a different event."
        , "Do templates A and B record the same operational event?"
        , "Only placeholders differ, such as 'user <*> logged in from <*>' and 'user {uuid} logged in from {ipv4}'."
        , "A fixed word that changes the event differs, such as GET and POST, or login and logout."
        )


-- | Indices of the pairs to merge, read from each answer's key: only a settled yes merges, since an
-- unmerged duplicate costs a row and a wrong merge hides a bug.
--
-- >>> mergedPairs (Map.fromList [("pair_0000", ELLM.AnswerNoul 0.9), ("pair_0001", ELLM.AnswerNoul 0.5), ("pair_0012", ELLM.AnswerNoul 0.75)])
-- [0,12]
mergedPairs :: Map Text ELLM.Answer -> [Int]
mergedPairs answers = [i | (k, p) <- Map.toList (nouls answers), settle p == Yes, Just i <- [readMaybe . toString =<< T.stripPrefix "pair_" k]]


data GroupKind = PathSegments | ErrorMessages


-- | 'Review' asks the original question; 'Challenge' asks a different judgment that a wrong merge
-- would fail, so a merge stands only when both agree.
data GroupPass = Review | Challenge


-- | One request per group: its context in the state, one question per member, and its shape.
-- Errors compare each message with the first; a single message asks nothing about members.
groupRequest :: GroupKind -> GroupPass -> Text -> [Text] -> (AE.Value, Map Text ELLM.Question)
groupRequest kind stage context members = case kind of
  PathSegments ->
    ( AE.object ["path_prefix" AE..= context, "values_seen_at_next_position" AE..= values]
    , Map.fromList $ indexed "value_" (map (segment stage) values) <> [("shape", pathShape) | Review <- [stage]]
    )
  ErrorMessages ->
    ( AE.object ["error_type" AE..= context, "anchor_message" AE..= viaNonEmpty head values]
    , Map.fromList $ indexed "value_" (map (message stage) (drop 1 values)) <> [("shape", errorShape) | length values > 1, Review <- [stage]]
    )
  where
    values = take 25 members
    segment Review v = noul ("Did a developer write “" <> v <> "” by hand as a route name?") "A word or hyphenated words naming a resource or action, such as login, activity-logs or update_sla." "A value generated at runtime, such as an id, reference, token, slug, filename or encoded blob, even a short one."
    segment Challenge v = noul ("Is “" <> v <> "” a value generated at runtime, such as an id, reference, token, slug or filename?") "An opaque value that varies per record or request, such as 4f9a2c or cus_8ZK2." "A fixed word a developer chose, such as settings or export."
    message Review m = noul ("Does this message report the same failure as `anchor_message`, differing only in values normalisation did not reach, such as hostnames, table names or a free-text tail?\nMessage: " <> m) "The same condition in the same operation, such as 'order {int} already cancelled' and 'order {hex} already cancelled'." "A different condition, operation or subsystem, such as 'already cancelled' and 'already completed'."
    message Challenge m = noul ("Does the text that differs between this message and `anchor_message` name a different condition, operation or subsystem?\nMessage: " <> m) "The differing text changes what failed, such as 'already cancelled' against 'already completed'." "The differing text is a value, such as a hostname, table name or order number."
    pathShape = ELLM.Choice "What kind of value appears in `values_seen_at_next_position`?" $ Map.fromList [("uuid", "A UUID."), ("numeric id", "A decimal number such as 48213."), ("hex hash", "A hexadecimal digest or object id."), ("prefixed id", "An id with a type prefix, such as cus_8ZK2 or ord-1234."), ("slug", "Lowercase words joined by hyphens that name a record, such as acme-corp."), ("token", "An opaque random string, such as a session or invite token."), ("filename", "A file name with an extension."), ("date", "A calendar date or timestamp."), ("email", "An email address."), ("other", "None of these.")]
    errorShape = ELLM.Choice "What kind of text varies between the messages?" $ Map.fromList [("hostname", "A host, domain or address."), ("table or column", "A database table or column name."), ("identifier", "An id, key or reference of a record."), ("number", "A count, size or duration."), ("free text", "A free-text tail written per occurrence."), ("path", "A file or URL path."), ("other", "None of these.")]


-- | The verdict code reaches from a group's answers. A member the state does not settle makes the
-- group "routes": merging distinct routes destroys data, leaving them apart costs a row.
--
-- >>> let a ps = Map.fromList [(k, ELLM.AnswerNoul p) | (k, p) <- zip ["value_0", "value_1"] ps]
-- >>> [fst (groupVerdict PathSegments Review (a ps)) | ps <- [[0.1, 0.2], [0.9, 0.8], [0.9, 0.1], [0.1, 0.5]]]
-- [Param,Routes,Mixed,Routes]
-- >>> [fst (groupVerdict ErrorMessages Review (a ps)) | ps <- [[0.9, 0.8], [0.1, 0.2], [0.9, 0.1]]]
-- [Param,Routes,Mixed]
-- >>> [fst (groupVerdict PathSegments Challenge (a ps)) | ps <- [[0.9, 0.8], [0.9, 0.6]]]
-- [Param,Routes]
-- >>> [fst (groupVerdict ErrorMessages Challenge (a ps)) | ps <- [[0.1, 0.2], [0.1, 0.4]]]
-- [Param,Routes]
-- >>> groupVerdict PathSegments Review (Map.insert "shape" (ELLM.AnswerChoice $ Map.fromList [("uuid", 0.8), ("slug", 0.2)]) (a [0.1, 0.1]))
-- (Param,"uuid")
groupVerdict :: GroupKind -> GroupPass -> Map Text ELLM.Answer -> (Drain.GroupVerdict, Text)
groupVerdict kind stage answers = (verdict, maybe "" (fromMaybe "" . topOption) (Map.lookup "shape" answers))
  where
    members = map settle $ Map.elems $ nouls $ Map.delete "shape" answers
    -- Whether a member, settled, reads as the same route / the same bug.
    oneOf = case (kind, stage) of
      (PathSegments, Review) -> (== No)
      (PathSegments, Challenge) -> (== Yes)
      (ErrorMessages, Review) -> (== Yes)
      (ErrorMessages, Challenge) -> (== No)
    apart = case (kind, stage) of
      (PathSegments, Review) -> (== Yes)
      (ErrorMessages, Review) -> (== No)
      (_, Challenge) -> const False
    verdict
      | all oneOf members = Drain.Param
      | any oneOf members && all (\m -> oneOf m || apart m) members = Drain.Mixed
      | otherwise = Drain.Routes


-- | One question per signal, all over the same conversation, which is read once for every signal.
signalQuestions :: [(Text, Text, Text)] -> Map Text ELLM.Question
signalQuestions signals = Map.fromList [(key, ELLM.Noul ("Does `conversation` show this, which the signal “" <> name <> "” describes: " <> description) Nothing) | (key, name, description) <- signals]


-- | Stored beside a verdict as its reason.
--
-- >>> signalReason 0.866
-- "Judged 87% likely by a decision model"
signalReason :: Double -> Text
signalReason p = "Judged " <> show @Text (round @Double @Int (p * 100)) <> "% likely by a decision model"


-- | Severity, error category and migration complexity for one issue, in one request over its facts.
-- Severity is skipped for API changes (their schema diff decides it) and the category is asked only
-- of runtime exceptions.
issueQuestions :: Bool -> Bool -> Map Text ELLM.Question
issueQuestions askSeverity askCategory =
  Map.fromList
    $ [("complexity", ELLM.Score "How much work will developers need to resolve this issue?" ["Developers need no change, or a small local one such as a config value or a guard.", "Developers change code in one service, such as handling a new field or fixing one call site.", "Developers coordinate changes across services or clients, such as migrating every client to a new required field."])]
    <> [ q
       | askSeverity
       , q <-
           [ ("auth", noul "Does the issue involve authentication or authorization, such as logins, tokens, sessions or permissions?" "Sign-in, token checks or access rules fail or change." "The issue is in other functionality, such as search or reporting.")
           , ("core_flow", noul "Does the issue affect core or revenue-bearing functionality, such as checkout, payments, signup or the main user flow?" "A step users must complete to use or pay for the product fails or slows." "A secondary feature, background report or internal tool is affected.")
           , ("users_affected", noul "Are users of the service seeing errors or failed requests because of this issue?" "Requests from users fail, error pages show, or user-facing logs report errors." "Only info or debug output, internal jobs or low-volume noise is affected.")
           , ("production", noul "Did the issue happen in production?" "The facts name a production service, environment or SLO." "The facts name a development, staging, test or preview environment.")
           ]
       ]
    <> [ ("category", ELLM.Choice "What is the root cause category of this runtime exception?" categories)
       | askCategory
       ]
  where
    categories =
      Map.fromList
        [ ("network", "A connection, DNS or socket failure between services.")
        , ("auth", "Credentials, tokens or sessions are missing, invalid or expired.")
        , ("permissions", "The caller is identified but not allowed to perform the action.")
        , ("validation", "Input failed a check, such as a malformed or missing field.")
        , ("resource", "A pool, memory, disk or quota ran out.")
        , ("config", "A setting, environment variable or feature flag is missing or wrong.")
        , ("dependency", "A library or external service returned an error or changed behaviour.")
        , ("runtime", "A programming error, such as a null access or a wrong type.")
        , ("data", "Stored data is missing, duplicated or inconsistent.")
        , ("timeout", "An operation took too long and was cancelled.")
        ]


data IssueJudgement = IssueJudgement {complexity :: Text, critical :: Maybe Bool, category :: Maybe Text}
  deriving stock (Eq, Show)


-- | Critical when it is not settled as outside production and touches auth, a core flow or users.
-- Nothing when the complexity answer is not one of the three levels asked.
--
-- >>> let n = ELLM.AnswerNoul
-- >>> let base = Map.fromList [("complexity", ELLM.AnswerScore $ Map.fromList [("0", 0.1), ("1", 0.2), ("2", 0.7)]), ("auth", n 0.1), ("core_flow", n 0.9), ("users_affected", n 0.2), ("production", n 0.5)]
-- >>> issueJudgement base
-- Just (IssueJudgement {complexity = "high", critical = Just True, category = Nothing})
-- >>> map (fmap (.critical) . issueJudgement . ($ base)) [Map.insert "production" (n 0.1), Map.insert "core_flow" (n 0.5)]
-- [Just (Just False),Just (Just False)]
-- >>> issueJudgement $ Map.fromList [("complexity", ELLM.AnswerScore $ Map.fromList [("0", 0.6), ("1", 0.4)]), ("category", ELLM.AnswerChoice $ Map.fromList [("timeout", 0.7), ("network", 0.3)])]
-- Just (IssueJudgement {complexity = "low", critical = Nothing, category = Just "timeout"})
-- >>> issueJudgement $ Map.insert "complexity" (n 0.9) base
-- Nothing
issueJudgement :: Map Text ELLM.Answer -> Maybe IssueJudgement
issueJudgement answers = do
  complexity <- Map.lookup "complexity" answers >>= topOption >>= readMaybe . toString >>= (["low", "medium", "high"] !!?)
  pure IssueJudgement{complexity, critical = (\p -> p /= No && any ((== Just Yes) . settledAt answers) ["auth", "core_flow", "users_affected"]) <$> settledAt answers "production", category = Map.lookup "category" answers >>= topOption}


-- | What a proof setup must do, and must not, each asked alone. 'setupRejection' names the failure.
setupQuestions :: Map Text ELLM.Question
setupQuestions =
  Map.fromList
    [ ("builds_revision", noul "Does `setup_script` build the checked-out revision before starting the app?" "It runs the repository's build, such as npm run build, cargo build or docker build, before the start command." "It starts an executable or image an earlier build left behind without building first.")
    , ("starts_own_app", noul "Does `setup_script` start the repository's own application, as its users reach it?" "It starts the app's server or frontend from the repository, such as npm start or ./bin/server." "It starts something else, such as a generic web server or another project.")
    , ("serves_harness", noul "Does `setup_script` serve a benchmark, demo, storybook or test-harness page?" "It opens a page such as bench/live-tail.html, a storybook or a demo route." "It serves the application's real pages.")
    , ("stub_server", noul "Does `setup_script` serve a static or stub server instead of the app?" "It runs a static file server, a mock or a stub that answers in the app's place, such as python -m http.server." "Every request reaches the application itself.")
    , ("invents_sessions", noul "Does `setup_script` write session values that the app never issued?" "It writes cookies, tokens or session rows by hand rather than signing in through the app." "It obtains every login by signing in or registering through the app.")
    ]


-- | The first failure the answers settle; an unsettled question keeps the setup, as a failed call does.
--
-- >>> let a ps = Map.fromList [(k, ELLM.AnswerNoul p) | (k, p) <- zip ["builds_revision", "starts_own_app", "serves_harness", "stub_server", "invents_sessions"] ps]
-- >>> map (setupRejection . a) [[0.9, 0.9, 0.1, 0.1, 0.1], [0.5, 0.9, 0.5, 0.1, 0.1], [0.9, 0.9, 0.8, 0.1, 0.1], [0.1, 0.9, 0.1, 0.1, 0.9]]
-- [Nothing,Nothing,Just "It serves a benchmark, demo, storybook or test-harness page instead of the app.",Just "It does not build the checked-out revision before starting the app."]
setupRejection :: Map Text ELLM.Answer -> Maybe Text
setupRejection answers = viaNonEmpty head [reason | (k, failing, reason) <- checks, settledAt answers k == Just failing]
  where
    checks =
      [ ("builds_revision", No, "It does not build the checked-out revision before starting the app.")
      , ("starts_own_app", No, "It does not start the repository's own app.")
      , ("serves_harness", Yes, "It serves a benchmark, demo, storybook or test-harness page instead of the app.")
      , ("stub_server", Yes, "It serves a static or stub server instead of the app.")
      , ("invents_sessions", Yes, "It invents session values the app never issued.")
      ]


-- | Per reachable probe: is it a health check, or an HTML shell that answers every path?
healthQuestions :: [(Text, Text)] -> Map Text ELLM.Question
healthQuestions probes = Map.fromList [(url, noul ("Is this response from a health-check endpoint that reports whether the service is up?\n" <> described) "A JSON or text status reply, such as {\"status\":\"ok\"} from /health or pong from /ping." "An HTML page, an app shell served on every path, or any page that is not a status check.") | (url, described) <- probes]


-- | Which open issue, if any, a chat message is about. Option names are the titles the model reads.
issueReferenceQuestions :: [Text] -> Map Text ELLM.Question
issueReferenceQuestions titles =
  Map.fromList
    [ ("refers", noul "Does `message` ask about one specific issue listed in `open_issues`?" "It names or describes one listed error, alert or change, such as 'why is checkout throwing NullPointerException?'." "It asks a general question, such as 'how many requests did we serve today?', or about something not listed.")
    , ("issue", ELLM.Choice "Which issue in `open_issues` does `message` ask about?" (Map.fromList [(t, "") | t <- titles]))
    ]


-- | The referenced title, when the message settles that it refers to one.
--
-- >>> referencedIssue $ Map.fromList [("refers", ELLM.AnswerNoul 0.9), ("issue", ELLM.AnswerChoice $ Map.fromList [("Checkout NPE", 0.8), ("Slow search", 0.2)])]
-- Just "Checkout NPE"
-- >>> referencedIssue $ Map.fromList [("refers", ELLM.AnswerNoul 0.5), ("issue", ELLM.AnswerChoice $ Map.fromList [("Checkout NPE", 0.8)])]
-- Nothing
referencedIssue :: Map Text ELLM.Answer -> Maybe Text
referencedIssue answers = guard (settledAt answers "refers" == Just Yes) *> (Map.lookup "issue" answers >>= topOption)


-- | Per facet field: does the request name one of its values, and which. Option names are the values.
facetQuestions :: [(Text, [Text])] -> Map Text ELLM.Question
facetQuestions fields =
  Map.fromList
    $ concat
      [ [ ("names " <> field, noul ("Does `request` name a specific " <> field <> " value from this project?") "It names or describes one, such as a service, status or operation the data contains." "It names none, or only a time range or a general aggregate.")
        , ("value " <> field, ELLM.Choice ("Which " <> field <> " value does `request` name?") (Map.fromList [(v, "") | v <- take 255 values]))
        ]
      | (field, values) <- fields
      , not (null values)
      ]


-- | (field, value) the request settles that it names.
--
-- >>> pinnedValues $ Map.fromList [("names service", ELLM.AnswerNoul 0.9), ("value service", ELLM.AnswerChoice $ Map.fromList [("checkout-svc", 0.9)]), ("names level", ELLM.AnswerNoul 0.2), ("value level", ELLM.AnswerChoice $ Map.fromList [("ERROR", 0.6)])]
-- [("service","checkout-svc")]
pinnedValues :: Map Text ELLM.Answer -> [(Text, Text)]
pinnedValues answers = [(field, v) | (k, p) <- Map.toList (nouls answers), settle p == Yes, Just field <- [T.stripPrefix "names " k], Just v <- [Map.lookup ("value " <> field) answers >>= topOption]]


-- | Per new endpoint: a scan or bot probe, rather than a route the service serves?
probeQuestions :: [(Text, Text)] -> Map Text ELLM.Question
probeQuestions endpoints = Map.fromList [(key, noul ("Is this request a vulnerability scan or bot probe, rather than a call to a route the service serves?\n" <> described) "The path hunts for secrets, admin panels or files the service does not serve, such as /.env, /wp-admin/setup.php or /.ssh/id_rsa." "The path names a resource or action of the service's own API, such as /api/orders/{id} or /v1/login.") | (key, described) <- endpoints]
