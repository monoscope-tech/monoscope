module Pkg.DecisionsSpec (spec) where

import Data.Aeson qualified as AE
import Data.Map.Strict qualified as Map
import Models.Projects.Projects qualified as Projects
import Pkg.Decisions qualified as D
import Pkg.Drain (GroupVerdict (..))
import Pkg.TestUtils
import System.Config (AuthContext (..), EnvConfig (..))


-- | Every judgment, asked of Jev with clear-cut fixtures that differ from the criteria's own examples.
-- Recorded once with @UPDATE_GOLDEN=true@ and a real @TYPESAFE_API_KEY@; replayed from test/golden after.
spec :: Spec
spec = aroundAll withTestResources do
  let ask' tr qs = do
        key <- maybe "golden-replay" toText . mfilter (not . null) <$> lookupEnv "TYPESAFE_API_KEY"
        runTestBg frozenTime tr (uncurry (D.decide tr.trATCtx.config{typesafeApiKey = key} testPid Projects.UsageBackground) qs) >>= either (fail . show) pure
      settled = fmap (Map.map D.settle . D.nouls)
      reviewed tr kind stage context = fmap (D.groupVerdict kind stage) . ask' tr . D.groupRequest kind stage context

  it "merges: one pattern, one route, one bug only when it is" \tr -> do
    D.mergedPairs
      <$> ask' tr (D.pairQuestions D.ErrorPatterns [("KeyError: 'user_id' in handlers/orders.py line 12", "KeyError: 'user_id' in handlers/orders.py line 48"), ("ValueError: invalid literal for int() with base 10: 'abc'", "ValueError: too many values to unpack (expected 2)")])
      `shouldReturn` [0]
    D.mergedPairs
      <$> ask' tr (D.pairQuestions D.LogTemplates [("payment <*> captured for order <*>", "payment {uuid} captured for order {integer}"), ("cache hit for key <*>", "cache miss for key <*>")])
      `shouldReturn` [0]
    let invoices = ["inv_8ZK2LQ", "inv_3MXP0A", "inv_Q7RT4C"]
    reviewed tr D.PathSegments D.Review "/api/v1/invoices" invoices `shouldReturn` (Param, "prefixed id")
    reviewed tr D.PathSegments D.Challenge "/api/v1/invoices" invoices `shouldReturn` (Param, "")
    fst <$> reviewed tr D.PathSegments D.Review "/api/v1/account" ["login", "logout", "reset-password"] `shouldReturn` Routes
    let hosts = ["could not connect to db-primary.internal: connection refused", "could not connect to db-replica-2.internal: connection refused"]
    fst <$> reviewed tr D.ErrorMessages D.Review "ConnectionError" hosts `shouldReturn` Param
    fst <$> reviewed tr D.ErrorMessages D.Challenge "ConnectionError" hosts `shouldReturn` Param
    fst <$> reviewed tr D.ErrorMessages D.Review "SubscriptionError" ["subscription {uuid} has expired", "subscription {uuid} was not found"] `shouldReturn` Routes

  it "triage: signals, issue severity and category, proof setups" \tr -> do
    let conversation = AE.object ["conversation" AE..= ("Opening request: Checkout takes 9 seconds since this morning. Why?\nassistant: [calls search_traces] The payment service's p99 rose after the 08:00 deploy." :: Text)]
    settled (ask' tr (conversation, D.signalQuestions [("slow", "Slow checkout", "The user asks why checkout is slow."), ("refund", "Refund request", "The user asks for a refund of a payment.")]))
      `shouldReturn` Map.fromList [("refund", D.No), ("slow", D.Yes)]
    let issue facts = D.issueJudgement <$> ask' tr (AE.object facts, D.issueQuestions True True)
    Just crash <- issue ["Issue type" AE..= ("Runtime exception" :: Text), "Title" AE..= ("NullPointerException in CheckoutController.placeOrder" :: Text), "Error message" AE..= ("Cannot invoke \"Cart.total()\" because \"cart\" is null" :: Text), "Service" AE..= ("checkout" :: Text), "Environment" AE..= ("production" :: Text), "Request context" AE..= ("POST /api/checkout" :: Text), "Occurrences" AE..= (340 :: Int)]
    (crash.critical, crash.category) `shouldBe` (Just True, Just "runtime")
    Just warmup <- issue ["Issue type" AE..= ("Log pattern" :: Text), "Title" AE..= ("cache warmed in <*> ms" :: Text), "Log level" AE..= ("debug" :: Text), "Service" AE..= ("catalog-worker" :: Text), "Environment" AE..= ("staging" :: Text), "Occurrences" AE..= (12 :: Int)]
    warmup.critical `shouldBe` Just False
    let setup script = D.setupRejection <$> ask' tr (AE.object ["repository" AE..= ("acme/shop" :: Text), "setup_script" AE..= (script :: Text)], D.setupQuestions)
    setup "npm ci && npm run build-storybook && npx http-server storybook-static -p 3000" >>= (`shouldSatisfy` isJust)
    setup "npm ci && npm run build && (npm run start -- --port 3000 &) && npx wait-on http://localhost:3000 && curl -c admin.cookies -d 'email=admin@acme.test&password=secret' http://localhost:3000/api/signup"
      `shouldReturn` Nothing

  it "routing: health checks, issue references, named facet values, scanner probes" \tr -> do
    settled (ask' tr (AE.String "HTTP probe results for a service being set up for uptime monitoring.", D.healthQuestions [("health", "URL: https://api.acme.io/healthz\nStatus: 200\nContent-Type: application/json\nBody: {\"status\":\"ok\",\"db\":\"up\"}"), ("shell", "URL: https://app.acme.io/status\nStatus: 200\nContent-Type: text/html\nBody: <!doctype html><html><body><div id=\"root\"></div><script src=\"/assets/app.js\"></script>")]))
      `shouldReturn` Map.fromList [("health", D.Yes), ("shell", D.No)]
    let open = ["NullPointerException in CheckoutController.placeOrder", "Slow search queries on catalog-service", "New endpoint GET /api/v2/orders"]
        reference message = D.referencedIssue <$> ask' tr (AE.object ["message" AE..= (message :: Text), "open_issues" AE..= open], D.issueReferenceQuestions open)
    reference "why is checkout throwing a null pointer since this morning?" `shouldReturn` Just "NullPointerException in CheckoutController.placeOrder"
    reference "how many requests did we serve yesterday?" `shouldReturn` Nothing
    D.pinnedValues
      <$> ask' tr (AE.object ["request" AE..= ("show failed POST requests to the checkout service" :: Text)], D.facetQuestions [("resource.service.name", ["checkout-svc", "catalog-svc", "auth-svc"]), ("attributes.http.request.method", ["GET", "POST"])])
      >>= (`shouldMatchList` [("resource.service.name", "checkout-svc"), ("attributes.http.request.method", "POST")])
    settled (ask' tr (AE.String "Endpoints first seen in a project's inbound HTTP traffic.", D.probeQuestions [("probe", "GET /wp-login.php\nHost: 203.0.113.7\nService: api"), ("route", "GET /api/v1/orders/{id}/invoice\nHost: api.acme.io\nService: orders")]))
      `shouldReturn` Map.fromList [("probe", D.Yes), ("route", D.No)]
