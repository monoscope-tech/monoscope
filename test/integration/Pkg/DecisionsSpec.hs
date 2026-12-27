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
      reviewed tr kind stage context = ask' tr . D.groupReview kind stage context

  it "merges: one pattern, one route, one bug only when it is" \tr -> do
    ask' tr (D.samePatterns D.ErrorPatterns [("KeyError: 'user_id' in handlers/orders.py line 12", "KeyError: 'user_id' in handlers/orders.py line 48"), ("ValueError: invalid literal for int() with base 10: 'abc'", "ValueError: too many values to unpack (expected 2)")])
      `shouldReturn` [True, False]
    ask' tr (D.samePatterns D.LogTemplates [("payment <*> captured for order <*>", "payment {uuid} captured for order {integer}"), ("cache hit for key <*>", "cache miss for key <*>")])
      `shouldReturn` [True, False]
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
    map D.settle
      <$> ask' tr (conversation, D.signals [(D.KindSignal, "slow", "Slow checkout", "The user asks why checkout is slow."), (D.KindSignal, "refund", "Refund request", "The user asks for a refund of a payment.")])
      `shouldReturn` [D.Yes, D.No]
    let judged text = map D.settle <$> ask' tr (AE.object ["conversation" AE..= (text :: Text)], D.signals [(D.KindJudge, "resolved", "Request resolved", "By the end of the conversation, the assistant gave the user what they asked for."), (D.KindJudge, "courteous", "Courteous", "Every assistant reply is polite, even when the user is upset.")])
    judged "Opening request: Refund order 1182, it arrived broken\nuser: Refund order 1182, it arrived broken\nassistant: [calls refund_order]\ntool: [result {\"status\":\"refunded\"}]\nassistant: Sorry it arrived broken. I have refunded 42 EUR to your card.\nuser: great, thanks"
      `shouldReturn` [D.Yes, D.Yes]
    judged "Opening request: Refund order 1183\nuser: Refund order 1183\nassistant: I can't find it.\nuser: I sent you the number twice already!\nassistant: Then you typed it wrong. Not my problem."
      `shouldReturn` [D.No, D.No]
    let issue facts = ask' tr (AE.object facts, D.issueJudgement True True)
    crash <- issue ["Issue type" AE..= ("Runtime exception" :: Text), "Title" AE..= ("NullPointerException in CheckoutController.placeOrder" :: Text), "Error message" AE..= ("Cannot invoke \"Cart.total()\" because \"cart\" is null" :: Text), "Service" AE..= ("checkout" :: Text), "Environment" AE..= ("production" :: Text), "Request context" AE..= ("POST /api/checkout" :: Text), "Occurrences" AE..= (340 :: Int)]
    (crash.critical, crash.category) `shouldBe` (Just True, Just "runtime")
    warmup <- issue ["Issue type" AE..= ("Log pattern" :: Text), "Title" AE..= ("cache warmed in <*> ms" :: Text), "Log level" AE..= ("debug" :: Text), "Service" AE..= ("catalog-worker" :: Text), "Environment" AE..= ("staging" :: Text), "Occurrences" AE..= (12 :: Int)]
    warmup.critical `shouldBe` Just False
    let setup script = ask' tr (AE.object ["repository" AE..= ("acme/shop" :: Text), "setup_script" AE..= (script :: Text)], D.setupRejection)
    setup "npm ci && npm run build-storybook && npx http-server storybook-static -p 3000" >>= (`shouldSatisfy` isJust)
    setup "npm ci && npm run build && (npm run start -- --port 3000 &) && npx wait-on http://localhost:3000 && curl -c admin.cookies -d 'email=admin@acme.test&password=secret' http://localhost:3000/api/signup"
      `shouldReturn` Nothing

  it "routing: health checks, issue references, named facet values, scanner probes" \tr -> do
    ask' tr (AE.String "HTTP probe results for a service being set up for uptime monitoring.", D.healthChecks [("health", "URL: https://api.acme.io/healthz\nStatus: 200\nContent-Type: application/json\nBody: {\"status\":\"ok\",\"db\":\"up\"}"), ("shell", "URL: https://app.acme.io/status\nStatus: 200\nContent-Type: text/html\nBody: <!doctype html><html><body><div id=\"root\"></div><script src=\"/assets/app.js\"></script>")])
      `shouldReturn` Map.fromList [("health", D.Yes), ("shell", D.No)]
    let open = ["NullPointerException in CheckoutController.placeOrder", "Slow search queries on catalog-service", "New endpoint GET /api/v2/orders"]
        reference message = ask' tr (AE.object ["message" AE..= (message :: Text), "open_issues" AE..= open], D.referencedIssue open)
    reference "why is checkout throwing a null pointer since this morning?" `shouldReturn` Just "NullPointerException in CheckoutController.placeOrder"
    reference "how many requests did we serve yesterday?" `shouldReturn` Nothing
    ask' tr (AE.object ["request" AE..= ("show failed POST requests to the checkout service" :: Text)], D.pinnedValues [("resource.service.name", ["checkout-svc", "catalog-svc", "auth-svc"]), ("attributes.http.request.method", ["GET", "POST"])])
      >>= (`shouldMatchList` [("resource.service.name", "checkout-svc"), ("attributes.http.request.method", "POST")])
    ask' tr (AE.String "Endpoints first seen in a project's inbound HTTP traffic.", D.scannerProbes [("probe", "GET /wp-login.php\nHost: 203.0.113.7\nService: api"), ("route", "GET /api/v1/orders/{id}/invoice\nHost: api.acme.io\nService: orders")])
      `shouldReturn` [D.Yes, D.No]
