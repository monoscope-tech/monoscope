module Data.Effectful.LLMSpec (spec) where

import Data.ByteString qualified as BS
import Data.Effectful.LLM (embedDocumentsBounded, embedDocumentsWithProgress, openAIEmbeddings, requestEmbeddings)
import Data.Text qualified as T
import Network.HTTP.Client qualified as HC
import Network.HTTP.Types (mkStatus)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Relude
import Test.Hspec


spec :: Spec
spec = do
  describe "durable embedding progress" do
    let cases :: [(String, [Int], [(Int, [Float])])]
        cases = [("completed documents survive a later failure", [36, 36], [(1, [1, 0])]), ("an unfinished document is never saved", [72], [])]
    forM_ cases \(label, sizes, expected) ->
      it label do
        saved <- newIORef []
        calls <- newIORef (0 :: Int)
        let docs = zip [1 :: Int ..] $ map (\n -> T.replicate (8188 * n) "a") sizes
            request batch = do
              modifyIORef' calls (+ 1)
              call <- readIORef calls
              pure $ if call == 2 then Left "provider unavailable" else Right (replicate (length batch) [1, 0])
        embedDocumentsWithProgress (embedDocumentsBounded request) (modifyIORef' saved . flip (<>)) docs
          `shouldReturn` Left "provider unavailable"
        readIORef saved `shouldReturn` expected
        readIORef calls `shouldReturn` 2

    it "returns and saves all document identities in input order" do
      saved <- newIORef []
      let docs = [(i, T.replicate 8191 "a") | i <- [1 :: Int .. 80]]
          request batch = pure $ Right $ replicate (length batch) [1, 0]
          expected = [(i, [1, 0]) | i <- [1 :: Int .. 80]]
      embedDocumentsWithProgress (embedDocumentsBounded request) (modifyIORef' saved . flip (<>)) docs `shouldReturn` Right expected
      readIORef saved `shouldReturn` expected

  describe "bounded embedding requests" do
    it "preserves long Unicode documents and keeps every request inside provider limits" do
      seen <- newIORef []
      let texts = ["short", T.replicate 100000 "🌍", T.replicate 400000 "abc "]
          request batch = do
            let sizes = map (BS.length . encodeUtf8) batch
            modifyIORef' seen (<> batch)
            pure
              $ if all (\n -> n > 0 && n < 8192) sizes && sum sizes <= 300000
                then Right (replicate (length batch) [1, 0])
                else Left "provider input limit exceeded"
      result <- embedDocumentsBounded request texts
      result `shouldBe` Right [[1, 0], [1, 0], [1, 0]]
      (mconcat <$> readIORef seen) `shouldReturn` mconcat texts

    it "rejects missing provider vectors instead of shifting document assignments" do
      embedDocumentsBounded (\_ -> pure $ Right []) ["hello"]
        `shouldReturn` Left "Embedding response count does not match request"

    it "does not call the provider for an empty input list" do
      embedDocumentsBounded (\_ -> expectationFailure "unexpected request" $> Left "called") []
        `shouldReturn` Right []

    it "combines all chunks by length and preserves document ordering" do
      let long = T.replicate 8188 "a" <> T.replicate 2047 "b"
          inputs = ["first", long, "last"]
          vector doc = case doc of
            "first" -> [0, 1]
            "last" -> [-1, 0]
            t | T.all (== 'a') t -> [1, 0]
            _ -> [0, 1]
      result <- embedDocumentsBounded (pure . Right . map vector) inputs
      case result of
        Right [firstVector, [x, y], lastVector] -> do
          firstVector `shouldBe` [0, 1]
          lastVector `shouldBe` [-1, 0]
          abs (x - 4 / sqrt 17) `shouldSatisfy` (< 0.000001)
          abs (y - 1 / sqrt 17) `shouldSatisfy` (< 0.000001)
        _ -> expectationFailure $ show result

    it "stops after a provider failure" do
      calls <- newIORef (0 :: Int)
      let request _ = modifyIORef' calls (+ 1) $> Left "rate limited"
      embedDocumentsBounded request [T.replicate 100000 "🌍"]
        `shouldReturn` Left "rate limited"
      readIORef calls `shouldReturn` 1

    it "fills byte-sized chunks for ASCII text" do
      calls <- newIORef (0 :: Int)
      let request batch = modifyIORef' calls (+ 1) $> Right (replicate (length batch) [1, 0])
      embedDocumentsBounded request [T.replicate 50000 "abc "]
        `shouldReturn` Right [[1, 0]]
      readIORef calls `shouldReturn` 1

    it "combines distinct vectors across request boundaries" do
      let input = T.replicate (8188 * 40) "a" <> T.replicate 8188 "b"
          vector doc = if T.all (== 'a') doc then [1, 0] else [0, 1]
      result <- embedDocumentsBounded (pure . Right . map vector) [input]
      case result of
        Right [[x, y]] -> do
          abs (x - 40 / sqrt 1601) `shouldSatisfy` (< 0.000001)
          abs (y - 1 / sqrt 1601) `shouldSatisfy` (< 0.000001)
        _ -> expectationFailure $ show result

  describe "embedding requests" do
    let limited = (429, "{\"error\":{\"code\":\"rate_limit_exceeded\"}}")
        spent = (429, "{\"error\":{\"code\":\"insufficient_quota\"}}")
        vectors = (200, "{\"data\":[{\"index\":1,\"embedding\":[0,1]},{\"index\":0,\"embedding\":[1,0]}],\"usage\":null}")
        cases :: [(String, [(Int, LByteString)], Maybe [[Float]], Int)]
        cases =
          [ ("retries a rate limit and orders vectors by input", [limited, limited, vectors], Just [[1, 0], [0, 1]], 3)
          , ("gives up after two retries", replicate 4 limited, Nothing, 3)
          , ("does not retry an exhausted quota", [spent, vectors], Nothing, 1)
          ]
    forM_ cases \(label, replies, expected, requests) ->
      it label do
        remaining <- newIORef replies
        let app _ respond = do
              (status, body) <- atomicModifyIORef' remaining \case r : rs -> (rs, r); [] -> ([], (500, ""))
              respond $ responseLBS (mkStatus status "") [("Retry-After", "0")] body
        testWithApplication (pure app) \port -> do
          manager <- HC.newManager HC.defaultManagerSettings
          result <- requestEmbeddings manager (openAIEmbeddings "key" $ "http://127.0.0.1:" <> show port) ["a", "b"]
          rightToMaybe result `shouldBe` expected
          (length replies -) . length <$> readIORef remaining `shouldReturn` requests
