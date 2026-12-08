{-# LANGUAGE OverloadedStrings #-}

-- Talstack's shape: a cabal-built Haskell server, sign-in through WorkOS, and signed-out pages answered with a
-- 404 page rather than a redirect, so a broken login renders a page instead of failing loudly.
module Main (main) where

import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy.Char8 qualified as L
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Network.HTTP.Types (hContentType, hLocation, status200, status302, status404)
import Network.Wai (Application, queryString, rawPathInfo, requestHeaders, responseLBS)
import Network.Wai.Handler.Warp (run)
import System.Environment (getEnv)
import System.Process (readProcess)

main :: IO ()
main = do
  port <- read <$> getEnv "PORT"
  workos <- getEnv "WORKOS_API_URL"
  client <- getEnv "WORKOS_CLIENT_ID"
  sessions <- newIORef ([] :: [B.ByteString])
  let callback = "http://127.0.0.1:" <> show port <> "/callback"
  run port $ app workos client callback sessions

app :: String -> String -> String -> IORef [B.ByteString] -> Application
app workos client callback sessions req respond = case rawPathInfo req of
  "/login" -> respond $ redirect $ B.pack $ workos <> "/user_management/authorize?provider=authkit&response_type=code&client_id=" <> client <> "&redirect_uri=" <> callback
  "/callback" -> do
    -- The server exchanges the code with WorkOS itself, as AuthKit apps do; curl keeps the canary's dependencies small.
    user <- readProcess "curl" ["-sf", "-X", "POST", workos <> "/user_management/authenticate", "-d", "grant_type=authorization_code&code=" <> maybe "" (maybe "" B.unpack) (lookup "code" (queryString req))] ""
    let sid = "workos-" <> B.pack (show (length user))
    atomicModifyIORef' sessions (\known -> (sid : known, ()))
    respond $ responseLBS status302 [(hLocation, "/"), ("Set-Cookie", "sid=" <> sid <> "; Path=/; HttpOnly")] ""
  _ -> do
    known <- readIORef sessions
    let cookie = maybe "" id (lookup "Cookie" (requestHeaders req))
        signedIn = any (\sid -> ("sid=" <> sid) `B.isInfixOf` cookie) known
    respond $
      if signedIn
        then html status200 "<title>Canary</title><main style=\"width:600px\"><h1>Orders</h1><p>Signed in as Proof User</p></main>"
        else html status404 "<title>Not found</title><main style=\"width:600px\"><p>Looks like this page took a wrong turn.</p></main>"
  where
    redirect to = responseLBS status302 [(hLocation, to)] ""
    html status body = responseLBS status [(hContentType, "text/html")] (L.pack body)
