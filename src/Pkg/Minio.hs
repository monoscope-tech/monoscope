module Pkg.Minio (isTransientError, isRefusal, runMinio) where

import Control.Retry (exponentialBackoff, limitRetries, retrying)
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Manager, responseStatus)
import Network.HTTP.Types (statusCode)
import Network.Minio (MinioErr (..), ServiceErr (..))
import Network.Minio qualified as Minio
import Relude


-- | Whether a storage error is likely to clear on a retry. Callers use the same
-- classification to keep transient outages visible without filing a durable issue.
isTransientError :: Minio.MinioErr -> Bool
isTransientError = \case
  MErrHTTP (HttpExceptionRequest _ c) -> case c of StatusCodeException r _ -> statusCode (responseStatus r) >= 500; ConnectionFailure _ -> True; ConnectionClosed -> True; _ -> False
  MErrHTTP _; MErrIO _ -> False
  MErrService (ServiceErr code _) -> code `elem` ["InternalError", "RequestTimeout", "ServiceUnavailable", "SlowDown", "Throttling"]
  MErrService _; MErrValidation _ -> False


-- | Whether the store turned the caller away: its credentials, permissions or bucket are wrong, which only
-- changing them can mend. Anything ambiguous (a timeout, an odd response) is not a refusal.
isRefusal :: Minio.MinioErr -> Bool
isRefusal = \case
  MErrHTTP (HttpExceptionRequest _ (StatusCodeException r _)) -> statusCode (responseStatus r) `elem` [401, 403, 404]
  MErrHTTP _; MErrIO _; MErrValidation _ -> False
  MErrService NoSuchBucket -> True
  MErrService (ServiceErr code _) -> code `elem` ["AccessDenied", "InvalidAccessKeyId", "SignatureDoesNotMatch"]
  MErrService _ -> False


-- | Reuse the application transport while keeping credentials, endpoint,
-- region and bucket-location cache local to this operation.
runMinio :: Manager -> Minio.ConnectInfo -> Minio.Minio a -> IO (Either Minio.MinioErr a)
runMinio manager config action =
  retrying (exponentialBackoff 100000 <> limitRetries 2) (\_ -> pure . either isTransientError (const False)) \_ -> do
    connection <- Minio.mkMinioConn config manager
    Minio.runMinioWith connection action
