module Pkg.Minio (runMinio) where

import Control.Retry (exponentialBackoff, limitRetries, retrying)
import Network.HTTP.Client (Manager)
import Network.Minio (MinioErr (..), ServiceErr (..))
import Network.Minio qualified as Minio
import Relude


-- | Reuse the application transport while keeping credentials, endpoint,
-- region and bucket-location cache local to this operation.
runMinio :: Manager -> Minio.ConnectInfo -> Minio.Minio a -> IO (Either Minio.MinioErr a)
runMinio manager config action =
  retrying (exponentialBackoff 100000 <> limitRetries 2) (\_ -> pure . either isTransient (const False)) \_ -> do
    connection <- Minio.mkMinioConn config manager
    Minio.runMinioWith connection action
  where
    isTransient = \case
      MErrHTTP _ -> True
      MErrIO _ -> True
      MErrService (ServiceErr code _) -> code `elem` ["InternalError", "RequestTimeout", "ServiceUnavailable", "SlowDown", "Throttling"]
      MErrService _ -> False
      MErrValidation _ -> False
