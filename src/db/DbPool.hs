-- | Minimal hasql connection pool on top of @resource-pool@.
--
-- Mirrors the @hasql-pool@ API ('use', 'UsageError') so it can be swapped for
-- the real package once the project moves to hasql >= 1.6 (hasql-pool versions
-- that support hasql 1.5 require an outdated resource-pool < 0.3).
--
-- Connections are opened lazily on first use, so the server starts even when
-- Postgres is down. A connection whose session fails at the client/connection
-- level, or throws, is discarded instead of being returned to the pool.
module DbPool (Pool, UsageError(..), acquirePool, releasePool, use) where

import Control.Exception (Exception, mask, onException, throwIO, try)
import qualified Data.Pool as RP
import qualified Hasql.Connection as C
import qualified Hasql.Session as S

newtype Pool = Pool (RP.Pool C.Connection)

data UsageError
    = ConnectionError C.ConnectionError
    | SessionError S.QueryError
    deriving (Show, Eq)

newtype ConnectionFailed = ConnectionFailed C.ConnectionError
    deriving Show

instance Exception ConnectionFailed

-- | @acquirePool size idleSeconds settings@
acquirePool :: Int -> Double -> C.Settings -> IO Pool
acquirePool size idle settings =
    Pool <$> RP.newPool (RP.defaultPoolConfig open C.release idle size)
  where
    open = C.acquire settings >>= either (throwIO . ConnectionFailed) pure

releasePool :: Pool -> IO ()
releasePool (Pool p) = RP.destroyAllResources p

use :: Pool -> S.Session a -> IO (Either UsageError a)
use (Pool p) session = mask $ \restore -> do
    taken <- try (restore (RP.takeResource p))
    case taken of
        Left (ConnectionFailed e) -> pure (Left (ConnectionError e))
        Right (conn, local) -> do
            res <- restore (S.run session conn) `onException` RP.destroyResource p local conn
            case res of
                Left e | brokenConnection e -> RP.destroyResource p local conn
                _                           -> RP.putResource local conn
            pure (either (Left . SessionError) Right res)
  where
    brokenConnection (S.QueryError _ _ (S.ClientError _)) = True
    brokenConnection _ = False
