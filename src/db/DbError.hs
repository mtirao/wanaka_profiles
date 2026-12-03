{-# LANGUAGE OverloadedStrings #-}

-- | Maps hasql pool/query errors to the standard 'ApiError' responses.
module DbError (DbFailure(..), classifyDbError, dbFailure) where

import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Hasql.Session as S
import Servant (Handler, err409, err422)

import qualified Hasql.Pool as P

import ApiError (throwApiError, internalError)

data DbFailure
    = UniqueViolation       -- ^ SQLSTATE 23505
    | ForeignKeyViolation   -- ^ SQLSTATE 23503
    | ConstraintViolation   -- ^ SQLSTATE 23502 (not null), 23514 (check)
    | OtherDbError
    deriving (Show, Eq)

classifyDbError :: P.UsageError -> DbFailure
classifyDbError err = case sqlState err of
    Just "23505" -> UniqueViolation
    Just "23503" -> ForeignKeyViolation
    Just "23502" -> ConstraintViolation
    Just "23514" -> ConstraintViolation
    _            -> OtherDbError

sqlState :: P.UsageError -> Maybe ByteString
sqlState (P.SessionUsageError se) = case se of
    S.QueryError _ _ ce -> fromCommand ce
    S.PipelineError ce  -> fromCommand ce
  where
    fromCommand (S.ResultError (S.ServerError code _ _ _ _)) = Just code
    fromCommand _ = Nothing
sqlState _ = Nothing

-- | Respond to a failed write/read. @entity@ prefixes the conflict code,
-- e.g. "PROFILE" -> PROFILE_ALREADY_EXISTS. Unexpected errors are logged and
-- returned as a generic 500 without leaking DB internals.
dbFailure :: Text -> P.UsageError -> Handler a
dbFailure entity err = case classifyDbError err of
    UniqueViolation     -> throwApiError err409 (entity <> "_ALREADY_EXISTS") "A record with the same key already exists."
    ForeignKeyViolation -> throwApiError err422 "INVALID_REFERENCE" "The request references a record that does not exist."
    ConstraintViolation -> throwApiError err422 "CONSTRAINT_VIOLATION" "The request violates a data constraint."
    OtherDbError        -> do
        liftIO $ putStrLn ("[DB error] " ++ show err)
        internalError
