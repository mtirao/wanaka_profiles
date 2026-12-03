{-# LANGUAGE OverloadedStrings #-}

module ProfileController
    ( getProfileHandler
    , createProfileHandler
    , deleteProfileHandler
    , updateProfileHandler
    ) where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Servant

import ApiError (throwApiError, internalError)
import DbError (dbFailure)
import Hasql.Pool (Pool)
import Profile
import ProfileDTO (ProfileDTO)

profileNotFound :: Handler a
profileNotFound = throwApiError err404 "PROFILE_NOT_FOUND" "No profile exists for this user."

getProfileHandler :: Pool -> Text -> Handler ProfileDTO
getProfileHandler pool uid = do
    res <- liftIO $ findProfile uid pool
    case res of
        Left e -> dbFailure "PROFILE" e
        Right [] -> profileNotFound
        Right (p:_) -> return $ toProfileDTO p

-- user_id has no unique constraint in the DB, so check for an existing
-- profile first (a unique index on profiles.user_id would make this race-free).
createProfileHandler :: Pool -> Text -> ProfileDTO -> Handler NoContent
createProfileHandler pool uid body = do
    existing <- liftIO $ findProfile uid pool
    case existing of
        Left e -> dbFailure "PROFILE" e
        Right (_:_) -> throwApiError err409 "PROFILE_ALREADY_EXISTS" "A profile already exists for this user."
        Right [] -> return ()
    res <- liftIO $ insertProfile uid body pool
    case res of
        Left e -> dbFailure "PROFILE" e
        Right [] -> internalError  -- INSERT ... RETURNING yields one row; empty is unexpected
        Right _ -> return NoContent

deleteProfileHandler :: Pool -> Text -> Handler NoContent
deleteProfileHandler pool uid = do
    res <- liftIO $ deleteProfile uid pool
    case res of
        Left e -> dbFailure "PROFILE" e
        Right [] -> profileNotFound
        Right _ -> return NoContent

updateProfileHandler :: Pool -> Text -> ProfileDTO -> Handler NoContent
updateProfileHandler pool uid body = do
    res <- liftIO $ updateProfile uid body pool
    case res of
        Left e -> dbFailure "PROFILE" e
        Right [] -> profileNotFound
        Right _ -> return NoContent
