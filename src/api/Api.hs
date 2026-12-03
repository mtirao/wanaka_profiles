{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module Api (API, ProfileAPI, api) where

import Servant
import Data.Text (Text)

import Auth (JwtAuth)
import ProfileDTO (ProfileDTO)

-- | Operations on one profile. Mounted twice: under @/me@ and under @/{id}@.
type ProfileAPI =
        Get '[JSON] ProfileDTO
    :<|> ReqBody '[JSON] ProfileDTO :> PostNoContent
    :<|> ReqBody '[JSON] ProfileDTO :> PutNoContent
    :<|> DeleteNoContent

-- API definition. Every route needs a bearer JWT (see Auth).
-- @/me@ is listed first so "me" is never captured as an id.
type API =
        "api" :> "wanaka" :> "profile" :> "me" :> JwtAuth :> ProfileAPI
    :<|> "api" :> "wanaka" :> "profile" :> Capture "id" Text :> JwtAuth :> ProfileAPI

api :: Proxy API
api = Proxy
