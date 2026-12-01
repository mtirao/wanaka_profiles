{-# LANGUAGE DataKinds     #-}
{-# LANGUAGE TypeOperators #-}

-- | Servant description of the profile endpoints.
--
-- The routes are still served by Scotty (see "Main"); this type is the
-- single source of truth used to generate the OpenAPI document.
module ProfileAPI (ProfileAPI, profileOpenApi) where

import Control.Lens ((&), (.~), (?~), mapped)
import Data.Data (Proxy (..))
import Data.OpenApi
import Data.Text (Text)
import Servant.API
import Servant.OpenApi (subOperations, toOpenApi)

import ErrorMessage (ErrorMessage)
import ProfileDTO (ProfileDTO)

type ProfileId = Capture' '[Description "User identifier"] "id" Text

type GetProfile    = ProfileId :> Get '[JSON] ProfileDTO
type CreateProfile = ReqBody '[JSON] ProfileDTO :> Verb 'POST 204 '[JSON] NoContent
type DeleteProfile = ProfileId :> Verb 'DELETE 204 '[JSON] NoContent
type UpdateProfile = ProfileId :> ReqBody '[JSON] ProfileDTO :> Verb 'PUT 204 '[JSON] NoContent

type ProfileAPI =
  "api" :> "wanaka" :> "profile" :>
    (    GetProfile
    :<|> CreateProfile
    :<|> DeleteProfile
    :<|> UpdateProfile
    )

api :: Proxy ProfileAPI
api = Proxy

profileOpenApi :: OpenApi
profileOpenApi =
  toOpenApi api
    & info . title       .~ "Wanaka Profiles API"
    & info . version     .~ "0.1.0.0"
    & info . description ?~ "User profile management for Wanaka"
    & servers            .~ ["http://localhost:3002"]
    & setResponseFor (ops (Proxy :: Proxy GetProfile))    404 (errorResponse "User not found")
    & setResponseFor (ops (Proxy :: Proxy DeleteProfile)) 404 (errorResponse "User not found")
    & setResponseFor (ops (Proxy :: Proxy UpdateProfile)) 404 (errorResponse "User not found")
    & setResponseFor (ops (Proxy :: Proxy CreateProfile)) 403 (errorResponse "User can't be created")
    & setResponseFor (ops (Proxy :: Proxy CreateProfile)) 400 (pure $ mempty & description .~ "Invalid profile payload")
    & setResponseFor (ops (Proxy :: Proxy UpdateProfile)) 400 (pure $ mempty & description .~ "Invalid profile payload")
  where
    ops sub = subOperations (prefixed sub) api
    prefixed :: Proxy sub -> Proxy ("api" :> "wanaka" :> "profile" :> sub)
    prefixed _ = Proxy
    errorResponse d =
      declareResponse "application/json" (Proxy :: Proxy ErrorMessage)
        & mapped . description .~ d
