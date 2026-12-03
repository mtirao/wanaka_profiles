{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

-- | OpenAPI 3 specification derived from the Servant 'API' type.
module ApiDocs (DocsAPI, apiSpec, apiSpecJson) where

import Control.Lens ((&), (.~), (?~), ix, at, Traversal')
import Data.Text (Text)
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as BL
import Data.OpenApi
import Servant
import Servant.OpenApi (toOpenApi)
import Network.HTTP.Media ((//))

import Api (api)
import ApiError (ApiError)

-- | Endpoint serving the spec itself.
type DocsAPI = "api" :> "wanaka" :> "openapi.json" :> Get '[JSON] OpenApi

apiSpec :: OpenApi
apiSpec = toOpenApi api
    & info . title       .~ "Wanaka Profiles API"
    & info . version     .~ "0.1.0.0"
    & info . description ?~ "User profile management service for Wanaka."
    & components . schemas . at "ApiError" ?~ toSchema (Proxy :: Proxy ApiError)
    & allOperations . responses . default_ ?~ Inline errorResponse
    & servers .~ ["http://localhost:3002"]
    & describe "/api/wanaka/profile/me"   get    "getMyProfile"    "Get the caller's profile"
    & describe "/api/wanaka/profile/me"   post   "createMyProfile" "Create the caller's profile"
    & describe "/api/wanaka/profile/me"   put    "updateMyProfile" "Replace the caller's profile"
    & describe "/api/wanaka/profile/me"   delete "deleteMyProfile" "Delete the caller's profile"
    & describe "/api/wanaka/profile/{id}" get    "getProfile"   "Get a user's profile"
    & describe "/api/wanaka/profile/{id}" post   "createProfile" "Create a user's profile"
    & describe "/api/wanaka/profile/{id}" delete "deleteProfile" "Delete a user's profile"
    & describe "/api/wanaka/profile/{id}" put    "updateProfile" "Replace a user's profile"

-- | Every error status returns the standard 'ApiError' envelope.
errorResponse :: Response
errorResponse = mempty
    & description .~ "Error response (any 4xx/5xx status)"
    & content .~ IOHM.fromList
        [ ("application" // "json", mempty & schema ?~ Ref (Reference "ApiError")) ]

-- | Set operationId (used by client generators for method names) and summary.
describe :: FilePath -> Traversal' PathItem (Maybe Operation) -> Text -> Text -> OpenApi -> OpenApi
describe path method opId summ spec = spec
    & paths . ix path . method . traverse . operationId ?~ opId
    & paths . ix path . method . traverse . summary     ?~ summ

-- | Pretty-printed JSON, used by the @--openapi@ CLI flag.
apiSpecJson :: BL.ByteString
apiSpecJson = encodePretty apiSpec
