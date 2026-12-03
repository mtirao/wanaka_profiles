{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module Server (app) where

import Data.Text (Text)
import Network.Wai (Application)
import Network.Wai.Middleware.RequestLogger (logStdoutDev)
import Servant

import Api (API, ProfileAPI)
import ApiDocs (DocsAPI, apiSpec)
import ApiError (errorFormatters, jsonErrorMiddleware)
import Auth (JwtSecret, authHandler, selfUserId, authorizeProfile)
import Hasql.Pool (Pool)
import ProfileController

-- API definition lives in Api; OpenAPI spec in ApiDocs
type FullAPI = DocsAPI :<|> API

fullApi :: Proxy FullAPI
fullApi = Proxy

-- Application entrypoint
app :: JwtSecret -> Pool -> Application
app secret pool = logStdoutDev
         $ jsonErrorMiddleware
         $ serveWithContext fullApi
               (authHandler secret :. errorFormatters :. EmptyContext)
               (pure apiSpec :<|> server pool)

-- Server implementation (same order as the `:<|>` chain in Api)
server :: Pool -> Server API
server pool = (\caller -> profileServer pool (selfUserId caller))
         :<|> (\uid caller -> profileServer pool (authorizeProfile caller uid))

-- | The profile handlers, for the user id that @resolve@ yields once the
-- access rule passes (it throws 403 otherwise).
profileServer :: Pool -> Handler Text -> Server ProfileAPI
profileServer pool resolve =
         (resolve >>= getProfileHandler pool)
    :<|> (\body -> resolve >>= \uid -> createProfileHandler pool uid body)
    :<|> (\body -> resolve >>= \uid -> updateProfileHandler pool uid body)
    :<|> (resolve >>= deleteProfileHandler pool)
