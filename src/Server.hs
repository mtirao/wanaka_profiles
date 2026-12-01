{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module Server (app) where

import Network.Wai (Application)
import Network.Wai.Middleware.RequestLogger (logStdoutDev)
import Servant

import Api (API)
import ApiDocs (DocsAPI, apiSpec)
import ApiError (errorFormatters, jsonErrorMiddleware)
import DbPool (Pool)
import ProfileController

-- API definition lives in Api; OpenAPI spec in ApiDocs
type FullAPI = DocsAPI :<|> API

fullApi :: Proxy FullAPI
fullApi = Proxy

-- Application entrypoint
app :: Pool -> Application
app pool = logStdoutDev
         $ jsonErrorMiddleware
         $ serveWithContext fullApi (errorFormatters :. EmptyContext) (pure apiSpec :<|> server pool)

-- Server implementation (same order as the `:<|>` chain in Api)
server :: Pool -> Server API
server pool = getProfileHandler pool
         :<|> createProfileHandler pool
         :<|> deleteProfileHandler pool
         :<|> updateProfileHandler pool
