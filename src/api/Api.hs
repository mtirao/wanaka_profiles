{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module Api (API, api) where

import Servant
import Data.Text (Text)

import ProfileDTO (ProfileDTO)

-- API definition
type API =
        "api" :> "wanaka" :> "profile"
            :> Capture "id" Text
            :> Get '[JSON] ProfileDTO
    :<|> "api" :> "wanaka" :> "profile"
            :> Capture "id" Text
            :> ReqBody '[JSON] ProfileDTO
            :> PostNoContent
    :<|> "api" :> "wanaka" :> "profile"
            :> Capture "id" Text
            :> DeleteNoContent
    :<|> "api" :> "wanaka" :> "profile"
            :> Capture "id" Text
            :> ReqBody '[JSON] ProfileDTO
            :> PutNoContent

api :: Proxy API
api = Proxy
