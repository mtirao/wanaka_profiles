{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies          #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}


module ErrorMessage where

import qualified Data.Text as T
import qualified Data.Text.Internal as TI
import Data.Text.Lazy as TL
import Data.Text.Lazy.Encoding
import Data.Aeson
import Control.Applicative
import GHC.Generics
import Data.Time.LocalTime
import Data.Int
import Data.Time.Clock.POSIX
import Data.Time
import GHC.RTS.Flags (MiscFlags(installSEHHandlers))
import qualified Data.Maybe
import qualified Data.ByteString.Lazy.Internal as BI
import Control.Lens (at, (&), (.~), (?~))
import Data.OpenApi
    ( NamedSchema (..), OpenApiType (OpenApiObject), ToSchema (..)
    , declareSchemaRef, properties, required, type_ )
import Data.Proxy (Proxy (..))

--ErrorMessage
newtype ErrorMessage = ErrorMessage Text
    deriving (Show)

instance ToJSON ErrorMessage where
    toJSON (ErrorMessage message) = object
        [
            "error" .= message
        ]

instance ToSchema ErrorMessage where
    declareNamedSchema _ = do
        textSchema <- declareSchemaRef (Proxy :: Proxy Text)
        return $ NamedSchema (Just "ErrorMessage") $ mempty
            & type_ ?~ OpenApiObject
            & properties . at "error" ?~ textSchema
            & required .~ ["error"]
