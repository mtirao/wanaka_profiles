{-# LANGUAGE OverloadedStrings #-}

-- | Standard JSON error envelope returned for every non-2xx response:
--
-- > { "errorCode": "GROUP_NOT_FOUND", "errorMessage": "...", "errorDetails": null }
module ApiError
    ( ApiError(..)
    , apiError
    , apiErrorWithDetails
    , throwApiError
    , internalError
    , errorFormatters
    , jsonErrorMiddleware
    , jsonErrorResponse
    ) where

import Control.Lens ((&), (.~), (?~))
import Data.Aeson (ToJSON(..), Value, encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.OpenApi (ToSchema(..), NamedSchema(..), OpenApiType(..), Referenced(..), toSchema, type_, properties, required, nullable, additionalProperties, AdditionalProperties(..))
import Data.Proxy (Proxy(..))
import Data.Text (Text, pack)
import Network.HTTP.Types (Status, statusCode, hContentType)
import qualified Network.HTTP.Types as H
import Network.Wai (Middleware, Response, responseLBS, responseStatus, responseHeaders)
import qualified Data.ByteString.Char8 as BS
import Servant

data ApiError = ApiError
    { errorCode    :: Text
    , errorMessage :: Text
    , errorDetails :: Maybe Value
    } deriving (Show)

instance ToJSON ApiError where
    toJSON (ApiError c m d) = object
        [ "errorCode"    .= c
        , "errorMessage" .= m
        , "errorDetails" .= d   -- always present; null when absent
        ]

instance ToSchema ApiError where
    declareNamedSchema _ = pure $ NamedSchema (Just "ApiError") $ mempty
        & type_ ?~ OpenApiObject
        & properties .~ IOHM.fromList
            [ ("errorCode",    Inline (toSchema (Proxy :: Proxy Text)))
            , ("errorMessage", Inline (toSchema (Proxy :: Proxy Text)))
            , ("errorDetails", Inline (mempty & type_ ?~ OpenApiObject & nullable ?~ True
                                              & additionalProperties ?~ AdditionalPropertiesAllowed True))
            ]
        & required .~ ["errorCode", "errorMessage", "errorDetails"]

jsonHeader :: H.Header
jsonHeader = (hContentType, "application/json;charset=utf-8")

-- | Turn a Servant error (err404, err401, ...) into one with the JSON envelope.
apiError :: ServerError -> Text -> Text -> ServerError
apiError base code msg = apiErrorWithDetails base code msg Nothing

apiErrorWithDetails :: ServerError -> Text -> Text -> Maybe Value -> ServerError
apiErrorWithDetails base code msg details = base
    { errBody    = encode (ApiError code msg details)
    , errHeaders = jsonHeader : filter ((/= hContentType) . fst) (errHeaders base)
    }

throwApiError :: ServerError -> Text -> Text -> Handler a
throwApiError base code msg = throwError (apiError base code msg)

-- | Generic 500. Deliberately does not leak the underlying (DB) error.
internalError :: Handler a
internalError = throwApiError err500 "INTERNAL_ERROR" "An unexpected error occurred."

-- | Formatters for errors Servant raises itself, before a handler runs.
errorFormatters :: ErrorFormatters
errorFormatters = defaultErrorFormatters
    { bodyParserErrorFormatter = \_ _ e ->
        apiErrorWithDetails err400 "INVALID_REQUEST_BODY" "The request body could not be parsed." (reason e)
    , urlParseErrorFormatter = \_ _ e ->
        apiErrorWithDetails err400 "INVALID_PATH_PARAMETER" "A path or query parameter is invalid." (reason e)
    , headerParseErrorFormatter = \_ _ e ->
        apiErrorWithDetails err400 "INVALID_HEADER" "A request header is invalid." (reason e)
    , notFoundErrorFormatter = \_ ->
        apiError err404 "ROUTE_NOT_FOUND" "The requested endpoint does not exist."
    }

-- | errorDetails payload for Servant's parse errors.
reason :: String -> Maybe Value
reason e = Just (object ["reason" .= e])

-- | Raw WAI response with the JSON envelope (for use in middleware).
jsonErrorResponse :: Status -> Text -> Text -> Response
jsonErrorResponse st code msg =
    responseLBS st [jsonHeader] (encode (ApiError code msg Nothing))

-- | Safety net: any error response (>= 400) that is not already JSON
-- (e.g. Servant's 405, a bare @throwError err500@) is rewritten to the envelope.
jsonErrorMiddleware :: Middleware
jsonErrorMiddleware app req respond = app req $ \res ->
    let st = responseStatus res
        isJson = maybe False (BS.isPrefixOf "application/json") (lookup hContentType (responseHeaders res))
    in if statusCode st >= 400 && not isJson
        then respond $ jsonErrorResponse st (defaultCode st) (decodeMsg st)
        else respond res
  where
    decodeMsg st = pack (BS.unpack (H.statusMessage st))

-- | Fallback error code derived from the HTTP status.
defaultCode :: Status -> Text
defaultCode st = case statusCode st of
    400 -> "BAD_REQUEST"
    401 -> "UNAUTHORIZED"
    403 -> "FORBIDDEN"
    404 -> "NOT_FOUND"
    405 -> "METHOD_NOT_ALLOWED"
    406 -> "NOT_ACCEPTABLE"
    409 -> "CONFLICT"
    415 -> "UNSUPPORTED_MEDIA_TYPE"
    422 -> "UNPROCESSABLE_ENTITY"
    500 -> "INTERNAL_ERROR"
    503 -> "SERVICE_UNAVAILABLE"
    n   -> pack ("HTTP_" ++ show n)
