{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Bearer-JWT authentication for Servant.
--
-- Tokens are issued by wanaka_authentication (HS256, claims @aud@, @sub@, @exp@).
-- A route marked with 'JwtAuth' gets the verified caller as an 'AuthUser';
-- a missing, malformed, badly signed or expired token is rejected with 401
-- before the handler runs.
module Auth
    ( JwtAuth
    , JwtSecret(..)
    , Caller(..)
    , CallerKind(..)
    , authHandler
    , selfUserId
    , authorizeProfile
    ) where

import Control.Lens ((&), (.~))
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON(..), withObject, (.:), (.:?), eitherDecodeStrict)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.OpenApi
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Jose.Jws (hmacDecode)
import Network.HTTP.Types (hAuthorization)
import Network.Wai (Request, requestHeaders)
import Servant
import Servant.OpenApi (HasOpenApi(..))
import Servant.Server.Experimental.Auth (AuthHandler, AuthServerData, mkAuthHandler)

import ApiError (throwApiError)

-- | Combinator for routes that require a valid bearer token.
type JwtAuth = AuthProtect "jwt"

-- | HMAC key shared with wanaka_authentication.
newtype JwtSecret = JwtSecret BS.ByteString

-- | What the token's @sub@ identifies, from its @token_use@ claim.
data CallerKind
    = UserCaller      -- ^ @token_use = "user"@ (from /accounts/login): sub is a user id
    | ServiceCaller   -- ^ @token_use = "service"@ (from /token): sub is a client id
    deriving (Show, Eq)

-- | The authenticated caller. 'subject' is the token's @sub@ claim.
data Caller = Caller
    { subject :: Text
    , kind    :: CallerKind
    , roles   :: [Text]   -- ^ @roles@ claim; "admin" for members of the admin group
    }

-- | Role that lets a user token access any profile.
adminRole :: Text
adminRole = "admin"

type instance AuthServerData JwtAuth = Caller

-- | The claims we rely on. @aud@ is not checked (wanaka_authentication puts
-- the grant type there); @token_use@ is what tells users and services apart.
-- Tokens without it predate the claim: 401 TOKEN_OUTDATED (log in again).
data Claims = Claims
    { sub      :: Text
    , exp      :: Integer
    , tokenUse :: Maybe Text   -- ^ Nothing: issued before the claim existed
    , roles    :: [Text]       -- ^ optional @roles@ claim, [] when absent
    }

instance FromJSON Claims where
    parseJSON = withObject "Claims" $ \o ->
        Claims <$> o .: "sub" <*> o .: "exp" <*> o .:? "token_use" <*> (fromMaybe [] <$> o .:? "roles")

authHandler :: JwtSecret -> AuthHandler Request Caller
authHandler (JwtSecret key) = mkAuthHandler $ \req -> do
    raw <- maybe missing pure (bearerToken req)
    claims :: Claims <- case hmacDecode key raw of
        Left _ -> invalid
        Right (_, payload) -> either (const invalid) pure (eitherDecodeStrict payload)
    now <- liftIO getPOSIXTime
    if fromInteger claims.exp <= now
        then throwApiError err401 "TOKEN_EXPIRED" "The bearer token has expired."
        else case claims.tokenUse of
            Just "user"    -> pure (Caller claims.sub UserCaller claims.roles)
            Just "service" -> pure (Caller claims.sub ServiceCaller claims.roles)
            Just _         -> invalid
            Nothing        -> throwApiError err401 "TOKEN_OUTDATED"
                                "The bearer token was issued before token_use existed; log in again for a new one."
  where
    missing = throwApiError err401 "MISSING_TOKEN" "An Authorization: Bearer <token> header is required."
    invalid = throwApiError err401 "INVALID_TOKEN" "The bearer token is invalid."

-- | The user id for @/profile/me@: only user tokens have one.
selfUserId :: Caller -> Handler Text
selfUserId c = case c.kind of
    UserCaller    -> pure c.subject
    ServiceCaller -> throwApiError err403 "USER_TOKEN_REQUIRED" "This endpoint needs a user token; service tokens have no profile."

-- | Access rule for @/profile/{id}@: a user may only touch their own profile
-- unless they have the admin role; service tokens may touch any.
authorizeProfile :: Caller -> Text -> Handler Text
authorizeProfile c uid = case c.kind of
    ServiceCaller -> pure uid
    UserCaller
        | c.subject == uid          -> pure uid
        | adminRole `elem` c.roles  -> pure uid
        | otherwise                 -> throwApiError err403 "PROFILE_ACCESS_DENIED" "You may only access your own profile."

-- | Extract the token from @Authorization: Bearer <token>@ (scheme is case-insensitive).
bearerToken :: Request -> Maybe BS.ByteString
bearerToken req = do
    h <- lookup hAuthorization (requestHeaders req)
    let (scheme, rest) = BC.break (== ' ') h
    if BC.map toLowerAscii scheme == "bearer"
        then let tok = BC.dropWhile (== ' ') rest in if BS.null tok then Nothing else Just tok
        else Nothing
  where
    toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

-- | OpenAPI: routes under 'JwtAuth' require the @bearerAuth@ scheme.
instance HasOpenApi sub => HasOpenApi (AuthProtect "jwt" :> sub) where
    toOpenApi _ = toOpenApi (Proxy :: Proxy sub)
        & components . securitySchemes .~ SecurityDefinitions (IOHM.fromList
            [ ("bearerAuth", SecurityScheme (SecuritySchemeHttp (HttpSchemeBearer (Just "JWT")))
                                            (Just "JWT issued by wanaka_authentication; sub = user id"))
            ])
        & allOperations . security .~ [SecurityRequirement (IOHM.fromList [("bearerAuth", [])])]
