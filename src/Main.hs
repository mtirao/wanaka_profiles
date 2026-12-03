module Main where

import Data.Text (pack)
import Data.Text.Encoding (encodeUtf8)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Configurator as C
import qualified Data.Configurator.Types as C
import qualified Hasql.Connection.Setting as Setting
import qualified Hasql.Connection.Setting.Connection as ConnSetting
import qualified Hasql.Pool as P
import qualified Hasql.Pool.Config as PoolConfig
import Network.Wai.Handler.Warp (run)
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)

import ApiDocs (apiSpecJson)
import Auth (JwtSecret(..))
import Server (app)

data DbConfig = DbConfig
    { dbName     :: String
    , dbUser     :: String
    , dbPassword :: String
    , dbHost     :: String
    , dbPort     :: Int
    }

makeDbConfig :: C.Config -> IO (Maybe DbConfig)
makeDbConfig conf = do
    dbConfname <- C.lookup conf "database.name" :: IO (Maybe String)
    dbConfUser <- C.lookup conf "database.user" :: IO (Maybe String)
    dbConfPassword <- C.lookup conf "database.password" :: IO (Maybe String)
    dbConfHost <- C.lookup conf "database.host" :: IO (Maybe String)
    dbConfPort <- C.lookup conf "database.port" :: IO (Maybe Int)
    return $ DbConfig <$> dbConfname
                      <*> dbConfUser
                      <*> dbConfPassword
                      <*> dbConfHost
                      <*> dbConfPort

main :: IO ()
main = do
    args <- getArgs
    if "--openapi" `elem` args
        then BL.putStrLn apiSpecJson
        else runServer

runServer :: IO ()
runServer = do
    loadedConf <- C.load [C.Required "application.conf"]
    dbConf <- makeDbConfig loadedConf
    -- JWT_SECRET env var wins over jwt.secret in application.conf; keep it out of git
    secret <- maybe (C.lookup loadedConf "jwt.secret") (pure . Just) =<< lookupEnv "JWT_SECRET"
    case (dbConf, secret) of
        (Nothing, _) -> die "Error loading configuration: application.conf needs database { name user password host port }"
        (_, Nothing) -> die "Missing JWT secret: set JWT_SECRET or jwt.secret in application.conf"
        (Just conf, Just jwtSecret) -> do
            -- libpq keyword/value string; values are quoted so an empty password parses
            let kv k v = k ++ "='" ++ concatMap esc v ++ "'"
                esc c = if c == '\\' || c == '\'' then ['\\', c] else [c]
                connString = pack $ unwords
                    [ kv "host" (dbHost conf), kv "port" (show (dbPort conf))
                    , kv "user" (dbUser conf), kv "password" (dbPassword conf)
                    , kv "dbname" (dbName conf) ]
                connSettings = Setting.connection (ConnSetting.string connString)
            -- connections are opened lazily on first use, so the server starts without Postgres
            pool <- P.acquire $ PoolConfig.settings
                [ PoolConfig.size 10
                , PoolConfig.acquisitionTimeout 60
                , PoolConfig.agingTimeout 60
                , PoolConfig.idlenessTimeout 60
                , PoolConfig.staticConnectionSettings [connSettings]
                ]
            putStrLn "Starting Servant server on port 3002"
            run 3002 (app (JwtSecret (encodeUtf8 $ pack jwtSecret)) pool)
