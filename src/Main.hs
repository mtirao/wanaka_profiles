module Main where

import Data.Text (pack)
import Data.Text.Encoding (encodeUtf8)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Configurator as C
import qualified Data.Configurator.Types as C
import qualified Hasql.Connection as S
import Network.Wai.Handler.Warp (run)
import System.Environment (getArgs)

import ApiDocs (apiSpecJson)
import DbPool (acquirePool)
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
    case dbConf of
        Nothing -> putStrLn "Error loading configuration"
        Just conf -> do
            let connSettings = S.settings (encodeUtf8 $ pack $ dbHost conf)
                                        (fromIntegral $ dbPort conf)
                                        (encodeUtf8 $ pack $ dbUser conf)
                                        (encodeUtf8 $ pack $ dbPassword conf)
                                        (encodeUtf8 $ pack $ dbName conf)
            -- 10 connections, idle ones closed after 60s; opened lazily on first use
            pool <- acquirePool 10 60 connSettings
            putStrLn "Starting Servant server on port 3002"
            run 3002 (app pool)
