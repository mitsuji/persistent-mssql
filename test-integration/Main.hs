{-# LANGUAGE OverloadedStrings #-}

-- | Tests against a real SQL Server. Settings from the environment:
-- MSSQL_HOST (skipped when unset), MSSQL_PORT, MSSQL_USER, MSSQL_PASSWORD,
-- MSSQL_DATABASE, MSSQL_CA_FILE (validate the server certificate with this CA;
-- otherwise the certificate is trusted).
module Main (main) where

import Control.Exception (bracket)
import Data.Maybe (fromMaybe, isNothing)
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.Hspec

import Database.Persist.MSSQL
import Database.MSSQLServer.Connection (connectWith, close)
import Database.MSSQLServer.Query (query_, Only (..))

main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_HOST"
  case mhost of
    Nothing -> putStrLn "MSSQL_HOST is not set; skipping integration tests" >> exitSuccess
    Just host -> do
      port <- maybe 1433 read <$> lookupEnv "MSSQL_PORT"
      user <- fromMaybe "sa" <$> lookupEnv "MSSQL_USER"
      pass <- fromMaybe "" <$> lookupEnv "MSSQL_PASSWORD"
      db   <- fromMaybe "master" <$> lookupEnv "MSSQL_DATABASE"
      caFile <- lookupEnv "MSSQL_CA_FILE"
      let settings = defaultConnectSettings
            { csHost = host
            , csPort = port
            , csDatabase = db
            , csAuthentication = SqlPassword user pass
            , csCAFile = caFile
            , csTrustServerCertificate = isNothing caFile
            }
      hspec $ spec settings

spec :: ConnectSettings -> Spec
spec settings =
  describe "the test server" $
    it "accepts a connection" $
      bracket (connectWith settings) close $ \conn -> do
        rs <- query_ conn "SELECT 1"
        map (\(Only n) -> n) rs `shouldBe` [1 :: Int]
