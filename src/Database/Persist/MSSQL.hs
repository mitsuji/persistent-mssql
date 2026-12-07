{-# LANGUAGE OverloadedStrings #-}
-- | Microsoft SQL Server backend for persistent, built on mssql-simple (no
-- ODBC).
--
-- > import Database.Persist.MSSQL
-- >
-- > main :: IO ()
-- > main = runStdoutLoggingT $
-- >   withMSSQLPool settings 10 $ \pool -> liftIO $ flip runSqlPool pool $ do
-- >     ...
-- >   where
-- >     settings = defaultConnectSettings
-- >       { csHost = "localhost", csAuthentication = SqlPassword "sa" "..." }
--
-- The connection settings are those of mssql-simple: TLS and certificate
-- validation, TDS 8.0 strict encryption, Microsoft Entra ID tokens.
--
-- Values: 'PersistNull' is sent as the SQL @NULL@; a 'UTCTime' is a
-- @datetime2@ in UTC (a @datetimeoffset@ column is read as its UTC time);
-- 'PersistText' is @nvarchar@; 'PersistRational' is @decimal(38, s)@.
module Database.Persist.MSSQL
  ( -- * Connections and pools
    withMSSQLPool
  , withMSSQLConn
  , createMSSQLPool
  , openMSSQLConn
  , connectionBackend
  , rawConnection
  , rdbms
    -- * Connection settings (from mssql-simple)
  , ConnectSettings (..)
  , defaultConnectSettings
  , Authentication (..)
  , Encrypt (..)
  ) where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Logger (MonadLoggerIO)
import Data.Pool (Pool)
import Data.Text (Text)

import Database.MSSQLServer.Connection ( ConnectSettings (..)
                                       , defaultConnectSettings
                                       , Authentication (..)
                                       , Encrypt (..)
                                       )
import Database.Persist.Sql (SqlBackend, withSqlPool, withSqlConn, createSqlPool)

import Database.Persist.MSSQL.Internal.Backend


-- | The name of the database of this backend
-- ('Database.Persist.SqlBackend.getRDBMS').
rdbms :: Text
rdbms = "mssql"

-- | Run an action with a pool of connections (the number given), closed
-- afterwards.
withMSSQLPool :: (MonadUnliftIO m, MonadLoggerIO m)
              => ConnectSettings -> Int -> (Pool SqlBackend -> m a) -> m a
withMSSQLPool settings = withSqlPool (openMSSQLConn settings)

-- | A pool of connections (the number given).
createMSSQLPool :: (MonadUnliftIO m, MonadLoggerIO m)
                => ConnectSettings -> Int -> m (Pool SqlBackend)
createMSSQLPool settings = createSqlPool (openMSSQLConn settings)

-- | Run an action with a connection, closed afterwards.
withMSSQLConn :: (MonadUnliftIO m, MonadLoggerIO m)
              => ConnectSettings -> (SqlBackend -> m a) -> m a
withMSSQLConn settings = withSqlConn (openMSSQLConn settings)
