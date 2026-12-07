-- | Microsoft SQL Server backend for persistent, built on mssql-simple (no
-- ODBC).
--
-- Work in progress: the backend ('Database.Persist.Sql.SqlBackend') comes in
-- the next version. The connection settings are those of mssql-simple.
module Database.Persist.MSSQL
  ( rdbms
    -- * Connection settings (from mssql-simple)
  , ConnectSettings (..)
  , defaultConnectSettings
  , Authentication (..)
  , Encrypt (..)
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Database.MSSQLServer.Connection ( ConnectSettings (..)
                                       , defaultConnectSettings
                                       , Authentication (..)
                                       , Encrypt (..)
                                       )

-- | The name of the database of this backend
-- ('Database.Persist.SqlBackend.getRDBMS').
rdbms :: Text
rdbms = T.pack "mssql"
