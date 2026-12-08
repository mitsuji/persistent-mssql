{-# LANGUAGE OverloadedStrings #-}
-- | The 'SqlBackend' of persistent on a connection of mssql-simple.
module Database.Persist.MSSQL.Internal.Backend
  ( openMSSQLConn
  , connectionBackend
  , rawConnection
  , escapeName
  , limitOffset
  , insertSql
  , rewrite
  ) where

import Control.Concurrent.MVar
import Control.Exception (mask, mask_, onException, throwIO, ErrorCall (..))
import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Acquire (Acquire, ReleaseType (..), mkAcquireType)
import Data.Conduit (ConduitM, yield)
import Data.IORef
import Data.Int (Int64)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vault.Strict as Vault
import System.IO.Unsafe (unsafePerformIO)

import qualified Database.MSSQLServer.Connection as MSSQL
import qualified Database.MSSQLServer.Query.Param as P
import Database.Persist
import Database.Persist.Sql hiding (migrate)
import Database.Persist.Sql.Util (mkInsertPlaceholders)
import Database.Persist.SqlBackend
import Database.Tds.Message (MetaColumnData (..), RawBytes)

import Database.Persist.MSSQL.Internal.Migration (migrate)
import Database.Persist.MSSQL.Internal.Placeholder
import Database.Persist.MSSQL.Internal.Stream
import Database.Persist.MSSQL.Internal.Upsert
import Database.Persist.MSSQL.Internal.Value


-- | A connection and the result set being streamed from it, if any.
data Conn = Conn
  { connRaw       :: !MSSQL.Connection
  , connActive    :: !(MVar (Maybe Busy))
    -- ^ the query whose result set is being streamed, if any; also the
    -- lock of the requests of this backend
  , connIsolation :: !(IORef Bool)
    -- ^ whether the isolation level was set for the transaction
  }

-- | A query whose result set is being streamed: the response must be read
-- (or cancelled) before the next request.
data Busy = Busy
  { activeSuspend :: IO ()  -- ^ read the rest of the rows into memory
  , activeAbort   :: IO ()  -- ^ cancel the request
  }

-- | Connect and make a backend.
openMSSQLConn :: MSSQL.ConnectSettings -> LogFunc -> IO SqlBackend
openMSSQLConn settings logFunc = do
  raw <- MSSQL.connectWith settings
  connectionBackend logFunc raw `onException` MSSQL.close raw

-- | A backend on a connection of mssql-simple (in autocommit mode, as
-- 'MSSQL.connectWith' makes it: persistent begins the transactions). The
-- backend closes the connection.
connectionBackend :: LogFunc -> MSSQL.Connection -> IO SqlBackend
connectionBackend logFunc raw = do
  conn <- Conn raw <$> newMVar Nothing <*> newIORef False
  smap <- newIORef Map.empty
  return $
    setConnMaxParams maxParams $
    setConnUpsertSql upsertSql $
    setConnPutManySql putManySql $
    setConnRepsertManySql repsertManySql $
    modifyConnVault (Vault.insert rawConnectionKey raw) $
    mkSqlBackend MkSqlBackendArgs
      { connPrepare = prepare' conn
      , connInsertSql = insertSql
      , connStmtMap = smap
      , connClose = closeConn conn
      , connMigrateSql = migrate
      , connBegin = \_ miso -> begin conn miso
      , connCommit = \_ -> endTransaction conn "IF @@TRANCOUNT > 0 COMMIT TRANSACTION"
      , connRollback = \_ -> endTransaction conn "IF @@TRANCOUNT > 0 ROLLBACK TRANSACTION"
      , connEscapeFieldName = escapeName . unFieldNameDB
      , connEscapeTableName = escapeName . unEntityNameDB . getEntityDBName
      , connEscapeRawName = escapeName
      , connNoLimit = ""
      , connRDBMS = "mssql"
      , connLimitOffset = limitOffset
      , connLogFunc = logFunc
      }

-- | At most 2100 parameters in a request, at most 1000 rows in a VALUES
-- clause (the parameters of insertMany_ are split by 'connMaxParams').
maxParams :: Int
maxParams = 1000

-- | The parameters of a request, at most.
maxRequestParams :: Int
maxRequestParams = 2100

rawConnectionKey :: Vault.Key MSSQL.Connection
rawConnectionKey = unsafePerformIO Vault.newKey
{-# NOINLINE rawConnectionKey #-}

-- | The connection of mssql-simple of a backend of this package.
rawConnection :: SqlBackend -> Maybe MSSQL.Connection
rawConnection = Vault.lookup rawConnectionKey . getConnVault

-- | @[name]@.
escapeName :: Text -> Text
escapeName n = "[" <> T.replace "]" "]]" n <> "]"

-- | @OFFSET ... FETCH@, which needs an @ORDER BY@: @ORDER BY (SELECT NULL)@
-- when the query has none of its own ('hasOrderBy').
limitOffset :: (Int, Int) -> Text -> Text
limitOffset (limit, offset) sql
  | limit <= 0 && offset <= 0 = sql
  | otherwise = T.concat
      [ sql
      , if hasOrderBy sql then "" else " ORDER BY (SELECT NULL)"
      , " OFFSET ", tshow (max 0 offset), " ROWS"
      , if limit > 0 then " FETCH NEXT " <> tshow limit <> " ROWS ONLY" else ""
      ]

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | @INSERT ... OUTPUT INSERTED.[id] VALUES (...)@.
insertSql :: EntityDef -> [PersistValue] -> InsertSqlResult
insertSql ent vals = case getEntityId ent of
  EntityIdNaturalKey _ -> ISRManyKeys (sql "") vals
  EntityIdField field -> ISRSingle (sql (" OUTPUT INSERTED." <> escapeName (unFieldNameDB (fieldDB field))))
  where
    (names, placeholders) = unzip (mkInsertPlaceholders ent (escapeName . unFieldNameDB))
    sql output = T.concat
      [ "INSERT INTO ", escapeName (unEntityNameDB (getEntityDBName ent))
      , if null names
          then output <> " DEFAULT VALUES"
          else T.concat [ " (", T.intercalate "," names, ")", output, " VALUES (", T.intercalate "," placeholders, ")" ]
      ]


-- | Run a request: the result set being streamed, if any, is read first.
withConn :: Conn -> IO a -> IO a
withConn c act = modifyMVar (connActive c) $ \a -> do
  mapM_ activeSuspend a
  r <- act
  return (Nothing, r)

-- | The SQL and the parameters of a statement.
--
-- SQL Server takes at most 2100 parameters in a request: the values of a
-- statement of more are in its SQL ('literal'), as of a long list of
-- @<-.@ or a large @putMany@.
render :: [Chunk] -> [PersistValue] -> IO (Text, [P.Param])
render chunks vals = case renderSql chunks [ inline a | a <- args ] of
  Nothing -> throwIO $ ErrorCall $ "persistent-mssql: " ++ show (length vals)
               ++ " value(s) for " ++ show (length [ () | Hole <- chunks ]) ++ " placeholder(s)"
  Just sql -> return (sql, zipWith param [1 ..] [ p | Param p <- args ])
  where
    args0 = map toArg vals
    args
      | length [ () | Param _ <- args0 ] <= maxRequestParams = args0
      | otherwise = zipWith (\v a -> maybe a Inline (literal v)) vals args0
    inline a = case a of
      Inline s -> Just s
      Param _ -> Nothing
    param i p = P.Param (T.pack (paramName i)) False p

prepare' :: Conn -> Text -> IO Statement
prepare' c sql = return Statement
  { stmtFinalize = return ()
  , stmtReset = return ()
  , stmtExecute = execute' c chunks
  , stmtQuery = query' c chunks
  }
  where
    chunks = parseSql (rewrite sql)

-- | The SQL of persistent that SQL Server does not take: @SELECT EXISTS(...)@
-- (of 'exists' and 'existsBy') becomes @SELECT CASE WHEN EXISTS(...) THEN
-- ... END@; an insert with the key in an @IDENTITY@ column needs
-- @IDENTITY_INSERT@ ('rewriteInsert').
rewrite :: Text -> Text
rewrite sql
  | Just s <- rewriteInsert sql = s
  | Just inner <- T.stripPrefix "SELECT EXISTS(" sql
  , ")" `T.isSuffixOf` inner
  = "SELECT CASE WHEN EXISTS(" <> inner <> " THEN CAST(1 AS BIT) ELSE CAST(0 AS BIT) END"
  | otherwise = sql

-- | Run a statement: the number of rows affected (a result set is read and
-- discarded).
execute' :: Conn -> [Chunk] -> [PersistValue] -> IO Int64
execute' c chunks vals = do
  (sql, ps) <- render chunks vals
  withConn c $ mask $ \restore -> do
    r <- start (connRaw c) sql ps
    case r of
      NoResultSet n -> return (fromInteger n)
      ResultSet _ s -> do
        e <- restore (drain s) `onException` abort s
        maybe (return 0) throwIO e

-- | The rows of a query: the state of its result set.
data Rows
  = Streaming !Stream
  | InMemory ![[RawBytes]] !End  -- ^ and the errors of the request, thrown after the rows
  | Finished

data Cursor = Cursor ![MetaColumnData] !(MVar Rows)

query' :: MonadIO m => Conn -> [Chunk] -> [PersistValue] -> Acquire (ConduitM () [PersistValue] m ())
query' c chunks vals = do
  cur <- mkAcquireType open close
  return (source cur)
  where
    open = do
      (sql, ps) <- render chunks vals
      modifyMVar (connActive c) $ \a -> do
        mapM_ activeSuspend a
        mask_ $ do
          r <- start (connRaw c) sql ps
          case r of
            NoResultSet _ -> do
              ref <- newMVar Finished
              return (Nothing, Cursor [] ref)
            ResultSet cols s -> do
              ref <- newMVar (Streaming s)
              return (Just (Busy (suspend ref s) (cancel ref s)), Cursor cols ref)

    -- read the rest of the rows into memory, when the connection is needed
    -- by another request (once: the stream may be over by now)
    suspend ref s = modifyMVar_ ref $ \st -> case st of
      Streaming s' | s' == s -> do
        (rs, e) <- rest s
        return (InMemory rs e)
      _ -> return st

    cancel ref s = modifyMVar_ ref $ \st -> case st of
      Streaming s' | s' == s -> abort s >> return Finished
      _ -> return st

    -- the rest is discarded (the rest of a batch still runs), or cancelled
    -- on an exception
    close (Cursor _ ref) rt = do
      let failed = case rt of
            ReleaseNormal -> False
            ReleaseEarly -> False
            _ -> True
      e <- modifyMVar ref $ \st -> case st of
        Streaming s
          | failed -> abort s >> return (Finished, Nothing)
          | otherwise -> (,) Finished <$> drain s
        InMemory _ e -> return (Finished, e)
        Finished -> return (Finished, Nothing)
      if failed then return () else maybe (return ()) throwIO e

    source cur = loop
      where
        loop = do
          r <- liftIO (fetch cur)
          case r of
            Nothing -> return ()
            Just row -> yield row >> loop

    fetch (Cursor cols ref) = do
      r <- modifyMVar ref $ \st -> case st of
        Finished -> return (st, Right Nothing)
        InMemory (row : rs) e -> return (InMemory rs e, Right (Just row))
        InMemory [] e -> return (Finished, maybe (Right Nothing) Left e)
        Streaming s -> do
          m <- next s
          return $ case m of
            Right row -> (st, Right (Just row))
            Left e -> (Finished, maybe (Right Nothing) Left e)
      case r of
        Left e -> throwIO e
        Right Nothing -> return Nothing
        Right (Just row) ->
          return $! Just $! forceList (zipWith (\(MetaColumnData _ _ ti _ _) rb -> fromColumn ti rb) cols row)

    forceList xs = foldr seq xs xs

closeConn :: Conn -> IO ()
closeConn c = modifyMVar_ (connActive c) $ \a -> do
  mapM_ activeAbort a
  MSSQL.close (connRaw c)
  return Nothing

-- | A SQL batch without parameters.
batch :: Conn -> Text -> IO ()
batch c sql = void (execute' c [Sql sql] [])

begin :: Conn -> Maybe IsolationLevel -> IO ()
begin c miso = case miso of
  Nothing -> batch c "BEGIN TRANSACTION"
  Just iso -> do
    batch c ("SET TRANSACTION ISOLATION LEVEL " <> level iso <> "; BEGIN TRANSACTION")
    writeIORef (connIsolation c) True
  where
    level iso = case iso of
      ReadUncommitted -> "READ UNCOMMITTED"
      ReadCommitted -> "READ COMMITTED"
      RepeatableRead -> "REPEATABLE READ"
      Serializable -> "SERIALIZABLE"

-- | Commit or roll back; the isolation level of the session is set back
-- to the default (READ COMMITTED) when it was set for the transaction.
endTransaction :: Conn -> Text -> IO ()
endTransaction c sql = do
  set <- readIORef (connIsolation c)
  if set
    then do
      writeIORef (connIsolation c) False
      batch c (sql <> "; SET TRANSACTION ISOLATION LEVEL READ COMMITTED")
    else batch c sql
