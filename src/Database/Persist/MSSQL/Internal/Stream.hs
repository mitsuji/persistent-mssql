{-# LANGUAGE ScopedTypeVariables #-}
-- | Running a statement: the rows of its result set are streamed, a thread
-- reads the response as the rows are fetched (the raw results of
-- mssql-simple 0.7.2). As in HDBC-mssql.
module Database.Persist.MSSQL.Internal.Stream
  ( Start (..)
  , Stream
  , End
  , start
  , next
  , rest
  , drain
  , abort
  ) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, myThreadId, throwTo)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (Exception, SomeException, fromException, throwIO, try, mask_, onException)
import Control.Monad (when)
import qualified Data.ByteString.Lazy as LB
import Data.IORef
import Data.Text (Text)

import qualified Database.MSSQLServer.Connection as MSSQL
import qualified Database.MSSQLServer.Query as Q
import Database.MSSQLServer.Query.Param (Param)
import Database.Tds.Message (MetaColumnData, RawBytes)


-- | How a statement started.
data Start
  = NoResultSet !Integer                  -- ^ the number of rows affected
  | ResultSet ![MetaColumnData] !Stream   -- ^ the first result set

-- | The end of a response: the errors of the request, if any (the
-- 'Q.SqlError' of mssql-simple, or another exception).
type End = Maybe SomeException

-- | Send a statement (a SQL batch without parameters, @sp_executesql@
-- otherwise) and wait for its first result set, or for the end of the
-- response when there is none.
start :: MSSQL.Connection -> Text -> [Param] -> IO Start

-- | The next row, or the end of the result set (and of the response: the
-- rest of it is read and discarded).
next :: Stream -> IO (Either End [RawBytes])

-- | The rest of the rows, read into memory, and the end of the response.
rest :: Stream -> IO ([[RawBytes]], End)

-- | Read and discard the rest of the response (the later statements of a
-- batch still run).
drain :: Stream -> IO End

-- | Cancel the request (ATTENTION).
abort :: Stream -> IO End

-- | A response being read by a thread. The thread reads the rows ahead (up
-- to 'readAhead' bytes), and they are taken in batches: waking the thread
-- that fetches may cost a switch of OS threads (when it is bound, e.g. the
-- main thread), too much for every row.
data Stream = Stream
  { sThread :: !ThreadId
  , sQueue  :: !(TVar [Item])    -- ^ read by the thread, in reverse order
  , sBytes  :: !(TVar Int)       -- ^ the size of the rows in the queue
  , sStop   :: !(TVar Bool)      -- ^ stop reading rows (the rest of the response is still read)
  , sTaken  :: !(IORef [Item])   -- ^ taken from the queue, not fetched yet
  }

instance Eq Stream where
  a == b = sTaken a == sTaken b

data Item = Row [RawBytes] | End End

data Aborted = Aborted deriving Show
instance Exception Aborted

-- | The size of the rows read ahead (at least one row is).
readAhead :: Int
readAhead = 1024 * 1024

start raw stmt ps = do
  startV <- newEmptyMVar
  q <- newTVarIO []
  bytes <- newTVarIO 0
  stop <- newTVarIO False
  taken <- newIORef []
  started <- newIORef False
  tid <- mask_ $ forkIOWithUnmask $ \unmask -> do
    tid <- myThreadId
    let s = Stream tid q bytes stop taken
    r <- try $ unmask $ Q.queryMultiple raw stmt ps $ \rs -> do
      m <- Q.nextResultSet rs
      case m of
        Nothing -> Just . toInteger <$> Q.rowsAffected rs
        Just cols -> do
          writeIORef started True
          putMVar startV (Right (ResultSet cols s))
          let loop = do
                m' <- Q.nextRow rs
                case m' of
                  Nothing -> return ()
                  Just row -> do
                    more <- atomically $ do
                      st <- readTVar stop
                      if st then return False else do
                        n <- readTVar bytes
                        check (n < readAhead)
                        modifyTVar' q (Row row :)
                        writeTVar bytes $! n + size row
                        return True
                    when more loop
          loop
          return Nothing
    let end = case r of
          Right _ -> Nothing
          Left (e :: SomeException)
            | Just Aborted <- fromException e -> Nothing
            | otherwise -> Just e
    st <- readIORef started
    if st
      then atomically (modifyTVar' q (End end :))
      else putMVar startV $ case (r, end) of
        (_, Just e) -> Left e
        (Right (Just n), _) -> Right (NoResultSet n)
        _ -> Right (NoResultSet 0)  -- aborted
  r <- takeMVar startV `onException` throwTo tid Aborted
  either throwIO return r
  where
    size row = sum [ 16 + maybe 0 (fromIntegral . LB.length) v | v <- row ]

-- | Take what the thread has read: wait for something.
takeItems :: Stream -> IO [Item]
takeItems s = do
  taken <- readIORef (sTaken s)
  case taken of
    [] -> atomically $ do
      items <- readTVar (sQueue s)
      check (not (null items))
      writeTVar (sQueue s) []
      writeTVar (sBytes s) 0
      return (reverse items)
    _ -> writeIORef (sTaken s) [] >> return taken

next s = do
  items <- takeItems s
  case items of
    Row row : rs -> writeIORef (sTaken s) rs >> return (Right row)
    End e : _ -> return (Left e)
    [] -> return (Left Nothing)

rest s = go []
  where
    go acc = do
      items <- takeItems s
      let rows = [ r | Row r <- items ]
          acc' = reverse rows ++ acc
      case [ e | End e <- items ] of
        e : _ -> return (reverse acc', e)
        [] -> go acc'

discard :: Stream -> IO End
discard s = do
  items <- takeItems s
  case [ e | End e <- items ] of
    e : _ -> return e
    [] -> discard s

drain s = atomically (writeTVar (sStop s) True) >> discard s

abort s = throwTo (sThread s) Aborted >> discard s

