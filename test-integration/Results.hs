{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Result sets: streaming, errors while streaming, interruptions, timeouts,
-- broken connections, and the state of the connections of a pool after
-- them.
module Results (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), SomeException, fromException, throwIO, try)
import Control.Monad (forM, forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.Resource (ResourceT, runResourceT)
import Data.Acquire (with)
import Data.Conduit (await, runConduit, sealConduitT, unsealConduitT, ($$++), (.|))
import qualified Data.Conduit.List as CL
import Data.List (sort)
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (diffUTCTime, getCurrentTime)
import System.Timeout (timeout)
import Test.Hspec

import Database.MSSQLServer.Connection (ResponseTimeout)
import Database.MSSQLServer.Query (SqlError (..))
import Database.Persist
import Database.Persist.Sql

import Database.Persist.MSSQL

type DB a = ReaderT SqlBackend (ResourceT IO) a

query :: Text -> [PersistValue] -> DB [[PersistValue]]
query sql vals = do
  acq <- rawQueryRes sql vals
  liftIO $ with acq $ \src -> runConduit (src .| CL.consume)

int :: Text -> DB Int
int sql = do
  [Single n] <- rawSql sql []
  return n

-- | n rows: 1, 2, ...
numbers :: Int -> Text
numbers n = "SELECT TOP (" <> T.pack (show n) <> ") CAST(ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) AS int) AS n FROM sys.all_columns a CROSS JOIN sys.all_columns b"

-- | Fold the rows of a query, with an action on each row.
foldRows :: Text -> (Int -> Int -> DB Int) -> DB Int
foldRows sql f = do
  acq <- rawQueryRes sql []
  backend <- ask
  liftIO $ with acq $ \src -> runResourceT $ flip runReaderT backend $
    runConduit $ src .| CL.foldM (\acc row -> case row of
      [PersistInt64 n] -> f acc (fromIntegral n)
      _ -> liftIO (throwIO (ErrorCall ("unexpected row: " ++ show row)))) 0

tryDB :: DB a -> DB (Either SomeException a)
tryDB act = do
  backend <- ask
  liftIO $ try (runResourceT (runReaderT act backend))

isSqlError :: Int -> SomeException -> Bool
isSqlError n e = maybe False ((== n) . sqlErrorNumber) (fromException e)

isTimeout :: SomeException -> Bool
isTimeout e = maybe False (\(_ :: ResponseTimeout) -> True) (fromException e)

io :: IO a -> DB a
io = liftIO

spec :: ConnectSettings -> Pool SqlBackend -> Spec
spec settings pool = do
  let db :: DB a -> IO a
      db = runResourceT . flip runSqlPool pool
      -- a pool of one connection: the same connection, used again
      withPool1 :: (Pool SqlBackend -> IO b) -> IO b
      withPool1 f = do
        p <- runNoLoggingT (createMSSQLPool settings 1)
        r <- f p
        destroyAllResources p
        return r
      counters = int "SELECT COUNT(*) FROM pm_num"

  describe "result sets" $ do
    it "returns the first result set of a batch and runs the rest" $ do
      db $ do
        r <- rawSql "SELECT 1; INSERT INTO pm_num (n) VALUES (7); SELECT 2" []
        io $ r `shouldBe` [Single (1 :: Int)]
        rawExecute "SELECT 1; INSERT INTO pm_num (n) VALUES (8)" []
      db (query "SELECT n FROM pm_num ORDER BY n" []) `shouldReturn` [[PersistInt64 7], [PersistInt64 8]]

    it "returns an empty result" $ db $ do
      r <- query "SELECT n FROM pm_num WHERE 1 = 0" []
      io $ r `shouldBe` []

    it "streams two queries alternately" $ db $ do
      a1 <- rawQueryRes (numbers 5) []
      a2 <- rawQueryRes (numbers 5) []
      rs <- io $ with a1 $ \s1 -> with a2 $ \s2 -> do
        (s1', x) <- sealConduitT s1 $$++ await
        (s2', y) <- sealConduitT s2 $$++ await
        (s1'', x') <- s1' $$++ await
        r1 <- runConduit (unsealConduitT s1'' .| CL.consume)
        (s2'', y') <- s2' $$++ await
        r2 <- runConduit (unsealConduitT s2'' .| CL.consume)
        return (x, y, x', r1, y', r2)
      let v n = [PersistInt64 n]
      io $ rs `shouldBe` (Just (v 1), Just (v 1), Just (v 2), map v [3, 4, 5], Just (v 2), map v [3, 4, 5])

    it "reads rows larger than the read-ahead, also while another statement runs" $ db $ do
      let big = "SELECT n, REPLICATE(CAST(NCHAR(64 + n) AS nvarchar(max)), 2000000) FROM (" <> numbers 20 <> ") t ORDER BY n"
          check rows = [ (n, T.length s, T.all (== toEnum (64 + fromIntegral n)) s) | [PersistInt64 n, PersistText s] <- rows ]
          expected = [ (n, 2000000, True) | n <- [1 .. 20] ]
      rows <- query big []
      io $ check rows `shouldBe` expected
      acq <- rawQueryRes big []
      backend <- ask
      rows' <- io $ with acq $ \src -> do
        (src', r1) <- sealConduitT src $$++ await
        -- the rest is read into memory
        _ <- runResourceT (runReaderT (int "SELECT 1") backend)
        rest <- runConduit (unsealConduitT src' .| CL.consume)
        return (maybe [] pure r1 ++ rest)
      io $ check rows' `shouldBe` expected

    it "throws the error of a request when its rows are streamed, and the transaction goes on" $ db $ do
      rawExecute "INSERT INTO pm_num (n) VALUES (1)" []
      r <- tryDB (query "SELECT 10 / (n - 3) FROM (VALUES (1), (2), (3), (4)) v(n)" [])
      io $ either (isSqlError 8134) (const False) r `shouldBe` True
      r' <- tryDB (foldRows "SELECT 1 / (n - 3) FROM (VALUES (1), (2), (3), (4)) v(n)" (\a _ -> return (a + 1)))
      io $ either (isSqlError 8134) (const False) r' `shouldBe` True
      counters >>= io . (`shouldBe` 1)

    it "rolls back and keeps the connection usable after an exception in the middle of a stream" $
      withPool1 $ \p1 -> do
        let db1 :: DB a -> IO a
            db1 = runResourceT . flip runSqlPool p1
        r <- try $ db1 $ do
          rawExecute "INSERT INTO pm_num (n) VALUES (1)" []
          foldRows (numbers 200000) $ \acc n -> do
            if n == 10 then io (throwIO (ErrorCall "boom")) else return (acc + n)
        either (\(ErrorCall m) -> m) (const "") r `shouldBe` "boom"
        db1 counters `shouldReturn` 0
        db1 (int "SELECT @@TRANCOUNT") `shouldReturn` 1
        db1 (query (numbers 3) []) `shouldReturn` [[PersistInt64 1], [PersistInt64 2], [PersistInt64 3]]

    it "runs statements in the middle of a stream" $ db $ do
      n <- foldRows (numbers 1000) $ \acc n -> do
        m <- int ("SELECT " <> T.pack (show n) <> " * 2")
        return (acc + m)
      io $ n `shouldBe` sum [ 2 * k | k <- [1 .. 1000] ]

    it "is interrupted while streaming, and the connection is usable" $
      withPool1 $ \p1 -> do
        let db1 :: DB a -> IO a
            db1 = runResourceT . flip runSqlPool p1
        -- NOWAIT: the server sends the first row before the delay
        r <- timeout 500000 $ db1 $
          query "SELECT 1; RAISERROR('', 0, 1) WITH NOWAIT; WAITFOR DELAY '00:00:03'; SELECT 2" []
        r `shouldBe` Nothing
        db1 (int "SELECT 3") `shouldReturn` 3
        db1 (int "SELECT @@TRANCOUNT") `shouldReturn` 1

    it "is interrupted while executing, and cancels the request" $
      withPool1 $ \p1 -> do
        let db1 :: DB a -> IO a
            db1 = runResourceT . flip runSqlPool p1
        forM_ [[], [PersistInt64 1]] $ \ps -> do
          t0 <- getCurrentTime
          r <- timeout 300000 $ db1 $
            rawExecute (if null ps then "WAITFOR DELAY '00:00:05'" else "WAITFOR DELAY '00:00:05'; SELECT ?") ps
          r' <- db1 (int "SELECT 4")
          t1 <- getCurrentTime
          (r, r') `shouldBe` (Nothing, 4)
          diffUTCTime t1 t0 `shouldSatisfy` (< 4)

    it "cancels a request after the command timeout" $ do
      t0 <- getCurrentTime
      runNoLoggingT $ withMSSQLConn settings { csCommandTimeout = Just 1 } $ \conn -> liftIO $ do
        let run' :: ReaderT SqlBackend IO a -> IO a
            run' = flip runSqlConn conn
        r <- try (run' (rawExecute "WAITFOR DELAY '00:00:05'" []))
        either isTimeout (const False) r `shouldBe` True
        run' (rawSql "SELECT 5" []) `shouldReturn` [Single (5 :: Int)]
        -- while streaming
        r' <- try (runResourceT (runReaderT (query "SELECT 1; RAISERROR('', 0, 1) WITH NOWAIT; WAITFOR DELAY '00:00:05'; SELECT 2" []) conn))
        either isTimeout (const False) r' `shouldBe` True
        run' (rawSql "SELECT 6" []) `shouldReturn` [Single (6 :: Int)]
      t1 <- getCurrentTime
      diffUTCTime t1 t0 `shouldSatisfy` (< 8)

    it "throws when the session is killed while streaming, and the pool connects again" $
      withPool1 $ \p1 -> do
        let db1 :: DB a -> IO a
            db1 = runResourceT . flip runSqlPool p1
        spid <- db1 (int "SELECT @@SPID")
        r <- try $ db1 $ do
          spid' <- int "SELECT @@SPID"
          io $ spid' `shouldBe` spid
          foldRows (numbers 200000) $ \acc n -> do
            if n == 10 then io (db (rawExecute ("KILL " <> T.pack (show spid)) [])) else return ()
            return (acc + 1)
        either (const "error") (const "done") (r :: Either SomeException Int) `shouldBe` ("error" :: String)
        -- the broken connection is not used again
        db1 (int "SELECT 7") `shouldReturn` 7

  describe "connections of a pool" $ do
    it "resets the isolation level after an exception" $
      withPool1 $ \p1 -> do
        let db1 :: DB a -> IO a
            db1 = runResourceT . flip runSqlPool p1
        let level = int "SELECT CAST(transaction_isolation_level AS INT) FROM sys.dm_exec_sessions WHERE session_id = @@SPID"
        r <- try $ runResourceT $ runSqlPoolWithIsolation (do
          l <- level
          io $ l `shouldBe` 4
          io $ throwIO (ErrorCall "boom")) p1 Serializable
        either (\(ErrorCall m) -> m) (const "") (r :: Either ErrorCall ()) `shouldBe` "boom"
        db1 level `shouldReturn` 2

    it "has no transaction left after an error of SQL Server" $
      withPool1 $ \p1 -> do
        let db1 :: DB a -> IO a
            db1 = runResourceT . flip runSqlPool p1
        -- XACT_ABORT: the error dooms the transaction
        r <- try $ db1 $ do
          rawExecute "SET XACT_ABORT ON" []
          rawExecute "INSERT INTO pm_num (n) VALUES (1)" []
          rawExecute "SELECT * FROM no_such_table" []
        either (isSqlError 208) (const False) r `shouldBe` True
        db1 (rawExecute "SET XACT_ABORT OFF" [])
        db1 (int "SELECT @@TRANCOUNT") `shouldReturn` 1
        db1 counters `shouldReturn` 0
        -- a constraint violation does not doom it: rolled back by persistent
        r' <- try $ db1 $ do
          rawExecute "INSERT INTO pm_num (n) VALUES (2)" []
          rawExecute "INSERT INTO pm_num (id, n) VALUES (1, 3)" []
        either (isSqlError 544) (const False) r' `shouldBe` True
        db1 counters `shouldReturn` 0

    it "runs many threads on a pool" $ do
      results <- forM [1 .. 8 :: Int] $ \t -> do
        v <- newEmptyMVar
        _ <- forkIO $ do
          r <- try $ forM [1 .. 20 :: Int] $ \i -> db $ do
            rows <- query (numbers 50) []
            [(Single a, Single b)] <- rawSql "SELECT ?, ?" [PersistInt64 (fromIntegral t), PersistInt64 (fromIntegral i)]
            rawExecute "INSERT INTO pm_num (n) VALUES (?)" [PersistInt64 (fromIntegral (t * 100 + i))]
            return (sort rows == [ [PersistInt64 n] | n <- [1 .. 50] ] && (a, b) == (t, i))
          putMVar v (r :: Either SomeException [Bool])
        return v
      rs <- timeout 120000000 (mapM takeMVar results)
      fmap (map (either (Left . show) (Right . and))) rs `shouldBe` Just (replicate 8 (Right True))
      db counters `shouldReturn` 160
