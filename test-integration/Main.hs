{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-top-binds -Wno-missing-signatures #-}

-- | Tests against a real SQL Server. Settings from the environment:
-- MSSQL_HOST (skipped when unset), MSSQL_PORT, MSSQL_USER, MSSQL_PASSWORD,
-- MSSQL_DATABASE, MSSQL_CA_FILE (validate the server certificate with this CA;
-- otherwise the certificate is trusted).
module Main (main) where

import Control.Exception (SomeException, try, throwIO, ErrorCall (..))
import Control.Monad (forM_, void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Reader (ReaderT)
import qualified Data.ByteString as B
import Control.Monad.Trans.Resource (ResourceT, runResourceT)
import Data.Acquire (with)
import Data.Conduit (runConduit, (.|))
import qualified Data.Conduit.List as CL
import Data.Int (Int64)
import Data.Maybe (fromMaybe, isNothing)
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.Hspec

import Database.Persist
import Database.Persist.Sql
import Database.Persist.TH
import Database.MSSQLServer.Query (SqlError)

import Database.Persist.MSSQL

share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
Person sql=pm_person
  name Text
  age Int Maybe
  photo B.ByteString Maybe
  UniqueName name
  deriving Show Eq
BlogPost sql=pm_blog_post
  title Text
  authorId PersonId
  deriving Show Eq
Typed sql=pm_typed
  i Int64
  d Double
  r Rational
  b Bool
  day Day
  tod TimeOfDay
  utc UTCTime
  t Text
  bs B.ByteString
  deriving Show Eq
Pair sql=pm_pair
  a Int
  b Text
  v Text
  Primary a b
  deriving Show Eq
Counter sql=pm_num
  n Int
  deriving Show Eq
|]

-- | The tables of the tests (children first).
tables :: [Text]
tables =
  [ "pm_blog_post", "pm_person", "pm_typed", "pm_pair", "pm_num"
  , "pm_mig_b", "pm_mig_a", "pm_mig_child", "pm_mig_parent"
  ]

dropTables :: MonadIO m => ReaderT SqlBackend m ()
dropTables = mapM_ (\t -> rawExecute ("DROP TABLE IF EXISTS " <> t) []) tables

share [mkPersist sqlSettings, mkMigrate "migrateV1"] [persistLowerCase|
MigA sql=pm_mig_a
  name Text maxlen=50
  old Int
  nullToNot Int Maybe
  deriving Show Eq
MigB sql=pm_mig_b
  x Int
  deriving Show Eq
|]

share [mkPersist sqlSettings, mkMigrate "migrateV2"] [persistLowerCase|
MigA2 sql=pm_mig_a
  name Text maxlen=100
  nullToNot Int default=7
  added Text Maybe
  addedDef Int default=3
  flag Bool default=1
  label Text default='xy'
  created UTCTime default=CURRENT_TIMESTAMP
  squared Int Maybe generated=POWER(null_to_not,2)
  UniqueMigName name
  deriving Show Eq
MigB2 sql=pm_mig_b
  x Int
  a MigA2Id Maybe OnDeleteSetNull
  deriving Show Eq
|]

share [mkPersist sqlSettings, mkMigrate "migrateV3"] [persistLowerCase|
MigA3 sql=pm_mig_a
  name Text maxlen=100
  nullToNot Int default=8
  added Text Maybe
  addedDef Int
  flag Int default=0
  label Text default='xy'
  created UTCTime default=CURRENT_TIMESTAMP
  squared Int Maybe generated=POWER(null_to_not,3)
  deriving Show Eq
MigB3 sql=pm_mig_b
  x Int
  a MigA3Id Maybe
  deriving Show Eq
|]

share [mkPersist sqlSettings, mkMigrate "migrateRefs"] [persistLowerCase|
MigParent sql=pm_mig_parent
  code Text
  sub Int
  name Text
  Primary code sub
  deriving Show Eq
MigChild sql=pm_mig_child
  code Text
  sub Int
  Foreign MigParent OnDeleteCascade fk_mig_parent code sub
  deriving Show Eq
|]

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
      pool <- runNoLoggingT (createMSSQLPool settings 4)
      void $ flip runSqlPool pool $ dropTables >> runMigrationQuiet migrateAll
      hspec (spec settings pool)
      destroyAllResources pool

type DB a = ReaderT SqlBackend (ResourceT IO) a

spec :: ConnectSettings -> Pool SqlBackend -> Spec
spec settings pool = do
  let db :: DB a -> IO a
      db = runResourceT . flip runSqlPool pool
      clean = db $ do
        deleteWhere ([] :: [Filter BlogPost])
        deleteWhere ([] :: [Filter Person])
        deleteWhere ([] :: [Filter Typed])
        deleteWhere ([] :: [Filter Pair])
        deleteWhere ([] :: [Filter Counter])

  before_ clean $ do
    describe "CRUD" $ do
      it "inserts, gets, updates, replaces and deletes" $ db $ do
        k <- insert (Person "alice" (Just 30) Nothing)
        get k >>= liftIO . (`shouldBe` Just (Person "alice" (Just 30) Nothing))
        update k [PersonAge +=. Just 1, PersonPhoto =. Just "\0\1\2"]
        get k >>= liftIO . (`shouldBe` Just (Person "alice" (Just 31) (Just "\0\1\2")))
        replace k (Person "alicia" Nothing Nothing)
        get k >>= liftIO . (`shouldBe` Just (Person "alicia" Nothing Nothing))
        delete k
        get k >>= liftIO . (`shouldBe` Nothing)

      it "gives the keys of inserts" $ db $ do
        ks <- mapM (\i -> insert (Counter i)) [1 .. 5]
        vs <- mapM getJust ks
        liftIO $ map counterN vs `shouldBe` [1 .. 5]

      it "inserts many" $ db $ do
        insertMany_ [ Counter i | i <- [1 .. 2500] ]
        count ([] :: [Filter Counter]) >>= liftIO . (`shouldBe` 2500)
        ks <- insertMany [ Counter i | i <- [1 .. 3] ]
        mapM getJust ks >>= liftIO . (`shouldBe` [Counter 1, Counter 2, Counter 3])

      it "works with an entity without columns but the key" $ db $ do
        -- a foreign key and a composite key
        p <- insert (Person "bob" Nothing Nothing)
        b <- insert (BlogPost "hello" p)
        get b >>= liftIO . (`shouldBe` Just (BlogPost "hello" p))
        k <- insert (Pair 1 "x" "v1")
        liftIO $ k `shouldBe` PairKey 1 "x"
        get k >>= liftIO . (`shouldBe` Just (Pair 1 "x" "v1"))
        update k [PairV =. "v2"]
        get (PairKey 1 "x") >>= liftIO . (`shouldBe` Just (Pair 1 "x" "v2"))
        delete k
        count ([] :: [Filter Pair]) >>= liftIO . (`shouldBe` 0)

      it "updates and deletes where" $ db $ do
        insertMany_ [ Counter i | i <- [1 .. 10] ]
        n <- updateWhereCount [CounterN >. 5] [CounterN *=. 10]
        liftIO $ n `shouldBe` 5
        m <- deleteWhereCount [CounterN <=. 3]
        liftIO $ m `shouldBe` 3
        selectList [] [Asc CounterN] >>= liftIO . (`shouldBe` map Counter [4, 5, 60, 70, 80, 90, 100]) . map entityVal

    describe "NULL" $ do
      it "stores NULL in columns of every type" $ db $ do
        k <- insert (Person "carol" Nothing Nothing)
        get k >>= liftIO . (`shouldBe` Just (Person "carol" Nothing Nothing))
        update k [PersonPhoto =. Just "x", PersonAge =. Just 1]
        update k [PersonPhoto =. Nothing, PersonAge =. Nothing]
        get k >>= liftIO . (`shouldBe` Just (Person "carol" Nothing Nothing))
      it "filters on NULL" $ db $ do
        insert_ (Person "a" Nothing Nothing)
        insert_ (Person "b" (Just 1) Nothing)
        selectList [PersonAge ==. Nothing] [] >>= liftIO . (`shouldBe` ["a"]) . map (personName . entityVal)
        selectList [PersonAge !=. Nothing] [] >>= liftIO . (`shouldBe` ["b"]) . map (personName . entityVal)

    describe "select" $ do
      let setup = insertMany_ [ Counter i | i <- [1 .. 20] ]
          ns = map (counterN . entityVal)
      it "filters and orders" $ db $ do
        setup
        selectList [CounterN <-. [3, 5, 7]] [Desc CounterN] >>= liftIO . (`shouldBe` [7, 5, 3]) . ns
        selectList ([CounterN <. 3] ||. [CounterN >. 18]) [Asc CounterN] >>= liftIO . (`shouldBe` [1, 2, 19, 20]) . ns
        selectList [CounterN /<-. [1 .. 18]] [Asc CounterN] >>= liftIO . (`shouldBe` [19, 20]) . ns
      it "limits and offsets" $ db $ do
        setup
        selectList [] [Asc CounterN, LimitTo 3] >>= liftIO . (`shouldBe` [1, 2, 3]) . ns
        selectList [] [Asc CounterN, OffsetBy 18] >>= liftIO . (`shouldBe` [19, 20]) . ns
        selectList [] [Desc CounterN, LimitTo 2, OffsetBy 5] >>= liftIO . (`shouldBe` [15, 14]) . ns
        r <- selectList [] [LimitTo 4] :: DB [Entity Counter]
        liftIO $ length r `shouldBe` 4
        selectFirst [CounterN >. 10] [Asc CounterN] >>= liftIO . (`shouldBe` Just 11) . fmap (counterN . entityVal)
      it "counts and checks existence" $ db $ do
        setup
        count [CounterN >=. 10] >>= liftIO . (`shouldBe` 11)
        exists [CounterN ==. 20] >>= liftIO . (`shouldBe` True)
        exists [CounterN ==. 21] >>= liftIO . (`shouldBe` False)
      it "selects keys" $ db $ do
        setup
        ks <- selectKeysList [CounterN <=. 2] [Asc CounterN]
        mapM getJust ks >>= liftIO . (`shouldBe` [Counter 1, Counter 2])

    describe "unique keys" $
      it "gets by a unique key and refuses a duplicate" $ db $ do
        k <- insert (Person "dave" (Just 40) Nothing)
        getBy (UniqueName "dave") >>= liftIO . (`shouldBe` Just (Entity k (Person "dave" (Just 40) Nothing)))
        insertUnique (Person "dave" Nothing Nothing) >>= liftIO . (`shouldBe` Nothing)
        existsBy (UniqueName "dave") >>= liftIO . (`shouldBe` True)
        deleteBy (UniqueName "dave")
        existsBy (UniqueName "dave") >>= liftIO . (`shouldBe` False)
        getBy (UniqueName "dave") >>= liftIO . (`shouldBe` Nothing)

    describe "types" $
      it "round-trips the values" $ db $ do
        let v = Typed
              { typedI = minBound
              , typedD = 1.5e300
              , typedR = 1234567.00000000000000000001
              , typedB = True
              , typedDay = fromGregorian 1 1 1
              , typedTod = TimeOfDay 23 59 59.9999999
              , typedUtc = UTCTime (fromGregorian 2026 12 7) 45296.1234567
              , typedT = "日本語 \x1F600 ' \"x\""
              , typedBs = B.pack [0 .. 255]
              }
            w = v { typedI = maxBound, typedD = -0.25, typedR = -1 / 4, typedB = False
                  , typedDay = fromGregorian 9999 12 31, typedT = "", typedBs = "" }
        k <- insert v
        k' <- insert w
        get k >>= liftIO . (`shouldBe` Just v)
        get k' >>= liftIO . (`shouldBe` Just w)

    describe "streaming" $ do
      it "runs queries while streaming the rows of another" $ db $ do
        ks <- mapM (\i -> insert (Person (T.pack ("p" ++ show i)) (Just i) Nothing)) [1 .. 50 :: Int]
        forM_ ks $ \p -> insert_ (BlogPost "post" p)
        n <- runConduit $ selectSource [] [Asc BlogPostId]
               .| CL.mapM (\(Entity _ b) -> getJust (blogPostAuthorId b))
               .| CL.fold (\a p -> a + fromMaybe 0 (personAge p)) 0
        liftIO $ n `shouldBe` sum [1 .. 50]
      it "streams a large result set" $ db $ do
        let sql = "SELECT TOP 300000 a.number * 1000 + b.number FROM master..spt_values a CROSS JOIN master..spt_values b WHERE a.type = 'P' AND b.type = 'P'"
        acq <- rawQueryRes sql []
        n <- liftIO $ with acq $ \src -> runConduit $ src .| CL.fold (\a _ -> a + 1) (0 :: Int)
        liftIO $ n `shouldBe` 300000
      it "stops early in the middle of a result set" $ db $ do
        insertMany_ [ Counter i | i <- [1 .. 3000] ]
        xs <- runConduit $ selectSource [] [Asc CounterN] .| CL.take 3
        liftIO $ map (counterN . entityVal) xs `shouldBe` [1, 2, 3]
        count ([] :: [Filter Counter]) >>= liftIO . (`shouldBe` 3000)

    describe "raw SQL" $ do
      it "runs rawSql with entities and values" $ db $ do
        k <- insert (Person "erin" (Just 25) Nothing)
        rs <- rawSql "SELECT ??, ? FROM pm_person WHERE name = ?" [PersistInt64 7, PersistText "erin"]
        liftIO $ rs `shouldBe` [(Entity k (Person "erin" (Just 25) Nothing), Single (7 :: Int))]
      it "takes NULL in place of a placeholder" $ db $ do
        rs <- rawSql "SELECT ?, ?, ?" [PersistNull, PersistInt64 1, PersistNull]
        liftIO $ rs `shouldBe` [(Single (Nothing :: Maybe Int), Single (1 :: Int), Single (Nothing :: Maybe Text))]
      it "throws SqlError and keeps the connection usable" $ db $ do
        r <- liftIO . try . flip runSqlPool pool $ rawExecute "SELECT * FROM no_such_table" []
        liftIO $ either (\(_ :: SqlError) -> True) (const False) r `shouldBe` True
        rs <- rawSql "SELECT 1" []
        liftIO $ rs `shouldBe` [Single (1 :: Int)]

    describe "transactions" $ do
      it "rolls back on an exception" $ do
        r <- try $ db $ do
          insert_ (Counter 1)
          liftIO $ throwIO (ErrorCall "boom")
        either (\(_ :: ErrorCall) -> True) (const False) r `shouldBe` True
        db (count ([] :: [Filter Counter])) `shouldReturn` 0
      it "rolls back with transactionUndo" $ do
        db $ do
          insert_ (Counter 1)
          transactionUndo
          insert_ (Counter 2)
        db (selectList [] []) >>= (`shouldBe` [Counter 2]) . map entityVal
      it "commits with transactionSave" $ do
        db $ do
          insert_ (Counter 1)
          transactionSave
          insert_ (Counter 2)
          transactionUndo
        db (selectList [] []) >>= (`shouldBe` [Counter 1]) . map entityVal
      it "sets the isolation level for a transaction" $ do
        let level :: ReaderT SqlBackend IO Int
            level = do
              [Single l] <- rawSql "SELECT CAST(transaction_isolation_level AS INT) FROM sys.dm_exec_sessions WHERE session_id = @@SPID" []
              return l
        runNoLoggingT @IO $ withMSSQLConn settings $ \conn -> liftIO $ do
          runSqlConnWithIsolation level conn Serializable `shouldReturn` 4
          runSqlConn level conn `shouldReturn` 2
          runSqlConnWithIsolation level conn ReadUncommitted `shouldReturn` 1
          runSqlConn level conn `shouldReturn` 2

    describe "upsert" $ do
      it "inserts or updates by a unique key" $ db $ do
        Entity k p <- upsert (Person "frank" (Just 1) Nothing) [PersonAge +=. Just 10]
        liftIO $ p `shouldBe` Person "frank" (Just 1) Nothing
        Entity k' p' <- upsert (Person "frank" (Just 1) Nothing) [PersonAge +=. Just 10, PersonPhoto =. Just "x"]
        liftIO $ (k', p') `shouldBe` (k, Person "frank" (Just 11) (Just "x"))
        Entity _ p'' <- upsertBy (UniqueName "frank") (Person "frank" Nothing Nothing) [PersonPhoto =. Nothing]
        liftIO $ p'' `shouldBe` Person "frank" (Just 11) Nothing
        count ([] :: [Filter Person]) >>= liftIO . (`shouldBe` 1)
      it "puts many" $ db $ do
        insert_ (Person "g1" (Just 1) Nothing)
        putMany [Person "g1" (Just 2) (Just "a"), Person "g2" Nothing Nothing, Person "g3" (Just 3) Nothing]
        selectList [] [Asc PersonName] >>= liftIO . (`shouldBe`
          [Person "g1" (Just 2) (Just "a"), Person "g2" Nothing Nothing, Person "g3" (Just 3) Nothing]) . map entityVal
      it "inserts with a key and repserts" $ do
        let k = toSqlKey 1000 :: Key Counter
        db $ do
          insertKey k (Counter 1)
          get k >>= liftIO . (`shouldBe` Just (Counter 1))
          repsert k (Counter 2)
          repsert (toSqlKey 1001) (Counter 3)
          repsertMany [(k, Counter 4), (toSqlKey 1002, Counter 5)]
          selectList [] [Asc CounterId] >>= liftIO . (`shouldBe` [(1000, 4), (1001, 3), (1002, 5)])
            . map (\(Entity i c) -> (fromSqlKey i, counterN c))
          -- the IDENTITY_INSERT is off again
          k' <- insert (Counter 6)
          liftIO $ fromSqlKey k' > 1002 `shouldBe` True
        -- also after an error
        r <- try $ db $ insertKey k (Counter 7)
        either (\(_ :: SqlError) -> True) (const False) r `shouldBe` True
        db $ insert_ (Counter 8)
        db (count ([] :: [Filter Counter])) `shouldReturn` 5

    describe "migration" $ do
      let columnType :: Text -> Text -> DB [(Single Text, Single Int, Single Bool)]
          columnType t c = rawSql "SELECT ty.name, CAST(col.max_length AS INT), col.is_nullable FROM sys.columns col JOIN sys.types ty ON ty.user_type_id = col.user_type_id WHERE col.object_id = OBJECT_ID(?) AND col.name = ?" [PersistText t, PersistText c]
      it "made the tables of the tests, and has nothing more to do" $ db $ do
        getMigration migrateAll >>= liftIO . (`shouldBe` [])
        -- a Text in a unique constraint or a primary key has a length
        columnType "pm_person" "name" >>= liftIO . (`shouldBe` [(Single "nvarchar", Single 900, Single False)])
        columnType "pm_pair" "b" >>= liftIO . (`shouldBe` [(Single "nvarchar", Single 900, Single False)])
        columnType "pm_typed" "t" >>= liftIO . (`shouldBe` [(Single "nvarchar", Single (-1), Single False)])
      it "changes a table" $ do
        db $ do
          rawExecute "DROP TABLE IF EXISTS pm_mig_b" []
          rawExecute "DROP TABLE IF EXISTS pm_mig_a" []
          void $ runMigrationQuiet migrateV1
        db $ do
          getMigration migrateV1 >>= liftIO . (`shouldBe` [])
          insert_ (MigA "a" 1 Nothing)
          insert_ (MigB 1)
        -- the column "old" is dropped: not without runMigrationUnsafe
        r <- try $ db $ runMigrationQuiet migrateV2
        either (\(_ :: SomeException) -> True) (const False) r `shouldBe` True
        void $ db $ runMigrationUnsafeQuiet migrateV2
        db $ do
          getMigration migrateV2 >>= liftIO . (`shouldBe` [])
          columnType "pm_mig_a" "name" >>= liftIO . (`shouldBe` [(Single "nvarchar", Single 200, Single False)])
          columnType "pm_mig_a" "null_to_not" >>= liftIO . (`shouldBe` [(Single "bigint", Single 8, Single False)])
          columnType "pm_mig_a" "old" >>= liftIO . (`shouldBe` [])
          [Entity k a] <- selectList [] []
          liftIO $ (migA2Name a, migA2NullToNot a, migA2Added a, migA2AddedDef a, migA2Flag a, migA2Label a, migA2Squared a)
            `shouldBe` ("a", 7, Nothing, 3, True, "xy", Just 49)
          -- the generated column, and the defaults
          k2 <- insert (MigA2 "b" 5 (Just "z") 0 False "" (UTCTime (fromGregorian 2026 1 1) 0) Nothing)
          get k2 >>= liftIO . (`shouldBe` Just (Just 25)) . fmap migA2Squared
          -- the foreign key, with ON DELETE SET NULL
          b <- insert (MigB2 2 (Just k))
          delete k
          get b >>= liftIO . (`shouldBe` Just (MigB2 2 Nothing))
          -- the unique constraint
          insertUnique (MigA2 "b" 1 Nothing 0 False "" (UTCTime (fromGregorian 2026 1 1) 0) Nothing)
            >>= liftIO . (`shouldBe` Nothing)
      it "changes defaults, types and constraints" $ do
        db $ do
          rawExecute "DROP TABLE IF EXISTS pm_mig_b" []
          rawExecute "DROP TABLE IF EXISTS pm_mig_a" []
          void $ runMigrationQuiet migrateV2
        db $ do
          getMigration migrateV2 >>= liftIO . (`shouldBe` [])
          a <- insert (MigA2 "a" 1 Nothing 0 False "" (UTCTime (fromGregorian 2026 1 1) 0) Nothing)
          insert_ (MigB2 1 (Just a))
        void $ db $ runMigrationUnsafeQuiet migrateV3
        db $ do
          getMigration migrateV3 >>= liftIO . (`shouldBe` [])
          defs <- rawSql "SELECT col.name, dc.definition FROM sys.default_constraints dc JOIN sys.columns col ON col.object_id = dc.parent_object_id AND col.column_id = dc.parent_column_id WHERE dc.parent_object_id = OBJECT_ID('pm_mig_a') ORDER BY col.name" []
          liftIO $ map (\(Single c, Single d) -> (c, d)) defs `shouldBe`
            ([("created", "(getdate())"), ("flag", "((0))"), ("label", "('xy')"), ("null_to_not", "((8))")] :: [(Text, Text)])
          columnType "pm_mig_a" "flag" >>= liftIO . (`shouldBe` [(Single "bigint", Single 8, Single False)])
          uqs <- rawSql "SELECT name FROM sys.key_constraints WHERE type = 'UQ' AND parent_object_id = OBJECT_ID('pm_mig_a')" []
          liftIO $ (uqs :: [Single Text]) `shouldBe` []
          fks <- rawSql "SELECT delete_referential_action_desc FROM sys.foreign_keys WHERE parent_object_id = OBJECT_ID('pm_mig_b')" []
          liftIO $ fks `shouldBe` [Single ("NO_ACTION" :: Text)]
          k <- insert (MigA3 "c" 2 Nothing 0 1 "" (UTCTime (fromGregorian 2026 1 1) 0) Nothing)
          get k >>= liftIO . (`shouldBe` Just (Just 8)) . fmap migA3Squared
      it "makes composite keys and foreign keys" $ do
       db $ do
        rawExecute "DROP TABLE IF EXISTS pm_mig_child" []
        rawExecute "DROP TABLE IF EXISTS pm_mig_parent" []
        void $ runMigrationQuiet migrateRefs
       db $ do
        getMigration migrateRefs >>= liftIO . (`shouldBe` [])
        p <- insert (MigParent "c" 1 "parent")
        insert_ (MigChild "c" 1)
        count ([] :: [Filter MigChild]) >>= liftIO . (`shouldBe` 1)
        delete p
        count ([] :: [Filter MigChild]) >>= liftIO . (`shouldBe` 0)
