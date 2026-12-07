{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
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
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- | The tests of persistent-test (the tests of the backends of persistent)
-- against a SQL Server: MSSQL_HOST (skipped when unset), MSSQL_PORT,
-- MSSQL_USER, MSSQL_PASSWORD, MSSQL_DATABASE, MSSQL_CA_FILE.
module Main (main) where

import MyInit

import qualified Data.ByteString as BS
import Data.Fixed
import Data.IntMap (IntMap)
import qualified Data.Text as T
import Data.Time (Day, TimeOfDay, UTCTime (..))
import Control.Exception (try)
import Data.IORef
import Data.List (sortOn)
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.Hspec.Runner (configSkipPredicate, defaultConfig, hspecWith)
import Test.QuickCheck

import qualified CompositeTest
import qualified CustomPersistFieldTest
import qualified CustomPrimaryKeyReferenceTest
import qualified DataTypeTest
import qualified EmbedOrderTest
import qualified EmbedTest
import qualified EmptyEntityTest
import qualified EquivalentTypeTest
import qualified ForeignKey
import qualified GeneratedColumnTestSQL
import qualified HtmlTest
import qualified LargeNumberTest
import qualified LongIdentifierTest
import qualified MaxLenTest
import qualified MaybeFieldDefsTest
import qualified MigrationColumnLengthTest
import qualified MigrationOnlyTest
import qualified MigrationTest
import qualified MpsCustomPrefixTest
import qualified MpsNoPrefixTest
import qualified PersistUniqueTest
import qualified PersistentTest
import qualified PrimaryTest
import qualified RawSqlTest
import qualified ReadWriteTest
import qualified Recursive
import qualified RenameTest
import qualified SumTypeTest
import qualified TransactionLevelTest
import qualified TreeTest
import qualified TypeLitFieldDefsTest
import qualified UniqueTest
import qualified UpsertTest

type Tuple a b = (a, b)

share
    [mkPersist persistSettings, mkMigrate "dataTypeMigrate"]
    [persistLowerCase|
DataTypeTable no-json
    text Text
    textMaxLen Text maxlen=100
    bytes ByteString
    bytesTextTuple (Tuple ByteString Text)
    bytesMaxLen ByteString maxlen=100
    int Int
    intList [Int]
    intMap (IntMap Int)
    double Double
    bool Bool
    day Day
    pico Pico
    time TimeOfDay
    utc UTCTime
|]

instance Arbitrary (DataTypeTableGeneric backend) where
    arbitrary =
        DataTypeTable
            <$> arbText -- text
            <*> (T.take 100 <$> arbText) -- textMaxLen
            <*> arbitrary -- bytes
            <*> liftA2 (,) arbitrary arbText -- bytesTextTuple
            <*> (BS.take 100 <$> arbitrary) -- bytesMaxLen
            <*> arbitrary -- int
            <*> arbitrary -- intList
            <*> arbitrary -- intMap
            <*> arbitrary -- double
            <*> arbitrary -- bool
            <*> arbitrary -- day
            <*> arbitrary -- pico
            <*> (truncateTimeOfDay =<< arbitrary) -- time
            <*> (truncateUTCTime =<< arbitrary) -- utc

setup :: (MonadUnliftIO m) => Migration -> ReaderT SqlBackend m ()
setup migration = do
    _ <- runMigrationUnsafeQuiet migration
    pure ()

main :: IO ()
main = do
    mhost <- lookupEnv "MSSQL_HOST"
    when (null mhost) $ do
        putStrLn "MSSQL_HOST is not set; skipping the tests of persistent-test"
        exitSuccess
    forM_ migrations $ \(name, migration) -> do
        r <- try (runConn (setup migration))
        case r of
            Left (e :: SomeException) -> putStrLn ("migration " ++ name ++ " failed: " ++ show e)
            Right () -> return ()
    -- the foreign keys of ForeignKey one by one: SQL Server refuses the
    -- cascading ones of a table to itself ("may cause cycles or multiple
    -- cascade paths"); the tests of those are skipped
    statements <- runConnResult (getMigration ForeignKey.compositeMigrate)
    -- the tables first
    forM_ (sortOn (not . T.isPrefixOf "CREATe") statements) $ \statement -> do
        r <- try (runConn (rawExecute statement []))
        case r of
            Left (e :: SomeException) -> putStrLn ("ForeignKey: " ++ T.unpack statement ++ " failed: " ++ show e)
            Right () -> return ()
    runConn $ do
        PersistentTest.cleanDB
        ForeignKey.cleanDB

    hspecWith defaultConfig{configSkipPredicate = Just skipped} $ do
        describe "the migrations of persistent-test" $
            -- (but the two of the table trees, with different names of its
            -- foreign key)
            forM_ [ m | m@(name, _) <- migrations, name `notElem` ["PersistentTest.treeMigrate", "TreeTest.treeMigrate"] ] $ \(name, migration) ->
                it (name ++ " has nothing more to do") $ do
                    statements <- runConnResult (getMigration migration)
                    statements `shouldBe` []
        RenameTest.specsWith db
        DataTypeTest.specsWith
            db
            (Just (runMigrationSilent dataTypeMigrate))
            [ TestFn "text" dataTypeTableText
            , TestFn "textMaxLen" dataTypeTableTextMaxLen
            , TestFn "bytes" dataTypeTableBytes
            , TestFn "bytesTextTuple" dataTypeTableBytesTextTuple
            , TestFn "bytesMaxLen" dataTypeTableBytesMaxLen
            , TestFn "int" dataTypeTableInt
            , TestFn "intList" dataTypeTableIntList
            , TestFn "intMap" dataTypeTableIntMap
            , TestFn "bool" dataTypeTableBool
            , TestFn "day" dataTypeTableDay
            , TestFn "time" dataTypeTableTime
            , TestFn "utc" dataTypeTableUtc
            ]
            [("pico", dataTypeTablePico)]
            dataTypeTableDouble
        HtmlTest.specsWith
            db
            (Just (runMigrationSilent HtmlTest.htmlMigrate))
        EmbedTest.specsWith db
        EmbedOrderTest.specsWith db
        LargeNumberTest.specsWith db
        ForeignKey.specsWith db
        UniqueTest.specsWith db
        MaxLenTest.specsWith db
        MaybeFieldDefsTest.specsWith db
        TypeLitFieldDefsTest.specsWith db
        Recursive.specsWith db
        SumTypeTest.specsWith db (Just (runMigrationSilent SumTypeTest.sumTypeMigrate))
        MigrationTest.specsWith db
        MigrationOnlyTest.specsWith
            db
            ( Just $ do
                void $ rawExecute "DROP TABLE IF EXISTS referencing" []
                void $ rawExecute "DROP TABLE IF EXISTS two_field" []
                void $ runMigrationSilent MigrationOnlyTest.migrateAll1
                void $ runMigrationSilent MigrationOnlyTest.migrateAll2
            )
        PersistentTest.specsWith db
        PersistentTest.filterOrSpecs db
        ReadWriteTest.specsWith db
        RawSqlTest.specsWith db
        UpsertTest.specsWith
            db
            UpsertTest.Don'tUpdateNull
            UpsertTest.UpsertPreserveOldKey
        MpsNoPrefixTest.specsWith db
        MpsCustomPrefixTest.specsWith db
        EmptyEntityTest.specsWith
            db
            (Just (runMigrationSilent EmptyEntityTest.migration))
        CompositeTest.specsWith db
        TreeTest.specsWith db
        PersistUniqueTest.specsWith db
        PrimaryTest.specsWith db
        CustomPersistFieldTest.specsWith db
        CustomPrimaryKeyReferenceTest.specsWith db
        MigrationColumnLengthTest.specsWith db
        EquivalentTypeTest.specsWith db
        TransactionLevelTest.specsWith db
        LongIdentifierTest.specsWith db
        GeneratedColumnTestSQL.specsWith db

migrations :: [(String, Migration)]
migrations =
    [ ("PersistentTest.testMigrate", PersistentTest.testMigrate)
    , ("PersistentTest.noPrefixMigrate", PersistentTest.noPrefixMigrate)
    , ("PersistentTest.customPrefixMigrate", PersistentTest.customPrefixMigrate)
    , ("PersistentTest.treeMigrate", PersistentTest.treeMigrate)
    , ("EmbedTest.embedMigrate", EmbedTest.embedMigrate)
    , ("EmbedOrderTest.embedOrderMigrate", EmbedOrderTest.embedOrderMigrate)
    , ("LargeNumberTest.numberMigrate", LargeNumberTest.numberMigrate)
    , ("UniqueTest.uniqueMigrate", UniqueTest.uniqueMigrate)
    , ("MaxLenTest.maxlenMigrate", MaxLenTest.maxlenMigrate)
    , ("MaybeFieldDefsTest.maybeFieldDefMigrate", MaybeFieldDefsTest.maybeFieldDefMigrate)
    , ("TypeLitFieldDefsTest.typeLitFieldDefsMigrate", TypeLitFieldDefsTest.typeLitFieldDefsMigrate)
    , ("Recursive.recursiveMigrate", Recursive.recursiveMigrate)
    , ("CompositeTest.compositeMigrate", CompositeTest.compositeMigrate)
    , ("TreeTest.treeMigrate", TreeTest.treeMigrate)
    , ("PersistUniqueTest.migration", PersistUniqueTest.migration)
    , ("RenameTest.migration", RenameTest.migration)
    , ("CustomPersistFieldTest.customFieldMigrate", CustomPersistFieldTest.customFieldMigrate)
    , ("PrimaryTest.migration", PrimaryTest.migration)
    , ("CustomPrimaryKeyReferenceTest.migration", CustomPrimaryKeyReferenceTest.migration)
    , ("MigrationColumnLengthTest.migration", MigrationColumnLengthTest.migration)
    , ("TransactionLevelTest.migration", TransactionLevelTest.migration)
    , ("LongIdentifierTest.migration", LongIdentifierTest.migration)
    , ("MigrationTest.migrationMigrate", MigrationTest.migrationMigrate)
    ]

-- | The tests that do not apply to SQL Server.
skipped :: ([String], String) -> Bool
skipped (_, test) =
    test
        `elem`
        -- raw SQL with LIMIT, which T-SQL has not (TOP, OFFSET ... FETCH)
        [ "RawSql Key instance"
        , "RawSql Entity instance"
        , "uses RawSql for a Primary key"
        -- a value too long for the column (maxlen) is an error, not
        -- truncated
        , "truncates values that are too long"
        -- the cascading foreign keys of a table to itself
        , "delete self referenced cascades"
        , "deletes sets null with self reference"
        , "deletes cascades with self reference to the whole chain"
        , "deletes cascades with field self reference to the whole chain"
        ]

-- | The result of an action on a connection.
runConnResult :: SqlPersistT (LoggingT IO) a -> IO a
runConnResult f = do
    r <- newIORef Nothing
    runConn (f >>= liftIO . writeIORef r . Just)
    maybe (fail "runConnResult: no result") return =<< readIORef r
