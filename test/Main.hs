{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec hiding (Arg)

import Database.Persist (PersistValue (..), LiteralType (..))
import Database.Tds.Message (TypeInfo (..))
import Database.MSSQLServer.Query.Param (ParamValue (..))

import Database.Persist.MSSQL
import Database.Persist.MSSQL.Internal.Backend (escapeName, limitOffset, rewrite)
import Database.Persist.MSSQL.Internal.Placeholder
import Database.Persist.MSSQL.Internal.Value

main :: IO ()
main = hspec $ do
  describe "rdbms" $
    it "is mssql" $
      T.unpack rdbms `shouldBe` "mssql"

  describe "parseSql / renderSql" $ do
    let params = map (const Nothing)
        render sql vs = renderSql (parseSql sql) vs
    it "numbers the placeholders" $
      render "SELECT ? , ?" (params [(), ()]) `shouldBe` Just "SELECT @P1 , @P2"
    it "skips literals, quoted names and comments" $ do
      let sql = "SELECT '?''?', N'?', \"?\"\"\", [?]]?], ? -- ?\n/* ? /* ? */ ? */ ?"
      render sql (params [(), ()]) `shouldBe`
        Just "SELECT '?''?', N'?', \"?\"\"\", [?]]?], @P1 -- ?\n/* ? /* ? */ ? */ @P2"
    it "puts SQL in place of a placeholder, numbering only the parameters" $
      render "VALUES (?, ?, ?)" [Nothing, Just "NULL", Nothing] `shouldBe` Just "VALUES (@P1, NULL, @P2)"
    it "fails on a wrong number of values" $ do
      render "SELECT ?" [] `shouldBe` Nothing
      render "SELECT ?" (params [(), ()]) `shouldBe` Nothing
    it "keeps SQL without placeholders" $
      render "SELECT 1" [] `shouldBe` Just "SELECT 1"

  describe "escapeName" $
    it "brackets a name, doubling ]" $
      escapeName "a]b c" `shouldBe` "[a]]b c]"

  describe "limitOffset" $ do
    it "keeps a query without limit and offset" $
      limitOffset (0, 0) "SELECT 1" `shouldBe` "SELECT 1"
    it "adds ORDER BY (SELECT NULL) when there is none" $
      limitOffset (10, 0) "SELECT a FROM t" `shouldBe`
        "SELECT a FROM t ORDER BY (SELECT NULL) OFFSET 0 ROWS FETCH NEXT 10 ROWS ONLY"
    it "keeps the ORDER BY of the query" $
      limitOffset (0, 5) "SELECT a FROM t ORDER BY a" `shouldBe`
        "SELECT a FROM t ORDER BY a OFFSET 5 ROWS"

  describe "rewrite" $ do
    it "rewrites SELECT EXISTS" $
      rewrite "SELECT EXISTS(SELECT 1 FROM [t] WHERE [a]=?)" `shouldBe`
        "SELECT CASE WHEN EXISTS(SELECT 1 FROM [t] WHERE [a]=?) THEN CAST(1 AS BIT) ELSE CAST(0 AS BIT) END"
    it "keeps other SQL" $
      rewrite "SELECT 1" `shouldBe` "SELECT 1"

  describe "toArg" $ do
    it "inlines NULL and unescaped literals" $ do
      inlined (toArg PersistNull) `shouldBe` Just "NULL"
      inlined (toArg (PersistLiteral_ Unescaped "DEFAULT")) `shouldBe` Just "DEFAULT"
      inlined (toArg (PersistText "x")) `shouldBe` Nothing
    it "sends a decimal Rational as decimal(38, s)" $
      case toArg (PersistRational 12.345) of
        Param (ParamValue (TIDecimalN 38 3) (Just b)) ->
          bytesDecimal 3 (LB.toStrict b) `shouldBe` 12.345
        _ -> expectationFailure "not a decimal"
    it "sends a Rational without a decimal expansion as float" $
      case toArg (PersistRational (1 / 3)) of
        Param (ParamValue TIFltN8 _) -> return ()
        _ -> expectationFailure "not a float"

  describe "decimalBytes / bytesDecimal" $
    it "round-trips" $
      mapM_ (\n -> bytesDecimal 2 (decimalBytes 16 n) `shouldBe` fromInteger n / 100)
        [0, 1, -1, 12345, -98765, 10 ^ (37 :: Int) - 1]

inlined :: Arg -> Maybe Text
inlined a = case a of
  Inline s -> Just s
  Param _ -> Nothing
