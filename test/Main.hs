{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Int (Int64)
import Data.Word (Word8, byteSwap32)
import Test.Hspec hiding (Arg)
import Test.QuickCheck

import Database.Persist (PersistValue (..), LiteralType (..), SqlType (..))
import Database.Tds.Message (TypeInfo (..), Collation (..), Data (..), Money)
import Database.MSSQLServer.Query.Param (ParamValue (..), ToParam (..))

import Database.Persist.MSSQL
import Database.Persist.MSSQL.Internal.Backend (escapeName, limitOffset, rewrite)
import Database.Persist.MSSQL.Internal.Migration (showSqlType, catalogType, normalizeDefault)
import Database.Persist.MSSQL.Internal.Placeholder
import Database.Persist.MSSQL.Internal.Upsert (rewriteInsert)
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
    it "finds the placeholders of any statement" $ property $ \(Statement parts) -> do
      let sql = T.concat (map partSql parts)
          holes = length [ () | PHole <- parts ]
          expected = T.concat (number 1 parts)
          number :: Int -> [Part] -> [Text]
          number _ [] = []
          number n (PHole : ps) = T.pack ("@P" ++ show n) : number (n + 1) ps
          number n (p : ps) = partSql p : number n ps
      length (filter (== Hole) (parseSql sql)) `shouldBe` holes
      render sql (replicate holes Nothing) `shouldBe` Just expected
    it "keeps the SQL between the placeholders" $ property $ \(Statement parts) -> do
      let sql = T.concat (map partSql parts)
          back = T.concat [ case c of Sql t -> t; Hole -> "?" | c <- parseSql sql ]
      back `shouldBe` sql
    it "puts SQL values in place, numbering only the parameters" $ property $ \(Statement parts) ->
      forAll (vectorOf (length [ () | PHole <- parts ]) (elements [Nothing, Just "NULL"])) $ \vals -> do
        let sql = T.concat (map partSql parts)
            go _ [] _ = []
            go n (PHole : ps) (Nothing : vs) = T.pack ("@P" ++ show n) : go (n + 1) ps vs
            go n (PHole : ps) (Just v : vs) = v : go n ps vs
            go n (p : ps) vs = partSql p : go n ps vs
        render sql vals `shouldBe` Just (T.concat (go (1 :: Int) parts vals))

  describe "escapeName" $
    it "brackets a name, doubling ]" $
      escapeName "a]b c" `shouldBe` "[a]]b c]"

  describe "limitOffset" $ do
    it "keeps a query without limit and offset" $
      limitOffset (0, 0) "SELECT 1" `shouldBe` "SELECT 1"
    it "adds ORDER BY (SELECT NULL) when there is none" $
      limitOffset (10, 0) "SELECT a FROM t" `shouldBe`
        "SELECT a FROM t ORDER BY (SELECT NULL) OFFSET 0 ROWS FETCH NEXT 10 ROWS ONLY"
    it "keeps the ORDER BY of the query" $ do
      limitOffset (0, 5) "SELECT a FROM t ORDER BY a" `shouldBe`
        "SELECT a FROM t ORDER BY a OFFSET 5 ROWS"
      limitOffset (1, 0) "SELECT a FROM t order\n  by a" `shouldBe`
        "SELECT a FROM t order\n  by a OFFSET 0 ROWS FETCH NEXT 1 ROWS ONLY"
    it "does not take an ORDER BY in a literal, a name, a comment or parentheses" $
      mapM_ (\sql -> limitOffset (1, 0) sql `shouldBe` sql <> " ORDER BY (SELECT NULL) OFFSET 0 ROWS FETCH NEXT 1 ROWS ONLY")
        [ "SELECT a FROM t WHERE b = 'ORDER BY'"
        , "SELECT [order by] FROM t"
        , "SELECT \"ORDER BY\" FROM t"
        , "SELECT a FROM t -- ORDER BY a"
        , "SELECT a /* ORDER BY a */ FROM t"
        , "SELECT ROW_NUMBER() OVER (ORDER BY a) FROM t"
        , "SELECT a FROM t WHERE a IN (SELECT TOP 1 b FROM u ORDER BY b)"
        , "SELECT a AS reorder_by FROM t"
        , "SELECT border, by_ FROM t"
        ]
    it "takes an ORDER BY after parentheses" $
      limitOffset (1, 0) "SELECT a FROM (SELECT a FROM t) x ORDER BY a" `shouldBe`
        "SELECT a FROM (SELECT a FROM t) x ORDER BY a OFFSET 0 ROWS FETCH NEXT 1 ROWS ONLY"

  describe "rewrite" $ do
    it "rewrites SELECT EXISTS" $
      rewrite "SELECT EXISTS(SELECT 1 FROM [t] WHERE [a]=?)" `shouldBe`
        "SELECT CASE WHEN EXISTS(SELECT 1 FROM [t] WHERE [a]=?) THEN CAST(1 AS BIT) ELSE CAST(0 AS BIT) END"
    it "keeps other SQL" $
      rewrite "SELECT 1" `shouldBe` "SELECT 1"

  describe "rewriteInsert" $ do
    it "puts an insert with a list of columns in IDENTITY_INSERT" $ do
      let r = maybe "" id (rewriteInsert "INSERT INTO [t]]x]([id],[a]) VALUES (?,?)")
      T.isInfixOf "COLUMNPROPERTY(OBJECT_ID(N'[t]]x]'), N'id', 'IsIdentity')" r `shouldBe` True
      T.isInfixOf "SET IDENTITY_INSERT [t]]x] ON" r `shouldBe` True
      T.isInfixOf "BEGIN TRY INSERT INTO [t]]x]([id],[a]) VALUES (?,?); END TRY" r `shouldBe` True
      length (filter (== Hole) (parseSql r)) `shouldBe` 2
    it "keeps the inserts of this backend" $
      rewriteInsert "INSERT INTO [t] ([a]) OUTPUT INSERTED.[id] VALUES (?)" `shouldBe` Nothing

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
    it "sends a Rational of more than 38 digits as float" $ do
      isFloat (toArg (PersistRational (10 ^ (38 :: Int)))) `shouldBe` True
      isFloat (toArg (PersistRational (1 / 2 ^ (39 :: Int)))) `shouldBe` True
      isFloat (toArg (PersistRational (10 ^ (38 :: Int) - 1))) `shouldBe` False
      isFloat (toArg (PersistRational (1 / 10 ^ (38 :: Int)))) `shouldBe` False
    it "sends the decimals of their scale" $
      mapM_ (\(r, s') -> case toArg (PersistRational r) of
                Param (ParamValue (TIDecimalN 38 sc) (Just b)) ->
                  (sc, bytesDecimal sc (LB.toStrict b)) `shouldBe` (s', r)
                _ -> expectationFailure (show r))
        [ (0, 0), (-1, 0), (1 / 8, 3), (-1 / 1024, 10), (10 ^ (37 :: Int), 0)
        , (-(10 ^ (38 :: Int) - 1) / 10 ^ (38 :: Int), 38), (123.4560, 3) ]
    it "sends every value as its parameter" $ do
      let day = fromGregorian 2026 12 7
          tod = TimeOfDay 1 2 3.4567891
      param (PersistText "日本") `shouldBe` Just (unParam (toParamValue ("日本" :: Text)))
      param (PersistByteString "\0\1") `shouldBe` Just (unParam (toParamValue ("\0\1" :: B.ByteString)))
      param (PersistInt64 minBound) `shouldBe` Just (unParam (toParamValue (minBound :: Int64)))
      param (PersistDouble 1.5) `shouldBe` Just (unParam (toParamValue (1.5 :: Double)))
      param (PersistBool True) `shouldBe` Just (unParam (toParamValue True))
      param (PersistDay day) `shouldBe` Just (unParam (toParamValue day))
      param (PersistTimeOfDay tod) `shouldBe` Just (unParam (toParamValue tod))
      -- datetime2, in UTC
      param (PersistUTCTime (UTCTime day 3723.5)) `shouldBe` Just (unParam (toParamValue (LocalTime day (TimeOfDay 1 2 3.5))))
      param (PersistObjectId "\1\2") `shouldBe` Just (unParam (toParamValue ("\1\2" :: B.ByteString)))
      param (PersistLiteral_ Escaped "x'y") `shouldBe` Just (unParam (toParamValue ("x'y" :: Text)))
      param (PersistLiteral_ DbSpecific "POINT(1 2)") `shouldBe` Just (unParam (toParamValue ("POINT(1 2)" :: Text)))
    it "sends lists, arrays and maps as the JSON of persistent" $ do
      param (PersistList [PersistInt64 1, PersistText "a"]) `shouldBe` Just (unParam (toParamValue ("[1,\"sa\"]" :: Text)))
      param (PersistArray [PersistBool True, PersistNull]) `shouldBe` Just (unParam (toParamValue ("[true,null]" :: Text)))
      param (PersistMap [("k", PersistDouble 0.5)]) `shouldBe` Just (unParam (toParamValue ("[[\"k\",0.5]]" :: Text)))

  describe "literal" $ do
    it "writes every value as SQL of the type of its parameter" $ do
      let day = fromGregorian 2024 2 9
      literal (PersistText "a'b 日本") `shouldBe` Just "N'a''b 日本'"
      literal (PersistText "") `shouldBe` Just "N''"
      literal (PersistByteString (B.pack [0, 15, 16, 255])) `shouldBe` Just "0x000f10ff"
      literal (PersistByteString "") `shouldBe` Just "0x"
      literal (PersistInt64 minBound) `shouldBe` Just "CAST(-9223372036854775808 AS BIGINT)"
      literal (PersistDouble 1.5) `shouldBe` Just "CAST(1.5e0 AS FLOAT)"
      literal (PersistDouble (-1.0e-300)) `shouldBe` Just "CAST(-1.0e-300 AS FLOAT)"
      literal (PersistRational 12.345) `shouldBe` Just "CAST(12.345 AS DECIMAL(38,3))"
      literal (PersistRational (-1 / 1000)) `shouldBe` Just "CAST(-0.001 AS DECIMAL(38,3))"
      literal (PersistRational 100) `shouldBe` Just "CAST(100 AS DECIMAL(38,0))"
      literal (PersistRational (1 / 4)) `shouldBe` Just "CAST(0.25 AS DECIMAL(38,2))"
      literal (PersistRational (1 / 3)) `shouldBe` Just "CAST(3.333333333333333e-1 AS FLOAT)"
      literal (PersistBool True) `shouldBe` Just "CAST(1 AS BIT)"
      literal (PersistDay (fromGregorian 1 1 1)) `shouldBe` Just "CAST('0001-01-01' AS DATE)"
      literal (PersistTimeOfDay (TimeOfDay 1 2 3.123456789)) `shouldBe` Just "CAST('01:02:03.1234567' AS TIME(7))"
      literal (PersistUTCTime (UTCTime day 86399.99999999)) `shouldBe` Just "CAST('2024-02-09 23:59:59.9999999' AS DATETIME2(7))"
      literal PersistNull `shouldBe` Just "NULL"
      literal (PersistList [PersistText "a'"]) `shouldBe` Just "N'[\"sa''\"]'"
      literal (PersistObjectId "\1") `shouldBe` Just "0x01"
      literal (PersistLiteral_ Escaped "x'") `shouldBe` Just "N'x'''"
      literal (PersistLiteral_ Unescaped "DEFAULT") `shouldBe` Just "DEFAULT"
    it "has no literal of a float that is not finite" $ do
      literal (PersistDouble (1 / 0)) `shouldBe` Nothing
      literal (PersistDouble (0 / 0)) `shouldBe` Nothing

  describe "migration types" $ do
    it "shows the types of persistent" $ do
      showSqlType SqlString Nothing `shouldBe` "NVARCHAR(MAX)"
      showSqlType SqlString (Just 100) `shouldBe` "NVARCHAR(100)"
      showSqlType SqlString (Just 5000) `shouldBe` "NVARCHAR(MAX)"
      showSqlType SqlBlob (Just 8000) `shouldBe` "VARBINARY(8000)"
      showSqlType (SqlNumeric 32 20) Nothing `shouldBe` "DECIMAL(32,20)"
      showSqlType SqlDayTime Nothing `shouldBe` "DATETIME2(7)"
      showSqlType (SqlOther "datetimeoffset") Nothing `shouldBe` "DATETIMEOFFSET(7)"
    it "reads the types of the catalog as they are shown" $ do
      catalogType "nvarchar" (-1) 0 0 `shouldBe` "NVARCHAR(MAX)"
      catalogType "nvarchar" 200 0 0 `shouldBe` "NVARCHAR(100)"
      catalogType "varbinary" 8000 0 0 `shouldBe` "VARBINARY(8000)"
      catalogType "decimal" 17 32 20 `shouldBe` "DECIMAL(32,20)"
      catalogType "float" 8 53 0 `shouldBe` "FLOAT"
      catalogType "datetime2" 8 27 7 `shouldBe` "DATETIME2(7)"
      catalogType "bigint" 8 19 0 `shouldBe` "BIGINT"
    it "compares defaults as SQL Server keeps them" $ do
      normalizeDefault "((0))" `shouldBe` normalizeDefault "0"
      normalizeDefault "('x y')" `shouldBe` normalizeDefault "'x y'"
      normalizeDefault "(getdate())" `shouldBe` normalizeDefault "CURRENT_TIMESTAMP"
      normalizeDefault "(power([a],(2)))" `shouldBe` normalizeDefault "POWER(a,2)"
      normalizeDefault "((1))" `shouldNotBe` normalizeDefault "2"

  describe "decimalBytes / bytesDecimal" $ do
    it "round-trips" $
      mapM_ (\n -> bytesDecimal 2 (decimalBytes 16 n) `shouldBe` fromInteger n / 100)
        [0, 1, -1, 12345, -98765, 10 ^ (37 :: Int) - 1]
    it "round-trips any decimal of 38 digits" $ property $ \(Decimal38 n) (Scale sc) ->
      bytesDecimal sc (decimalBytes 16 n) `shouldBe` fromInteger n / 10 ^ sc

  describe "fromColumn" $ do
    it "reads NULL of every type" $
      mapM_ (\ti -> (show ti, fromColumn ti Nothing) `shouldBe` (show ti, PersistNull)) everyType
    it "reads the integer types" $ do
      let int ti n = fromColumn ti (toRawBytes ti (n :: Int))
      int TIInt1 255 `shouldBe` PersistInt64 255
      int TIIntN1 0 `shouldBe` PersistInt64 0
      int TIInt2 (-32768) `shouldBe` PersistInt64 (-32768)
      int TIIntN2 32767 `shouldBe` PersistInt64 32767
      int TIInt4 (-2147483648) `shouldBe` PersistInt64 (-2147483648)
      int TIIntN4 2147483647 `shouldBe` PersistInt64 2147483647
      int TIInt8 minBound `shouldBe` PersistInt64 minBound
      int TIIntN8 maxBound `shouldBe` PersistInt64 maxBound
    it "reads bit" $ do
      fromColumn TIBit (toRawBytes TIBit True) `shouldBe` PersistBool True
      fromColumn TIBitN (toRawBytes TIBitN False) `shouldBe` PersistBool False
    it "reads the floating point types" $ do
      fromColumn TIFlt4 (toRawBytes TIFlt4 (1.5 :: Float)) `shouldBe` PersistDouble 1.5
      fromColumn TIFltN4 (toRawBytes TIFltN4 (-0.25 :: Float)) `shouldBe` PersistDouble (-0.25)
      fromColumn TIFlt8 (toRawBytes TIFlt8 (1e300 :: Double)) `shouldBe` PersistDouble 1e300
      fromColumn TIFltN8 (toRawBytes TIFltN8 (-2.5 :: Double)) `shouldBe` PersistDouble (-2.5)
    it "reads money and smallmoney" $ do
      let money ti m = fromColumn ti (toRawBytes ti (m :: Money))
      money TIMoney8 922337203685477.5807 `shouldBe` PersistRational 922337203685477.5807
      money TIMoneyN8 (-922337203685477.5808) `shouldBe` PersistRational (-922337203685477.5808)
      money TIMoney4 214748.3647 `shouldBe` PersistRational 214748.3647
      money TIMoneyN4 (-214748.3648) `shouldBe` PersistRational (-214748.3648)
    it "reads decimal and numeric with their scale" $ do
      let n38 = 10 ^ (38 :: Int) - 1
      fromColumn (TIDecimalN 38 0) (Just (lazy (decimalBytes 16 n38))) `shouldBe` PersistRational (fromInteger n38)
      fromColumn (TINumericN 38 38) (Just (lazy (decimalBytes 16 (negate n38))))
        `shouldBe` PersistRational (negate (fromInteger n38) / 10 ^ (38 :: Int))
      fromColumn (TINumericN 5 0) (Just (lazy (decimalBytes 4 0))) `shouldBe` PersistRational 0
      fromColumn (TIDecimalN 10 3) (Just (lazy (decimalBytes 8 (-12345)))) `shouldBe` PersistRational (-12.345)
    it "reads datetime and smalldatetime in UTC" $ do
      let lt = LocalTime (fromGregorian 2024 2 29) (TimeOfDay 1 2 3)
          u = PersistUTCTime (localTimeToUTC utc lt)
      fromColumn TIDateTime8 (toRawBytes TIDateTime8 lt) `shouldBe` u
      fromColumn TIDateTimeN8 (toRawBytes TIDateTimeN8 lt) `shouldBe` u
      let lt' = LocalTime (fromGregorian 2079 6 6) (TimeOfDay 23 59 0)
          u' = PersistUTCTime (localTimeToUTC utc lt')
      fromColumn TIDateTime4 (toRawBytes TIDateTime4 lt') `shouldBe` u'
      fromColumn TIDateTimeN4 (toRawBytes TIDateTimeN4 lt') `shouldBe` u'
    it "reads date, time, datetime2 and datetimeoffset" $ do
      let d = fromGregorian 9999 12 31
          t = TimeOfDay 23 59 59.9999999
          zt = ZonedTime (LocalTime (fromGregorian 1 1 2) (TimeOfDay 0 0 0)) (minutesToTimeZone (-720))
      fromColumn TIDate (toRawBytes TIDate d) `shouldBe` PersistDay d
      fromColumn (TITime 7) (toRawBytes (TITime 7) t) `shouldBe` PersistTimeOfDay t
      fromColumn (TITime 0) (toRawBytes (TITime 0) (TimeOfDay 1 2 3)) `shouldBe` PersistTimeOfDay (TimeOfDay 1 2 3)
      fromColumn (TIDateTime2 7) (toRawBytes (TIDateTime2 7) (LocalTime d t)) `shouldBe` PersistUTCTime (UTCTime d (timeOfDayToTime t))
      fromColumn (TIDateTime2 3) (toRawBytes (TIDateTime2 3) (LocalTime d (TimeOfDay 1 2 3.456)))
        `shouldBe` PersistUTCTime (UTCTime d 3723.456)
      -- the offset is taken off: 0001-01-02 00:00 -12:00 is 0001-01-02 12:00 UTC
      fromColumn (TIDateTimeOffset 7) (toRawBytes (TIDateTimeOffset 7) zt)
        `shouldBe` PersistUTCTime (UTCTime (fromGregorian 1 1 2) 43200)
    it "reads uniqueidentifier as text, in the mixed-endian layout" $
      fromColumn TIGUID (Just (LB.pack [0xff, 0x19, 0x96, 0x6f, 0x86, 0x8b, 0x11, 0xd0, 0xb4, 0x2d, 0x00, 0xc0, 0x4f, 0xc9, 0x64, 0xff]))
        `shouldBe` PersistText "6f9619ff-8b86-d011-b42d-00c04fc964ff"
    it "reads the Unicode types" $ do
      let utf16 = toRawBytes (TINVarChar 20 c0) ("日本 \x1F600" :: String)
      mapM_ (\ti -> fromColumn ti utf16 `shouldBe` PersistText "日本 \x1F600")
        [TINVarChar 20 c0, TINVarChar 0xffff c0, TINChar 20 c0, TINText 16 c0, TIXml Nothing]
    it "reads the binary types as bytes" $
      mapM_ (\ti -> fromColumn ti (Just (LB.pack [0, 1, 255])) `shouldBe` PersistByteString (B.pack [0, 1, 255]))
        [TIBinary 3, TIVarBinary 3, TIBigBinary 3, TIBigVarBinary 3, TIBigVarBinary 0xffff, TIImage 16]
    it "decodes the non-Unicode types with the code page of the collation" $ do
      let japanese = Collation (byteSwap32 0x00d00411) 0
          utf8 = Collation (byteSwap32 0x04d00409) 0
          latin1 = Collation (byteSwap32 0x00d00409) 52
          sjis = Just (LB.pack [0x93, 0xfa, 0x96, 0x7b])
      mapM_ (\ti -> fromColumn ti sjis `shouldBe` PersistText "日本")
        [TIBigVarChar 10 japanese, TIBigVarChar 0xffff japanese, TIBigChar 4 japanese, TIText 16 japanese]
      fromColumn (TIBigVarChar 10 utf8) (Just "\xe6\x97\xa5") `shouldBe` PersistText "日"
      fromColumn (TIBigVarChar 10 latin1) (Just "caf\xe9 \x80") `shouldBe` PersistText "café €"
    it "decodes a Unicode-only collation as CP1252" $ do
      -- Hindi_CI_AS
      let hindi = Collation (byteSwap32 0x00d00439) 0
      fromColumn (TIBigVarChar 10 hindi) (Just "ab\xe9") `shouldBe` PersistText "ab\xe9"
    it "keeps the bytes of the legacy char types (no collation)" $ do
      fromColumn (TIVarChar 10) (Just "ab") `shouldBe` PersistByteString "ab"
      fromColumn (TIChar 10) (Just "ab") `shouldBe` PersistByteString "ab"
    it "reads sql_variant as the value it holds" $ do
      fromColumn (TIVariant 8016) (Just (LB.pack [0x38, 0, 7, 0, 0, 0])) `shouldBe` PersistInt64 7
      -- decimal(5, 2) 123.45
      fromColumn (TIVariant 8016) (Just (LB.pack ([0x6a, 2, 5, 2] ++ B.unpack (decimalBytes 4 12345)))) `shouldBe` PersistRational 123.45
      -- nvarchar(10) N'ab'
      fromColumn (TIVariant 8016) (Just (LB.pack [0xe7, 7, 10, 0, 0, 0, 0, 0, 0, 0x61, 0, 0x62, 0])) `shouldBe` PersistText "ab"
      fromColumn (TIVariant 8016) (Just (LB.pack [0x28, 0] <> maybe LB.empty id (toRawBytes TIDate (fromGregorian 2024 1 2))))
        `shouldBe` PersistDay (fromGregorian 2024 1 2)

lazy :: B.ByteString -> LB.ByteString
lazy = LB.fromStrict

c0 :: Collation
c0 = Collation 0 0

everyType :: [TypeInfo]
everyType =
  [ TIBit, TIBitN, TIInt1, TIInt2, TIInt4, TIInt8, TIIntN1, TIIntN2, TIIntN4, TIIntN8
  , TIMoney4, TIMoney8, TIMoneyN4, TIMoneyN8, TIDateTime4, TIDateTime8, TIDateTimeN4, TIDateTimeN8
  , TIFlt4, TIFlt8, TIFltN4, TIFltN8, TIGUID, TIDecimalN 10 2, TINumericN 10 2
  , TIChar 1, TIVarChar 1, TIBigChar 1 c0, TIBigVarChar 1 c0, TIText 16 c0
  , TINChar 2 c0, TINVarChar 2 c0, TINText 16 c0, TIXml Nothing
  , TIBinary 1, TIVarBinary 1, TIBigBinary 1, TIBigVarBinary 1, TIImage 16
  , TIVariant 8016, TIDate, TITime 7, TIDateTime2 7, TIDateTimeOffset 7 ]

param :: PersistValue -> Maybe (String, Maybe LB.ByteString)
param v = case toArg v of
  Param p -> Just (unParam p)
  Inline _ -> Nothing

unParam :: ParamValue -> (String, Maybe LB.ByteString)
unParam (ParamValue ti b) = (show ti, b)
unParam _ = ("a table", Nothing)

isFloat :: Arg -> Bool
isFloat a = case a of
  Param (ParamValue TIFltN8 _) -> True
  _ -> False

-- | A statement of code, literals, quoted names, comments and placeholders.
newtype Statement = Statement [Part]
  deriving Show

data Part = PCode Text | PQuoted Text | PHole
  deriving (Eq, Show)

partSql :: Part -> Text
partSql p = case p of
  PCode t -> t
  PQuoted t -> t
  PHole -> "?"

instance Arbitrary Statement where
  arbitrary = Statement . glue <$> listOf part
    where
      part = frequency
        [ (4, PCode . T.pack <$> listOf1 (elements "SELECTabc_1 ,()=*@\n\t+"))
        , (3, pure PHole)
        , (1, PQuoted . (\t -> "'" <> esc '\'' t <> "'") <$> inner)
        , (1, PQuoted . (\t -> "N'" <> esc '\'' t <> "'") <$> inner)
        , (1, PQuoted . (\t -> "\"" <> esc '"' t <> "\"") <$> inner)
        , (1, PQuoted . (\t -> "[" <> T.replace "]" "]]" t <> "]") <$> inner)
        , (1, PQuoted . (\t -> "--" <> T.filter (/= '\n') t <> "\n") <$> inner)
        , (1, PQuoted . (\t -> "/*" <> t <> "*/") . noComment <$> inner)
        , (1, nested)
        ]
      nested = (\a b -> PQuoted ("/* " <> a <> " /* " <> b <> " */ */")) <$> (noComment <$> inner) <*> (noComment <$> inner)
      inner = T.pack <$> listOf (elements "ab?'\"[]-/* \n")
      esc q = T.concatMap (\c -> if c == q then T.pack [q, q] else T.singleton c)
      noComment = T.replace "*" "" . T.replace "/" ""
      glue ps = case ps of
        PCode a : PCode b : rest -> glue (PCode (a <> b) : rest)
        p : rest -> p : glue rest
        [] -> []

newtype Decimal38 = Decimal38 Integer
  deriving Show

instance Arbitrary Decimal38 where
  arbitrary = Decimal38 <$> choose (negate (10 ^ (38 :: Int) - 1), 10 ^ (38 :: Int) - 1)

newtype Scale = Scale Word8
  deriving Show

instance Arbitrary Scale where
  arbitrary = Scale <$> choose (0, 38)

inlined :: Arg -> Maybe Text
inlined a = case a of
  Inline s -> Just s
  Param _ -> Nothing
