{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The values of every type of SQL Server: the columns read as
-- 'PersistValue', the parameters, the limits, the code pages.
module Values (spec) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.Resource (ResourceT, runResourceT)
import qualified Data.ByteString as B
import Data.Acquire (with)
import Data.Conduit (runConduit, (.|))
import qualified Data.Conduit.List as CL
import Data.Int (Int64)
import Data.Pool (Pool)
import Data.Ratio ((%))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Test.Hspec

import Database.Persist
import Database.Persist.Sql

type DB a = ReaderT SqlBackend (ResourceT IO) a

-- | The rows of a query.
query :: Text -> [PersistValue] -> DB [[PersistValue]]
query sql vals = do
  acq <- rawQueryRes sql vals
  liftIO $ with acq $ \src -> runConduit (src .| CL.consume)

-- | The value of a query of one row and one column.
value :: Text -> [PersistValue] -> DB PersistValue
value sql vals = do
  r <- query sql vals
  case r of
    [[v]] -> return v
    _ -> liftIO (fail ("unexpected result: " ++ show r))

select :: Text -> DB PersistValue
select e = value ("SELECT " <> e) []

roundTrip :: PersistValue -> DB PersistValue
roundTrip v = value "SELECT ?" [v]

shouldBeIO :: (Show a, Eq a) => a -> a -> DB ()
shouldBeIO a b = liftIO (a `shouldBe` b)

utcAt :: Day -> TimeOfDay -> PersistValue
utcAt d t = PersistUTCTime (UTCTime d (timeOfDayToTime t))

-- | Whether the server has the collation (no _UTF8 before SQL Server 2019).
hasCollation :: Text -> DB Bool
hasCollation c = do
  n <- value "SELECT COUNT(*) FROM fn_helpcollations() WHERE name = ?" [PersistText c]
  return (n == PersistInt64 1)

spec :: Pool SqlBackend -> Spec
spec pool = do
  let db :: DB a -> IO a
      db = runResourceT . flip runSqlPool pool
      day = fromGregorian 2024 2 29

  describe "values" $ do
    it "round-trips every PersistValue through parameters" $ db $ do
      let tod = TimeOfDay 12 34 56.789
          long = T.replicate 5000 "x日"
      mapM_ (\(v, expected) -> roundTrip v >>= shouldBeIO (v, expected) . (,) v)
        [ (PersistText "日本語 \x1F600 '\"", PersistText "日本語 \x1F600 '\"")
        , (PersistText "", PersistText "")
        , (PersistText long, PersistText long)
        , (PersistByteString (B.pack [0, 1, 255]), PersistByteString (B.pack [0, 1, 255]))
        , (PersistByteString (B.replicate 10000 7), PersistByteString (B.replicate 10000 7))
        , (PersistByteString "", PersistByteString "")
        , (PersistInt64 (-5), PersistInt64 (-5))
        , (PersistDouble 1.5, PersistDouble 1.5)
        , (PersistRational 12.345, PersistRational 12.345)
        , (PersistRational (1 / 3), PersistDouble (1 / 3))
        , (PersistBool True, PersistBool True)
        , (PersistBool False, PersistBool False)
        , (PersistDay day, PersistDay day)
        , (PersistTimeOfDay tod, PersistTimeOfDay tod)
        , (utcAt day tod, utcAt day tod)
        , (PersistNull, PersistNull)
        , (PersistList [PersistInt64 1, PersistText "a"], PersistText "[1,\"sa\"]")
        , (PersistArray [PersistBool True], PersistText "[true]")
        , (PersistMap [("k", PersistInt64 1)], PersistText "[[\"k\",1]]")
        , (PersistObjectId "\1\2", PersistByteString "\1\2")
        , (PersistLiteral_ Escaped "a'b", PersistText "a'b")
        , (PersistLiteral_ DbSpecific "x", PersistText "x")
        , (PersistLiteral_ Unescaped "1 + 1", PersistInt64 2)
        ]

    it "puts the values of a statement of more than 2100 parameters in its SQL, as the parameters" $ db $ do
      let n = 2101 :: Int
          many vs = query (T.concat
            [ "SELECT v FROM (VALUES "
            , T.intercalate ", " [ "(" <> T.pack (show i) <> ", ?)" | i <- [1 .. length vs] ]
            , ") AS t(i, v) ORDER BY i" ]) vs
          -- each value, as it comes back of a parameter
          check xs = forM_ xs $ \x -> do
            expected <- roundTrip x
            r <- many (replicate n x)
            (x, map head r) `shouldBeIO` (x, replicate n expected)
          cycleTo xs = take n (cycle xs)
          doubles = [ fromIntegral i * 1.0000000000000002 ^ i / 3 | i <- [1 .. 300 :: Int] ]
            ++ [ 1.7976931348623157e308, -1.7976931348623157e308, 2.2250738585072014e-308, 0, -0, 0.1, 1 / 3, 123456789.123456789, 1e-300, 1e300 ]
      -- the values come back as they were sent
      let same vs = do
            r <- many vs
            map head r `shouldBeIO` vs
      same (cycleTo [ PersistText t | t <- ["", "a'b", "日本語 \x1F600", "''", "N'x'", "\\", "?", "--", "/*"] ])
      same (cycleTo [ PersistByteString b | b <- ["", "\0", "\255\1", B.replicate 100 0xab] ])
      same (cycleTo [ PersistInt64 i | i <- [minBound, maxBound, 0, -1, 42] ])
      same (cycleTo (map PersistDouble doubles))
      -- (decimals of different scales in a column of VALUES are of one type)
      check [ PersistRational r | r <- [0, -1, 12.345, 10 ^ (37 :: Int), -(10 ^ (38 :: Int) - 1) / 10 ^ (38 :: Int), 1 / 1024] ]
      same (cycleTo [ PersistBool b | b <- [True, False] ])
      same (cycleTo [ PersistDay d | d <- [fromGregorian 1 1 1, fromGregorian 9999 12 31, day] ])
      same (cycleTo [ PersistTimeOfDay t | t <- [midnight, TimeOfDay 23 59 59.9999999, TimeOfDay 1 2 3.4567891] ])
      same (cycleTo [ utcAt d t | d <- [fromGregorian 1 1 1, fromGregorian 9999 12 31], t <- [midnight, TimeOfDay 23 59 59.9999999] ])
      -- as the parameters: a Rational of no decimal expansion is a float, a
      -- time is truncated to 100 ns, the JSON of persistent
      check ([ PersistRational (1 / 3), PersistTimeOfDay (TimeOfDay 1 2 3.123456789), utcAt day (TimeOfDay 1 2 3.99999999)
                     , PersistList [PersistInt64 1, PersistText "a"], PersistMap [("k", PersistNull)], PersistObjectId "\1"
                     , PersistLiteral_ Escaped "x'", PersistLiteral_ DbSpecific "y", PersistLiteral_ Unescaped "1 + 1", PersistNull ])

    it "reads the columns of every type" $ db $ do
      r <- query (T.concat
             [ "SELECT CAST(1 AS bit), CAST(2 AS tinyint), CAST(3 AS smallint), CAST(4 AS int), CAST(5 AS bigint)"
             , ", CAST(1.25 AS real), CAST(2.5 AS float), CAST(-12.345 AS decimal(10,3)), CAST(1.5 AS numeric(5,1))"
             , ", CAST(12.3456 AS money), CAST(1.5 AS smallmoney)"
             , ", CAST('abc' AS varchar(10)), CAST('ab' AS char(3)), CAST(N'あい' AS nvarchar(10)), CAST(N'x' AS nchar(2))"
             , ", CAST(0x0102 AS varbinary(10)), CAST(0x01 AS binary(2))"
             , ", CAST('2024-02-29' AS date), CAST('01:02:03.5' AS time(1)), CAST('2024-02-29 01:02:03' AS datetime)"
             , ", CAST('2024-02-29 01:02:03.1234567' AS datetime2), CAST('2024-02-29 01:02:00' AS smalldatetime)"
             , ", CAST('2024-02-29 10:02:03 +09:00' AS datetimeoffset)"
             , ", CAST('6F9619FF-8B86-D011-B42D-00C04FC964FF' AS uniqueidentifier), CAST(N'<a/>' AS xml)"
             , ", CAST(CAST(7 AS int) AS sql_variant), CAST(N'v' AS sql_variant), CAST(NULL AS int)"
             , ", CAST(N'long' AS nvarchar(max)), CAST('long' AS varchar(max)), CAST(0x03 AS varbinary(max))"
             , ", CAST(1 AS rowversion), HIERARCHYID::Parse('/1/')"
             ]) []
      r `shouldBeIO`
        [[ PersistBool True, PersistInt64 2, PersistInt64 3, PersistInt64 4, PersistInt64 5
         , PersistDouble 1.25, PersistDouble 2.5, PersistRational (-12.345), PersistRational 1.5
         , PersistRational 12.3456, PersistRational 1.5
         , PersistText "abc", PersistText "ab ", PersistText "あい", PersistText "x "
         , PersistByteString (B.pack [1, 2]), PersistByteString (B.pack [1, 0])
         , PersistDay day, PersistTimeOfDay (TimeOfDay 1 2 3.5), utcAt day (TimeOfDay 1 2 3)
         , utcAt day (TimeOfDay 1 2 3.1234567), utcAt day (TimeOfDay 1 2 0)
         , utcAt day (TimeOfDay 1 2 3)
         , PersistText "6f9619ff-8b86-d011-b42d-00c04fc964ff", PersistText "<a/>"
         , PersistInt64 7, PersistText "v", PersistNull
         , PersistText "long", PersistText "long", PersistByteString (B.pack [3])
         , PersistByteString (B.pack [0, 0, 0, 0, 0, 0, 0, 1]), PersistByteString (B.pack [0x58])
         ]]

    it "reads NULL of every type" $ db $ do
      let types = [ "bit", "tinyint", "smallint", "int", "bigint", "real", "float", "decimal(10,3)"
                  , "money", "smallmoney", "varchar(10)", "char(3)", "nvarchar(10)", "nchar(2)"
                  , "varchar(max)", "nvarchar(max)", "varbinary(10)", "binary(2)", "varbinary(max)"
                  , "date", "time", "datetime", "datetime2", "smalldatetime", "datetimeoffset"
                  , "uniqueidentifier", "xml", "sql_variant" ]
      r <- query ("SELECT " <> T.intercalate ", " [ "CAST(NULL AS " <> t <> ")" | t <- types ]) []
      r `shouldBeIO` [map (const PersistNull) types]

    it "writes the values of persistent in columns of every type, and reads them" $ db $ do
      rawExecute "DROP TABLE IF EXISTS #pm_types" []
      rawExecute (T.concat
        [ "CREATE TABLE #pm_types (id int IDENTITY PRIMARY KEY"
        , ", a bit NULL, b tinyint NULL, c smallint NULL, d real NULL, e money NULL, f smallmoney NULL"
        , ", g varchar(20) COLLATE Japanese_CI_AS NULL, h char(4) NULL, i nchar(3) NULL"
        , ", j datetime NULL, k smalldatetime NULL, l datetimeoffset NULL, m datetime2(3) NULL, n time(0) NULL"
        , ", o uniqueidentifier NULL, p xml NULL, q sql_variant NULL, r text COLLATE Japanese_CI_AS NULL, s ntext NULL, t image NULL"
        , ", u decimal(5,2) NULL, v binary(3) NULL)" ]) []
      let cols = "a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v"
          ins vs = rawExecute ("INSERT INTO #pm_types (" <> cols <> ") VALUES (" <> T.intercalate ", " (map (const "?") vs) <> ")") vs
          t0 = TimeOfDay 1 2 3
      ins [ PersistBool True, PersistInt64 255, PersistInt64 (-32768), PersistDouble 1.5
          , PersistRational 12.3456, PersistRational (-1.25)
          , PersistText "日本語", PersistText "ab", PersistText "あ"
          , utcAt day (TimeOfDay 1 2 3.003), utcAt day (TimeOfDay 1 2 29), utcAt day t0
          , utcAt day (TimeOfDay 1 2 3.1234), PersistTimeOfDay (TimeOfDay 1 2 3.6)
          , PersistText "6F9619FF-8B86-D011-B42D-00C04FC964FF", PersistText "<a b=\"1\"/>"
          , PersistInt64 7, PersistText "テキスト", PersistText "テキスト", PersistByteString "\0\1"
          , PersistRational 1.005, PersistByteString "\1" ]
      ins (replicate 22 PersistNull)
      r <- query ("SELECT " <> cols <> " FROM #pm_types ORDER BY id") []
      r `shouldBeIO`
        [ [ PersistBool True, PersistInt64 255, PersistInt64 (-32768), PersistDouble 1.5
          , PersistRational 12.3456, PersistRational (-1.25)
          , PersistText "日本語", PersistText "ab  ", PersistText "あ  "
          -- datetime: in 1/300 s, truncated to picoseconds
          , utcAt day (TimeOfDay 1 2 (fromRational (3 + 1 % 300))), utcAt day (TimeOfDay 1 2 0), utcAt day t0
          , utcAt day (TimeOfDay 1 2 3.123), PersistTimeOfDay (TimeOfDay 1 2 4)
          , PersistText "6f9619ff-8b86-d011-b42d-00c04fc964ff", PersistText "<a b=\"1\"/>"
          , PersistInt64 7, PersistText "テキスト", PersistText "テキスト", PersistByteString "\0\1"
          , PersistRational 1.01, PersistByteString "\1\0\0" ]
        , replicate 22 PersistNull ]
      rawExecute "DROP TABLE #pm_types" []

    it "decodes non-Unicode strings in the code page of the collation" $ db $ do
      let collations =
            [ ("SQL_Latin1_General_CP1_CI_AS", "café")
            , ("SQL_Latin1_General_CP850_CI_AS", "café")
            , ("Latin1_General_CI_AS", "café €")
            , ("Japanese_CI_AS", "日本語のテキスト")
            , ("Japanese_XJIS_140_CI_AS", "日本語")
            , ("Chinese_PRC_CI_AS", "中文")
            , ("Chinese_Taiwan_Stroke_CI_AS", "中文")
            , ("Korean_Wansung_CI_AS", "한국어")
            , ("Cyrillic_General_CI_AS", "Привет")
            , ("Greek_CI_AS", "Γειά")
            , ("Polish_CI_AS", "Zażółć")
            , ("Turkish_CI_AS", "Işık")
            , ("Hebrew_CI_AS", "שלום")
            , ("Arabic_CI_AS", "مرحبا")
            , ("Thai_CI_AS", "ภาษาไทย")
            , ("Vietnamese_CI_AS", "Đông")
            , ("Latin1_General_100_CI_AS_SC_UTF8", "日本語 café")
            ]
      forM_ collations $ \(coll, s) -> do
        known <- hasCollation coll
        if not known then return () else do
          v <- value ("SELECT CAST(? COLLATE " <> coll <> " AS varchar(100))") [PersistText s]
          (coll, v) `shouldBeIO` (coll, PersistText s)
          -- text: not of the collations of supplementary characters or UTF-8
          unless (any (`T.isInfixOf` coll) ["_140_", "_SC", "_UTF8"]) $ do
           v' <- value ("SELECT CAST(CAST(? COLLATE " <> coll <> " AS varchar(max)) AS text)") [PersistText (T.replicate 2000 s)]
           (coll, v') `shouldBeIO` (coll, PersistText (T.replicate 2000 s))

    it "decodes varchar as the server converts it to nvarchar, in every collation" $ db $ do
      let sample = "aZ09 éèüßñçåøæœŠšŽžŸ€‚„…†‡‰‹›“”•–—™ ĄąĆćĘęŁłŃńŚśŹźŻż ŐőŰű ĞğİıŞş ЖжЩщЁёЇїЎў ΑαΩωΆά שלוםאת عربيةپچ ไทยกข đĐơƯ ĀāĒēĪī ÅåÄäÖö ¡¿°±²³µ¶·¹º»¼½¾ 日本語カタカナひらがな 中文简体繁體 한국어 ｱｲｳ ①②"
          lit = "N'" <> sample <> "'"
          chunksOf n xs = if null xs then [] else take n xs : chunksOf n (drop n xs)
      rows <- query "SELECT name FROM fn_helpcollations() WHERE COLLATIONPROPERTY(name, 'CodePage') <> 0 ORDER BY name" []
      let colls = [ n | [PersistText n] <- rows ]
      wrong <- fmap concat $ forM (chunksOf 400 colls) $ \ch -> do
        r <- query ("SELECT " <> T.intercalate ", " (concat
               [ [ "CAST(" <> lit <> " COLLATE " <> n <> " AS varchar(400))"
                 , "CAST(CAST(" <> lit <> " COLLATE " <> n <> " AS varchar(400)) AS nvarchar(400))" ]
               | n <- ch ])) []
        let pairs (a : b : xs) = (a, b) : pairs xs
            pairs _ = []
        return [ (n, ours, server) | [row] <- [r], (n, (ours, server)) <- zip ch (pairs row), ours /= server ]
      length colls `shouldSatisfyIO` (> 0)
      wrong `shouldBeIO` []

  describe "value boundaries" $ do
    let n38 = 10 ^ (38 :: Int) - 1 :: Integer
        first = fromGregorian 1 1 1
        lastDay = fromGregorian 9999 12 31
        endOfDay = TimeOfDay 23 59 59.9999999

    it "round-trips the limits of the integer types" $ db $ do
      mapM_ (\v -> roundTrip v >>= shouldBeIO v)
        [ PersistInt64 minBound, PersistInt64 maxBound, PersistInt64 0 ]
      mapM_ (\(e, v) -> select e >>= shouldBeIO (e, v) . (,) e)
        [ ("CAST(0 AS tinyint)", PersistInt64 0), ("CAST(255 AS tinyint)", PersistInt64 255)
        , ("CAST(-32768 AS smallint)", PersistInt64 (-32768)), ("CAST(32767 AS smallint)", PersistInt64 32767)
        , ("CAST(-2147483648 AS int)", PersistInt64 (-2147483648)), ("CAST(2147483647 AS int)", PersistInt64 2147483647)
        , ("CAST(-9223372036854775808 AS bigint)", PersistInt64 (minBound :: Int64))
        , ("CAST(9223372036854775807 AS bigint)", PersistInt64 (maxBound :: Int64))
        ]

    it "round-trips the limits of decimal" $ db $ do
      mapM_ (\v -> roundTrip v >>= shouldBeIO v)
        [ PersistRational (fromInteger n38), PersistRational (fromInteger (negate n38))
        , PersistRational (negate n38 % 10 ^ (38 :: Int))
        , PersistRational 0, PersistRational (-0.5), PersistRational (1 % 10 ^ (38 :: Int)) ]
      mapM_ (\(e, v) -> select e >>= shouldBeIO (e, v) . (,) e)
        [ ("CAST('99999999999999999999999999999999999999' AS decimal(38, 0))", PersistRational (fromInteger n38))
        , ("CAST('-9999999999999999999.9999999999999999999' AS decimal(38, 19))", PersistRational (negate n38 % 10 ^ (19 :: Int)))
        , ("CAST(-1.5 AS numeric(2, 1))", PersistRational (-1.5))
        , ("CAST(0 AS decimal(1, 0))", PersistRational 0)
        ]

    it "reads the limits of money and smallmoney" $ db $
      mapM_ (\(e, v) -> select e >>= shouldBeIO (e, v) . (,) e)
        [ ("CAST('922337203685477.5807' AS money)", PersistRational 922337203685477.5807)
        , ("CAST('-922337203685477.5808' AS money)", PersistRational (-922337203685477.5808))
        , ("CAST('214748.3647' AS smallmoney)", PersistRational 214748.3647)
        , ("CAST('-214748.3648' AS smallmoney)", PersistRational (-214748.3648))
        , ("CAST('0.0001' AS money)", PersistRational 0.0001)
        ]

    it "round-trips the limits of float, empty strings and empty bytes" $ db $ do
      mapM_ (\v -> roundTrip v >>= shouldBeIO v)
        [ PersistDouble 1.7976931348623157e308, PersistDouble (-1.7976931348623157e308)
        , PersistDouble 2.2250738585072014e-308, PersistDouble 5.0e-324, PersistDouble 0 ]
      select "CAST(3.4028235e38 AS real)" >>= shouldBeIO (PersistDouble 3.4028234663852886e38)
      select "CAST('' AS varchar(10))" >>= shouldBeIO (PersistText "")
      select "CAST('' AS char(2))" >>= shouldBeIO (PersistText "  ")

    it "rounds the fractions of datetime2, time and datetimeoffset to their precision" $ db $ do
      let fractions = [56, 56.1, 56.12, 56.123, 56.1235, 56.12346, 56.123457, 56.1234567]
          d = fromGregorian 2024 1 2
      forM_ (zip [0 :: Int ..] fractions) $ \(p, sec) -> do
        let ps = T.pack (show p)
        dt <- select ("CAST('2024-01-02 12:34:56.1234567' AS datetime2(" <> ps <> "))")
        t <- select ("CAST('12:34:56.1234567' AS time(" <> ps <> "))")
        dto <- select ("CAST('2024-01-02 12:34:56.1234567 +09:00' AS datetimeoffset(" <> ps <> "))")
        (p, dt, t, dto) `shouldBeIO`
          (p, utcAt d (TimeOfDay 12 34 sec), PersistTimeOfDay (TimeOfDay 12 34 sec), utcAt d (TimeOfDay 3 34 sec))
      -- datetime: in 1/300 s (.997 is 299/300), truncated to picoseconds
      select "CAST('2024-01-02 12:34:56.997' AS datetime)" >>= shouldBeIO (utcAt d (TimeOfDay 12 34 (fromRational (56 + 299 % 300))))
      select "CAST('2024-01-02 12:34:56.999' AS datetime)" >>= shouldBeIO (utcAt d (TimeOfDay 12 34 57))
      select "CAST('2024-01-02 12:34:29.998' AS smalldatetime)" >>= shouldBeIO (utcAt d (TimeOfDay 12 34 0))

    it "round-trips the first and the last day" $ db $ do
      mapM_ (\v -> roundTrip v >>= shouldBeIO v)
        [ PersistDay first, PersistDay lastDay
        , utcAt first midnight, utcAt lastDay endOfDay
        , PersistTimeOfDay midnight, PersistTimeOfDay endOfDay ]
      select "CAST('0001-01-01' AS date)" >>= shouldBeIO (PersistDay first)
      select "CAST('9999-12-31 23:59:59.9999999' AS datetime2)" >>= shouldBeIO (utcAt lastDay endOfDay)
      select "CAST('1753-01-01' AS datetime)" >>= shouldBeIO (utcAt (fromGregorian 1753 1 1) midnight)
      select "CAST('9999-12-31 23:59:59.997' AS datetime)" >>= shouldBeIO (utcAt lastDay (TimeOfDay 23 59 (fromRational (59 + 299 % 300))))
      select "CAST('1900-01-01' AS smalldatetime)" >>= shouldBeIO (utcAt (fromGregorian 1900 1 1) midnight)
      select "CAST('2079-06-06 23:59' AS smalldatetime)" >>= shouldBeIO (utcAt (fromGregorian 2079 6 6) (TimeOfDay 23 59 0))

    it "reads datetimeoffset in UTC" $ db $ do
      forM_ [("+05:45", 345), ("-12:00", -720), ("+14:00", 840), ("+00:00", 0 :: Int)] $ \(o, mins) -> do
        v <- select ("CAST('2024-01-02 03:04:05.1234567 " <> o <> "' AS datetimeoffset)")
        let local = LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5.1234567)
        (o, v) `shouldBeIO` (o, PersistUTCTime (localTimeToUTC (minutesToTimeZone mins) local))
      select "CAST('0001-01-01 00:00:00 -14:00' AS datetimeoffset)" >>= shouldBeIO (PersistUTCTime (UTCTime first 50400))
      select "CAST('9999-12-31 23:59:59 +14:00' AS datetimeoffset)" >>= shouldBeIO (utcAt lastDay (TimeOfDay 9 59 59))

    it "refuses a value out of the range of a column" $ db $ do
      rawExecute "DROP TABLE IF EXISTS #pm_range" []
      rawExecute "CREATE TABLE #pm_range (a tinyint NULL, b nvarchar(3) NULL, c decimal(3,1) NULL, d smalldatetime NULL)" []
      forM_ [ ("a", PersistInt64 256), ("a", PersistInt64 (-1)), ("b", PersistText "abcd")
            , ("c", PersistRational 100), ("d", utcAt (fromGregorian 2080 1 1) midnight) ] $ \(col, v) -> do
        r <- tryDB (rawExecute ("INSERT INTO #pm_range (" <> col <> ") VALUES (?)") [v])
        (col, either (const "error") (const "inserted") r) `shouldBeIO` (col, "error" :: Text)
      n <- value "SELECT COUNT(*) FROM #pm_range" []
      n `shouldBeIO` PersistInt64 0
      rawExecute "DROP TABLE #pm_range" []

-- | An error of SQL Server in a statement, in the transaction (which goes on).
tryDB :: DB a -> DB (Either SomeException a)
tryDB act = do
  backend <- ask
  liftIO $ try (runResourceT (runReaderT act backend))

shouldSatisfyIO :: Show a => a -> (a -> Bool) -> DB ()
shouldSatisfyIO a p = liftIO (a `shouldSatisfy` p)
