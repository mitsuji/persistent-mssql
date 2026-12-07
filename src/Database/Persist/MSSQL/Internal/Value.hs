{-# LANGUAGE ScopedTypeVariables #-}
-- | Conversion between 'PersistValue' and the values of TDS: parameters and
-- columns.
module Database.Persist.MSSQL.Internal.Value
  ( Arg (..)
  , toArg
  , literal
  , fromColumn
  , decimalBytes
  , bytesDecimal
  ) where

import Data.Bits ((.&.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB

import Data.Ratio (denominator, numerator, (%))
import Numeric (showEFloat, showHex)
import Text.Printf (printf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (Day, TimeOfDay, LocalTime (..), ZonedTime, localTimeToUTC, utcToLocalTime, utc, zonedTimeToUTC, showGregorian, timeOfDayToTime)
import qualified Data.UUID.Types as UUID
import Data.Word (Word8)

import Database.MSSQLServer.Query.Param (ParamValue (..), ToParam (..))
import Database.Persist (PersistValue (..), LiteralType (..), listToJSON, mapToJSON)
import Database.Tds.Message

import Database.Persist.MSSQL.Internal.CodePage (collationCodePage, decodeCodePage)


-- | A value in a statement: a parameter, or SQL.
data Arg = Param !ParamValue | Inline !Text

-- | How a value is sent.
--
-- 'PersistNull' is the SQL @NULL@, not a parameter: the server converts a
-- NULL parameter only to some types (a NULL @nvarchar@ is not a
-- @varbinary@, a NULL @varbinary@ is not a @date@, ...). So is an unescaped
-- literal ('Unescaped'), as it is meant to be.
toArg :: PersistValue -> Arg
toArg v = case v of
  PersistText t -> Param (toParamValue t)
  PersistByteString b -> Param (toParamValue b)
  PersistInt64 i -> Param (toParamValue i)
  PersistDouble d -> Param (toParamValue d)
  PersistRational r -> Param (rationalParam r)
  PersistBool b -> Param (toParamValue b)
  PersistDay d -> Param (toParamValue (d :: Day))
  PersistTimeOfDay t -> Param (toParamValue (t :: TimeOfDay))
  -- datetime2, in UTC
  PersistUTCTime t -> Param (toParamValue (utcToLocalTime utc t))
  PersistNull -> Inline (T.pack "NULL")
  PersistList l -> Param (toParamValue (listToJSON l))
  PersistMap m -> Param (toParamValue (mapToJSON m))
  PersistArray l -> Param (toParamValue (listToJSON l))
  PersistObjectId b -> Param (toParamValue b)
  PersistLiteral_ Unescaped b -> Inline (TE.decodeUtf8With lenientDecode b)
  PersistLiteral_ Escaped b -> Param (toParamValue (TE.decodeUtf8With lenientDecode b))
  PersistLiteral_ DbSpecific b -> Param (toParamValue (TE.decodeUtf8With lenientDecode b))

-- | @decimal(38, s)@ when the number has a finite decimal expansion that
-- fits, @float@ otherwise.
rationalParam :: Rational -> ParamValue
rationalParam r = case rationalDecimal r of
  Just (n, s) ->
    let ti = TIDecimalN 38 (fromIntegral s)
    in ParamValue ti (Just (LB.fromStrict (decimalBytes 16 n)))
  Nothing -> toParamValue (fromRational r :: Double)

-- | The digits and the scale of a number of @decimal(38, s)@.
rationalDecimal :: Rational -> Maybe (Integer, Int)
rationalDecimal r = case decimalScale (denominator r) of
  Just s | s <= 38, abs n < 10 ^ (38 :: Int) -> Just (n, s)
    where n = numerator r * 10 ^ s `div` denominator r
  _ -> Nothing
  where
    -- the scale of d = 2^a 5^b: max a b
    decimalScale :: Integer -> Maybe Int
    decimalScale d = let (a, d') = factor 2 d 0
                         (b, d'') = factor 5 d' 0
                     in if d'' == 1 then Just (max a b) else Nothing
    factor p d k | d `mod` p == 0 = factor p (d `div` p) (k + 1)
                 | otherwise = (k :: Int, d)

-- | A value as SQL, of the type of its parameter ('toArg'): for a statement
-- of more parameters than SQL Server takes (2100). 'Nothing' for a value
-- that has no literal (a @float@ that is not finite).
literal :: PersistValue -> Maybe Text
literal v = case v of
  PersistText t -> Just (text t)
  PersistByteString b -> Just (bytes b)
  PersistInt64 i -> Just (cast (show i) "BIGINT")
  PersistDouble d -> double d
  PersistRational r -> case rationalDecimal r of
    Just (n, s) -> Just (cast (decimalText n s) ("DECIMAL(38," ++ show s ++ ")"))
    Nothing -> double (fromRational r :: Double)
  PersistBool b -> Just (cast (if b then "1" else "0") "BIT")
  PersistDay d -> Just (cast ("'" ++ showGregorian d ++ "'") "DATE")
  PersistTimeOfDay t -> Just (cast ("'" ++ time t ++ "'") "TIME(7)")
  PersistUTCTime t -> let LocalTime d tod = utcToLocalTime utc t
                      in Just (cast ("'" ++ showGregorian d ++ " " ++ time tod ++ "'") "DATETIME2(7)")
  PersistNull -> Just (T.pack "NULL")
  PersistList l -> Just (text (listToJSON l))
  PersistMap m -> Just (text (mapToJSON m))
  PersistArray l -> Just (text (listToJSON l))
  PersistObjectId b -> Just (bytes b)
  PersistLiteral_ Unescaped b -> Just (TE.decodeUtf8With lenientDecode b)
  PersistLiteral_ _ b -> Just (text (TE.decodeUtf8With lenientDecode b))
  where
    cast x ty = T.pack ("CAST(" ++ x ++ " AS " ++ ty ++ ")")
    text t = T.concat [T.pack "N'", T.replace (T.pack "'") (T.pack "''") t, T.pack "'"]
    bytes b = T.pack ("0x" ++ concatMap (\w -> (if w < 16 then ('0' :) else id) (showHex w "")) (B.unpack b))
    double d
      | isNaN d || isInfinite d = Nothing
      | otherwise = Just (cast (showEFloat Nothing d "") "FLOAT")
    decimalText n s =
      let digits = show (abs n)
          padded = replicate (s + 1 - length digits) '0' ++ digits
          (i, f) = splitAt (length padded - s) padded
      in (if n < 0 then "-" else "") ++ i ++ (if s > 0 then "." ++ f else "")
    -- hh:mm:ss.fffffff, truncated to 100 ns as the parameters
    time t =
      let ticks = truncate (toRational (timeOfDayToTime t) * 10000000) :: Integer
          (secs, frac) = ticks `divMod` 10000000
          (mins, sec) = secs `divMod` 60
          (h, m) = mins `divMod` 60
      in printf "%02d:%02d:%02d.%07d" h m sec frac

-- | The value of a decimal: sign (1: positive) and the absolute value in
-- little endian, of the given length.
decimalBytes :: Int -> Integer -> B.ByteString
decimalBytes len n = B.pack (sign : [ fromIntegral ((abs n `shiftR` (8 * k)) .&. 0xff) | k <- [0 .. len - 1] ])
  where
    sign = if n < 0 then 0 else 1

-- | The inverse of 'decimalBytes' with a scale.
bytesDecimal :: Word8 -> B.ByteString -> Rational
bytesDecimal scale bs = case B.uncons bs of
  Nothing -> error "bytesDecimal: empty value"
  Just (sign, mag) ->
    let n = B.foldr (\b acc -> acc `shiftL` 8 + toInteger b) 0 mag
    in (if sign == 0 then negate n else n) % (10 ^ scale)


-- | The value of a column.
--
-- Integers are 'PersistInt64', @decimal@ / @numeric@ / @money@
-- 'PersistRational', @datetime@ / @datetime2@ / @smalldatetime@ (in UTC)
-- and @datetimeoffset@ 'PersistUTCTime', @uniqueidentifier@ 'PersistText';
-- @varchar@ / @char@ / @text@ are decoded from the code page of their
-- collation ('PersistByteString' when it is not available).
fromColumn :: TypeInfo -> RawBytes -> PersistValue
fromColumn _ Nothing = PersistNull
fromColumn ti rb@(Just bs) = case ti of
  TINull -> PersistNull
  TIBit -> PersistBool $! dat
  TIBitN -> PersistBool $! dat
  TIInt1 -> int
  TIInt2 -> int
  TIInt4 -> int
  TIInt8 -> int
  TIIntN1 -> int
  TIIntN2 -> int
  TIIntN4 -> int
  TIIntN8 -> int
  TIMoney4 -> money
  TIMoney8 -> money
  TIMoneyN4 -> money
  TIMoneyN8 -> money
  TIDateTime4 -> localTime
  TIDateTime8 -> localTime
  TIDateTimeN4 -> localTime
  TIDateTimeN8 -> localTime
  TIFlt4 -> float
  TIFltN4 -> float
  TIFlt8 -> PersistDouble $! dat
  TIFltN8 -> PersistDouble $! dat
  TIGUID -> PersistText $! T.pack (UUID.toString (dat :: UUID.UUID))
  TIDecimalN _ s -> PersistRational $! bytesDecimal s strict
  TINumericN _ s -> PersistRational $! bytesDecimal s strict
  -- non-Unicode strings, in the code page of the collation
  TIChar _ -> bytes
  TIVarChar _ -> bytes
  TIBigChar _ c -> chars c
  TIBigVarChar _ c -> chars c
  TIText _ c -> chars c
  TINChar _ _ -> text
  TINVarChar _ _ -> text
  TINText _ _ -> text
  TIXml _ -> text
  TIBinary _ -> bytes
  TIVarBinary _ -> bytes
  TIBigBinary _ -> bytes
  TIBigVarBinary _ -> bytes
  TIImage _ -> bytes
  TIUdt{} -> bytes
  TIVariant _ -> uncurry fromColumn (unwrapVariant ti rb)
  TIDate -> PersistDay $! dat
  TITime _ -> PersistTimeOfDay $! dat
  TIDateTime2 _ -> localTime
  TIDateTimeOffset _ -> PersistUTCTime $! zonedTimeToUTC (dat :: ZonedTime)
  where
    dat :: Data a => a
    dat = fromRawBytes ti rb
    strict = LB.toStrict bs
    int = PersistInt64 $! fromIntegral (dat :: Int)
    money = PersistRational $! toRational (dat :: Money)
    localTime = PersistUTCTime $! localTimeToUTC utc (dat :: LocalTime)
    float = PersistDouble $! realToFrac (dat :: Float)
    bytes = PersistByteString $! strict
    chars c = case decodeCodePage (collationCodePage c) strict of
      Just t -> PersistText $! t
      Nothing -> bytes
    text = PersistText $! (dat :: Text)

