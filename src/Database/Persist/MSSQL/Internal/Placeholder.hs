-- | The placeholders of persistent (@?@): each one becomes a named parameter
-- of @sp_executesql@ (@\@P1@, @\@P2@, ...) or, for the values that cannot
-- be parameters (NULL, unescaped literals), the SQL of the value.
module Database.Persist.MSSQL.Internal.Placeholder
  ( Chunk (..)
  , parseSql
  , renderSql
  , paramName
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | A statement: SQL and placeholders.
data Chunk = Sql !Text | Hole
  deriving (Eq, Show)

-- | Find each @?@ outside string literals, quoted identifiers and comments.
--
-- Skipped: @\'...\'@ (also @N\'...\'@; @\'\'@ inside), @"..."@ (@""@ inside),
-- @[...]@ (@]]@ inside), @-- ...@ to the end of the line, and @/* ... */@
-- (nested, as in T-SQL).
parseSql :: Text -> [Chunk]
parseSql = merge . go . T.unpack
  where
    go :: String -> [Either String ()]
    go s = case s of
      [] -> []
      '?' : rest -> Right () : go rest
      '\'' : rest -> quoted '\'' '\'' rest
      '"' : rest -> quoted '"' '"' rest
      '[' : rest -> quoted '[' ']' rest
      '-' : '-' : rest -> let (c, rest') = break (== '\n') rest
                          in Left ("--" ++ c) : go rest'
      '/' : '*' : rest -> let (c, rest') = blockComment (1 :: Int) rest
                          in Left ("/*" ++ c) : go rest'
      c : rest -> Left [c] : go rest
      where
        -- up to and including the closing quote; a doubled one is part of it
        quoted open close rest =
          let (q, rest') = untilClose close rest
          in Left (open : q) : go rest'

    untilClose :: Char -> String -> (String, String)
    untilClose close s = case s of
      [] -> ([], [])
      c : d : rest | c == close && d == close -> let (q, r) = untilClose close rest in (c : d : q, r)
      c : rest | c == close -> ([c], rest)
               | otherwise -> let (q, r) = untilClose close rest in (c : q, r)

    blockComment :: Int -> String -> (String, String)
    blockComment depth s = case s of
      [] -> ([], [])
      '*' : '/' : rest
        | depth == 1 -> ("*/", rest)
        | otherwise -> let (c, r) = blockComment (depth - 1) rest in ("*/" ++ c, r)
      '/' : '*' : rest -> let (c, r) = blockComment (depth + 1) rest in ("/*" ++ c, r)
      c : rest -> let (c', r) = blockComment depth rest in (c : c', r)

    merge :: [Either String ()] -> [Chunk]
    merge xs = case span isSql xs of
      ([], []) -> []
      ([], _ : rest) -> Hole : merge rest
      (ss, rest) -> Sql (T.pack (concat [ s | Left s <- ss ])) : merge rest
    isSql = either (const True) (const False)

-- | The SQL of a statement: the placeholders filled in order, with a
-- parameter (@Nothing@: the next of @\@P1@, @\@P2@, ...) or with SQL.
-- 'Nothing' when the number of values is not the number of placeholders.
renderSql :: [Chunk] -> [Maybe Text] -> Maybe Text
renderSql chunks vals = T.concat <$> go chunks vals (1 :: Int)
  where
    go cs vs n = case (cs, vs) of
      ([], []) -> Just []
      ([], _) -> Nothing
      (Sql s : cs', _) -> (s :) <$> go cs' vs n
      (Hole : _, []) -> Nothing
      (Hole : cs', Nothing : vs') -> (T.pack (paramName n) :) <$> go cs' vs' (n + 1)
      (Hole : cs', Just s : vs') -> (s :) <$> go cs' vs' n

-- | The name of the n-th parameter (from 1): @\@P1@.
paramName :: Int -> String
paramName i = "@P" ++ show i
