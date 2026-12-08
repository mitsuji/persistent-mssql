-- | The placeholders of persistent (@?@): each one becomes a named parameter
-- of @sp_executesql@ (@\@P1@, @\@P2@, ...) or, for the values that cannot
-- be parameters (NULL, unescaped literals), the SQL of the value.
module Database.Persist.MSSQL.Internal.Placeholder
  ( Chunk (..)
  , parseSql
  , renderSql
  , paramName
  , hasOrderBy
  ) where

import Data.Char (isAlphaNum, toUpper)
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
parseSql = merge . map piece . lexSql . T.unpack
  where
    piece p = case p of
      Code c -> Left [c]
      Other s -> Left s
      QMark -> Right ()

    merge :: [Either String ()] -> [Chunk]
    merge xs = case span isSql xs of
      ([], []) -> []
      ([], _ : rest) -> Hole : merge rest
      (ss, rest) -> Sql (T.pack (concat [ s | Left s <- ss ])) : merge rest
    isSql = either (const True) (const False)

-- | Whether a query has an @ORDER BY@ of its own: outside parentheses
-- (subqueries, @OVER (...)@), string literals, quoted identifiers and
-- comments.
hasOrderBy :: Text -> Bool
hasOrderBy = orderBy . words' . topLevel (0 :: Int) . lexSql . T.unpack
  where
    -- the characters of code at the top level; a space for anything else
    topLevel depth ps = case ps of
      [] -> []
      Code '(' : rest -> ' ' : topLevel (depth + 1) rest
      Code ')' : rest -> ' ' : topLevel (max 0 (depth - 1)) rest
      Code c : rest | depth == 0 -> toUpper c : topLevel depth rest
      _ : rest -> ' ' : topLevel depth rest
    words' s = case dropWhile (not . isWordChar) s of
      [] -> []
      s' -> let (w, rest) = span isWordChar s' in w : words' rest
    isWordChar c = isAlphaNum c || c `elem` ("_@#$" :: String)
    orderBy ws = case ws of
      "ORDER" : "BY" : _ -> True
      _ : rest -> orderBy rest
      [] -> False

-- | A piece of a statement.
data Piece
  = Code !Char      -- ^ a character of the code
  | Other String    -- ^ a literal, a quoted identifier or a comment
  | QMark           -- ^ a placeholder

lexSql :: String -> [Piece]
lexSql = go
  where
    go :: String -> [Piece]
    go s = case s of
      [] -> []
      '?' : rest -> QMark : go rest
      '\'' : rest -> quoted '\'' '\'' rest
      '"' : rest -> quoted '"' '"' rest
      '[' : rest -> quoted '[' ']' rest
      '-' : '-' : rest -> let (c, rest') = break (== '\n') rest
                          in Other ("--" ++ c) : go rest'
      '/' : '*' : rest -> let (c, rest') = blockComment (1 :: Int) rest
                          in Other ("/*" ++ c) : go rest'
      c : rest -> Code c : go rest
      where
        -- up to and including the closing quote; a doubled one is part of it
        quoted open close rest =
          let (q, rest') = untilClose close rest
          in Other (open : q) : go rest'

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
