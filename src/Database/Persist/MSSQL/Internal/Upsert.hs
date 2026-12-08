{-# LANGUAGE OverloadedStrings #-}
-- | @upsert@, @putMany@ and @repsertMany@ by @MERGE@, and the inserts of
-- explicit values in an @IDENTITY@ column.
module Database.Persist.MSSQL.Internal.Upsert
  ( upsertSql
  , putManySql
  , repsertManySql
  , identityInsert
  , rewriteInsert
  ) where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NEL
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

import Database.Persist.Sql hiding (migrate)

import Database.Persist.MSSQL.Internal.Migration (showSqlType)

-- | @upsertBy@: the values of the record (all its fields), the values of
-- the updates (in the given SQL), the values of the unique key; a row of
-- the entity (@??@).
--
-- The rows of @OUTPUT@ go through a table variable: they are filtered with
-- the values of the unique key, which come last. A NULL in the key matches
-- no row: the record is inserted.
upsertSql :: EntityDef -> NonEmpty (FieldNameHS, FieldNameDB) -> Text -> Text
upsertSql ent uniqs updates = T.concat
  [ "SET NOCOUNT ON; "
  , "DECLARE @pm_out TABLE (", commas [ escapeF (fieldDB f) <> " " <> wideType f | f <- columns ], "); "
  , "MERGE INTO ", table, " WITH (HOLDLOCK)"
  , " USING (VALUES (", commas (map castParam fields), ")) AS ", src
  , " (", commas (map (escapeF . fieldDB) fields), ")"
  , " ON ", ands [ table <> "." <> escapeF u <> " = " <> src <> "." <> escapeF u | u <- uniqNames ]
  , " WHEN MATCHED THEN UPDATE SET ", updates
  , " WHEN NOT MATCHED THEN ", insertFromSource
  , " OUTPUT ", commas [ "INSERTED." <> escapeF (fieldDB f) | f <- columns ], " INTO @pm_out; "
  , "SELECT ?? FROM @pm_out AS ", table
  -- the values of the key (NULL, of a nullable key, too)
  , " WHERE EXISTS (SELECT ", commas [ table <> "." <> escapeF u | u <- uniqNames ]
  , " INTERSECT SELECT ", commas [ "?" | _ <- uniqNames ], ")"
  ]
  where
    table = escapeE (getEntityDBName ent)
    fields = getEntityFields ent
    columns = NEL.toList (keyAndEntityFields ent)
    uniqNames = map snd (NEL.toList uniqs)
    insertFromSource = T.concat
      [ "INSERT (", commas (map (escapeF . fieldDB) inserted), ") VALUES ("
      , commas [ src <> "." <> escapeF (fieldDB f) | f <- inserted ], ")" ]
    inserted = filter (isNothing . fieldGenerated) fields

-- | @putMany@: the rows (all the fields of each record) are inserted, or
-- replace the rows with the same values of a unique key.
putManySql :: EntityDef -> Int -> Text
putManySql ent n = mergeRows ent n fields uniqs
  where
    fields = getEntityFields ent
    uniqs = [ map snd (NEL.toList (uniqueFields u)) | u <- getEntityUniques ent ]

-- | @repsertMany@: the rows (the key and the fields of each record, but
-- the generated ones) are inserted, or replace the rows with the same key.
repsertManySql :: EntityDef -> Int -> Text
repsertManySql ent n = case getEntityId ent of
  EntityIdField idField ->
    identityInsert (escapeE (getEntityDBName ent)) (unFieldNameDB (fieldDB idField)) sql
  EntityIdNaturalKey _ -> sql
  where
    fields = filter (isNothing . fieldGenerated) (NEL.toList (keyAndEntityFields ent))
    sql = mergeRows ent n fields [map fieldDB (NEL.toList (getEntityKeyFields ent))]

-- | @MERGE@ of rows of the given fields, matched by any of the keys; the
-- matched rows are updated (all the fields but the primary key, as
-- @ON DUPLICATE KEY UPDATE@ of MySQL: the columns of a unique key too).
mergeRows :: EntityDef -> Int -> [FieldDef] -> [[FieldNameDB]] -> Text
mergeRows ent n fields keys = T.concat
  [ "MERGE INTO ", table, " WITH (HOLDLOCK)"
  , " USING (VALUES ", commas (replicate n row), ") AS ", src
  , " (", commas (map (escapeF . fieldDB) fields), ")"
  , " ON ", T.intercalate " OR " [ "(" <> ands (map match k) <> ")" | k <- keys ]
  , if null updated then "" else
      " WHEN MATCHED THEN UPDATE SET " <> commas [ escapeF c <> " = " <> src <> "." <> escapeF c | c <- updated ]
  , " WHEN NOT MATCHED THEN INSERT (", commas (map escapeF inserted)
  , ") VALUES (", commas [ src <> "." <> escapeF c | c <- inserted ], ");"
  ]
  where
    table = escapeE (getEntityDBName ent)
    row = "(" <> commas (map castParam fields) <> ")"
    match c = table <> "." <> escapeF c <> " = " <> src <> "." <> escapeF c
    inserted = [ fieldDB f | f <- fields, isNothing (fieldGenerated f) ]
    keyCols = map fieldDB (NEL.toList (getEntityKeyFields ent))
    updated = filter (`notElem` keyCols) inserted

-- | Run an insert with @IDENTITY_INSERT@ on when the column is the
-- @IDENTITY@ column of the table (and off afterwards, also on an error).
identityInsert :: Text -> Text -> Text -> Text
identityInsert table column sql = T.concat
  [ "DECLARE @pm_identity BIT = CASE WHEN COLUMNPROPERTY(OBJECT_ID(N'", literal table, "'), N'"
  , literal column, "', 'IsIdentity') = 1 THEN 1 ELSE 0 END; "
  , "IF @pm_identity = 1 SET IDENTITY_INSERT ", table, " ON; "
  , "BEGIN TRY ", sql, "; END TRY "
  , "BEGIN CATCH IF @pm_identity = 1 SET IDENTITY_INSERT ", table, " OFF; THROW; END CATCH; "
  , "IF @pm_identity = 1 SET IDENTITY_INSERT ", table, " OFF;"
  ]
  where
    literal = T.replace "'" "''"

-- | The inserts of persistent with an explicit list of columns
-- (@INSERT INTO [t]([id],...) VALUES ...@, of @insertKey@,
-- @insertEntityMany@, @insertMany_@, @repsert@): with 'identityInsert' for
-- the first column, which is the key in those with the key.
rewriteInsert :: Text -> Maybe Text
rewriteInsert sql = do
  rest <- T.stripPrefix "INSERT INTO " sql
  (table, rest') <- bracketed rest
  rest'' <- T.stripPrefix "(" rest'
  (column, _) <- bracketed rest''
  return (identityInsert table (unescape column) sql)
  where
    -- a name in brackets (with ]] in it), and what follows
    bracketed t = do
      body <- T.stripPrefix "[" t
      let go acc s = case T.uncons s of
            Just (']', s') -> case T.uncons s' of
              Just (']', s'') -> go (acc <> "]]") s''
              _ -> Just ("[" <> acc <> "]", s')
            Just (c, s') -> go (T.snoc acc c) s'
            Nothing -> Nothing
      go "" body
    unescape = T.replace "]]" "]" . T.dropEnd 1 . T.drop 1

-- | A parameter in a @VALUES@ of a source: with the type of the column, so
-- that a NULL (SQL, not a parameter) has it.
castParam :: FieldDef -> Text
castParam f = "CAST(? AS " <> wideType f <> ")"

-- | The type of a field, at its widest for strings.
wideType :: FieldDef -> Text
wideType f = showSqlType (fieldSqlType f) Nothing

src :: Text
src = "[pm_src]"

commas :: [Text] -> Text
commas = T.intercalate ", "

ands :: [Text] -> Text
ands = T.intercalate " AND "

escapeName :: Text -> Text
escapeName n = "[" <> T.replace "]" "]]" n <> "]"

escapeE :: EntityNameDB -> Text
escapeE = escapeName . unEntityNameDB

escapeF :: FieldNameDB -> Text
escapeF = escapeName . unFieldNameDB
