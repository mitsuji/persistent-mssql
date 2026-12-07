{-# LANGUAGE OverloadedStrings #-}
-- | Migration: the statements that make the tables of the database (in the
-- default schema of the user) match the entities.
--
-- The tables, columns, defaults, unique constraints and foreign keys are
-- read from the catalog views (@sys.columns@, @sys.key_constraints@,
-- @sys.foreign_keys@, ...).
module Database.Persist.MSSQL.Internal.Migration
  ( migrate
    -- * For the tests
  , showSqlType
  , catalogType
  , normalizeDefault
  , uniqueMaxLen
  ) where

import Control.Monad (forM)
import Data.Acquire (with)
import Data.Char (isSpace)
import Data.Conduit (runConduit, (.|))
import qualified Data.Conduit.List as CL
import Data.Either (partitionEithers)
import Data.List (find, sort)
import qualified Data.List.NonEmpty as NEL
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

import Database.Persist.Sql hiding (migrate, Unique)

-- | The length of a @Text@ (@nvarchar@) or @ByteString@ (@varbinary@)
-- column without @maxlen@ in a primary key or a unique constraint: the
-- columns of an index are limited (900 bytes in a clustered index, 1700 in
-- a nonclustered one), so @nvarchar(max)@ cannot be one.
uniqueMaxLen :: Integer
uniqueMaxLen = 450

-- | A foreign key: name, columns, referenced table and columns, actions.
data ForeignKey = ForeignKey
  { fkName :: !ConstraintNameDB
  , fkColumns :: ![FieldNameDB]
  , fkRefTable :: !EntityNameDB
  , fkRefColumns :: ![FieldNameDB]
  , fkOnDelete :: !CascadeAction
  , fkOnUpdate :: !CascadeAction
  } deriving (Eq, Show)

-- | A column in the database.
data DbColumn = DbColumn
  { dcName :: !FieldNameDB
  , dcNull :: !Bool
  , dcType :: !Text                       -- ^ as 'showSqlType' shows it
  , dcDefault :: !(Maybe (Text, Text))    -- ^ constraint name and definition
  , dcComputed :: !(Maybe Text)
  } deriving (Show)

-- | The migration of an entity ('connMigrateSql'): the statements and
-- whether each one may lose data.
migrate :: [EntityDef] -> (Text -> IO Statement) -> EntityDef -> IO (Either [Text] [(Bool, Text)])
migrate allDefs getter ent = do
  let (cols0, udefs, fdefs) = mkColumns allDefs ent emptyBackendSpecificOverrides
      uniqueCols = [ (uniqueDBName u, map snd (NEL.toList (uniqueFields u))) | u <- udefs ]
      table = getEntityDBName ent
      idName = fieldDB <$> getEntityIdField ent
  case foreignKeys allDefs ent cols0 fdefs of
    Left err -> return (Left [err])
    Right fks -> do
      let -- an unlimited column in a key gets a length; a column of a
          -- foreign key, the length of the column it references
          cols = [ if isNothing (cMaxLen c) && limited (cSqlType c)
                     then c { cMaxLen = keyLength allDefs ent fks (cName c) } else c
                 | c <- cols0, not (safeToRemove ent (cName c)) ]
          limited t = t == SqlString || t == SqlBlob
          -- a unique key with a nullable column is a filtered unique index
          -- (a unique constraint takes NULL as a value: one row with NULL)
          uniques = [ Unique n fs (any nullable fs) | (n, fs) <- uniqueCols ]
          nullable f = any (\c -> cName c == f && cNull c) cols
      old <- readColumns getter table
      case old of
        [] -> return $ Right $
          (False, createTable ent cols [ u | u <- uniques, not (uFiltered u) ])
            : map ((,) False) ([ addUnique table cols u | u <- uniques, uFiltered u ] ++ map (addForeignKey table) fks)
        _ -> do
          oldUniques <- readUniques getter table
          oldFks <- readForeignKeys getter table
          return $ Right $ alterTable ent idName cols old uniques oldUniques fks oldFks

-- | The length of a @Text@ or @ByteString@ column without @maxlen@ that is
-- in a key: that of the column it references (a column of a foreign key
-- must have the length of the referenced one), or 'uniqueMaxLen' (in a
-- primary key or a unique constraint).
keyLength :: [EntityDef] -> EntityDef -> [ForeignKey] -> FieldNameDB -> Maybe Integer
keyLength allDefs ent fks col =
  case [ (fkRefTable fk, r) | fk <- fks, (c, r) <- zip (fkColumns fk) (fkRefColumns fk), c == col ] of
    (t, r) : _ -> case find ((== t) . getEntityDBName) allDefs of
      Just d | Just f <- find ((== r) . fieldDB) (getEntityKeyFields d) -> Just (fieldLength d f)
      _ -> Nothing
    [] | col `elem` keyColumns ent -> Just uniqueMaxLen
       | otherwise -> Nothing
  where
    fieldLength _ f = case [ n | FieldAttrMaxlen n <- fieldAttrs f ] of
      n : _ -> n
      [] -> uniqueMaxLen
    keyColumns e = concatMap (map snd . NEL.toList . uniqueFields) (getEntityUniquesNoPrimaryKey e)
      ++ case getEntityId e of
           EntityIdNaturalKey cdef -> map fieldDB (NEL.toList (compositeFields cdef))
           EntityIdField _ -> []

-- | The foreign keys of an entity: those of its columns and its @Foreign@
-- declarations.
foreignKeys :: [EntityDef] -> EntityDef -> [Column] -> [ForeignDef] -> Either Text [ForeignKey]
foreignKeys allDefs ent cols fdefs = do
  fromCols <- forM [ (c, r) | c <- cols, Just r <- [cReference c], Just (cName c) /= idName ] $ \(c, r) -> do
    refCols <- keyColumns (crTableName r)
    return ForeignKey
      { fkName = crConstraintName r
      , fkColumns = [cName c]
      , fkRefTable = crTableName r
      , fkRefColumns = refCols
      , fkOnDelete = action (fcOnDelete (crFieldCascade r))
      , fkOnUpdate = action (fcOnUpdate (crFieldCascade r))
      }
  let fromDefs =
        [ ForeignKey
            { fkName = foreignConstraintNameDBName f
            , fkColumns = map (snd . fst) (foreignFields f)
            , fkRefTable = foreignRefTableDBName f
            , fkRefColumns = map (snd . snd) (foreignFields f)
            , fkOnDelete = action (fcOnDelete (foreignFieldCascade f))
            , fkOnUpdate = action (fcOnUpdate (foreignFieldCascade f))
            }
        | f <- fdefs ]
      names = map fkName fromDefs
  return $ fromDefs ++ filter ((`notElem` names) . fkName) fromCols
  where
    idName = fieldDB <$> getEntityIdField ent
    keyColumns t = case find ((== t) . getEntityDBName) allDefs of
      Nothing -> Left $ "persistent-mssql: the table " <> unEntityNameDB t
                   <> " referenced by " <> unEntityNameDB (getEntityDBName ent) <> " is not defined"
      Just d -> Right (map fieldDB (NEL.toList (getEntityKeyFields d)))
    action = maybe Restrict noAction

-- | A unique key: a unique constraint, or a unique index filtered on its
-- nullable columns (@WHERE [c] IS NOT NULL@).
data Unique = Unique
  { uName :: !ConstraintNameDB
  , uColumns :: ![FieldNameDB]
  , uFiltered :: !Bool
  } deriving (Show)

-- | The same key (the order of the columns aside).
sameUnique :: Unique -> Unique -> Bool
sameUnique a b = uName a == uName b && sort (uColumns a) == sort (uColumns b) && uFiltered a == uFiltered b

-- | A field that the migration drops (@SafeToRemove@).
safeToRemove :: EntityDef -> FieldNameDB -> Bool
safeToRemove ent name =
  any (\f -> fieldDB f == name && FieldAttrSafeToRemove `elem` fieldAttrs f) (getEntityFieldsDatabase ent)

addUnique :: EntityNameDB -> [Column] -> Unique -> Text
addUnique table cols u
  | uFiltered u = T.concat
      [ "CREATE UNIQUE INDEX ", escapeC (uName u), " ON ", escapeE table
      , " (", T.intercalate ", " (map escapeF (uColumns u)), ") WHERE "
      , T.intercalate " AND " [ escapeF (cName c) <> " IS NOT NULL" | c <- cols, cName c `elem` uColumns u, cNull c ]
      ]
  | otherwise = "ALTER TABLE " <> escapeE table <> " ADD CONSTRAINT " <> escapeC (uName u)
      <> " UNIQUE (" <> T.intercalate ", " (map escapeF (uColumns u)) <> ")"

dropUnique :: EntityNameDB -> Unique -> Text
dropUnique table u
  | uFiltered u = "DROP INDEX " <> escapeC (uName u) <> " ON " <> escapeE table
  | otherwise = dropConstraint table (unConstraintNameDB (uName u))

-- | @CREATE TABLE@, with the primary key and the unique constraints.
createTable :: EntityDef -> [Column] -> [Unique] -> Text
createTable ent cols uniques = T.concat
  -- "CREATe": persistent runs these first (Database.Persist.Sql.Migration)
  [ "CREATe TABLE ", escapeE (getEntityDBName ent), " ("
  , T.intercalate ", " (idColumn ++ map columnSql nonId ++ primaryKey ++ map uniqueSql uniques)
  , ")"
  ]
  where
    idField = getEntityIdField ent
    nonId = [ c | c <- cols, Just (cName c) /= fmap fieldDB idField ]
    idColumn = case (getEntityId ent, find ((== fmap fieldDB idField) . Just . cName) cols) of
      (EntityIdField _, Just c) -> [idColumnSql c]
      _ -> []
    primaryKey = case getEntityId ent of
      EntityIdNaturalKey cdef ->
        ["PRIMARY KEY (" <> T.intercalate ", " (map (escapeF . fieldDB) (NEL.toList (compositeFields cdef))) <> ")"]
      EntityIdField _ -> []
    uniqueSql u = "CONSTRAINT " <> escapeC (uName u) <> " UNIQUE (" <> T.intercalate ", " (map escapeF (uColumns u)) <> ")"

-- | The id column: @IDENTITY@ when it is a @BIGINT@ without a default.
idColumnSql :: Column -> Text
idColumnSql c = T.concat
  [ escapeF (cName c), " ", showSqlType (cSqlType c) (cMaxLen c)
  , case (cSqlType c, cDefault c) of
      (SqlInt64, Nothing) -> " IDENTITY(1,1)"
      _ -> ""
  , " NOT NULL"
  , maybe "" (\d -> " DEFAULT " <> d) (cDefault c)
  , " PRIMARY KEY"
  ]

-- | A column in @CREATE TABLE@ or @ALTER TABLE ... ADD@.
columnSql :: Column -> Text
columnSql c = case cGenerated c of
  Just expr -> escapeF (cName c) <> " AS (" <> expr <> ")"
  Nothing -> T.concat
    [ escapeF (cName c), " ", showSqlType (cSqlType c) (cMaxLen c)
    , if cNull c then " NULL" else " NOT NULL"
    , maybe "" (" DEFAULT " <>) (columnDefault c)
    ]

-- | The default of a column (@NULL@ is no default).
columnDefault :: Column -> Maybe Text
columnDefault c = case cDefault c of
  Just d | T.toUpper (T.strip d) /= "NULL" -> Just d
  _ -> Nothing

addForeignKey :: EntityNameDB -> ForeignKey -> Text
addForeignKey table fk = T.concat
  [ "ALTER TABLE ", escapeE table, " ADD CONSTRAINT ", escapeC (fkName fk)
  , " FOREIGN KEY (", T.intercalate ", " (map escapeF (fkColumns fk)), ")"
  , " REFERENCES ", escapeE (fkRefTable fk)
  , " (", T.intercalate ", " (map escapeF (fkRefColumns fk)), ")"
  , " ON DELETE ", actionSql (fkOnDelete fk)
  , " ON UPDATE ", actionSql (fkOnUpdate fk)
  ]
  where
    actionSql a = case a of
      Cascade -> "CASCADE"
      SetNull -> "SET NULL"
      SetDefault -> "SET DEFAULT"
      _ -> "NO ACTION"

-- | SQL Server has no RESTRICT: RESTRICT (and NO ACTION, of persistent
-- 2.18) are NO ACTION, as 'Restrict'.
noAction :: CascadeAction -> CascadeAction
noAction a = case a of
  Cascade -> Cascade
  SetNull -> SetNull
  SetDefault -> SetDefault
  _ -> Restrict

dropConstraint :: EntityNameDB -> Text -> Text
dropConstraint table name = "ALTER TABLE " <> escapeE table <> " DROP CONSTRAINT " <> escapeName name

-- | The statements that change a table: first the constraints to drop,
-- then the columns, then the constraints to add.
alterTable
  :: EntityDef -> Maybe FieldNameDB
  -> [Column] -> [DbColumn]
  -> [Unique] -> [Unique]
  -> [ForeignKey] -> [ForeignKey]
  -> [(Bool, Text)]
alterTable ent idName cols old uniques oldUniques fks oldFks =
  map safe (fkDrops ++ uniqueDrops) ++ columnChanges ++ map safe (uniqueAdds ++ fkAdds)
  where
    safe s = (False, s)
    -- constraints: dropped when they are gone or changed
    fkDrops = [ dropConstraint table (unConstraintNameDB (fkName f)) | f <- oldFks, f `notElem` fks ]
    fkAdds = [ addForeignKey table f | f <- fks, f `notElem` oldFks ]
    table = getEntityDBName ent
    uniqueDrops = [ dropUnique table u | u <- oldUniques, not (any (sameUnique u) uniques) ]
    uniqueAdds = [ addUnique table cols u | u <- uniques, not (any (sameUnique u) oldUniques) ]

    columnChanges =
      concat [ changeColumn c (find ((== cName c) . dcName) old) | c <- cols, Just (cName c) /= idName ]
      ++ concat [ dropColumn d | d <- old, dcName d `notElem` map cName cols, Just (dcName d) /= idName ]

    alter c = "ALTER TABLE " <> escapeE table <> " ALTER COLUMN " <> escapeF (cName c)
      <> " " <> showSqlType (cSqlType c) (cMaxLen c) <> if cNull c then " NULL" else " NOT NULL"
    add c = "ALTER TABLE " <> escapeE table <> " ADD " <> columnSql c
    addDefault c d = "ALTER TABLE " <> escapeE table <> " ADD DEFAULT " <> d <> " FOR " <> escapeF (cName c)
    dropDefault d = maybe [] (\(n, _) -> [safe (dropConstraint table n)]) (dcDefault d)
    dropColumn d = dropDefault d ++
      [(not (safeToRemove ent (dcName d)), "ALTER TABLE " <> escapeE table <> " DROP COLUMN " <> escapeF (dcName d))]

    changeColumn c Nothing = [safe (add c)]
    changeColumn c (Just d)
      -- a computed column is made again
      | cGenerated c /= Nothing || dcComputed d /= Nothing =
          if fmap normalizeDefault (cGenerated c) == fmap normalizeDefault (dcComputed d)
            then []
            else dropColumn d ++ [safe (add c)]
      | otherwise =
          let newType = showSqlType (cSqlType c) (cMaxLen c)
              typeChanged = normalizeType newType /= normalizeType (dcType d)
              nullChanged = cNull c /= dcNull d
              newDef = columnDefault c
              defChanged = fmap normalizeDefault newDef /= fmap (normalizeDefault . snd) (dcDefault d)
              -- the default constraint is in the way of a change of the type
              redoDefault = defChanged || (typeChanged && dcDefault d /= Nothing)
              fill = case newDef of
                Just v | dcNull d && not (cNull c) ->
                  [safe ("UPDATE " <> escapeE table <> " SET " <> escapeF (cName c) <> " = " <> v
                          <> " WHERE " <> escapeF (cName c) <> " IS NULL")]
                _ -> []
          in (if redoDefault then dropDefault d else [])
             ++ fill
             ++ (if typeChanged || nullChanged then [safe (alter c)] else [])
             ++ (if redoDefault then maybe [] (\v -> [safe (addDefault c v)]) newDef else [])

-- | A type for comparison: no spaces, upper case.
normalizeType :: Text -> Text
normalizeType = T.toUpper . T.filter (not . isSpace)

-- | A default (or the expression of a computed column) for comparison.
-- SQL Server keeps them as it parsed them: @((0))@ for @0@,
-- @([a]*(2))@ for @a*2@, @(getdate())@ for @CURRENT_TIMESTAMP@; so the
-- parentheses, brackets and spaces are ignored, and the case.
normalizeDefault :: Text -> Text
normalizeDefault = synonym . T.toCaseFold . T.filter (`notElem` ("()[] \t\r\n" :: String))
  where
    synonym t = if t == "current_timestamp" then "getdate" else t

-- | The SQL type of a persistent type.
showSqlType :: SqlType -> Maybe Integer -> Text
showSqlType t maxLen = case t of
  SqlString -> "NVARCHAR(" <> len 4000 <> ")"
  SqlBlob -> "VARBINARY(" <> len 8000 <> ")"
  SqlInt32 -> "INT"
  SqlInt64 -> "BIGINT"
  SqlReal -> "FLOAT"
  SqlNumeric p s -> "DECIMAL(" <> tshow p <> "," <> tshow s <> ")"
  SqlBool -> "BIT"
  SqlDay -> "DATE"
  SqlTime -> "TIME(7)"
  SqlDayTime -> "DATETIME2(7)"
  SqlOther o -> case T.toUpper (T.strip o) of
    -- the default precision, as the catalog shows it
    u | u `elem` ["TIME", "DATETIME2", "DATETIMEOFFSET"] -> u <> "(7)"
      | otherwise -> o
  where
    len limit = case maxLen of
      Just n | n >= 1 && n <= limit -> tshow n
      _ -> "MAX"

-- | The type of a column from the catalog (type name, @max_length@ in
-- bytes, @precision@, @scale@), as 'showSqlType' shows it.
catalogType :: Text -> Integer -> Integer -> Integer -> Text
catalogType name maxLength prec scale = case T.toLower name of
  "nvarchar" -> "NVARCHAR(" <> chars 2 <> ")"
  "nchar" -> "NCHAR(" <> chars 2 <> ")"
  "varchar" -> "VARCHAR(" <> chars 1 <> ")"
  "char" -> "CHAR(" <> chars 1 <> ")"
  "varbinary" -> "VARBINARY(" <> chars 1 <> ")"
  "binary" -> "BINARY(" <> chars 1 <> ")"
  "decimal" -> "DECIMAL(" <> tshow prec <> "," <> tshow scale <> ")"
  "numeric" -> "NUMERIC(" <> tshow prec <> "," <> tshow scale <> ")"
  "float" | prec == 53 -> "FLOAT"
          | otherwise -> "REAL"
  "time" -> "TIME(" <> tshow scale <> ")"
  "datetime2" -> "DATETIME2(" <> tshow scale <> ")"
  "datetimeoffset" -> "DATETIMEOFFSET(" <> tshow scale <> ")"
  _ -> T.toUpper name
  where
    chars bytesPerChar
      | maxLength < 0 = "MAX"
      | otherwise = tshow (maxLength `div` bytesPerChar)

tshow :: Show a => a -> Text
tshow = T.pack . show


-- | The object id of a table in the default schema of the user.
objectId :: Text
objectId = "OBJECT_ID(QUOTENAME(SCHEMA_NAME()) + N'.' + QUOTENAME(?), N'U')"

query :: (Text -> IO Statement) -> Text -> [PersistValue] -> IO [[PersistValue]]
query getter sql vals = do
  stmt <- getter sql
  with (stmtQuery stmt vals) $ \src -> runConduit (src .| CL.consume)

readColumns :: (Text -> IO Statement) -> EntityNameDB -> IO [DbColumn]
readColumns getter table = do
  rows <- query getter (T.concat
    [ "SELECT c.name, c.is_nullable, t.name, c.max_length, c.precision, c.scale, dc.name, dc.definition, cc.definition"
    , " FROM sys.columns c"
    , " JOIN sys.types t ON t.user_type_id = c.user_type_id"
    , " LEFT JOIN sys.default_constraints dc ON dc.object_id = c.default_object_id"
    , " LEFT JOIN sys.computed_columns cc ON cc.object_id = c.object_id AND cc.column_id = c.column_id"
    , " WHERE c.object_id = ", objectId
    , " ORDER BY c.column_id"
    ]) [PersistText (unEntityNameDB table)]
  either (fail . T.unpack) return $ case partitionEithers (map column rows) of
    ([], cs) -> Right cs
    (e : _, _) -> Left e
  where
    column row = case row of
      [PersistText n, PersistBool nul, PersistText ty, PersistInt64 ml, PersistInt64 p, PersistInt64 s, dn, dd, cd] ->
        Right DbColumn
          { dcName = FieldNameDB n
          , dcNull = nul
          , dcType = catalogType ty (toInteger ml) (toInteger p) (toInteger s)
          , dcDefault = (,) <$> text dn <*> text dd
          , dcComputed = text cd
          }
      _ -> Left ("persistent-mssql: unexpected column in sys.columns: " <> tshow row)
    text v = case v of
      PersistText t -> Just t
      _ -> Nothing

-- | The unique constraints and the other unique indexes (but the primary
-- key).
readUniques :: (Text -> IO Statement) -> EntityNameDB -> IO [Unique]
readUniques getter table = do
  rows <- query getter (T.concat
    [ "SELECT i.name, c.name, i.is_unique_constraint"
    , " FROM sys.indexes i"
    , " JOIN sys.index_columns ic ON ic.object_id = i.object_id AND ic.index_id = i.index_id"
    , " JOIN sys.columns c ON c.object_id = ic.object_id AND c.column_id = ic.column_id"
    , " WHERE i.is_unique = 1 AND i.is_primary_key = 0 AND ic.is_included_column = 0"
    , " AND i.object_id = ", objectId
    , " ORDER BY i.name, ic.key_ordinal"
    ]) [PersistText (unEntityNameDB table)]
  return
    [ Unique (ConstraintNameDB k) (map fst cs) (not constraint)
    | (k, cs@((_, constraint) : _)) <- group [ (k, (FieldNameDB c, b)) | [PersistText k, PersistText c, PersistBool b] <- rows ] ]

readForeignKeys :: (Text -> IO Statement) -> EntityNameDB -> IO [ForeignKey]
readForeignKeys getter table = do
  rows <- query getter (T.concat
    [ "SELECT fk.name, pc.name, OBJECT_NAME(fk.referenced_object_id), rc.name"
    , ", fk.delete_referential_action_desc, fk.update_referential_action_desc"
    , " FROM sys.foreign_keys fk"
    , " JOIN sys.foreign_key_columns fkc ON fkc.constraint_object_id = fk.object_id"
    , " JOIN sys.columns pc ON pc.object_id = fkc.parent_object_id AND pc.column_id = fkc.parent_column_id"
    , " JOIN sys.columns rc ON rc.object_id = fkc.referenced_object_id AND rc.column_id = fkc.referenced_column_id"
    , " WHERE fk.parent_object_id = ", objectId
    , " ORDER BY fk.name, fkc.constraint_column_id"
    ]) [PersistText (unEntityNameDB table)]
  let cols = [ (n, (c, t, r, d, u)) | [PersistText n, PersistText c, PersistText t, PersistText r, PersistText d, PersistText u] <- rows ]
  return
    [ ForeignKey
        { fkName = ConstraintNameDB n
        , fkColumns = [ FieldNameDB c | (c, _, _, _, _) <- cs ]
        , fkRefTable = EntityNameDB t
        , fkRefColumns = [ FieldNameDB r | (_, _, r, _, _) <- cs ]
        , fkOnDelete = action d
        , fkOnUpdate = action u
        }
    | (n, cs@((_, t, _, d, u) : _)) <- group cols ]
  where
    action a = case a of
      "CASCADE" -> Cascade
      "SET_NULL" -> SetNull
      "SET_DEFAULT" -> SetDefault
      _ -> Restrict

-- | Group consecutive pairs by their first element.
group :: Eq k => [(k, v)] -> [(k, [v])]
group [] = []
group ((k, v) : rest) = (k, v : map snd same) : group others
  where
    (same, others) = span ((== k) . fst) rest

escapeName :: Text -> Text
escapeName n = "[" <> T.replace "]" "]]" n <> "]"

escapeE :: EntityNameDB -> Text
escapeE = escapeName . unEntityNameDB

escapeF :: FieldNameDB -> Text
escapeF = escapeName . unFieldNameDB

escapeC :: ConstraintNameDB -> Text
escapeC = escapeName . unConstraintNameDB
