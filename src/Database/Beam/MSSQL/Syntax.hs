{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE UndecidableInstances #-}

-- | SQL Server (T-SQL) implementations of the beam syntax classes.
--
-- Values are kept apart from the text of the statement and sent as
-- parameters (@\@p1@, @\@p2@, ...) of @sp_executesql@; see
-- 'renderParameterized'. Equal values share one parameter, so an expression
-- that appears both in @GROUP BY@ and in the select list stays the same
-- expression.
--
-- SQL Server has no boolean type: a condition (@a = b@, @EXISTS ...@) cannot
-- be selected, and a @bit@ column cannot be used as a condition. Each
-- expression therefore knows whether it is a value or a condition
-- ('ExprKind'), and is converted where the other is needed
-- ('valueSyntax', 'predSyntax').
module Database.Beam.MSSQL.Syntax
  ( -- * Syntax
    MSSQLSyntax (..)
  , Piece (..)
  , MSSQLValue (..)
  , emit, emitValue, quotedIdentifier, parens, commas
  , renderLiteral, renderParameterized, maxParameters
  , mssqlEscape

    -- * Commands
  , MSSQLCommandSyntax (..)
  , MSSQLSelectSyntax (..), MSSQLSelectTableSyntax (..)
  , MSSQLInsertSyntax (..), MSSQLInsertValuesSyntax (..), MSSQLOnConflictSyntax (..)
  , MSSQLUpdateSyntax (..), MSSQLDeleteSyntax (..)
  , formatInsert, formatUpdate, formatDelete, insertChunks
  , groupByDefaults
  , fromMSSQLCommand

    -- * Expressions
  , MSSQLExpressionSyntax (..), ExprKind (..)
  , valueSyntax, predSyntax, fromMSSQLExpression
  , MSSQLValueSyntax (..)
  , MSSQLFieldNameSyntax (..)
  , MSSQLTableNameSyntax (..), renderTableName
  , MSSQLFromSyntax (..), MSSQLTableSourceSyntax (..)
  , MSSQLProjectionSyntax (..), MSSQLGroupingSyntax (..)
  , MSSQLOrderingSyntax (..), renderOrdering
  , MSSQLComparisonQuantifierSyntax (..)
  , MSSQLAggregationSetQuantifierSyntax (..)
  , MSSQLWindowFrameSyntax (..), MSSQLWindowFrameBoundsSyntax (..), MSSQLWindowFrameBoundSyntax (..)
  , MSSQLCommonTableExpressionSyntax (..)

    -- * Values
  , scientificValue, textValue

    -- * Data types
  , MSSQLDataTypeSyntax (..)
  , mssqlDataType
  , mssqlIdentityType, mssqlBigIdentityType
  , mssqlNVarCharMax, mssqlVarBinaryMax
  , mssqlDateTime2Type, mssqlDateTimeOffsetType
  , mssqlUniqueIdentifierType

    -- * DDL
  , MSSQLCreateTableSyntax (..), MSSQLDropTableSyntax (..)
  , MSSQLAlterTableSyntax (..), MSSQLAlterTableActionSyntax (..)
  , MSSQLAlterColumnActionSyntax (..)
  , MSSQLColumnSchemaSyntax (..)
  , MSSQLColumnConstraintDefinitionSyntax (..), MSSQLColumnConstraintSyntax (..)
  , MSSQLTableConstraintSyntax (..)
  , MSSQLMatchTypeSyntax (..), MSSQLReferentialActionSyntax (..)
  , MSSQLTableOptionsSyntax (..)
  , MSSQLSchemaNameSyntax (..), MSSQLCreateSchemaSyntax (..), MSSQLDropSchemaSyntax (..)
  , MSSQLIndexOptions (..)
  ) where

import           Data.Aeson (object, withObject, (.=), (.:))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.DList as DL
import           Data.Fixed (Fixed (..), HasResolution (..))
import           Data.Hashable (Hashable (..))
import           Data.Int
import qualified Data.IntSet as IntSet
import           Data.List (foldl')
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import           Data.Maybe (fromMaybe)
import           Data.Proxy (Proxy (..))
import           Data.Scientific (Scientific, base10Exponent, coefficient, formatScientific, FPFormat (..), toRealFloat)
import           Data.String (IsString (..))
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import           Data.Time
import qualified Data.UUID.Types as UUID
import           Data.Word
import           GHC.Generics (Generic)
import           GHC.TypeLits (TypeError)
import           Numeric (showHex)

import           Database.Beam.Backend.Internal.Compat (PreferExplicitSize)
import           Database.Beam.Backend.SQL
import           Database.Beam.Backend.SQL.AST (ExtractField (..))
import           Database.Beam.Query.CustomSQL (IsCustomSqlSyntax (..))
import           Database.Beam.Migrate.SQL.SQL92
import           Database.Beam.Migrate.SQL.Builder (SqlConstraintAttributesBuilder (..), sqlConstraintAttributesSerialized)
import           Database.Beam.Migrate.Serialization
import           Database.Beam.Migrate.Checks (HasDataTypeCreatedCheck (..))

import           Database.MSSQLServer.Query.Param (Param (..), ParamValue (..), ToParam (..))
import           Database.Tds.Message (TypeInfo (..))

-- * Raw syntax

-- | A piece of a statement: text, or a value.
data Piece = PText !T.Text
           | PValue !MSSQLValue

-- | A value: the parameter to send, and the same value as a T-SQL literal
-- (used when the statement cannot have parameters, and for display).
data MSSQLValue = MSSQLValue
  { mssqlValueParam   :: !ParamValue
  , mssqlValueLiteral :: !T.Text
  }

-- | A statement or part of one.
newtype MSSQLSyntax = MSSQLSyntax { mssqlPieces :: DL.DList Piece }
  deriving (Semigroup, Monoid)

instance Eq MSSQLSyntax where
  a == b = renderKey a == renderKey b

instance Hashable MSSQLSyntax where
  hashWithSalt salt = hashWithSalt salt . renderKey

instance Show MSSQLSyntax where
  show = T.unpack . renderLiteral

instance IsString MSSQLSyntax where
  fromString = emit . T.pack

instance Sql92DisplaySyntax MSSQLSyntax where
  displaySyntax = T.unpack . renderLiteral

-- | Literal rendering that also tells values from text (for 'Eq').
renderKey :: MSSQLSyntax -> [Either T.Text T.Text]
renderKey (MSSQLSyntax ps) = go (DL.toList ps)
  where
    go [] = []
    go (PText t : rest) = case go rest of
      Left t' : rest' -> Left (t <> t') : rest'
      rest' -> Left t : rest'
    go (PValue v : rest) = Right (valueKey v) : go rest

valueKey :: MSSQLValue -> T.Text
valueKey (MSSQLValue param lit) = case param of
  ParamValue ti _ -> lit <> " :: " <> T.pack (show ti)
  TableValue n _ _ -> lit <> " :: " <> n

emit :: T.Text -> MSSQLSyntax
emit t = MSSQLSyntax (DL.singleton (PText t))

emitValue :: MSSQLValue -> MSSQLSyntax
emitValue v = MSSQLSyntax (DL.singleton (PValue v))

-- | @[name]@, with @]@ doubled.
quotedIdentifier :: T.Text -> MSSQLSyntax
quotedIdentifier = emit . quoteIdent

quoteIdent :: T.Text -> T.Text
quoteIdent t = "[" <> T.replace "]" "]]" t <> "]"

-- | Escape a string for a @N'...'@ literal.
mssqlEscape :: T.Text -> T.Text
mssqlEscape = T.replace "'" "''"

parens :: MSSQLSyntax -> MSSQLSyntax
parens a = emit "(" <> a <> emit ")"

commas :: [MSSQLSyntax] -> MSSQLSyntax
commas [] = mempty
commas (x:xs) = x <> foldMap (emit ", " <>) xs

sepBy :: T.Text -> [MSSQLSyntax] -> MSSQLSyntax
sepBy _ [] = mempty
sepBy s (x:xs) = x <> foldMap (emit s <>) xs

-- | The statement with every value written as a literal.
renderLiteral :: MSSQLSyntax -> T.Text
renderLiteral (MSSQLSyntax ps) = TL.toStrict . TB.toLazyText $ foldMap f (DL.toList ps)
  where
    f (PText t) = TB.fromText t
    f (PValue v) = TB.fromText (mssqlValueLiteral v)

-- | Statements with more distinct values than this are sent with the values
-- written as literals (SQL Server takes at most 2100 parameters).
maxParameters :: Int
maxParameters = 2000

-- | The statement with @\@p1@, @\@p2@, ... in place of the values, and the
-- parameters. Equal values share one parameter.
renderParameterized :: MSSQLSyntax -> (T.Text, [Param])
renderParameterized syn@(MSSQLSyntax ps)
  | M.size names > maxParameters = (renderLiteral syn, [])
  | otherwise = (TL.toStrict (TB.toLazyText (foldMap f pieces)), params)
  where
    pieces = DL.toList ps
    (names, revParams) = foldl' step (M.empty, []) [ v | PValue v <- pieces ]
    step (m, acc) v =
      let k = valueKey v
      in if M.member k m then (m, acc)
         else let n = "@p" <> T.pack (show (M.size m + 1))
              in (M.insert k n m, Param n False (mssqlValueParam v) : acc)
    params = reverse revParams
    f (PText t) = TB.fromText t
    f (PValue v) = TB.fromText (fromMaybe (mssqlValueLiteral v) (M.lookup (valueKey v) names))

-- * Commands

-- | A command. @INSERT@ is kept apart: it may become several statements
-- (rows with @DEFAULT@ in different columns, more than 1000 rows).
data MSSQLCommandSyntax
  = MSSQLCommandSyntax MSSQLSyntax
    -- ^ a statement, sent with parameters
  | MSSQLCommandDdl MSSQLSyntax
    -- ^ a statement that cannot have parameters (DDL): values are inlined
  | MSSQLCommandInsert MSSQLInsertSyntax

instance Show MSSQLCommandSyntax where
  show = unlines . map (T.unpack . renderLiteral . snd) . fromMSSQLCommand

-- | The statements of a command, each with whether it may have parameters.
fromMSSQLCommand :: MSSQLCommandSyntax -> [(Bool, MSSQLSyntax)]
fromMSSQLCommand (MSSQLCommandSyntax s) = [(True, s)]
fromMSSQLCommand (MSSQLCommandDdl s) = [(False, s)]
fromMSSQLCommand (MSSQLCommandInsert i) = map ((,) True) (formatInsert Nothing i)

instance Sql92DisplaySyntax MSSQLCommandSyntax where
  displaySyntax = show

newtype MSSQLSelectSyntax = MSSQLSelectSyntax { fromMSSQLSelect :: MSSQLSyntax }
  deriving (Eq, Show)

data MSSQLSelectTableSyntax
  = MSSQLSelectTableSimple
    { stQuantifier :: Maybe MSSQLSyntax
    , stProjection :: MSSQLSyntax
    , stRest       :: MSSQLSyntax   -- ^ FROM ... WHERE ... GROUP BY ... HAVING ...
    }
  | MSSQLSelectTableCompound MSSQLSyntax

renderSelectTable :: Maybe MSSQLSyntax -> MSSQLSelectTableSyntax -> MSSQLSyntax
renderSelectTable top (MSSQLSelectTableSimple q proj rest) =
  emit "SELECT " <> maybe mempty (<> emit " ") q <>
  maybe mempty (\n -> emit "TOP " <> parens n <> emit " ") top <>
  proj <> rest
renderSelectTable _ (MSSQLSelectTableCompound s) = s

data MSSQLInsertSyntax = MSSQLInsertSyntax
  { insertTable      :: !MSSQLTableNameSyntax
  , insertFields     :: [T.Text]
  , insertValues     :: !MSSQLInsertValuesSyntax
  , insertOnConflict :: !(Maybe MSSQLOnConflictSyntax)
  }

-- | An upsert, written as @MERGE@: the target table is @[target]@ and the
-- new rows are @[excluded]@.
data MSSQLOnConflictSyntax = MSSQLOnConflictSyntax
  { onConflictOn      :: MSSQLSyntax         -- ^ the condition of @ON@
  , onConflictMatched :: Maybe MSSQLSyntax   -- ^ @WHEN MATCHED ...@, if any
  }

data MSSQLInsertValuesSyntax
  = MSSQLInsertExpressions [[MSSQLExpressionSyntax]]
  | MSSQLInsertFromSql MSSQLSelectSyntax

data MSSQLUpdateSyntax = MSSQLUpdateSyntax
  { updateTable  :: !MSSQLTableNameSyntax
  , updateFields :: [(MSSQLFieldNameSyntax, MSSQLExpressionSyntax)]
  , updateWhere  :: Maybe MSSQLExpressionSyntax
  }

data MSSQLDeleteSyntax = MSSQLDeleteSyntax
  { deleteTable :: !MSSQLTableNameSyntax
  , deleteWhere :: Maybe MSSQLExpressionSyntax
  }

-- | Split the rows of an @INSERT@ into groups with @DEFAULT@ in the same
-- columns, dropping those columns (SQL Server rejects @DEFAULT@ for
-- @IDENTITY@ columns). A group of rows with only defaults is one row with no
-- columns (@DEFAULT VALUES@); several such rows stay several rows.
groupByDefaults :: [T.Text] -> MSSQLInsertValuesSyntax -> [([T.Text], MSSQLInsertValuesSyntax)]
groupByDefaults flds (MSSQLInsertExpressions es) =
    [ ( [ f | (i, f) <- zip [0 :: Int ..] flds, not (IntSet.member i d) ]
      , MSSQLInsertExpressions (NE.toList rows) )
    | (d, rows) <- grouped ]
  where
    split row = ( IntSet.fromList [ i | (i, e) <- zip [0..] row, isDefault e ]
                , [ e | e <- row, not (isDefault e) ] )
    grouped = map (\xs -> (fst (NE.head xs), fmap snd xs)) $
              NE.groupBy (\a b -> fst a == fst b) (map split es)
    isDefault MSSQLExpressionDefault = True
    isDefault _ = False
groupByDefaults flds v = [(flds, v)]

-- | Split rows into statements of at most 1000 rows (the limit of
-- @VALUES@) and at most 'maxParameters' values.
insertChunks :: [[MSSQLExpressionSyntax]] -> [[[MSSQLExpressionSyntax]]]
insertChunks = go
  where
    go [] = []
    go rows = let (c, rest) = take' 0 0 rows in c : go rest
    take' :: Int -> Int -> [[MSSQLExpressionSyntax]] -> ([[MSSQLExpressionSyntax]], [[MSSQLExpressionSyntax]])
    take' _ _ [] = ([], [])
    take' n v (r:rs)
      | n > 0 && (n >= 1000 || v + nv > maxParameters) = ([], r:rs)
      | otherwise = let (a, b) = take' (n + 1) (v + nv) rs in (r : a, b)
      where nv = sum (map (countValues . valueSyntax) r)
    countValues (MSSQLSyntax ps) = length [ () | PValue _ <- DL.toList ps ]

-- | The statements of an @INSERT@, with an optional @OUTPUT@ clause.
formatInsert :: Maybe MSSQLSyntax -> MSSQLInsertSyntax -> [MSSQLSyntax]
formatInsert output (MSSQLInsertSyntax tbl fields values (Just oc)) =
  concat [ merge fs vs | (fs, vs) <- groupByDefaults fields values ]
  where
    merge [] _ = error "beam-mssql: an upsert needs at least one column that is not DEFAULT"
    merge fs src = [ mergeStmt fs s | s <- sources fs src ]
    sources _ (MSSQLInsertFromSql (MSSQLSelectSyntax s)) = [ parens s ]
    sources _ (MSSQLInsertExpressions rows) =
      [ parens (emit "VALUES " <> commas (map (parens . commas . map valueSyntax) chunk))
      | chunk <- insertChunks rows ]
    mergeStmt fs src =
      emit "MERGE INTO " <> renderTableName tbl <> emit " WITH (HOLDLOCK) AS [target] USING " <> src <>
      emit " AS [excluded] " <> parens (commas (map quotedIdentifier fs)) <>
      emit " ON " <> onConflictOn oc <>
      maybe mempty (emit " " <>) (onConflictMatched oc) <>
      emit " WHEN NOT MATCHED THEN INSERT " <> parens (commas (map quotedIdentifier fs)) <>
      emit " VALUES " <> parens (commas [ emit "[excluded]." <> quotedIdentifier f | f <- fs ]) <>
      maybe mempty (\o -> emit " OUTPUT " <> o) output <>
      emit ";"
formatInsert output (MSSQLInsertSyntax tbl fields values Nothing) =
  concat [ stmts fs vs | (fs, vs) <- groupByDefaults fields values ]
  where
    out = maybe mempty (\o -> emit " OUTPUT " <> o) output
    into fs = emit "INSERT INTO " <> renderTableName tbl <>
              (if null fs then mempty else emit " " <> parens (commas (map quotedIdentifier fs))) <>
              out
    stmts fs (MSSQLInsertFromSql (MSSQLSelectSyntax s)) = [ into fs <> emit " " <> s ]
    stmts [] (MSSQLInsertExpressions rows) = [ into [] <> emit " DEFAULT VALUES" | _ <- rows ]
    stmts fs (MSSQLInsertExpressions rows) =
      [ into fs <> emit " VALUES " <> commas (map (parens . commas . map valueSyntax) chunk)
      | chunk <- insertChunks rows ]

-- | An @UPDATE@, with an optional @OUTPUT@ clause.
formatUpdate :: Maybe MSSQLSyntax -> MSSQLUpdateSyntax -> MSSQLSyntax
formatUpdate output (MSSQLUpdateSyntax tbl fields where_) =
  emit "UPDATE " <> renderTableName tbl <>
  emit " SET " <> commas [ fromMSSQLFieldName f <> emit " = " <> valueSyntax e | (f, e) <- fields ] <>
  maybe mempty (\o -> emit " OUTPUT " <> o) output <>
  maybe mempty (\w -> emit " WHERE " <> predSyntax w) where_

-- | A @DELETE@, with an optional @OUTPUT@ clause.
formatDelete :: Maybe MSSQLSyntax -> MSSQLDeleteSyntax -> MSSQLSyntax
formatDelete output (MSSQLDeleteSyntax tbl where_) =
  emit "DELETE FROM " <> renderTableName tbl <>
  maybe mempty (\o -> emit " OUTPUT " <> o) output <>
  maybe mempty (\w -> emit " WHERE " <> predSyntax w) where_

instance IsSql92Syntax MSSQLCommandSyntax where
  type Sql92SelectSyntax MSSQLCommandSyntax = MSSQLSelectSyntax
  type Sql92InsertSyntax MSSQLCommandSyntax = MSSQLInsertSyntax
  type Sql92UpdateSyntax MSSQLCommandSyntax = MSSQLUpdateSyntax
  type Sql92DeleteSyntax MSSQLCommandSyntax = MSSQLDeleteSyntax

  selectCmd = MSSQLCommandSyntax . fromMSSQLSelect
  insertCmd = MSSQLCommandInsert
  updateCmd = MSSQLCommandSyntax . formatUpdate Nothing
  deleteCmd = MSSQLCommandSyntax . formatDelete Nothing

-- * Names

data MSSQLTableNameSyntax = MSSQLTableNameSyntax (Maybe T.Text) T.Text
  deriving (Eq, Show)

renderTableName :: MSSQLTableNameSyntax -> MSSQLSyntax
renderTableName (MSSQLTableNameSyntax Nothing t) = quotedIdentifier t
renderTableName (MSSQLTableNameSyntax (Just s) t) = quotedIdentifier s <> emit "." <> quotedIdentifier t

-- | The name as one string (for @sp_rename@, @OBJECT_ID@).
tableNameText :: MSSQLTableNameSyntax -> T.Text
tableNameText (MSSQLTableNameSyntax Nothing t) = quoteIdent t
tableNameText (MSSQLTableNameSyntax (Just s) t) = quoteIdent s <> "." <> quoteIdent t

instance IsSql92TableNameSyntax MSSQLTableNameSyntax where
  tableName = MSSQLTableNameSyntax

newtype MSSQLFieldNameSyntax = MSSQLFieldNameSyntax { fromMSSQLFieldName :: MSSQLSyntax }
  deriving (Eq, Show)

instance IsSql92FieldNameSyntax MSSQLFieldNameSyntax where
  qualifiedField a b = MSSQLFieldNameSyntax (quotedIdentifier a <> emit "." <> quotedIdentifier b)
  unqualifiedField a = MSSQLFieldNameSyntax (quotedIdentifier a)

-- * Select

instance IsSql92SelectSyntax MSSQLSelectSyntax where
  type Sql92SelectSelectTableSyntax MSSQLSelectSyntax = MSSQLSelectTableSyntax
  type Sql92SelectOrderingSyntax MSSQLSelectSyntax = MSSQLOrderingSyntax

  selectStmt tbl ordering limit offset = MSSQLSelectSyntax $
    case (ordering, limit, offset) of
      ([], Nothing, Nothing) -> renderSelectTable Nothing tbl
      ([], Just l, Nothing) | MSSQLSelectTableSimple {} <- tbl ->
        renderSelectTable (Just (int l)) tbl
      ([], _, _) | MSSQLSelectTableSimple Nothing _ _ <- tbl ->
        renderSelectTable Nothing tbl <> emit " ORDER BY (SELECT NULL)" <> paging
      ([], _, _) ->
        -- DISTINCT or UNION/INTERSECT/EXCEPT: ORDER BY (SELECT NULL) is
        -- not allowed there, so page a derived table.
        emit "SELECT * FROM " <> parens (renderSelectTable Nothing tbl) <>
        emit " AS [t__paged] ORDER BY (SELECT NULL)" <> paging
      (_, _, _) ->
        renderSelectTable Nothing tbl <>
        emit " ORDER BY " <> commas (concatMap renderOrdering ordering) <> paging
    where
      int = emit . T.pack . show
      -- OFFSET is always written with ORDER BY: a derived table or a
      -- subquery may only have ORDER BY together with OFFSET or TOP.
      paging = emit " OFFSET " <> int (fromMaybe 0 offset) <> emit " ROWS" <>
               maybe mempty (\l -> emit " FETCH NEXT " <> int l <> emit " ROWS ONLY") limit

instance IsSql92SelectTableSyntax MSSQLSelectTableSyntax where
  type Sql92SelectTableSelectSyntax MSSQLSelectTableSyntax = MSSQLSelectSyntax
  type Sql92SelectTableExpressionSyntax MSSQLSelectTableSyntax = MSSQLExpressionSyntax
  type Sql92SelectTableProjectionSyntax MSSQLSelectTableSyntax = MSSQLProjectionSyntax
  type Sql92SelectTableFromSyntax MSSQLSelectTableSyntax = MSSQLFromSyntax
  type Sql92SelectTableGroupingSyntax MSSQLSelectTableSyntax = MSSQLGroupingSyntax
  type Sql92SelectTableSetQuantifierSyntax MSSQLSelectTableSyntax = MSSQLAggregationSetQuantifierSyntax

  selectTableStmt q proj from where_ grouping having =
    MSSQLSelectTableSimple (fromMSSQLAggregationSetQuantifier <$> q) (fromMSSQLProjection proj) $
      maybe mempty (\f -> emit " FROM " <> fromMSSQLFrom f) from <>
      maybe mempty (\w -> emit " WHERE " <> predSyntax w) where_ <>
      maybe mempty (\g -> emit " GROUP BY " <> fromMSSQLGrouping g) grouping <>
      maybe mempty (\h -> emit " HAVING " <> predSyntax h) having

  unionTables all_ = tableOp (if all_ then "UNION ALL" else "UNION")
  intersectTables True = \_ _ -> error "beam-mssql: SQL Server does not support INTERSECT ALL"
  intersectTables False = tableOp "INTERSECT"
  exceptTable True = \_ _ -> error "beam-mssql: SQL Server does not support EXCEPT ALL"
  exceptTable False = tableOp "EXCEPT"

tableOp :: T.Text -> MSSQLSelectTableSyntax -> MSSQLSelectTableSyntax -> MSSQLSelectTableSyntax
tableOp op a b = MSSQLSelectTableCompound (operand a <> emit (" " <> op <> " ") <> operand b)
  where
    operand t@MSSQLSelectTableSimple {} = renderSelectTable Nothing t
    operand (MSSQLSelectTableCompound s) = parens s

instance IsSql99SelectSyntax MSSQLSelectSyntax

newtype MSSQLCommonTableExpressionSyntax = MSSQLCommonTableExpressionSyntax MSSQLSyntax

instance IsSql99CommonTableExpressionSelectSyntax MSSQLSelectSyntax where
  type Sql99SelectCTESyntax MSSQLSelectSyntax = MSSQLCommonTableExpressionSyntax
  withSyntax ctes (MSSQLSelectSyntax s) = MSSQLSelectSyntax $
    emit "WITH " <> commas [ c | MSSQLCommonTableExpressionSyntax c <- ctes ] <> emit " " <> s

instance IsSql99RecursiveCommonTableExpressionSelectSyntax MSSQLSelectSyntax where
  -- T-SQL has no RECURSIVE keyword: a CTE that refers to itself is recursive.
  withRecursiveSyntax = withSyntax

instance IsSql99CommonTableExpressionSyntax MSSQLCommonTableExpressionSyntax where
  type Sql99CTESelectSyntax MSSQLCommonTableExpressionSyntax = MSSQLSelectSyntax
  cteSubquerySyntax nm cols (MSSQLSelectSyntax s) = MSSQLCommonTableExpressionSyntax $
    quotedIdentifier nm <>
    (if null cols then mempty else parens (commas (map quotedIdentifier cols))) <>
    emit " AS " <> parens s

newtype MSSQLProjectionSyntax = MSSQLProjectionSyntax { fromMSSQLProjection :: MSSQLSyntax }

instance IsSql92ProjectionSyntax MSSQLProjectionSyntax where
  type Sql92ProjectionExpressionSyntax MSSQLProjectionSyntax = MSSQLExpressionSyntax
  projExprs es = MSSQLProjectionSyntax $
    commas [ valueSyntax e <> maybe mempty (\n -> emit " AS " <> quotedIdentifier n) nm | (e, nm) <- es ]

data MSSQLFromSyntax = MSSQLFromSyntax
  { fromIsJoin    :: Bool
  , fromMSSQLFrom :: MSSQLSyntax
  }

instance IsSql92FromSyntax MSSQLFromSyntax where
  type Sql92FromTableSourceSyntax MSSQLFromSyntax = MSSQLTableSourceSyntax
  type Sql92FromExpressionSyntax MSSQLFromSyntax = MSSQLExpressionSyntax

  fromTable (MSSQLTableSourceSyntax src) Nothing = MSSQLFromSyntax False src
  fromTable (MSSQLTableSourceSyntax src) (Just (nm, cols)) = MSSQLFromSyntax False $
    src <> emit " AS " <> quotedIdentifier nm <>
    maybe mempty (parens . commas . map quotedIdentifier) cols

  innerJoin a b Nothing = joinSyntax "CROSS JOIN" a b Nothing
  innerJoin a b on = joinSyntax "INNER JOIN" a b on
  leftJoin a b on = joinSyntax "LEFT JOIN" a b (Just (fromMaybe trueE on))
  rightJoin a b on = joinSyntax "RIGHT JOIN" a b (Just (fromMaybe trueE on))

instance IsSql92FromOuterJoinSyntax MSSQLFromSyntax where
  outerJoin a b on = joinSyntax "FULL OUTER JOIN" a b (Just (fromMaybe trueE on))

trueE :: MSSQLExpressionSyntax
trueE = predicate2 (emit "1 = 1")

joinSyntax :: T.Text -> MSSQLFromSyntax -> MSSQLFromSyntax -> Maybe MSSQLExpressionSyntax -> MSSQLFromSyntax
joinSyntax kw a b on = MSSQLFromSyntax True $
  fromMSSQLFrom a <> emit (" " <> kw <> " ") <>
  (if fromIsJoin b then parens (fromMSSQLFrom b) else fromMSSQLFrom b) <>
  maybe mempty (\e -> emit " ON " <> predSyntax e) on

newtype MSSQLTableSourceSyntax = MSSQLTableSourceSyntax { fromMSSQLTableSource :: MSSQLSyntax }

instance IsSql92TableSourceSyntax MSSQLTableSourceSyntax where
  type Sql92TableSourceTableNameSyntax MSSQLTableSourceSyntax = MSSQLTableNameSyntax
  type Sql92TableSourceSelectSyntax MSSQLTableSourceSyntax = MSSQLSelectSyntax
  type Sql92TableSourceExpressionSyntax MSSQLTableSourceSyntax = MSSQLExpressionSyntax

  tableNamed = MSSQLTableSourceSyntax . renderTableName
  tableFromSubSelect (MSSQLSelectSyntax s) = MSSQLTableSourceSyntax (parens s)
  tableFromValues rows = MSSQLTableSourceSyntax . parens $
    emit "VALUES " <> commas (map (parens . commas . map valueSyntax) rows)

newtype MSSQLGroupingSyntax = MSSQLGroupingSyntax { fromMSSQLGrouping :: MSSQLSyntax }

instance IsSql92GroupingSyntax MSSQLGroupingSyntax where
  type Sql92GroupingExpressionSyntax MSSQLGroupingSyntax = MSSQLExpressionSyntax
  groupByExpressions = MSSQLGroupingSyntax . commas . map valueSyntax

-- | An ordering term. SQL Server has no @NULLS FIRST@/@NULLS LAST@: they are
-- written as an extra term before the expression.
data MSSQLOrderingSyntax = MSSQLOrderingSyntax
  { orderingExpr  :: MSSQLSyntax
  , orderingDesc  :: Bool
  , orderingNulls :: Maybe Bool   -- ^ @Just True@: nulls first
  }

renderOrdering :: MSSQLOrderingSyntax -> [MSSQLSyntax]
renderOrdering (MSSQLOrderingSyntax e desc nulls) =
  [ emit "CASE WHEN " <> parens e <> emit (" IS NULL THEN " <> a <> " ELSE " <> b <> " END")
  | Just first <- [nulls], let (a, b) = if first then ("0", "1") else ("1", "0") ] ++
  [ e <> emit (if desc then " DESC" else " ASC") ]

instance IsSql92OrderingSyntax MSSQLOrderingSyntax where
  type Sql92OrderingExpressionSyntax MSSQLOrderingSyntax = MSSQLExpressionSyntax
  ascOrdering e = MSSQLOrderingSyntax (valueSyntax e) False Nothing
  descOrdering e = MSSQLOrderingSyntax (valueSyntax e) True Nothing

instance IsSql2003OrderingElementaryOLAPOperationsSyntax MSSQLOrderingSyntax where
  nullsFirstOrdering o = o { orderingNulls = Just True }
  nullsLastOrdering o = o { orderingNulls = Just False }

newtype MSSQLComparisonQuantifierSyntax = MSSQLComparisonQuantifierSyntax { fromMSSQLComparisonQuantifier :: MSSQLSyntax }

instance IsSql92QuantifierSyntax MSSQLComparisonQuantifierSyntax where
  quantifyOverAll = MSSQLComparisonQuantifierSyntax (emit "ALL")
  quantifyOverAny = MSSQLComparisonQuantifierSyntax (emit "ANY")

newtype MSSQLAggregationSetQuantifierSyntax = MSSQLAggregationSetQuantifierSyntax { fromMSSQLAggregationSetQuantifier :: MSSQLSyntax }

instance IsSql92AggregationSetQuantifierSyntax MSSQLAggregationSetQuantifierSyntax where
  setQuantifierDistinct = MSSQLAggregationSetQuantifierSyntax (emit "DISTINCT")
  setQuantifierAll = MSSQLAggregationSetQuantifierSyntax (emit "ALL")

-- * Insert, update, delete

instance IsSql92InsertSyntax MSSQLInsertSyntax where
  type Sql92InsertTableNameSyntax MSSQLInsertSyntax = MSSQLTableNameSyntax
  type Sql92InsertValuesSyntax MSSQLInsertSyntax = MSSQLInsertValuesSyntax
  insertStmt t f v = MSSQLInsertSyntax t f v Nothing

instance IsSql92InsertValuesSyntax MSSQLInsertValuesSyntax where
  type Sql92InsertValuesExpressionSyntax MSSQLInsertValuesSyntax = MSSQLExpressionSyntax
  type Sql92InsertValuesSelectSyntax MSSQLInsertValuesSyntax = MSSQLSelectSyntax
  insertSqlExpressions = MSSQLInsertExpressions
  insertFromSql = MSSQLInsertFromSql

instance IsSql92UpdateSyntax MSSQLUpdateSyntax where
  type Sql92UpdateTableNameSyntax MSSQLUpdateSyntax = MSSQLTableNameSyntax
  type Sql92UpdateFieldNameSyntax MSSQLUpdateSyntax = MSSQLFieldNameSyntax
  type Sql92UpdateExpressionSyntax MSSQLUpdateSyntax = MSSQLExpressionSyntax
  updateStmt = MSSQLUpdateSyntax

instance IsSql92DeleteSyntax MSSQLDeleteSyntax where
  type Sql92DeleteTableNameSyntax MSSQLDeleteSyntax = MSSQLTableNameSyntax
  type Sql92DeleteExpressionSyntax MSSQLDeleteSyntax = MSSQLExpressionSyntax
  deleteStmt tbl Nothing w = MSSQLDeleteSyntax tbl w
  deleteStmt _ (Just _) _ = error "beam-mssql: invariant failed: DELETE must not have a table alias"

-- * Expressions

-- | Whether an expression is a value or a condition, and whether the
-- condition can be unknown (@EXISTS@, @IS NULL@ ... are never unknown).
data ExprKind = KValue | KPredicate | KPredicate2
  deriving (Eq, Show, Generic)
instance Hashable ExprKind

data MSSQLExpressionSyntax
  = MSSQLExpressionSyntax !ExprKind MSSQLSyntax
  | MSSQLExpressionDefault
  | MSSQLExpressionRow [MSSQLExpressionSyntax]    -- ^ 'rowE'
  | MSSQLExpressionList [MSSQLExpressionSyntax]   -- ^ 'quantifierListE'
  deriving (Eq, Show, Generic)
instance Hashable MSSQLExpressionSyntax

value, predicate :: MSSQLSyntax -> MSSQLExpressionSyntax
value = MSSQLExpressionSyntax KValue
predicate = MSSQLExpressionSyntax KPredicate

-- | A condition that is never unknown.
predicate2 :: MSSQLSyntax -> MSSQLExpressionSyntax
predicate2 = MSSQLExpressionSyntax KPredicate2

-- | 'predicate2' if all the operands are never unknown.
predicateOf :: [MSSQLExpressionSyntax] -> MSSQLSyntax -> MSSQLExpressionSyntax
predicateOf es
  | all twoValued es = predicate2
  | otherwise = predicate
  where twoValued (MSSQLExpressionSyntax KPredicate2 _) = True
        twoValued _ = False

-- | The expression as a value: a condition becomes a @bit@ (@NULL@ when
-- unknown). A condition that is never unknown is written once.
valueSyntax :: MSSQLExpressionSyntax -> MSSQLSyntax
valueSyntax (MSSQLExpressionSyntax KValue s) = s
valueSyntax (MSSQLExpressionSyntax KPredicate2 p) =
  emit "CASE WHEN " <> p <> emit " THEN CAST(1 AS bit) ELSE CAST(0 AS bit) END"
valueSyntax (MSSQLExpressionSyntax KPredicate p) =
  emit "CASE WHEN " <> p <> emit " THEN CAST(1 AS bit) WHEN NOT " <> parens p <> emit " THEN CAST(0 AS bit) END"
valueSyntax MSSQLExpressionDefault = emit "DEFAULT"
valueSyntax (MSSQLExpressionRow es) = parens (commas (map valueSyntax es))
valueSyntax (MSSQLExpressionList es) = quantifierListSyntax es

-- | The expression as a condition: a value @v@ becomes @v = 1@.
predSyntax :: MSSQLExpressionSyntax -> MSSQLSyntax
predSyntax (MSSQLExpressionSyntax KPredicate p) = p
predSyntax (MSSQLExpressionSyntax KPredicate2 p) = p
predSyntax e = parens (valueSyntax e) <> emit " = 1"

fromMSSQLExpression :: MSSQLExpressionSyntax -> MSSQLSyntax
fromMSSQLExpression = valueSyntax

-- | @(SELECT [q].[v] FROM (VALUES (a), (b)) AS [q]([v]))@, the operand of
-- @= ANY@ for a list.
quantifierListSyntax :: [MSSQLExpressionSyntax] -> MSSQLSyntax
quantifierListSyntax es =
  parens $ emit "SELECT [q__].[v] FROM " <>
  parens (emit "VALUES " <> commas (map (parens . valueSyntax) es)) <>
  emit " AS [q__]([v])"

pv :: MSSQLExpressionSyntax -> MSSQLSyntax
pv = parens . valueSyntax

pp :: MSSQLExpressionSyntax -> MSSQLSyntax
pp = parens . predSyntax

binOp :: T.Text -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax
binOp op a b = value (pv a <> emit (" " <> op <> " ") <> pv b)

compOp :: T.Text -> Maybe MSSQLComparisonQuantifierSyntax
       -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax
compOp op Nothing a b = predicate (pv a <> emit (" " <> op <> " ") <> pv b)
compOp op (Just q) a b = predicate $
  pv a <> emit (" " <> op <> " ") <> fromMSSQLComparisonQuantifier q <> emit " " <> rhs
  where
    rhs = case b of
      MSSQLExpressionList es -> quantifierListSyntax es
      MSSQLExpressionSyntax _ s -> s      -- a subquery: already in parentheses
      _ -> pv b

func :: T.Text -> [MSSQLExpressionSyntax] -> MSSQLExpressionSyntax
func f args = value (emit f <> parens (commas (map valueSyntax args)))

unsupported :: String -> a
unsupported what = error ("beam-mssql: SQL Server does not support " ++ what)

instance IsSql92ExpressionSyntax MSSQLExpressionSyntax where
  type Sql92ExpressionValueSyntax MSSQLExpressionSyntax = MSSQLValueSyntax
  type Sql92ExpressionSelectSyntax MSSQLExpressionSyntax = MSSQLSelectSyntax
  type Sql92ExpressionFieldNameSyntax MSSQLExpressionSyntax = MSSQLFieldNameSyntax
  type Sql92ExpressionQuantifierSyntax MSSQLExpressionSyntax = MSSQLComparisonQuantifierSyntax
  type Sql92ExpressionCastTargetSyntax MSSQLExpressionSyntax = MSSQLDataTypeSyntax
  type Sql92ExpressionExtractFieldSyntax MSSQLExpressionSyntax = ExtractField

  valueE (MSSQLValueSyntax s) = value s
  rowE = MSSQLExpressionRow
  quantifierListE = MSSQLExpressionList
  coalesceE es = func "COALESCE" es
  caseE cases else_ = value $
    emit "CASE " <>
    foldMap (\(c, r) -> emit "WHEN " <> predSyntax c <> emit " THEN " <> valueSyntax r <> emit " ") cases <>
    emit "ELSE " <> valueSyntax else_ <> emit " END"
  fieldE (MSSQLFieldNameSyntax s) = value s

  betweenE a b c = predicate (pv a <> emit " BETWEEN " <> pv b <> emit " AND " <> pv c)

  andE a b = predicateOf [a, b] (pp a <> emit " AND " <> pp b)
  orE a b = predicateOf [a, b] (pp a <> emit " OR " <> pp b)
  addE = binOp "+"
  subE = binOp "-"
  mulE = binOp "*"
  divE = binOp "/"
  modE = binOp "%"
  likeE a b = predicate (pv a <> emit " LIKE " <> pv b)
  overlapsE _ _ = unsupported "OVERLAPS"
  nullIfE a b = func "NULLIF" [a, b]
  positionE needle haystack = func "CHARINDEX" [needle, haystack]

  eqE = compOp "="
  neqE = compOp "<>"
  ltE = compOp "<"
  gtE = compOp ">"
  leE = compOp "<="
  geE = compOp ">="

  castE e t = value (emit "CAST" <> parens (pv e <> emit " AS " <> fromMSSQLDataType t))

  notE a = predicateOf [a] (emit "NOT " <> pp a)
  negateE a = value (emit "-" <> pv a)
  isNullE a = predicate2 (pv a <> emit " IS NULL")
  isNotNullE a = predicate2 (pv a <> emit " IS NOT NULL")
  -- SQL Server has no IS TRUE: the bit (NULL when unknown) is compared.
  isTrueE a = predicate2 (emit "COALESCE" <> parens (valueSyntax a <> emit ", 0") <> emit " = 1")
  isNotTrueE a = predicate2 (emit "COALESCE" <> parens (valueSyntax a <> emit ", 0") <> emit " <> 1")
  isFalseE a = predicate2 (emit "COALESCE" <> parens (valueSyntax a <> emit ", 1") <> emit " = 0")
  isNotFalseE a = predicate2 (emit "COALESCE" <> parens (valueSyntax a <> emit ", 1") <> emit " <> 0")
  isUnknownE a = predicate2 (pv a <> emit " IS NULL")
  isNotUnknownE a = predicate2 (pv a <> emit " IS NOT NULL")
  -- LEN ignores trailing spaces: measure with one more character.
  charLengthE a = value (emit "(LEN(" <> pv a <> emit " + N'.') - 1)")
  octetLengthE a = func "DATALENGTH" [a]
  bitLengthE a = value (emit "8 * DATALENGTH" <> parens (valueSyntax a))
  lowerE a = func "LOWER" [a]
  upperE a = func "UPPER" [a]
  trimE a = value (emit "LTRIM(RTRIM" <> parens (valueSyntax a) <> emit ")")
  absE a = func "ABS" [a]

  -- beam gives every extracted field the type 'Double'.
  extractE field a = value $ emit "CAST(" <> body <> emit " AS FLOAT)"
    where
      body = case field of
        ExtractFieldTimeZoneHour   -> emit "(DATEPART(tz, " <> valueSyntax a <> emit ") / 60)"
        ExtractFieldTimeZoneMinute -> emit "(DATEPART(tz, " <> valueSyntax a <> emit ") % 60)"
        ExtractFieldDateTimeYear   -> datepart "year"
        ExtractFieldDateTimeMonth  -> datepart "month"
        ExtractFieldDateTimeWeek   -> datepart "iso_week"
        ExtractFieldDateTimeDay    -> datepart "day"
        ExtractFieldDateTimeHour   -> datepart "hour"
        ExtractFieldDateTimeMinute -> datepart "minute"
        ExtractFieldDateTimeSecond ->
          emit "(" <> datepart "second" <> emit " + " <> datepart "nanosecond" <> emit " / 1000000000.0)"
      datepart p = emit ("DATEPART(" <> p <> ", ") <> valueSyntax a <> emit ")"

  existsE (MSSQLSelectSyntax s) = predicate2 (emit "EXISTS " <> parens s)
  uniqueE _ = unsupported "UNIQUE (subquery)"
  subqueryE (MSSQLSelectSyntax s) = value (parens s)

  currentTimestampE = value (emit "SYSDATETIME()")
  defaultE = MSSQLExpressionDefault

  inE (MSSQLExpressionRow cols) rows = rowIn cols rows
  inE e es = predicate (pv e <> emit " IN " <> parens (commas (map valueSyntax es)))
  inSelectE (MSSQLExpressionRow _) _ = unsupported "row values in IN (subquery)"
  inSelectE e (MSSQLSelectSyntax s) = predicate (pv e <> emit " IN " <> parens s)

-- | @(a, b) IN ((1, 2), (3, 4))@: SQL Server has no row values, so it is
-- written as @EXISTS@ over a @VALUES@ table.
rowIn :: [MSSQLExpressionSyntax] -> [MSSQLExpressionSyntax] -> MSSQLExpressionSyntax
rowIn cols rows = predicate $
  emit "EXISTS (SELECT 1 FROM " <>
  parens (emit "VALUES " <> commas (map (parens . commas . map valueSyntax . rowItems) rows)) <>
  emit " AS [r__]" <> parens (commas names) <>
  emit " WHERE " <> sepBy " AND " [ pv c <> emit " = [r__]." <> n | (c, n) <- zip cols names ] <>
  emit ")"
  where
    names = [ quotedIdentifier ("c" <> T.pack (show i)) | i <- [0 .. length cols - 1] ]
    rowItems (MSSQLExpressionRow xs) = xs
    rowItems x = [x]

instance IsSql99FunctionExpressionSyntax MSSQLExpressionSyntax where
  functionCallE fn args = value (valueSyntax fn <> parens (commas (map valueSyntax args)))
  functionNameE nm = value (emit nm)

instance IsSql99ExpressionSyntax MSSQLExpressionSyntax where
  distinctE _ = unsupported "DISTINCT (subquery)"
  similarToE _ _ = unsupported "SIMILAR TO"
  instanceFieldE e f = value (pv e <> emit "." <> quotedIdentifier f)
  refFieldE e f = value (pv e <> emit "." <> quotedIdentifier f)

instance IsSql99ConcatExpressionSyntax MSSQLExpressionSyntax where
  concatE [] = value (emit "N''")
  concatE [x] = x
  concatE xs = value (parens (sepBy " + " (map pv xs)))

instance IsSql92AggregationExpressionSyntax MSSQLExpressionSyntax where
  type Sql92AggregationSetQuantifierSyntax MSSQLExpressionSyntax = MSSQLAggregationSetQuantifierSyntax
  countAllE = value (emit "COUNT(*)")
  countE = unAgg "COUNT"
  sumE = unAgg "SUM"
  avgE = unAgg "AVG"
  minE = unAgg "MIN"
  maxE = unAgg "MAX"

unAgg :: T.Text -> Maybe MSSQLAggregationSetQuantifierSyntax -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax
unAgg fn q e = value $
  emit fn <> parens (maybe mempty (\(MSSQLAggregationSetQuantifierSyntax s) -> s <> emit " ") q <> valueSyntax e)

-- | @EVERY@ / @SOME@ as @MIN@ / @MAX@ over 1 and 0.
boolAgg :: T.Text -> Maybe MSSQLAggregationSetQuantifierSyntax -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax
boolAgg fn q e = value $
  emit "CAST(" <> valueSyntax (unAgg fn q asInt) <> emit " AS bit)"
  where asInt = case e of
          MSSQLExpressionSyntax KPredicate2 p -> value (emit "CASE WHEN " <> p <> emit " THEN 1 ELSE 0 END")
          _ -> value (emit "CASE WHEN " <> predSyntax e <> emit " THEN 1 WHEN NOT " <> pp e <> emit " THEN 0 END")

instance IsSql99AggregationExpressionSyntax MSSQLExpressionSyntax where
  everyE = boolAgg "MIN"
  someE = boolAgg "MAX"
  anyE = boolAgg "MAX"

instance IsSql2003ExpressionSyntax MSSQLExpressionSyntax where
  type Sql2003ExpressionWindowFrameSyntax MSSQLExpressionSyntax = MSSQLWindowFrameSyntax
  overE e (MSSQLWindowFrameSyntax f) = value (valueSyntax e <> emit " OVER " <> parens f)
  rowNumberE = value (emit "ROW_NUMBER()")

instance IsSql2003ExpressionAdvancedOLAPOperationsSyntax MSSQLExpressionSyntax where
  percentRankAggE = value (emit "PERCENT_RANK()")
  denseRankAggE = value (emit "DENSE_RANK()")
  cumeDistAggE = value (emit "CUME_DIST()")

instance IsSql2003ExpressionElementaryOLAPOperationsSyntax MSSQLExpressionSyntax where
  filterAggE _ _ = unsupported "FILTER (WHERE ...) on aggregates"
  rankAggE = value (emit "RANK()")

instance IsSql2003EnhancedNumericFunctionsExpressionSyntax MSSQLExpressionSyntax where
  lnE a = func "LOG" [a]
  expE a = func "EXP" [a]
  sqrtE a = func "SQRT" [a]
  ceilE a = func "CEILING" [a]
  floorE a = func "FLOOR" [a]
  powerE a b = func "POWER" [a, b]

instance IsSql2003EnhancedNumericFunctionsAggregationExpressionSyntax MSSQLExpressionSyntax where
  stddevPopE = unAgg "STDEVP"
  stddevSampE = unAgg "STDEV"
  varPopE = unAgg "VARP"
  varSampE = unAgg "VAR"
  covarPopE = binAggUnsupported "COVAR_POP"
  covarSampE = binAggUnsupported "COVAR_SAMP"
  corrE = binAggUnsupported "CORR"
  regrSlopeE = binAggUnsupported "REGR_SLOPE"
  regrInterceptE = binAggUnsupported "REGR_INTERCEPT"
  regrCountE = binAggUnsupported "REGR_COUNT"
  regrRSquaredE = binAggUnsupported "REGR_R2"
  regrAvgXE = binAggUnsupported "REGR_AVGX"
  regrAvgYE = binAggUnsupported "REGR_AVGY"
  regrSXXE = binAggUnsupported "REGR_SXX"
  regrSXYE = binAggUnsupported "REGR_SXY"
  regrSYYE = binAggUnsupported "REGR_SYY"

binAggUnsupported :: String -> Maybe MSSQLAggregationSetQuantifierSyntax -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax -> MSSQLExpressionSyntax
binAggUnsupported nm _ _ _ = unsupported nm

instance IsSql2003NtileExpressionSyntax MSSQLExpressionSyntax where
  ntileE a = func "NTILE" [a]

instance IsSql2003LeadAndLagExpressionSyntax MSSQLExpressionSyntax where
  leadE a n d = func "LEAD" (a : maybe [] (: maybe [] pure d) n)
  lagE a n d = func "LAG" (a : maybe [] (: maybe [] pure d) n)

instance IsSql2003FirstValueAndLastValueExpressionSyntax MSSQLExpressionSyntax where
  firstValueE a = func "FIRST_VALUE" [a]
  lastValueE a = func "LAST_VALUE" [a]

instance IsSql2003NthValueExpressionSyntax MSSQLExpressionSyntax where
  nthValueE _ _ = unsupported "NTH_VALUE"

-- | The inside of @OVER (...)@.
newtype MSSQLWindowFrameSyntax = MSSQLWindowFrameSyntax MSSQLSyntax
newtype MSSQLWindowFrameBoundsSyntax = MSSQLWindowFrameBoundsSyntax MSSQLSyntax
newtype MSSQLWindowFrameBoundSyntax = MSSQLWindowFrameBoundSyntax (T.Text -> MSSQLSyntax)

instance IsSql2003WindowFrameSyntax MSSQLWindowFrameSyntax where
  type Sql2003WindowFrameExpressionSyntax MSSQLWindowFrameSyntax = MSSQLExpressionSyntax
  type Sql2003WindowFrameOrderingSyntax MSSQLWindowFrameSyntax = MSSQLOrderingSyntax
  type Sql2003WindowFrameBoundsSyntax MSSQLWindowFrameSyntax = MSSQLWindowFrameBoundsSyntax
  frameSyntax partition ordering bounds = MSSQLWindowFrameSyntax $ sepBy " " $
    [ emit "PARTITION BY " <> commas (map valueSyntax p) | Just p <- [partition], not (null p) ] ++
    [ emit "ORDER BY " <> commas (concatMap renderOrdering o) | Just o <- [ordering], not (null o) ] ++
    [ emit "ROWS " <> b | Just (MSSQLWindowFrameBoundsSyntax b) <- [bounds] ]

instance IsSql2003WindowFrameBoundsSyntax MSSQLWindowFrameBoundsSyntax where
  type Sql2003WindowFrameBoundsBoundSyntax MSSQLWindowFrameBoundsSyntax = MSSQLWindowFrameBoundSyntax
  fromToBoundSyntax (MSSQLWindowFrameBoundSyntax from) Nothing =
    MSSQLWindowFrameBoundsSyntax (from "PRECEDING")
  fromToBoundSyntax (MSSQLWindowFrameBoundSyntax from) (Just (MSSQLWindowFrameBoundSyntax to)) =
    MSSQLWindowFrameBoundsSyntax (emit "BETWEEN " <> from "PRECEDING" <> emit " AND " <> to "FOLLOWING")

instance IsSql2003WindowFrameBoundSyntax MSSQLWindowFrameBoundSyntax where
  unboundedSyntax = MSSQLWindowFrameBoundSyntax $ \w -> emit ("UNBOUNDED " <> w)
  nrowsBoundSyntax 0 = MSSQLWindowFrameBoundSyntax $ \_ -> emit "CURRENT ROW"
  nrowsBoundSyntax n = MSSQLWindowFrameBoundSyntax $ \w -> emit (T.pack (show n) <> " " <> w)

instance IsCustomSqlSyntax MSSQLExpressionSyntax where
  newtype CustomSqlSyntax MSSQLExpressionSyntax =
    MSSQLCustomExpressionSyntax { fromMSSQLCustomExpression :: MSSQLSyntax }
    deriving (Semigroup, Monoid)
  customExprSyntax = value . fromMSSQLCustomExpression
  renderSyntax = MSSQLCustomExpressionSyntax . pv

instance IsString (CustomSqlSyntax MSSQLExpressionSyntax) where
  fromString = MSSQLCustomExpressionSyntax . emit . T.pack

-- * Values

newtype MSSQLValueSyntax = MSSQLValueSyntax { fromMSSQLValue :: MSSQLSyntax }

paramValue :: ToParam a => T.Text -> a -> MSSQLValueSyntax
paramValue lit x = MSSQLValueSyntax (emitValue (MSSQLValue (toParamValue x) lit))

showT :: Show a => a -> T.Text
showT = T.pack . show

-- | An integer that may not fit in @int@: a literal @bigint@ (or @decimal@).
intLiteral :: Integer -> T.Text
intLiteral i
  | i >= -2147483648 && i <= 2147483647 = showT i
  | i >= -9223372036854775808 && i <= 9223372036854775807 = "CAST(" <> showT i <> " AS bigint)"
  | otherwise = "CAST(" <> showT i <> " AS decimal(38, 0))"

-- | A @N'...'@ value.
textValue :: T.Text -> MSSQLValueSyntax
textValue t = paramValue ("N'" <> mssqlEscape t <> "'") t

instance HasSqlValueSyntax MSSQLValueSyntax Int8 where
  sqlValueSyntax i = paramValue (showT i) (fromIntegral i :: Int16)
instance HasSqlValueSyntax MSSQLValueSyntax Int16 where
  sqlValueSyntax i = paramValue (showT i) i
instance HasSqlValueSyntax MSSQLValueSyntax Int32 where
  sqlValueSyntax i = paramValue (showT i) i
instance HasSqlValueSyntax MSSQLValueSyntax Int64 where
  sqlValueSyntax i = paramValue (intLiteral (toInteger i)) i
instance HasSqlValueSyntax MSSQLValueSyntax Word8 where
  sqlValueSyntax i = paramValue (showT i) i
instance HasSqlValueSyntax MSSQLValueSyntax Word16 where
  sqlValueSyntax i = paramValue (showT i) (fromIntegral i :: Int32)
instance HasSqlValueSyntax MSSQLValueSyntax Word32 where
  sqlValueSyntax i = paramValue (intLiteral (toInteger i)) (fromIntegral i :: Int64)
instance HasSqlValueSyntax MSSQLValueSyntax Word64 where
  sqlValueSyntax i
    | i <= fromIntegral (maxBound :: Int64) = paramValue (intLiteral (toInteger i)) (fromIntegral i :: Int64)
    | otherwise = scientificValue (fromIntegral i)
instance HasSqlValueSyntax MSSQLValueSyntax Integer where
  sqlValueSyntax i
    | i >= toInteger (minBound :: Int64) && i <= toInteger (maxBound :: Int64) = paramValue (intLiteral i) (fromIntegral i :: Int64)
    | otherwise = scientificValue (fromIntegral i)
instance TypeError (PreferExplicitSize Int Int32) => HasSqlValueSyntax MSSQLValueSyntax Int where
  sqlValueSyntax i = paramValue (intLiteral (toInteger i)) (fromIntegral i :: Int64)
instance TypeError (PreferExplicitSize Word Word32) => HasSqlValueSyntax MSSQLValueSyntax Word where
  sqlValueSyntax i = paramValue (intLiteral (toInteger i)) (fromIntegral i :: Int64)

instance HasSqlValueSyntax MSSQLValueSyntax Bool where
  sqlValueSyntax b = paramValue (if b then "CAST(1 AS bit)" else "CAST(0 AS bit)") b

instance HasSqlValueSyntax MSSQLValueSyntax Double where
  sqlValueSyntax d = paramValue ("CAST(" <> showT d <> " AS float)") d
instance HasSqlValueSyntax MSSQLValueSyntax Float where
  sqlValueSyntax d = paramValue ("CAST(" <> showT d <> " AS real)") d

instance HasSqlValueSyntax MSSQLValueSyntax Scientific where
  sqlValueSyntax = scientificValue

instance HasResolution a => HasSqlValueSyntax MSSQLValueSyntax (Fixed a) where
  sqlValueSyntax f =
    let s = round (logBase 10 (fromInteger (resolution (Proxy :: Proxy a))) :: Double) :: Int
    in paramValue ("CAST(" <> showT f <> " AS decimal(38, " <> showT s <> "))") f

-- | A @decimal(p, s)@ value with the smallest precision and scale that hold
-- it; numbers that need more than 38 digits are sent as @float@.
--
-- The type is kept small because SQL Server gives every row of a @VALUES@
-- list (and every branch of a @UNION@) one type: with @decimal(38, 10)@ and
-- @decimal(38, 1)@ it would choose @decimal(38, 1)@, dropping digits of the
-- first value, while @decimal(30, 10)@ and @decimal(1, 1)@ give
-- @decimal(30, 10)@.
scientificValue :: Scientific -> MSSQLValueSyntax
scientificValue x
  | prec <= 38 =
      MSSQLValueSyntax $ emitValue $
        MSSQLValue (ParamValue (TIDecimalN (fromIntegral prec) (fromIntegral scale)) (Just (LB.pack bytes)))
                   ("CAST(" <> T.pack (formatScientific Fixed Nothing x) <> " AS decimal("
                    <> showT prec <> ", " <> showT scale <> "))")
  | otherwise = sqlValueSyntax (toRealFloat x :: Double)
  where
    e = base10Exponent x
    c = coefficient x
    scale = max 0 (negate e)
    n = if e >= 0 then c * 10 ^ e else c
    prec = maximum [1, scale, length (show (abs n))]
    len | prec <= 9 = 4
        | prec <= 19 = 8
        | prec <= 28 = 12
        | otherwise = 16 :: Int
    bytes = (if n < 0 then 0 else 1) : le len (abs n)
    le 0 _ = []
    le k i = fromIntegral (i `mod` 256) : le (k - 1) (i `div` 256)

instance HasSqlValueSyntax MSSQLValueSyntax T.Text where
  sqlValueSyntax = textValue
instance HasSqlValueSyntax MSSQLValueSyntax TL.Text where
  sqlValueSyntax = textValue . TL.toStrict
instance HasSqlValueSyntax MSSQLValueSyntax String where
  sqlValueSyntax = textValue . T.pack
instance HasSqlValueSyntax MSSQLValueSyntax Char where
  sqlValueSyntax = textValue . T.singleton

instance HasSqlValueSyntax MSSQLValueSyntax B.ByteString where
  sqlValueSyntax b = paramValue ("0x" <> T.pack (concatMap hex (B.unpack b))) b
    where hex w = let h = showHex w "" in if length h == 1 then '0' : h else h
instance HasSqlValueSyntax MSSQLValueSyntax LB.ByteString where
  sqlValueSyntax = sqlValueSyntax . LB.toStrict

instance HasSqlValueSyntax MSSQLValueSyntax Day where
  sqlValueSyntax d = paramValue (castLit "date" (formatTime defaultTimeLocale "%0Y-%m-%d" d)) d
instance HasSqlValueSyntax MSSQLValueSyntax TimeOfDay where
  sqlValueSyntax t = paramValue (castLit "time(7)" (formatTime defaultTimeLocale "%T%Q" t)) t
instance HasSqlValueSyntax MSSQLValueSyntax LocalTime where
  sqlValueSyntax t = paramValue (castLit "datetime2(7)" (formatTime defaultTimeLocale "%0Y-%m-%d %T%Q" t)) t
-- | Sent as @datetime2(7)@ in UTC.
instance HasSqlValueSyntax MSSQLValueSyntax UTCTime where
  sqlValueSyntax t = paramValue (castLit "datetime2(7)" (formatTime defaultTimeLocale "%0Y-%m-%d %T%Q" t)) t
instance HasSqlValueSyntax MSSQLValueSyntax ZonedTime where
  sqlValueSyntax t = paramValue (castLit "datetimeoffset(7)" (formatTime defaultTimeLocale "%0Y-%m-%d %T%Q %Ez" t)) t

instance HasSqlValueSyntax MSSQLValueSyntax UUID.UUID where
  sqlValueSyntax u = paramValue (castLit "uniqueidentifier" (UUID.toString u)) u

castLit :: T.Text -> String -> T.Text
castLit ty s = "CAST('" <> T.pack s <> "' AS " <> ty <> ")"

instance HasSqlValueSyntax MSSQLValueSyntax SqlNull where
  sqlValueSyntax _ = MSSQLValueSyntax (emit "NULL")

instance HasSqlValueSyntax MSSQLValueSyntax x => HasSqlValueSyntax MSSQLValueSyntax (Maybe x) where
  sqlValueSyntax (Just x) = sqlValueSyntax x
  sqlValueSyntax Nothing = sqlValueSyntax SqlNull

-- * Data types

-- | A column type: its T-SQL, and its serialized form (beam-migrate).
data MSSQLDataTypeSyntax = MSSQLDataTypeSyntax
  { fromMSSQLDataType       :: MSSQLSyntax
  , mssqlDataTypeSerialized :: BeamSerializedDataType
  }

-- | Types are equal when they are written the same, ignoring case: the
-- types read from the catalog are compared with the types of a schema.
instance Eq MSSQLDataTypeSyntax where
  a == b = dataTypeKey a == dataTypeKey b
instance Hashable MSSQLDataTypeSyntax where
  hashWithSalt s = hashWithSalt s . dataTypeKey

dataTypeKey :: MSSQLDataTypeSyntax -> T.Text
dataTypeKey = T.toCaseFold . renderLiteral . fromMSSQLDataType
instance Show MSSQLDataTypeSyntax where
  show = show . fromMSSQLDataType
instance Sql92DisplaySyntax MSSQLDataTypeSyntax where
  displaySyntax = displaySyntax . fromMSSQLDataType
instance Sql92SerializableDataTypeSyntax MSSQLDataTypeSyntax where
  serializeDataType = fromBeamSerializedDataType . mssqlDataTypeSerialized

-- | Types are created with their tables.
instance HasDataTypeCreatedCheck MSSQLDataTypeSyntax where
  dataTypeHasBeenCreated _ _ = True

-- | A SQL Server type given by its T-SQL, e.g. @mssqlDataType "money"@.
mssqlDataType :: T.Text -> MSSQLDataTypeSyntax
mssqlDataType t = MSSQLDataTypeSyntax (emit t)
  (BeamSerializedDataType (beamSerializeJSON "mssql" (object [ "custom" .= t ])))

dt :: T.Text -> BeamSerializedDataType -> MSSQLDataTypeSyntax
dt t = MSSQLDataTypeSyntax (emit t)

lenOrMax :: Maybe Word -> T.Text
lenOrMax = maybe "(MAX)" (\p -> "(" <> showT p <> ")")

-- | Each type is written in full (@DATETIME2(7)@, @DECIMAL(18, 0)@,
-- @NCHAR(1)@), as SQL Server reports it, so that a schema can be compared
-- with the database.
instance IsSql92DataTypeSyntax MSSQLDataTypeSyntax where
  domainType nm = MSSQLDataTypeSyntax (quotedIdentifier nm) (domainType nm)
  -- Text is Unicode: CHAR and VARCHAR are NCHAR and NVARCHAR. VARCHAR with
  -- no length is NVARCHAR(MAX) (in T-SQL it would be one character).
  charType p cs = dt ("NCHAR" <> lenOr1 p) (charType p cs)
  varCharType p cs = dt ("NVARCHAR" <> lenOrMax p) (varCharType p cs)
  nationalCharType p = dt ("NCHAR" <> lenOr1 p) (nationalCharType p)
  nationalVarCharType p = dt ("NVARCHAR" <> lenOrMax p) (nationalVarCharType p)
  bitType p = dt "BIT" (bitType p)
  varBitType p = dt ("VARBINARY" <> lenOrMax p) (varBitType p)
  numericType p = dt ("NUMERIC" <> numPrec p) (numericType p)
  decimalType p = dt ("DECIMAL" <> numPrec p) (decimalType p)
  intType = dt "INT" intType
  smallIntType = dt "SMALLINT" smallIntType
  -- FLOAT(1) to FLOAT(24) is REAL.
  floatType (Just p) | p <= 24 = dt "REAL" (floatType (Just p))
  floatType p = dt "FLOAT" (floatType p)
  doubleType = dt "FLOAT" doubleType
  realType = dt "REAL" realType
  dateType = dt "DATE" dateType
  timeType p tz = dt ("TIME" <> fracPrec p) (timeType p tz)
  timestampType p False = dt ("DATETIME2" <> fracPrec p) (timestampType p False)
  timestampType p True = dt ("DATETIMEOFFSET" <> fracPrec p) (timestampType p True)

-- | The digits of fractional seconds: 7 by default.
fracPrec :: Maybe Word -> T.Text
fracPrec p = "(" <> showT (fromMaybe 7 p) <> ")"

lenOr1 :: Maybe Word -> T.Text
lenOr1 p = "(" <> showT (fromMaybe 1 p) <> ")"

-- | Precision and scale: 18 and 0 by default.
numPrec :: Maybe (Word, Maybe Word) -> T.Text
numPrec p = let (n, s) = maybe (18, 0) (\(n', s') -> (n', fromMaybe 0 s')) p
            in "(" <> showT n <> ", " <> showT s <> ")"

instance IsSql99DataTypeSyntax MSSQLDataTypeSyntax where
  characterLargeObjectType = dt "NVARCHAR(MAX)" characterLargeObjectType
  binaryLargeObjectType = dt "VARBINARY(MAX)" binaryLargeObjectType
  booleanType = dt "BIT" booleanType
  arrayType _ _ = unsupported "array types"
  rowType _ = unsupported "row types"

instance IsSql2003BinaryAndVarBinaryDataTypeSyntax MSSQLDataTypeSyntax where
  binaryType p = dt ("BINARY" <> lenOr1 p) (binaryType p)
  varBinaryType p = dt ("VARBINARY" <> lenOrMax p) (varBinaryType p)

instance IsSql2008BigIntDataTypeSyntax MSSQLDataTypeSyntax where
  bigIntType = dt "BIGINT" bigIntType

-- | @INT IDENTITY(1,1)@ / @BIGINT IDENTITY(1,1)@ (beam-migrate 'genericSerial').
mssqlIdentityType, mssqlBigIdentityType :: MSSQLDataTypeSyntax
mssqlIdentityType = dt "INT IDENTITY(1,1)" (BeamSerializedDataType (beamSerializeJSON "mssql" "identity"))
mssqlBigIdentityType = dt "BIGINT IDENTITY(1,1)" (BeamSerializedDataType (beamSerializeJSON "mssql" "bigidentity"))

mssqlNVarCharMax, mssqlVarBinaryMax, mssqlUniqueIdentifierType :: MSSQLDataTypeSyntax
mssqlNVarCharMax = varCharType Nothing Nothing
mssqlVarBinaryMax = varBinaryType Nothing
mssqlUniqueIdentifierType = mssqlDataType "UNIQUEIDENTIFIER"

mssqlDateTime2Type, mssqlDateTimeOffsetType :: MSSQLDataTypeSyntax
mssqlDateTime2Type = timestampType Nothing False
mssqlDateTimeOffsetType = timestampType Nothing True

-- * DDL

newtype MSSQLCreateTableSyntax = MSSQLCreateTableSyntax { fromMSSQLCreateTable :: MSSQLSyntax }
newtype MSSQLDropTableSyntax = MSSQLDropTableSyntax { fromMSSQLDropTable :: MSSQLSyntax }
newtype MSSQLAlterTableSyntax = MSSQLAlterTableSyntax { fromMSSQLAlterTable :: MSSQLSyntax }
-- | An action, given the table.
newtype MSSQLAlterTableActionSyntax = MSSQLAlterTableActionSyntax (MSSQLTableNameSyntax -> MSSQLSyntax)
-- | @NOT NULL@ or @NULL@.
newtype MSSQLAlterColumnActionSyntax = MSSQLAlterColumnActionSyntax Bool
data MSSQLTableOptionsSyntax = MSSQLTableOptionsSyntax

instance IsSql92DdlCommandSyntax MSSQLCommandSyntax where
  type Sql92DdlCommandCreateTableSyntax MSSQLCommandSyntax = MSSQLCreateTableSyntax
  type Sql92DdlCommandAlterTableSyntax MSSQLCommandSyntax = MSSQLAlterTableSyntax
  type Sql92DdlCommandDropTableSyntax MSSQLCommandSyntax = MSSQLDropTableSyntax
  createTableCmd = MSSQLCommandDdl . fromMSSQLCreateTable
  alterTableCmd = MSSQLCommandDdl . fromMSSQLAlterTable
  dropTableCmd = MSSQLCommandDdl . fromMSSQLDropTable

instance IsSql92CreateTableSyntax MSSQLCreateTableSyntax where
  type Sql92CreateTableTableNameSyntax MSSQLCreateTableSyntax = MSSQLTableNameSyntax
  type Sql92CreateTableColumnSchemaSyntax MSSQLCreateTableSyntax = MSSQLColumnSchemaSyntax
  type Sql92CreateTableTableConstraintSyntax MSSQLCreateTableSyntax = MSSQLTableConstraintSyntax
  type Sql92CreateTableOptionsSyntax MSSQLCreateTableSyntax = MSSQLTableOptionsSyntax
  createTableSyntax _ nm cols constraints = MSSQLCreateTableSyntax $
    emit "CREATE TABLE " <> renderTableName nm <> emit " " <>
    parens (commas ([ quotedIdentifier c <> emit " " <> fromMSSQLColumnSchema s | (c, s) <- cols ] ++
                    map fromMSSQLTableConstraint constraints))

instance IsSql92DropTableSyntax MSSQLDropTableSyntax where
  type Sql92DropTableTableNameSyntax MSSQLDropTableSyntax = MSSQLTableNameSyntax
  dropTableSyntax nm = MSSQLDropTableSyntax (emit "DROP TABLE " <> renderTableName nm)

instance IsSql92AlterTableSyntax MSSQLAlterTableSyntax where
  type Sql92AlterTableTableNameSyntax MSSQLAlterTableSyntax = MSSQLTableNameSyntax
  type Sql92AlterTableAlterTableActionSyntax MSSQLAlterTableSyntax = MSSQLAlterTableActionSyntax
  alterTableSyntax nm (MSSQLAlterTableActionSyntax f) = MSSQLAlterTableSyntax (f nm)

instance IsSql92AlterTableActionSyntax MSSQLAlterTableActionSyntax where
  type Sql92AlterTableAlterColumnActionSyntax MSSQLAlterTableActionSyntax = MSSQLAlterColumnActionSyntax
  type Sql92AlterTableColumnSchemaSyntax MSSQLAlterTableActionSyntax = MSSQLColumnSchemaSyntax

  -- ALTER COLUMN needs the column type: it is read from the catalog.
  alterColumnSyntax col (MSSQLAlterColumnActionSyntax notNull) = MSSQLAlterTableActionSyntax $ \tbl ->
    emit "DECLARE @t__ nvarchar(300) = " <> columnTypeQuery tbl col <> emit "; " <>
    emit "DECLARE @s__ nvarchar(max) = N'ALTER TABLE " <> emit (mssqlEscape (tableNameText tbl)) <>
    emit " ALTER COLUMN " <> emit (mssqlEscape (quoteIdent col)) <> emit " ' + @t__ + N'" <>
    emit (if notNull then " NOT NULL" else " NULL") <> emit "'; EXEC sp_executesql @s__"
  addColumnSyntax col schema = MSSQLAlterTableActionSyntax $ \tbl ->
    emit "ALTER TABLE " <> renderTableName tbl <> emit " ADD " <> quotedIdentifier col <> emit " " <>
    fromMSSQLColumnSchema schema
  dropColumnSyntax col = MSSQLAlterTableActionSyntax $ \tbl ->
    emit "ALTER TABLE " <> renderTableName tbl <> emit " DROP COLUMN " <> quotedIdentifier col
  renameTableToSyntax new = MSSQLAlterTableActionSyntax $ \tbl ->
    emit "EXEC sp_rename N'" <> emit (mssqlEscape (tableNameText tbl)) <> emit "', N'" <> emit (mssqlEscape new) <> emit "'"
  renameColumnToSyntax old new = MSSQLAlterTableActionSyntax $ \tbl ->
    emit "EXEC sp_rename N'" <> emit (mssqlEscape (tableNameText tbl <> "." <> quoteIdent old)) <>
    emit "', N'" <> emit (mssqlEscape new) <> emit "', N'COLUMN'"

-- | A query for the T-SQL type of a column (e.g. @nvarchar(20)@).
columnTypeQuery :: MSSQLTableNameSyntax -> T.Text -> MSSQLSyntax
columnTypeQuery tbl col = emit $
  "(SELECT CASE WHEN ty.name IN (N'varchar', N'char', N'varbinary', N'binary') " <>
    "THEN ty.name + N'(' + CASE WHEN c.max_length = -1 THEN N'max' ELSE CAST(c.max_length AS nvarchar(10)) END + N')' " <>
  "WHEN ty.name IN (N'nvarchar', N'nchar') " <>
    "THEN ty.name + N'(' + CASE WHEN c.max_length = -1 THEN N'max' ELSE CAST(c.max_length / 2 AS nvarchar(10)) END + N')' " <>
  "WHEN ty.name IN (N'decimal', N'numeric') " <>
    "THEN ty.name + N'(' + CAST(c.precision AS nvarchar(10)) + N', ' + CAST(c.scale AS nvarchar(10)) + N')' " <>
  "WHEN ty.name IN (N'datetime2', N'time', N'datetimeoffset') " <>
    "THEN ty.name + N'(' + CAST(c.scale AS nvarchar(10)) + N')' " <>
  "ELSE ty.name END " <>
  "FROM sys.columns c JOIN sys.types ty ON ty.user_type_id = c.user_type_id " <>
  "WHERE c.object_id = OBJECT_ID(N'" <> mssqlEscape (tableNameText tbl) <> "') AND c.name = N'" <> mssqlEscape col <> "')"

instance IsSql92AlterColumnActionSyntax MSSQLAlterColumnActionSyntax where
  setNotNullSyntax = MSSQLAlterColumnActionSyntax True
  setNullSyntax = MSSQLAlterColumnActionSyntax False

data MSSQLColumnSchemaSyntax = MSSQLColumnSchemaSyntax { fromMSSQLColumnSchema :: MSSQLSyntax }
  deriving (Eq, Show, Generic)
instance Hashable MSSQLColumnSchemaSyntax
instance Sql92DisplaySyntax MSSQLColumnSchemaSyntax where
  displaySyntax = displaySyntax . fromMSSQLColumnSchema

instance IsSql92ColumnSchemaSyntax MSSQLColumnSchemaSyntax where
  type Sql92ColumnSchemaColumnTypeSyntax MSSQLColumnSchemaSyntax = MSSQLDataTypeSyntax
  type Sql92ColumnSchemaExpressionSyntax MSSQLColumnSchemaSyntax = MSSQLExpressionSyntax
  type Sql92ColumnSchemaColumnConstraintDefinitionSyntax MSSQLColumnSchemaSyntax = MSSQLColumnConstraintDefinitionSyntax
  columnSchemaSyntax ty def constraints collation = MSSQLColumnSchemaSyntax $
    fromMSSQLDataType ty <>
    maybe mempty (\c -> emit " COLLATE " <> emit c) collation <>
    maybe mempty (\d -> emit " DEFAULT " <> parens (valueSyntax d)) def <>
    foldMap (\c -> emit " " <> fromMSSQLColumnConstraintDefinition c) constraints

data MSSQLColumnConstraintDefinitionSyntax = MSSQLColumnConstraintDefinitionSyntax
  { fromMSSQLColumnConstraintDefinition :: MSSQLSyntax
  , mssqlColumnConstraintDefinitionSerialized :: BeamSerializedConstraintDefinition
  }
instance Eq MSSQLColumnConstraintDefinitionSyntax where
  a == b = fromMSSQLColumnConstraintDefinition a == fromMSSQLColumnConstraintDefinition b
instance Hashable MSSQLColumnConstraintDefinitionSyntax where
  hashWithSalt s = hashWithSalt s . fromMSSQLColumnConstraintDefinition
instance Show MSSQLColumnConstraintDefinitionSyntax where
  show = show . fromMSSQLColumnConstraintDefinition
instance Sql92DisplaySyntax MSSQLColumnConstraintDefinitionSyntax where
  displaySyntax = displaySyntax . fromMSSQLColumnConstraintDefinition
instance Sql92SerializableConstraintDefinitionSyntax MSSQLColumnConstraintDefinitionSyntax where
  serializeConstraint = fromBeamSerializedConstraintDefinition . mssqlColumnConstraintDefinitionSerialized

instance IsSql92ColumnConstraintDefinitionSyntax MSSQLColumnConstraintDefinitionSyntax where
  type Sql92ColumnConstraintDefinitionConstraintSyntax MSSQLColumnConstraintDefinitionSyntax = MSSQLColumnConstraintSyntax
  type Sql92ColumnConstraintDefinitionAttributesSyntax MSSQLColumnConstraintDefinitionSyntax = SqlConstraintAttributesBuilder
  -- SQL Server has no deferrable constraints: the attributes are ignored.
  constraintDefinitionSyntax nm (MSSQLColumnConstraintSyntax s ser) attrs =
    MSSQLColumnConstraintDefinitionSyntax
      (maybe mempty (\n -> emit "CONSTRAINT " <> quotedIdentifier n <> emit " ") nm <> s)
      (constraintDefinitionSyntax nm ser (fmap sqlConstraintAttributesSerialized attrs))

data MSSQLColumnConstraintSyntax = MSSQLColumnConstraintSyntax
  { fromMSSQLColumnConstraint :: MSSQLSyntax
  , mssqlColumnConstraintSerialized :: BeamSerializedConstraint
  }

instance IsSql92ColumnConstraintSyntax MSSQLColumnConstraintSyntax where
  type Sql92ColumnConstraintMatchTypeSyntax MSSQLColumnConstraintSyntax = MSSQLMatchTypeSyntax
  type Sql92ColumnConstraintReferentialActionSyntax MSSQLColumnConstraintSyntax = MSSQLReferentialActionSyntax
  type Sql92ColumnConstraintExpressionSyntax MSSQLColumnConstraintSyntax = MSSQLExpressionSyntax

  notNullConstraintSyntax = MSSQLColumnConstraintSyntax (emit "NOT NULL") notNullConstraintSyntax
  uniqueColumnConstraintSyntax = MSSQLColumnConstraintSyntax (emit "UNIQUE") uniqueColumnConstraintSyntax
  primaryKeyColumnConstraintSyntax = MSSQLColumnConstraintSyntax (emit "PRIMARY KEY") primaryKeyColumnConstraintSyntax
  checkColumnConstraintSyntax e =
    MSSQLColumnConstraintSyntax (emit "CHECK " <> parens (predSyntax e))
      (checkColumnConstraintSyntax (BeamSerializedExpression (renderLiteral (predSyntax e))))
  referencesConstraintSyntax tbl cols _match onUpdate onDelete =
    MSSQLColumnConstraintSyntax
      (emit "REFERENCES " <> quotedIdentifier tbl <> parens (commas (map quotedIdentifier cols)) <>
       maybe mempty (\a -> emit " ON UPDATE " <> fromMSSQLReferentialAction a) onUpdate <>
       maybe mempty (\a -> emit " ON DELETE " <> fromMSSQLReferentialAction a) onDelete)
      (referencesConstraintSyntax tbl cols Nothing
         (mssqlReferentialActionSerialized <$> onUpdate) (mssqlReferentialActionSerialized <$> onDelete))

data MSSQLMatchTypeSyntax = MSSQLMatchTypeSyntax
instance IsSql92MatchTypeSyntax MSSQLMatchTypeSyntax where
  fullMatchSyntax = MSSQLMatchTypeSyntax
  partialMatchSyntax = MSSQLMatchTypeSyntax

data MSSQLReferentialActionSyntax = MSSQLReferentialActionSyntax
  { fromMSSQLReferentialAction :: MSSQLSyntax
  , mssqlReferentialActionSerialized :: BeamSerializedReferentialAction
  }
instance IsSql92ReferentialActionSyntax MSSQLReferentialActionSyntax where
  referentialActionCascadeSyntax = MSSQLReferentialActionSyntax (emit "CASCADE") referentialActionCascadeSyntax
  referentialActionSetNullSyntax = MSSQLReferentialActionSyntax (emit "SET NULL") referentialActionSetNullSyntax
  referentialActionSetDefaultSyntax = MSSQLReferentialActionSyntax (emit "SET DEFAULT") referentialActionSetDefaultSyntax
  referentialActionNoActionSyntax = MSSQLReferentialActionSyntax (emit "NO ACTION") referentialActionNoActionSyntax

newtype MSSQLTableConstraintSyntax = MSSQLTableConstraintSyntax { fromMSSQLTableConstraint :: MSSQLSyntax }

instance IsSql92TableConstraintSyntax MSSQLTableConstraintSyntax where
  primaryKeyConstraintSyntax cols = MSSQLTableConstraintSyntax $
    emit "PRIMARY KEY " <> parens (commas (map quotedIdentifier (NE.toList cols)))
  foreignKeyConstraintSyntax local refTbl refCols onUpdate onDelete = MSSQLTableConstraintSyntax $
    emit "FOREIGN KEY " <> parens (commas (map quotedIdentifier (NE.toList local))) <>
    emit " REFERENCES " <> quotedIdentifier refTbl <> parens (commas (map quotedIdentifier (NE.toList refCols))) <>
    emit " ON UPDATE " <> fkAction onUpdate <> emit " ON DELETE " <> fkAction onDelete
    where
      fkAction ForeignKeyActionCascade = emit "CASCADE"
      fkAction ForeignKeyActionSetNull = emit "SET NULL"
      fkAction ForeignKeyActionSetDefault = emit "SET DEFAULT"
      fkAction ForeignKeyActionRestrict = emit "NO ACTION"
      fkAction ForeignKeyNoAction = emit "NO ACTION"

-- Schemas

newtype MSSQLSchemaNameSyntax = MSSQLSchemaNameSyntax T.Text
newtype MSSQLCreateSchemaSyntax = MSSQLCreateSchemaSyntax MSSQLSyntax
newtype MSSQLDropSchemaSyntax = MSSQLDropSchemaSyntax MSSQLSyntax

instance IsSql92SchemaNameSyntax MSSQLSchemaNameSyntax where
  schemaName = MSSQLSchemaNameSyntax

instance IsSql92CreateSchemaSyntax MSSQLCreateSchemaSyntax where
  type Sql92CreateSchemaSchemaNameSyntax MSSQLCreateSchemaSyntax = MSSQLSchemaNameSyntax
  createSchemaSyntax (MSSQLSchemaNameSyntax s) = MSSQLCreateSchemaSyntax (emit "CREATE SCHEMA " <> quotedIdentifier s)

instance IsSql92DropSchemaSyntax MSSQLDropSchemaSyntax where
  type Sql92DropSchemaSchemaNameSyntax MSSQLDropSchemaSyntax = MSSQLSchemaNameSyntax
  dropSchemaSyntax (MSSQLSchemaNameSyntax s) = MSSQLDropSchemaSyntax (emit "DROP SCHEMA " <> quotedIdentifier s)

instance IsSql92DdlSchemaCommandSyntax MSSQLCommandSyntax where
  type Sql92DdlCommandCreateSchemaSyntax MSSQLCommandSyntax = MSSQLCreateSchemaSyntax
  type Sql92DdlCommandDropSchemaSyntax MSSQLCommandSyntax = MSSQLDropSchemaSyntax
  createSchemaCmd (MSSQLCreateSchemaSyntax s) = MSSQLCommandDdl s
  dropSchemaCmd (MSSQLDropSchemaSyntax s) = MSSQLCommandDdl s

-- Indexes

newtype MSSQLIndexOptions = MSSQLIndexOptions { mssqlIndexUnique :: Bool }
  deriving (Show, Eq, Hashable)

instance IsSql92CreateDropIndexSyntax MSSQLCommandSyntax where
  type Sql92CreateIndexOptionsSyntax MSSQLCommandSyntax = MSSQLIndexOptions
  defaultIndexOptions = MSSQLIndexOptions False
  createIndexCmd nm tbl cols opts = MSSQLCommandDdl $
    emit (if mssqlIndexUnique opts then "CREATE UNIQUE INDEX " else "CREATE INDEX ") <>
    quotedIdentifier nm <> emit " ON " <> renderTableName tbl <> emit " " <>
    parens (commas (map quotedIdentifier (NE.toList cols)))
  -- DROP INDEX needs the table: it is looked up by the index name.
  dropIndexCmd nm = MSSQLCommandDdl $ emit $
    "DECLARE @s__ nvarchar(max) = (SELECT TOP (1) N'DROP INDEX ' + QUOTENAME(i.name) + N' ON ' + " <>
    "QUOTENAME(SCHEMA_NAME(o.schema_id)) + N'.' + QUOTENAME(o.name) " <>
    "FROM sys.indexes i JOIN sys.objects o ON o.object_id = i.object_id " <>
    "WHERE i.name = N'" <> mssqlEscape nm <> "' AND o.is_ms_shipped = 0); EXEC sp_executesql @s__"
  serializeIndexOptions opts = object [ "unique" .= mssqlIndexUnique opts ]
  deserializeIndexOptions = withObject "MSSQLIndexOptions" $ \v -> MSSQLIndexOptions <$> v .: "unique"

instance IsSql92UniqueIndexSyntax MSSQLCommandSyntax where
  setUniqueIndexOptions u opts = opts { mssqlIndexUnique = u }
  indexIsUnique = mssqlIndexUnique
