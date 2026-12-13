{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The 'MSSQL' backend and the 'MSSQLM' monad.
module Database.Beam.MSSQL.Connection
  ( MSSQL (..)
  , MSSQLM (..)
  , runBeamMSSQL
  , runBeamMSSQLDebug
  , runBeamMSSQLWith

    -- * Rows
  , parseRow

    -- * Upsert
  , SqlConflictTarget (..)
  , SqlConflictAction (..)
  ) where

import           Control.Exception (throwIO)
import           Control.Monad (forM)
import           Control.Monad.Free.Church (runF)
import           Control.Monad.IO.Class (MonadIO (..))
import           Control.Monad.Reader (ReaderT (..), ask, runReaderT)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import           Data.Fixed (Fixed, HasResolution)
import           Data.Int
import           Data.IORef
import           Data.Proxy (Proxy (..))
import           Data.Scientific (Scientific, fromFloatDigits, scientific, floatingOrInteger)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import           Data.Time (Day, LocalTime, TimeOfDay, UTCTime, ZonedTime)
import           Data.Typeable (Typeable, typeRep)
import qualified Data.UUID.Types as UUID
import           Data.Word
import           GHC.TypeLits (TypeError)

import           Database.Beam.Backend
import           Database.Beam.Backend.Internal.Compat (PreferExplicitSize)
import           Database.Beam.Backend.SQL.BeamExtensions
                   ( MonadBeamInsertReturning (..), MonadBeamUpdateReturning (..)
                   , MonadBeamDeleteReturning (..), BeamHasInsertOnConflict (..) )
import           Database.Beam.Migrate.Generics (HasDefaultSqlDataType (..))
import           Database.Beam.Migrate.SQL (BeamMigrateOnlySqlBackend, FieldReturnType (..))
import qualified Database.Beam.Migrate.SQL as Migrate
import           Database.Beam.Migrate.SQL.BeamExtensions (BeamSqlBackendHasSerial (..))
import           Database.Beam.Query
                   ( HasQBuilder (..), HasSqlEqualityCheck, HasSqlQuantifiedEqualityCheck
                   , HasSqlInTable (..), DataType (..), SqlInsert (..), SqlInsertValues (..)
                   , SqlUpdate (..), SqlDelete (..) )
import           Database.Beam.Query.Internal
import           Database.Beam.Query.SQL92 (buildSql92Query')
import           Database.Beam.Schema.Tables
                   ( Beamable, Columnar' (..), DatabaseEntity (..), DatabaseEntityDescriptor (..)
                   , TableEntity, TableField (..), TableSettings, changeBeamRep, allBeamValues )

import           Database.MSSQLServer.Connection (Connection)
import           Database.MSSQLServer.Query
                   ( FromField (..), queryMultiple, nextResultSet, nextRow )
import           Database.MSSQLServer.Query.Param (Param (..))
import           Database.Tds.Message (TypeInfo (..), RawBytes, MetaColumnData (..))

import           Database.Beam.MSSQL.Syntax

-- | The SQL Server backend.
data MSSQL = MSSQL

instance BeamBackend MSSQL where
  type BackendFromField MSSQL = FromField

instance BeamSqlBackend MSSQL
type instance BeamSqlBackendSyntax MSSQL = MSSQLCommandSyntax

instance HasQBuilder MSSQL where
  buildSqlQuery = buildSql92Query' True

-- | @IN@ on rows is written with @EXISTS@ (see 'inE').
instance HasSqlInTable MSSQL

instance BeamSqlBackendIsString MSSQL T.Text
instance BeamSqlBackendIsString MSSQL String

instance BeamMigrateOnlySqlBackend MSSQL

-- * The monad

-- | Runs beam statements on a connection.
newtype MSSQLM a = MSSQLM { runMSSQLM :: ReaderT (T.Text -> IO (), Connection) IO a }
  deriving (Functor, Applicative, Monad, MonadIO, MonadFail)

-- | Run beam statements on a connection.
runBeamMSSQL :: Connection -> MSSQLM a -> IO a
runBeamMSSQL = runBeamMSSQLWith (\_ -> pure ())

-- | 'runBeamMSSQL' that prints each statement and its parameters.
runBeamMSSQLDebug :: (String -> IO ()) -> Connection -> MSSQLM a -> IO a
runBeamMSSQLDebug logger = runBeamMSSQLWith (logger . T.unpack)

-- | 'runBeamMSSQL' with a logger for the statements.
runBeamMSSQLWith :: (T.Text -> IO ()) -> Connection -> MSSQLM a -> IO a
runBeamMSSQLWith logger conn (MSSQLM m) = runReaderT m (logger, conn)

-- | Statement text and parameters of a statement.
prepare :: Bool -> MSSQLSyntax -> (T.Text, [Param])
prepare True s = renderParameterized s
prepare False s = (renderLiteral s, [])

logStatement :: (T.Text -> IO ()) -> T.Text -> [Param] -> IO ()
logStatement logger sql ps =
  logger (sql <> if null ps then "" else "\n-- With values: " <> T.pack (show [ (n, v) | Param n _ v <- ps ]))

-- | Run a statement; the rows of its first result set.
runStatement :: (T.Text -> IO ()) -> Connection -> Bool -> MSSQLSyntax
             -> ((IO (Maybe [(TypeInfo, RawBytes)])) -> IO a) -> IO a
runStatement logger conn params s k = do
  let (sql, ps) = prepare params s
  logStatement logger sql ps
  queryMultiple conn sql ps $ \rs -> do
    m <- nextResultSet rs
    case m of
      Nothing -> k (pure Nothing)
      Just mcds -> do
        done <- newIORef False
        let tis = [ ti | MetaColumnData _ _ ti _ _ <- mcds ]
            next = readIORef done >>= \case
              True -> pure Nothing
              False -> nextRow rs >>= \case
                Nothing -> writeIORef done True >> pure Nothing
                Just vs -> pure (Just (zip tis vs))
        k next

instance MonadBeam MSSQL MSSQLM where
  runNoReturn cmd = MSSQLM $ do
    (logger, conn) <- ask
    liftIO $ mapM_ (\(p, s) -> runStatement logger conn p s (\_ -> pure ())) (fromMSSQLCommand cmd)

  runReturningMany cmd action = MSSQLM $ do
    env@(logger, conn) <- ask
    let run next = runReaderT (runMSSQLM (action (MSSQLM (liftIO (next >>= traverse decode))))) env
    case fromMSSQLCommand cmd of
      [(p, s)] -> liftIO (runStatement logger conn p s run)
      stmts -> liftIO $ do
        -- several statements: their rows are read first
        rows <- concat <$> forM stmts (\(p, s) -> runStatement logger conn p s collect)
        ref <- newIORef rows
        run (atomicModifyIORef' ref (\case [] -> ([], Nothing); r : rs -> (rs, Just r)))
    where
      decode r = either throwIO pure (parseRow r)

collect :: IO (Maybe a) -> IO [a]
collect next = go []
  where go acc = next >>= maybe (pure (reverse acc)) (\x -> go (x : acc))

-- | Read a row with 'fromBackendRow'.
parseRow :: forall a. FromBackendRow MSSQL a => [(TypeInfo, RawBytes)] -> Either BeamRowReadError a
parseRow cols = fst <$> runParser fromBackendRow (0, cols)

type ParseState = (Int, [(TypeInfo, RawBytes)])

runParser :: FromBackendRowM MSSQL x -> ParseState -> Either BeamRowReadError (x, ParseState)
runParser (FromBackendRowM f) = runF f (\x st -> Right (x, st)) step

step :: FromBackendRowF MSSQL (ParseState -> Either BeamRowReadError r) -> ParseState -> Either BeamRowReadError r
step (ParseOneField (next :: b -> ParseState -> Either BeamRowReadError r)) (i, cols) =
  case cols of
    [] -> Left (BeamRowReadError (Just i) (ColumnNotEnoughColumns i))
    (ti, rb) : rest -> case fromField ti rb :: Either String b of
      Right x -> next x (i + 1, rest)
      Left msg -> Left $ BeamRowReadError (Just i) $ case rb of
        Nothing -> ColumnUnexpectedNull
        Just _ -> ColumnTypeMismatch (show (typeRep (Proxy :: Proxy b))) (show ti) msg
step (Alt a b next) st =
  case runParser a st of
    Right (x, st') -> next x st'
    Left ea -> case runParser b st of
      Right (x, st') -> next x st'
      Left _ -> Left ea
step (FailParseWith e) _ = Left e

-- * Values read from rows

instance FromBackendRow MSSQL Bool
instance FromBackendRow MSSQL Double
instance FromBackendRow MSSQL Float
instance FromBackendRow MSSQL Int16
instance FromBackendRow MSSQL Int32
instance FromBackendRow MSSQL Int64
instance FromBackendRow MSSQL Word8
instance FromBackendRow MSSQL T.Text
instance FromBackendRow MSSQL TL.Text
instance FromBackendRow MSSQL B.ByteString
instance FromBackendRow MSSQL LB.ByteString
instance FromBackendRow MSSQL UTCTime
instance FromBackendRow MSSQL LocalTime
instance FromBackendRow MSSQL ZonedTime
instance FromBackendRow MSSQL Day
instance FromBackendRow MSSQL TimeOfDay
instance FromBackendRow MSSQL UUID.UUID
instance (HasResolution a, Typeable a) => FromBackendRow MSSQL (Fixed a)

instance FromBackendRow MSSQL Int8 where
  fromBackendRow = fromIntegral <$> (fromBackendRow :: FromBackendRowM MSSQL Int16)
instance FromBackendRow MSSQL Word16 where
  fromBackendRow = fromIntegral <$> (fromBackendRow :: FromBackendRowM MSSQL Int32)
instance FromBackendRow MSSQL Word32 where
  fromBackendRow = fromIntegral <$> (fromBackendRow :: FromBackendRowM MSSQL Int64)
instance FromBackendRow MSSQL Word64 where
  fromBackendRow = fromIntegral <$> (fromBackendRow :: FromBackendRowM MSSQL Integer)
instance TypeError (PreferExplicitSize Int Int32) => FromBackendRow MSSQL Int where
  fromBackendRow = fromIntegral <$> (fromBackendRow :: FromBackendRowM MSSQL Int64)
instance TypeError (PreferExplicitSize Word Word32) => FromBackendRow MSSQL Word where
  fromBackendRow = fromIntegral <$> (fromBackendRow :: FromBackendRowM MSSQL Int64)

instance FromBackendRow MSSQL Char where
  fromBackendRow = do
    t <- fromBackendRow
    case T.uncons t of
      Just (c, _) -> pure c
      Nothing -> fail "Need a string of length one for Char"

-- | A NULL.
newtype NullField = NullField ()
instance FromField NullField where
  fromField _ Nothing = Right (NullField ())
  fromField _ _ = Left "not NULL"

instance FromBackendRow MSSQL SqlNull where
  fromBackendRow = SqlNull <$ (parseOneField :: FromBackendRowM MSSQL NullField)

-- | A number: @decimal@, @numeric@, an integer, @float@ or @money@.
newtype ScientificField = ScientificField Scientific
instance FromField ScientificField where
  fromField _ Nothing = Left "unexpected NULL (use Maybe)"
  fromField ti rb@(Just bs) = ScientificField <$> case ti of
    TIDecimalN _ s -> decimal s
    TINumericN _ s -> decimal s
    TIFlt4 -> fromFloatDigits <$> (fromField ti rb :: Either String Double)
    TIFlt8 -> fromFloatDigits <$> (fromField ti rb :: Either String Double)
    TIFltN4 -> fromFloatDigits <$> (fromField ti rb :: Either String Double)
    TIFltN8 -> fromFloatDigits <$> (fromField ti rb :: Either String Double)
    _ -> (fromInteger <$> (fromField ti rb :: Either String Integer))
    where
      decimal s = case LB.unpack bs of
        sign : ds ->
          let n = foldr (\d acc -> acc * 256 + toInteger d) 0 ds
          in Right (scientific (if sign == 0 then negate n else n) (negate (fromIntegral s)))
        [] -> Left "empty decimal"

instance FromBackendRow MSSQL Scientific where
  fromBackendRow = (\(ScientificField x) -> x) <$> parseOneField

-- | An integer column, or a @decimal@ / @numeric@ with no fraction (as written
-- for 'Integer' and 'Word64' values beyond the range of @bigint@).
instance FromBackendRow MSSQL Integer where
  fromBackendRow = do
    x <- fromBackendRow
    case floatingOrInteger (x :: Scientific) :: Either Double Integer of
      Right n -> pure n
      Left _ -> fail ("Not an integer: " ++ show x)

-- * Equality

instance HasSqlEqualityCheck MSSQL Bool
instance HasSqlQuantifiedEqualityCheck MSSQL Bool
instance HasSqlEqualityCheck MSSQL Double
instance HasSqlQuantifiedEqualityCheck MSSQL Double
instance HasSqlEqualityCheck MSSQL Float
instance HasSqlQuantifiedEqualityCheck MSSQL Float
instance HasSqlEqualityCheck MSSQL Int8
instance HasSqlQuantifiedEqualityCheck MSSQL Int8
instance HasSqlEqualityCheck MSSQL Int16
instance HasSqlQuantifiedEqualityCheck MSSQL Int16
instance HasSqlEqualityCheck MSSQL Int32
instance HasSqlQuantifiedEqualityCheck MSSQL Int32
instance HasSqlEqualityCheck MSSQL Int64
instance HasSqlQuantifiedEqualityCheck MSSQL Int64
instance HasSqlEqualityCheck MSSQL Integer
instance HasSqlQuantifiedEqualityCheck MSSQL Integer
instance HasSqlEqualityCheck MSSQL Word8
instance HasSqlQuantifiedEqualityCheck MSSQL Word8
instance HasSqlEqualityCheck MSSQL Word16
instance HasSqlQuantifiedEqualityCheck MSSQL Word16
instance HasSqlEqualityCheck MSSQL Word32
instance HasSqlQuantifiedEqualityCheck MSSQL Word32
instance HasSqlEqualityCheck MSSQL Word64
instance HasSqlQuantifiedEqualityCheck MSSQL Word64
instance HasSqlEqualityCheck MSSQL Scientific
instance HasSqlQuantifiedEqualityCheck MSSQL Scientific
instance HasResolution a => HasSqlEqualityCheck MSSQL (Fixed a)
instance HasResolution a => HasSqlQuantifiedEqualityCheck MSSQL (Fixed a)
instance HasSqlEqualityCheck MSSQL T.Text
instance HasSqlQuantifiedEqualityCheck MSSQL T.Text
instance HasSqlEqualityCheck MSSQL TL.Text
instance HasSqlQuantifiedEqualityCheck MSSQL TL.Text
instance HasSqlEqualityCheck MSSQL String
instance HasSqlQuantifiedEqualityCheck MSSQL String
instance HasSqlEqualityCheck MSSQL Char
instance HasSqlQuantifiedEqualityCheck MSSQL Char
instance HasSqlEqualityCheck MSSQL B.ByteString
instance HasSqlQuantifiedEqualityCheck MSSQL B.ByteString
instance HasSqlEqualityCheck MSSQL LB.ByteString
instance HasSqlQuantifiedEqualityCheck MSSQL LB.ByteString
instance HasSqlEqualityCheck MSSQL UTCTime
instance HasSqlQuantifiedEqualityCheck MSSQL UTCTime
instance HasSqlEqualityCheck MSSQL LocalTime
instance HasSqlQuantifiedEqualityCheck MSSQL LocalTime
instance HasSqlEqualityCheck MSSQL ZonedTime
instance HasSqlQuantifiedEqualityCheck MSSQL ZonedTime
instance HasSqlEqualityCheck MSSQL Day
instance HasSqlQuantifiedEqualityCheck MSSQL Day
instance HasSqlEqualityCheck MSSQL TimeOfDay
instance HasSqlQuantifiedEqualityCheck MSSQL TimeOfDay
instance HasSqlEqualityCheck MSSQL UUID.UUID
instance HasSqlQuantifiedEqualityCheck MSSQL UUID.UUID
instance TypeError (PreferExplicitSize Int Int32) => HasSqlEqualityCheck MSSQL Int
instance TypeError (PreferExplicitSize Int Int32) => HasSqlQuantifiedEqualityCheck MSSQL Int
instance TypeError (PreferExplicitSize Word Word32) => HasSqlEqualityCheck MSSQL Word
instance TypeError (PreferExplicitSize Word Word32) => HasSqlQuantifiedEqualityCheck MSSQL Word

-- * beam-migrate types

instance HasDefaultSqlDataType MSSQL B.ByteString where
  defaultSqlDataType _ _ _ = mssqlVarBinaryMax
instance HasDefaultSqlDataType MSSQL LB.ByteString where
  defaultSqlDataType _ _ _ = mssqlVarBinaryMax
instance HasDefaultSqlDataType MSSQL LocalTime where
  defaultSqlDataType _ _ _ = mssqlDateTime2Type
instance HasDefaultSqlDataType MSSQL UTCTime where
  defaultSqlDataType _ _ _ = mssqlDateTime2Type
instance HasDefaultSqlDataType MSSQL ZonedTime where
  defaultSqlDataType _ _ _ = mssqlDateTimeOffsetType
instance HasDefaultSqlDataType MSSQL UUID.UUID where
  defaultSqlDataType _ _ _ = mssqlUniqueIdentifierType
instance HasDefaultSqlDataType MSSQL Int8 where
  defaultSqlDataType _ _ _ = smallIntType
instance HasDefaultSqlDataType MSSQL Word8 where
  defaultSqlDataType _ _ _ = mssqlDataType "TINYINT"
instance HasDefaultSqlDataType MSSQL Float where
  defaultSqlDataType _ _ _ = realType

-- | Integer types that can be @IDENTITY@ columns.
class HasDefaultSqlDataType MSSQL a => IsMSSQLIdentityType a where
  identityType :: Proxy a -> MSSQLDataTypeSyntax
instance IsMSSQLIdentityType Int32 where identityType _ = mssqlIdentityType
instance IsMSSQLIdentityType Int64 where identityType _ = mssqlBigIdentityType

instance IsMSSQLIdentityType a => HasDefaultSqlDataType MSSQL (SqlSerial a) where
  defaultSqlDataType _ be embedded
    | embedded = defaultSqlDataType (Proxy :: Proxy a) be embedded
    | otherwise = identityType (Proxy :: Proxy a)

-- | A field type that has a default (an @IDENTITY@ column).
data MSSQLHasDefault = MSSQLHasDefault
instance FieldReturnType 'True 'False MSSQL resTy a =>
         FieldReturnType 'False 'False MSSQL resTy (MSSQLHasDefault -> a) where
  field' _ _ nm ty _ collation constraints MSSQLHasDefault =
    field' (Proxy @'True) (Proxy @'False) nm ty Nothing collation constraints

instance IsMSSQLIdentityType n => BeamSqlBackendHasSerial n MSSQL where
  genericSerial nm = Migrate.field nm (DataType (identityType (Proxy :: Proxy n))) MSSQLHasDefault

-- * INSERT / UPDATE / DELETE with OUTPUT

-- | @OUTPUT INSERTED.[a], ...@ for a projection of the table.
outputClause :: forall table a. (Beamable table, Projectible MSSQL a)
             => T.Text -> TableSettings table -> (table (QExpr MSSQL ()) -> a) -> MSSQLSyntax
outputClause prefix tblSettings mkProjection =
  commas (map valueSyntax (project (Proxy @MSSQL) (mkProjection fields) "t"))
  where
    fields = changeBeamRep (\(Columnar' fd) ->
      Columnar' (QExpr (pure (fieldE (qualifiedField prefix (_fieldName fd)))))) tblSettings

instance MonadBeamInsertReturning MSSQL MSSQLM where
  runInsertReturningListWith SqlInsertNoRows _ = pure []
  runInsertReturningListWith (SqlInsert tblSettings ins) mkProjection =
    concat <$> mapM (runReturningList . MSSQLCommandSyntax)
                    (formatInsert (Just (outputClause "INSERTED" tblSettings mkProjection)) ins)

instance MonadBeamUpdateReturning MSSQL MSSQLM where
  runUpdateReturningListWith SqlIdentityUpdate _ = pure []
  runUpdateReturningListWith (SqlUpdate tblSettings upd) mkProjection =
    runReturningList $ MSSQLCommandSyntax $
      formatUpdate (Just (outputClause "INSERTED" tblSettings mkProjection)) upd

instance MonadBeamDeleteReturning MSSQL MSSQLM where
  runDeleteReturningListWith (SqlDelete tblSettings del) mkProjection =
    runReturningList $ MSSQLCommandSyntax $
      formatDelete (Just (outputClause "DELETED" tblSettings mkProjection)) del

-- * Upsert (MERGE)

instance BeamHasInsertOnConflict MSSQL where
  -- | The conflict condition, given the target table and the new row.
  newtype SqlConflictTarget MSSQL table = MSSQLConflictTarget
    { unMSSQLConflictTarget :: Maybe (table (QExpr MSSQL QInternal) -> table (QExpr MSSQL QInternal) -> MSSQLSyntax) }
  newtype SqlConflictAction MSSQL table = MSSQLConflictAction
    { unMSSQLConflictAction :: forall s. table (QField s) -> table (QExpr MSSQL s) -> Maybe MSSQLSyntax }

  insertOnConflict (DatabaseEntity dt) values target action = case values of
    SqlInsertValuesEmpty -> SqlInsertNoRows
    SqlInsertValues vs -> SqlInsert (dbTableSettings dt) (insertWithConflict dt vs target action)

  anyConflict = MSSQLConflictTarget Nothing
  conflictingFields mkProj = MSSQLConflictTarget $ Just $ \tgt new ->
    sepBy' " AND " [ parens (valueSyntax a) <> emit " = " <> parens (valueSyntax b)
                   | (a, b) <- zip (project (Proxy @MSSQL) (mkProj tgt) "t")
                                   (project (Proxy @MSSQL) (mkProj new) "t") ]
  conflictingFieldsWhere mkProj mkWhere = MSSQLConflictTarget $ Just $ \tgt new ->
    let eqs = maybe (error "conflictingFields") id (unMSSQLConflictTarget (conflictingFields mkProj))
        QExpr w = mkWhere tgt
    in parens (eqs tgt new) <> emit " AND " <> parens (predSyntax (w "t"))

  onConflictDoNothing = MSSQLConflictAction $ \_ _ -> Nothing
  onConflictUpdateSet mkAssignments = MSSQLConflictAction $ \tbl new ->
    Just (emit "WHEN MATCHED THEN UPDATE SET " <> assignments (mkAssignments tbl new))
  onConflictUpdateSetWhere mkAssignments mkWhere = MSSQLConflictAction $ \tbl new ->
    let QExpr w = mkWhere tbl new
    in Just (emit "WHEN MATCHED AND " <> parens (predSyntax (w "t")) <>
             emit " THEN UPDATE SET " <> assignments (mkAssignments tbl new))

insertWithConflict :: forall table. Beamable table
                   => DatabaseEntityDescriptor MSSQL (TableEntity table) -> MSSQLInsertValuesSyntax
                   -> SqlConflictTarget MSSQL table -> SqlConflictAction MSSQL table -> MSSQLInsertSyntax
insertWithConflict dt vs (MSSQLConflictTarget mtgt) (MSSQLConflictAction act) =
  MSSQLInsertSyntax (tableNameFromEntity dt) fieldNames vs (Just (MSSQLOnConflictSyntax on (act (qfields "target") (exprs "excluded"))))
  where
    settings = dbTableSettings dt
    fieldNames = allBeamValues (\(Columnar' fd) -> _fieldName fd) settings
    qfields :: forall s. T.Text -> table (QField s)
    qfields alias = changeBeamRep (\(Columnar' fd) -> Columnar' (QField True alias (_fieldName fd))) settings
    exprs :: forall s. T.Text -> table (QExpr MSSQL s)
    exprs alias = changeBeamRep (\(Columnar' fd) ->
      Columnar' (QExpr (pure (fieldE (qualifiedField alias (_fieldName fd)))))) settings
    on = case mtgt of
      Nothing -> error "beam-mssql: anyConflict is not supported (MERGE needs the columns of the conflict)"
      Just f -> f (exprs "target") (exprs "excluded")

assignments :: QAssignment MSSQL s -> MSSQLSyntax
assignments (QAssignment as) =
  commas [ fromMSSQLFieldName f <> emit " = " <> valueSyntax e | (f, e) <- as ]

sepBy' :: T.Text -> [MSSQLSyntax] -> MSSQLSyntax
sepBy' _ [] = emit "1 = 1"
sepBy' s (x : xs) = x <> foldMap (emit s <>) xs
