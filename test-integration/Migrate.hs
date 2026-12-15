{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | beam-migrate against a real SQL Server.
module Migrate (spec) where

import           Control.Arrow ((>>>))
import           Control.Monad (forM_)
import qualified Data.ByteString as B
import qualified Data.HashSet as HS
import           Data.Int
import qualified Data.List.NonEmpty as NE
import           Data.Scientific (Scientific)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time
import qualified Data.UUID.Types as UUID
import           Data.Word
import           Test.Hspec

import           Database.Beam
import           Database.Beam.Backend.SQL (SqlSerial (..))
import           Database.Beam.Migrate hiding (migrateScript)
import qualified Database.Beam.Migrate.Backend as Tool
import           Database.Beam.Migrate.Simple hiding (migrateScript)
import           Database.Beam.MSSQL
import           Database.Beam.MSSQL.Migrate
import qualified Database.Beam.MSSQL.Migrate as MM
import           Database.MSSQLServer.Connection (Connection)
import           Database.MSSQLServer.Query (sql, query_)

data AuthorT f = Author
  { _authorId    :: C f (SqlSerial Int32)
  , _authorName  :: C f Text
  , _authorEmail :: C f (Maybe Text)
  } deriving (Generic, Beamable)
instance Table AuthorT where
  data PrimaryKey AuthorT f = AuthorId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = AuthorId . _authorId

-- | A column of each type with a default SQL type.
data BookT f = Book
  { _bookId        :: C f (SqlSerial Int32)
  , _bookAuthor    :: PrimaryKey AuthorT f
  , _bookTitle     :: C f Text
  , _bookPrice     :: C f Scientific
  , _bookPages     :: C f Int16
  , _bookSold      :: C f Int64
  , _bookRating    :: C f Word8
  , _bookScore     :: C f Double
  , _bookWeight    :: C f Float
  , _bookAvailable :: C f Bool
  , _bookPublished :: C f Day
  , _bookUpdated   :: C f LocalTime
  , _bookOpens     :: C f TimeOfDay
  , _bookGuid      :: C f UUID.UUID
  , _bookCover     :: C f (Maybe B.ByteString)
  } deriving (Generic, Beamable)
instance Table BookT where
  data PrimaryKey BookT f = BookId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = BookId . _bookId

data LibDb f = LibDb
  { _authors :: f (TableEntity AuthorT)
  , _books   :: f (TableEntity BookT)
  } deriving (Generic, Database be)

libDb :: CheckedDatabaseSettings MSSQL LibDb
libDb = defaultMigratableDbSettings `withDbModification` dbModification
  { _authors = modifyCheckedTable (const "bmm_authors") checkedTableModification
  , _books = modifyCheckedTable (const "bmm_books") checkedTableModification
      -- (NVARCHAR(MAX), the type of Text, cannot be a key of an index)
      <> addTableIndex "bmm_books_guid" mssqlUniqueIndex
           (\b -> selectorColumnName _bookGuid b NE.:| [])
      <> addTableIndex "bmm_books_published" mssqlIndex
           (\b -> selectorColumnName _bookPublished b NE.:| [selectorColumnName _bookPages b])
      <> addTableForeignKey (_authors libDb)
           (\b -> selectorColumnName (\b' -> let AuthorId x = _bookAuthor b' in x) b NE.:| [])
           primaryKeyColumns ForeignKeyNoAction ForeignKeyActionCascade
  }

-- | 'LibDb' with a new nullable column.
data AuthorV2T f = AuthorV2
  { _a2Id    :: C f (SqlSerial Int32)
  , _a2Name  :: C f Text
  , _a2Email :: C f (Maybe Text)
  , _a2Born  :: C f (Maybe Day)
  } deriving (Generic, Beamable)
instance Table AuthorV2T where
  data PrimaryKey AuthorV2T f = AuthorV2Id (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = AuthorV2Id . _a2Id

data LibDbV2 f = LibDbV2
  { _authorsV2 :: f (TableEntity AuthorV2T)
  } deriving (Generic, Database be)

libDbV2 :: CheckedDatabaseSettings MSSQL LibDbV2
libDbV2 = defaultMigratableDbSettings `withDbModification` dbModification
  { _authorsV2 = modifyCheckedTable (const "bmm_authors") checkedTableModification
      { _a2Id = "id", _a2Name = "name", _a2Email = "email", _a2Born = "born" }
  }

-- | A table made by explicit migration steps.
data StepT f = Step
  { _stepId   :: C f Int32
  , _stepName :: C f Text
  , _stepNote :: C f (Maybe Text)
  } deriving (Generic, Beamable)
instance Table StepT where
  data PrimaryKey StepT f = StepId (C f Int32) deriving (Generic, Beamable)
  primaryKey = StepId . _stepId

newtype StepDb f = StepDb { _steps :: f (TableEntity StepT) } deriving (Generic, Database be)

-- | 'StepT' after 'stepV2'.
data Step2T f = Step2
  { _step2Id    :: C f Int32
  , _step2Label :: C f Text
  , _step2Count :: C f Int32
  } deriving (Generic, Beamable)
instance Table Step2T where
  data PrimaryKey Step2T f = Step2Id (C f Int32) deriving (Generic, Beamable)
  primaryKey = Step2Id . _step2Id

newtype Step2Db f = Step2Db { _steps2 :: f (TableEntity Step2T) } deriving (Generic, Database be)

stepV1 :: Migration MSSQL (CheckedDatabaseSettings MSSQL StepDb)
stepV1 = StepDb <$> createTable "bmm_steps"
  (Step (field "id" int notNull) (field "name" (varchar (Just 50)) notNull) (field "note" (maybeType nvarcharMax)))

-- | Rename a column, add one with a default, drop one, rename the table.
stepV2 :: CheckedDatabaseSettings MSSQL StepDb -> Migration MSSQL (CheckedDatabaseSettings MSSQL Step2Db)
stepV2 db = Step2Db <$> alterTable (_steps db) (\s -> do
  label <- renameColumnTo "label" (_stepName s)
  count <- addColumn (field "count" int notNull (defaultTo_ (val_ 0)))
  dropColumn (_stepNote s)
  renameTableTo "bmm_steps2" (Step2 (_stepId s) label count))

steps :: MigrationSteps MSSQL () (CheckedDatabaseSettings MSSQL Step2Db)
steps = migrationStep "create" (const stepV1) >>> migrationStep "alter" stepV2

-- | 'libDb' with a nullable name and a NOT NULL email.
data AuthorV3T f = AuthorV3
  { _a3Id    :: C f (SqlSerial Int32)
  , _a3Name  :: C f (Maybe Text)
  , _a3Email :: C f Text
  } deriving (Generic, Beamable)
instance Table AuthorV3T where
  data PrimaryKey AuthorV3T f = AuthorV3Id (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = AuthorV3Id . _a3Id

newtype LibDbV3 f = LibDbV3 { _authorsV3 :: f (TableEntity AuthorV3T) } deriving (Generic, Database be)

libDbV3 :: CheckedDatabaseSettings MSSQL LibDbV3
libDbV3 = defaultMigratableDbSettings `withDbModification` dbModification
  { _authorsV3 = modifyCheckedTable (const "bmm_authors") checkedTableModification
      { _a3Id = "id", _a3Name = "name", _a3Email = "email" }
  }

dropAll :: Connection -> IO ()
dropAll conn = forM_ ["bmm_books", "bmm_authors", "bmm_steps", "bmm_steps2"] $ \t ->
  sql conn ("IF OBJECT_ID(N'" <> t <> "') IS NOT NULL DROP TABLE " <> t) :: IO ()

-- | Columns of a table: name, type, nullable.
columnsOf :: Connection -> Text -> IO [(Text, Text, Bool)]
columnsOf conn t = query_ conn
  ("SELECT c.name, ty.name, c.is_nullable FROM sys.columns c JOIN sys.types ty ON ty.user_type_id = c.user_type_id \
   \WHERE c.object_id = OBJECT_ID(N'" <> t <> "') ORDER BY c.column_id")

-- | Predicates about the tables of these tests.
ours :: HS.HashSet SomeDatabasePredicate -> [SomeDatabasePredicate]
ours = filter (T.isInfixOf "bmm_" . T.pack . show) . HS.toList

-- | The tests, given a connection string for the same database.
spec :: String -> Connection -> (forall a. MSSQLM a -> IO a) -> Spec
spec connStr conn run = describe "beam-migrate" $ before_ (dropAll conn) $ do
  it "creates a schema with autoMigrate and verifies it" $ do
    run (autoMigrate migrationBackend libDb)
    run (verifySchema migrationBackend libDb) >>= \r -> case r of
      VerificationSucceeded -> pure ()
      VerificationFailed ps -> expectationFailure ("missing: " ++ show ps)
    map (\(n, t, _) -> (n, t)) <$> columnsOf conn "bmm_books" `shouldReturn`
      [ ("id", "int"), ("author__id", "int"), ("title", "nvarchar"), ("price", "numeric"), ("pages", "smallint")
      , ("sold", "bigint"), ("rating", "tinyint"), ("score", "float"), ("weight", "real"), ("available", "bit")
      , ("published", "date"), ("updated", "datetime2"), ("opens", "time"), ("guid", "uniqueidentifier"), ("cover", "varbinary") ]

  it "reads back exactly the predicates of the schema" $ do
    run (autoMigrate migrationBackend libDb)
    r <- run (checkSchema migrationBackend libDb ignoreAll)
    ours (missingPredicates r) `shouldBe` []
    ours (unexpectedPredicates r) `shouldBe` []

  it "finds nothing to do on an up-to-date database" $ do
    run (autoMigrate migrationBackend libDb)
    fmap length <$> simpleMigration run' migrationBackend () libDb `shouldReturn` Just 0

  it "adds a column" $ do
    run (autoMigrate migrationBackend libDb)
    sql conn "DROP TABLE bmm_books" :: IO ()
    run (autoMigrate migrationBackend libDbV2)
    run (verifySchema migrationBackend libDbV2) >>= \r -> case r of
      VerificationSucceeded -> pure ()
      VerificationFailed ps -> expectationFailure ("missing: " ++ show ps)
    columnsOf conn "bmm_authors" `shouldReturn`
      [("id", "int", False), ("name", "nvarchar", False), ("email", "nvarchar", True), ("born", "date", True)]

  it "refuses to drop data" $ do
    run (autoMigrate migrationBackend libDbV2)
    run (autoMigrate migrationBackend libDb) `shouldThrow` anyException

  it "runs migration steps" $ do
    _ <- run (runMigrationSteps 0 (Just 1) steps (\_ _ -> executeMigration runNoReturn))
    columnsOf conn "bmm_steps" `shouldReturn` [("id", "int", False), ("name", "nvarchar", False), ("note", "nvarchar", True)]
    _ <- run (runMigrationSteps 1 Nothing steps (\_ _ -> executeMigration runNoReturn))
    columnsOf conn "bmm_steps" `shouldReturn` []
    columnsOf conn "bmm_steps2" `shouldReturn` [("id", "int", False), ("label", "nvarchar", False), ("count", "int", False)]

  it "reads and writes the table renamed by renameTableTo (haskell-beam/beam#833)" $ do
    db <- run (runMigrationSteps 0 Nothing steps (\_ _ -> executeMigration runNoReturn))
    run (verifySchema migrationBackend db) >>= \r -> case r of
      VerificationSucceeded -> pure ()
      VerificationFailed ps -> expectationFailure ("missing: " ++ show ps)
    let t = _steps2 (unCheckDatabase db)
    run (runInsert (insert t (insertValues [Step2 1 "one" 2])))
    rs <- run (runSelectReturningList (select (all_ t)))
    map (\x -> (_step2Id x, _step2Label x, _step2Count x)) rs `shouldBe` [(1, "one", 2)]

  it "drops a table" $ do
    run (executeMigration runNoReturn (stepV1 >>= \db -> dropTable (_steps db)))
    columnsOf conn "bmm_steps" `shouldReturn` []

  it "changes NULL and NOT NULL" $ do
    run (autoMigrate migrationBackend libDbV2)
    Just cmds <- simpleMigration run' migrationBackend () libDbV3
    length cmds `shouldBe` 3
    mapM_ (run . runNoReturn) cmds
    columnsOf conn "bmm_authors" `shouldReturn` [("id", "int", False), ("name", "nvarchar", True), ("email", "nvarchar", False)]
    run (verifySchema migrationBackend libDbV3) >>= \r -> case r of
      VerificationSucceeded -> pure ()
      VerificationFailed ps -> expectationFailure ("missing: " ++ show ps)

  it "writes a script" $ do
    let script = T.concat (MM.migrateScript (migrationStep "create" (const stepV1)))
    script `shouldSatisfy` T.isInfixOf "CREATE TABLE [bmm_steps]"
    script `shouldSatisfy` T.isInfixOf "\nGO\n"

  it "generates Haskell for the database" $ do
    run (autoMigrate migrationBackend libDb)
    hs <- run (haskellSchema migrationBackend)
    hs `shouldSatisfy` ("bmm_books" `T.isInfixOf`) . T.pack

  it "connects with a connection string" $ do
    c <- Tool.backendConnect migrationBackend connStr
    r <- Tool.backendRun c (run'' (autoMigrate migrationBackend libDb >> verifySchema migrationBackend libDb))
    Tool.backendClose c
    case r of
      Right VerificationSucceeded -> pure ()
      other -> expectationFailure (either id show other)
    Tool.backendConnect migrationBackend "Server=localhost;Bogus=1" `shouldThrow` anyException
  where
    run' :: forall a. () -> MSSQLM a -> IO a
    run' () = run
    run'' :: MSSQLM a -> MSSQLM a
    run'' = id
