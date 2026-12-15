{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-missing-signatures -Wno-unused-top-binds -Wno-orphans -Wno-type-defaults #-}

-- | Tests against a real SQL Server. Settings from the environment:
-- MSSQL_HOST (skipped when unset), MSSQL_PORT, MSSQL_USER, MSSQL_PASSWORD,
-- MSSQL_DATABASE, MSSQL_CA_FILE (validate the server certificate with this
-- CA; otherwise the certificate is trusted), BEAM_DEBUG (print statements).
module Main (main) where

import           Control.Exception (SomeException, try)
import           Control.Monad (forM_)
import           Data.Int
import           Data.List (sort)
import           Data.Maybe (fromMaybe, isNothing, isJust)
import           Data.Scientific (Scientific)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as B
import           Data.Time
import qualified Data.UUID.Types as UUID
import           Data.Word
import           System.Environment (lookupEnv)
import           System.Exit (exitSuccess)
import           Test.Hspec

import qualified Migrate

import           Database.Beam
import           Database.Beam.Backend.SQL (BeamRowReadError (..), ColumnParseError (..), BeamSqlBackendCanSerialize)
import           Database.Beam.Backend.SQL.BeamExtensions
import           Database.Beam.MSSQL
import           Database.Beam.Query.Internal (unsafeRetype)
import           Database.MSSQLServer.Connection
import           Database.MSSQLServer.Query (SqlError (..), sql, withTransaction)


-- * Schema

data UserT f = User
  { _userId     :: C f (SqlSerial Int32)
  , _userName   :: C f Text
  , _userEmail  :: C f Text
  , _userAge    :: C f (Maybe Int32)
  , _userActive :: C f Bool
  } deriving (Generic, Beamable)
type User = UserT Identity
deriving instance Show User
deriving instance Eq User
instance Table UserT where
  data PrimaryKey UserT f = UserId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = UserId . _userId
deriving instance Show (PrimaryKey UserT Identity)
deriving instance Eq (PrimaryKey UserT Identity)
deriving instance Show (PrimaryKey UserT (Nullable Identity))
deriving instance Eq (PrimaryKey UserT (Nullable Identity))

data PostT f = Post
  { _postId     :: C f (SqlSerial Int32)
  , _postAuthor :: PrimaryKey UserT f
  , _postTitle  :: C f Text
  , _postScore  :: C f Double
  , _postEditor :: PrimaryKey UserT (Nullable f)
  } deriving (Generic, Beamable)
type Post = PostT Identity
deriving instance Show Post
deriving instance Eq Post
instance Table PostT where
  data PrimaryKey PostT f = PostId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = PostId . _postId

-- | Every supported type.
data TypesT f = Types
  { _tId       :: C f Int32
  , _tInt8     :: C f Int8
  , _tInt16    :: C f Int16
  , _tInt64    :: C f Int64
  , _tWord8    :: C f Word8
  , _tWord16   :: C f Word16
  , _tWord32   :: C f Word32
  , _tWord64   :: C f Word64
  , _tDouble   :: C f Double
  , _tFloat    :: C f Float
  , _tDecimal  :: C f Scientific
  , _tBool     :: C f Bool
  , _tText     :: C f Text
  , _tBytes    :: C f B.ByteString
  , _tDay      :: C f Day
  , _tTime     :: C f TimeOfDay
  , _tLocal    :: C f LocalTime
  , _tUtc      :: C f UTCTime
  , _tZoned    :: C f ZonedTime
  , _tUuid     :: C f UUID.UUID
  , _tMaybe    :: C f (Maybe Text)
  } deriving (Generic, Beamable)
type Types = TypesT Identity
deriving instance Show Types
instance Table TypesT where
  data PrimaryKey TypesT f = TypesId (C f Int32) deriving (Generic, Beamable)
  primaryKey = TypesId . _tId

-- | A table with a composite key.
data PairT f = Pair
  { _pairA :: C f Int32
  , _pairB :: C f Text
  , _pairV :: C f Int32
  } deriving (Generic, Beamable)
type Pair = PairT Identity
deriving instance Show Pair
deriving instance Eq Pair
instance Table PairT where
  data PrimaryKey PairT f = PairKey (C f Int32) (C f Text) deriving (Generic, Beamable)
  primaryKey p = PairKey (_pairA p) (_pairB p)

-- | A tree, for recursive CTEs.
data NodeT f = Node
  { _nodeId     :: C f Int32
  , _nodeParent :: C f (Maybe Int32)
  , _nodeLabel  :: C f Text
  } deriving (Generic, Beamable)
type Node = NodeT Identity
deriving instance Show Node
instance Table NodeT where
  data PrimaryKey NodeT f = NodeId (C f Int32) deriving (Generic, Beamable)
  primaryKey = NodeId . _nodeId

data TestDb f = TestDb
  { _users :: f (TableEntity UserT)
  , _posts :: f (TableEntity PostT)
  , _types :: f (TableEntity TypesT)
  , _pairs :: f (TableEntity PairT)
  , _nodes :: f (TableEntity NodeT)
  } deriving (Generic, Database be)

testDb :: DatabaseSettings be TestDb
testDb = defaultDbSettings `withDbModification` dbModification
  { _users = setEntityName "bm_users"
  , _posts = setEntityName "bm_posts" <> modifyTableFields tableModification
      { _postAuthor = UserId "author_id", _postEditor = UserId "editor_id" }
  , _types = setEntityName "bm_types"
  , _pairs = setEntityName "bm_pairs"
  , _nodes = setEntityName "bm_nodes"
  }

schemaSql :: [Text]
schemaSql =
  [ "IF OBJECT_ID(N'bm_posts') IS NOT NULL DROP TABLE bm_posts"
  , "IF OBJECT_ID(N'bm_users') IS NOT NULL DROP TABLE bm_users"
  , "IF OBJECT_ID(N'bm_types') IS NOT NULL DROP TABLE bm_types"
  , "IF OBJECT_ID(N'bm_pairs') IS NOT NULL DROP TABLE bm_pairs"
  , "IF OBJECT_ID(N'bm_nodes') IS NOT NULL DROP TABLE bm_nodes"
  , "CREATE TABLE bm_users (id INT IDENTITY(1,1) PRIMARY KEY, name NVARCHAR(100) NOT NULL, \
    \email NVARCHAR(200) NOT NULL DEFAULT N'none', age INT NULL, active BIT NOT NULL DEFAULT 1)"
  , "CREATE TABLE bm_posts (id INT IDENTITY(1,1) PRIMARY KEY, author_id INT NOT NULL REFERENCES bm_users(id), \
    \title NVARCHAR(200) NOT NULL, score FLOAT NOT NULL, editor_id INT NULL REFERENCES bm_users(id))"
  , "CREATE TABLE bm_types (id INT PRIMARY KEY, int8 SMALLINT NOT NULL, int16 SMALLINT NOT NULL, int64 BIGINT NOT NULL, \
    \word8 TINYINT NOT NULL, word16 INT NOT NULL, word32 BIGINT NOT NULL, word64 DECIMAL(20,0) NOT NULL, \
    \[double] FLOAT NOT NULL, [float] REAL NOT NULL, [decimal] DECIMAL(38,10) NOT NULL, bool BIT NOT NULL, \
    \text NVARCHAR(MAX) NOT NULL, bytes VARBINARY(MAX) NOT NULL, day DATE NOT NULL, time TIME(7) NOT NULL, \
    \local DATETIME2(7) NOT NULL, utc DATETIME2(7) NOT NULL, zoned DATETIMEOFFSET(7) NOT NULL, \
    \uuid UNIQUEIDENTIFIER NOT NULL, maybe NVARCHAR(100) NULL)"
  , "CREATE TABLE bm_pairs (a INT NOT NULL, b NVARCHAR(50) NOT NULL, v INT NOT NULL, PRIMARY KEY (a, b))"
  , "CREATE TABLE bm_nodes (id INT PRIMARY KEY, parent INT NULL, label NVARCHAR(50) NOT NULL)"
  ]

-- * Main

main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_HOST"
  case mhost of
    Nothing -> putStrLn "MSSQL_HOST is not set; skipping integration tests" >> exitSuccess
    Just host -> do
      port <- maybe 1433 read <$> lookupEnv "MSSQL_PORT"
      user <- fromMaybe "sa" <$> lookupEnv "MSSQL_USER"
      pass <- fromMaybe "" <$> lookupEnv "MSSQL_PASSWORD"
      db   <- fromMaybe "master" <$> lookupEnv "MSSQL_DATABASE"
      caFile <- lookupEnv "MSSQL_CA_FILE"
      debug <- isJust <$> lookupEnv "BEAM_DEBUG"
      let settings = defaultConnectSettings
            { csHost = host
            , csPort = port
            , csDatabase = db
            , csAuthentication = SqlPassword user pass
            , csCAFile = caFile
            , csTrustServerCertificate = isNothing caFile
            }
      conn <- connectWith settings
      let run :: MSSQLM a -> IO a
          run = if debug then runBeamMSSQLDebug putStrLn conn else runBeamMSSQL conn
      -- beam-migrate makes a whole database match a schema: its tests use
      -- a database of their own.
      migrateDb <- fromMaybe "beam_mssql_migrate" <$> lookupEnv "MSSQL_MIGRATE_DATABASE"
      sql conn (T.pack ("IF DB_ID(N'" ++ migrateDb ++ "') IS NULL CREATE DATABASE [" ++ migrateDb ++ "]")) :: IO ()
      mconn <- connectWith settings { csDatabase = migrateDb }
      let mrun :: MSSQLM a -> IO a
          mrun = if debug then runBeamMSSQLDebug putStrLn mconn else runBeamMSSQL mconn
          connStr = "Server=" ++ host ++ "," ++ show port ++ ";Database=" ++ migrateDb ++ ";User Id=" ++ user
                    ++ ";Password={" ++ concatMap (\c -> if c == '}' then "}}" else [c]) pass ++ "}"
                    ++ ";TrustServerCertificate=True"
      hspec $ do
        beforeAll_ (resetSchema conn) $ spec conn run
        Migrate.spec connStr mconn mrun

resetSchema :: Connection -> IO ()
resetSchema conn = forM_ schemaSql $ \s -> sql conn s :: IO ()

-- | Remove the rows of every table and add the sample rows.
seed :: Connection -> (forall a. MSSQLM a -> IO a) -> IO ()
seed conn run = do
  forM_ [ "DELETE FROM bm_posts", "DELETE FROM bm_users", "DELETE FROM bm_types", "DELETE FROM bm_pairs"
        , "DELETE FROM bm_nodes", reseed "bm_users", reseed "bm_posts" ] $ \s -> sql conn s :: IO ()
  run $ do
    runInsert $ insert (_users testDb) $ insertExpressions
      [ User default_ (val_ "alice") (val_ "alice@example.com") (lit (Just 30)) (val_ True)
      , User default_ (val_ "bob") (val_ "bob@example.com") (lit (Just 25)) (val_ False)
      , User default_ (val_ "carol") (val_ "carol@example.com") (val_ Nothing) (val_ True)
      , User default_ (val_ "dave") (val_ "dave@example.com") (lit (Just 41)) (val_ True)
      ]
    runInsert $ insert (_posts testDb) $ insertExpressions
      [ Post default_ (UserId (val_ 1)) (val_ "hello") (val_ 1.5) (UserId (val_ Nothing))
      , Post default_ (UserId (val_ 1)) (val_ "again") (val_ 2.5) (UserId (lit (Just 2)))
      , Post default_ (UserId (val_ 2)) (val_ "bob's post") (val_ 4.0) (UserId (val_ Nothing))
      , Post default_ (UserId (val_ 4)) (val_ "dave 1") (val_ 3.0) (UserId (lit (Just 1)))
      , Post default_ (UserId (val_ 4)) (val_ "dave 2") (val_ 5.0) (UserId (val_ Nothing))
      ]
    runInsert $ insert (_pairs testDb) $ insertValues
      [ Pair 1 "a" 10, Pair 1 "b" 20, Pair 2 "a" 30, Pair 2 "b" 40, Pair 3 "c" 50 ]
    runInsert $ insert (_nodes testDb) $ insertValues
      [ Node 1 Nothing "root", Node 2 (Just 1) "a", Node 3 (Just 1) "b", Node 4 (Just 2) "a1", Node 5 (Just 4) "a1x" ]

-- | Make the next identity value 1. (A table that never had a row starts at the
-- seed itself, so it is reseeded only when it had rows.)
reseed :: Text -> Text
reseed t = "IF EXISTS (SELECT 1 FROM sys.identity_columns WHERE object_id = OBJECT_ID(N'" <> t <> "') \
           \AND last_value IS NOT NULL) DBCC CHECKIDENT ('" <> t <> "', RESEED, 0) WITH NO_INFOMSGS"

-- | 'val_' with the type of the expression given by the value.
lit :: forall a s. BeamSqlBackendCanSerialize MSSQL a => a -> QExpr MSSQL s a
lit = val_

names :: [User] -> [Text]
names = map _userName

allUsers :: Q MSSQL TestDb s (UserT (QExpr MSSQL s))
allUsers = all_ (_users testDb)

spec :: Connection -> (forall a. MSSQLM a -> IO a) -> Spec
spec conn run = before_ (seed conn run) $ do
  let list :: (Projectible MSSQL a, FromBackendRow MSSQL (QExprToIdentity a))
           => Q MSSQL TestDb QBaseScope a -> IO [QExprToIdentity a]
      list = run . runSelectReturningList . select
      one :: (Projectible MSSQL a, FromBackendRow MSSQL (QExprToIdentity a))
          => Q MSSQL TestDb QBaseScope a -> IO (Maybe (QExprToIdentity a))
      one = run . runSelectReturningOne . select

  describe "select" $ do
    it "reads a whole table" $ do
      us <- list $ orderBy_ (asc_ . _userId) allUsers
      names us `shouldBe` ["alice", "bob", "carol", "dave"]
      map _userAge us `shouldBe` [Just 30, Just 25, Nothing, Just 41]
      map _userActive us `shouldBe` [True, False, True, True]
    it "filters with guard_ and filter_" $ do
      us <- list $ orderBy_ (asc_ . _userName) $ filter_ (\u -> _userAge u >=. just_ 30) allUsers
      names us `shouldBe` ["alice", "dave"]
      us' <- list $ do { u <- allUsers; guard_ (_userActive u); pure (_userName u) }
      sort us' `shouldBe` ["alice", "carol", "dave"]
    it "uses a bit column as a condition" $ do
      us <- list $ filter_ (\u -> not_ (_userActive u)) allUsers
      names us `shouldBe` ["bob"]
    it "selects a condition as a value" $ do
      rs <- list $ orderBy_ (asc_ . fst) $ fmap (\u -> (_userName u, fromMaybe_ 0 (_userAge u) >=. 30)) allUsers
      rs `shouldBe` [("alice", True), ("bob", False), ("carol", False), ("dave", True)]
    it "selects SQL tri-state booleans" $ do
      rs <- list $ orderBy_ (asc_ . fst) $ fmap (\u -> (_userName u, possiblyNullBool_ (_userAge u ==?. just_ 30))) allUsers
      map snd rs `shouldBe` [Just True, Just False, Nothing, Just False]
      rs' <- list $ orderBy_ (\(n, _, _, _) -> asc_ n) $ fmap (\u -> ( _userName u
                                                       , isTrue_ (_userAge u ==?. just_ 30)
                                                       , isNotFalse_ (_userAge u ==?. just_ 30)
                                                       , isUnknown_ (_userAge u ==?. just_ 30))) allUsers
      rs' `shouldBe` [ ("alice", True, True, False), ("bob", False, False, False)
                     , ("carol", False, True, True), ("dave", False, False, False) ]
    it "compares Maybe values with Haskell semantics" $ do
      us <- list $ filter_ (\u -> _userAge u ==. nothing_) allUsers
      names us `shouldBe` ["carol"]
      us' <- list $ orderBy_ (asc_ . _userName) $ filter_ (\u -> _userAge u /=. just_ 25) allUsers
      names us' `shouldBe` ["alice", "carol", "dave"]
    it "orders, limits and offsets" $ do
      let q = orderBy_ (desc_ . _userName) allUsers
      (names <$> list (limit_ 2 q)) `shouldReturn` ["dave", "carol"]
      (names <$> list (offset_ 1 q)) `shouldReturn` ["carol", "bob", "alice"]
      (names <$> list (limit_ 2 (offset_ 1 q))) `shouldReturn` ["carol", "bob"]
    it "limits and offsets without an order" $ do
      length <$> list (limit_ 3 allUsers) `shouldReturn` 3
      length <$> list (offset_ 3 allUsers) `shouldReturn` 1
      length <$> list (limit_ 1 (offset_ 1 allUsers)) `shouldReturn` 1
    it "limits DISTINCT and set operations" $ do
      length <$> list (limit_ 2 (nub_ (fmap _userActive allUsers))) `shouldReturn` 2
      length <$> list (offset_ 1 (nub_ (fmap _userActive allUsers))) `shouldReturn` 1
      length <$> list (limit_ 3 (fmap _userName allUsers `unionAll_` fmap _userName allUsers)) `shouldReturn` 3
      length <$> list (offset_ 5 (fmap _userName allUsers `unionAll_` fmap _userName allUsers)) `shouldReturn` 3
    it "orders DISTINCT" $
      list (orderBy_ desc_ (nub_ (fmap _userActive allUsers))) `shouldReturn` [True, False]
    it "orders with NULLs first or last" $ do
      rs <- list $ orderBy_ (\u -> nullsFirst_ (asc_ (_userAge u))) allUsers
      map _userAge rs `shouldBe` [Nothing, Just 25, Just 30, Just 41]
      rs' <- list $ orderBy_ (\u -> nullsLast_ (asc_ (_userAge u))) allUsers
      map _userAge rs' `shouldBe` [Just 25, Just 30, Just 41, Nothing]
      rs'' <- list $ orderBy_ (\u -> nullsFirst_ (desc_ (_userAge u))) allUsers
      map _userAge rs'' `shouldBe` [Nothing, Just 41, Just 30, Just 25]
    it "selects values without a table" $ do
      one (pure (lit (42 :: Int32), lit ("x" :: Text))) `shouldReturn` Just (42, "x")
    it "runs runSelectReturningOne" $ do
      r <- one $ filter_ (\u -> _userName u ==. "bob") allUsers
      fmap _userEmail r `shouldBe` Just "bob@example.com"
      one (filter_ (\u -> _userName u ==. "nobody") allUsers) `shouldReturn` Nothing
    it "looks up by primary key" $ do
      u <- run $ runSelectReturningOne $ lookup_ (_users testDb) (UserId 3)
      fmap _userName u `shouldBe` Just "carol"

  describe "expressions" $ do
    it "does arithmetic" $
      one (pure (lit (7 :: Int32) + 3, lit (7 :: Int32) - 10, lit (7 :: Int32) * 6, lit (7 :: Int32) `div_` 2, lit (7 :: Int32) `mod_` 4, negate (lit (5 :: Int32)), abs (lit (-5 :: Int32))))
        `shouldReturn` Just (10, -3, 42, 3, 3, -5, 5)
    it "uses LIKE, BETWEEN and IN" $ do
      (sort . names <$> list (filter_ (\u -> _userName u `like_` "%a%") allUsers)) `shouldReturn` ["alice", "carol", "dave"]
      (sort . names <$> list (filter_ (\u -> between_ (_userAge u) (just_ 25) (just_ 35)) allUsers)) `shouldReturn` ["alice", "bob"]
      (sort . names <$> list (filter_ (\u -> _userName u `in_` ["bob", "dave", "zed"]) allUsers)) `shouldReturn` ["bob", "dave"]
      (names <$> list (filter_ (\u -> _userName u `in_` []) allUsers)) `shouldReturn` []
    it "uses IN on rows (composite keys)" $ do
      ps <- list $ filter_ (\p -> primaryKey p `in_` [PairKey 1 "b", PairKey 2 "a", PairKey 9 "z"]) (all_ (_pairs testDb))
      sort (map _pairV ps) `shouldBe` [20, 30]
    it "compares rows (composite keys)" $ do
      ps <- list $ filter_ (\p -> primaryKey p ==. PairKey 2 "b") (all_ (_pairs testDb))
      map _pairV ps `shouldBe` [40]
    it "uses string functions" $ do
      r <- one $ pure ( as_ @Int32 (charLength_ (lit ("héllo  " :: Text))), lower_ (lit ("AbC" :: Text)), upper_ (lit ("AbC" :: Text))
                      , trim_ (lit ("  x  " :: Text)), concat_ [val_ "a", lit ("b" :: Text), val_ "c"]
                      , as_ @Int32 (octetLength_ (lit ("ab" :: Text))))
      r `shouldBe` Just (7, "abc", "ABC", "x", "abc", 4)
    it "uses position_ (haskell-beam/beam#831)" $ do
      r <- one $ pure ( as_ @Int32 (position_ (lit ("ll" :: Text)) (lit "hello"))
                      , as_ @Int32 (position_ (lit ("x" :: Text)) (lit "hello"))
                      , as_ @Int32 (position_ (lit ("%" :: Text)) (lit "50%")) )
      r `shouldBe` Just (3, 0, 3)
    it "uses CASE, COALESCE and maybe_" $ do
      rs <- list $ orderBy_ (\(n, _, _, _) -> asc_ n) $ fmap (\u -> ( _userName u
                                                       , if_ [ (_userAge u >. just_ 35) `then_` lit ("old" :: Text)
                                                             , (_userAge u >. just_ 26) `then_` val_ "mid" ] (else_ "young")
                                                       , coalesce_ [_userAge u] (val_ 0)
                                                       , maybe_ (lit (-1)) (+ 1) (_userAge u))) allUsers
      rs `shouldBe` [ ("alice", "mid", 30, 31), ("bob", "young", 25, 26)
                    , ("carol", "young", 0, -1), ("dave", "old", 41, 42) ]
    it "casts" $ do
      one (pure (cast_ (lit (42 :: Int32)) (varchar Nothing), cast_ (lit ("17" :: Text)) int))
        `shouldReturn` Just ("42" :: Text, 17 :: Int32)
    it "uses EXISTS and subqueries" $ do
      us <- list $ orderBy_ (asc_ . _userName) $ filter_ (\u -> exists_ (filter_ (\p -> _postAuthor p ==. primaryKey u) (all_ (_posts testDb)))) allUsers
      names us `shouldBe` ["alice", "bob", "dave"]
      one (pure (subquery_ (aggregate_ (\_ -> as_ @Int32 countAll_) (all_ (_posts testDb))))) `shouldReturn` Just 5
      flags <- list $ orderBy_ (asc_ . fst) $ fmap (\u -> (_userName u, exists_ (filter_ (\p -> _postAuthor p ==. primaryKey u) (all_ (_posts testDb))))) allUsers
      flags `shouldBe` [("alice", True), ("bob", True), ("carol", False), ("dave", True)]
    it "uses IN (subquery)" $ do
      us <- list $ orderBy_ (asc_ . _userName) $ filter_ (\u -> _userId u `inQuery_` fmap (\p -> let UserId a = _postAuthor p in a) (all_ (_posts testDb))) allUsers
      names us `shouldBe` ["alice", "bob", "dave"]
    it "uses ANY and ALL" $ do
      us <- list $ orderBy_ (asc_ . _userName) $ filter_' (\u -> _userName u ==*. anyIn_ [val_ "bob", val_ "carol"]) allUsers
      names us `shouldBe` ["bob", "carol"]
      us' <- list $ orderBy_ (asc_ . _userName) $ filter_' (\u -> _userName u /=*. allIn_ [val_ "bob", val_ "carol"]) allUsers
      names us' `shouldBe` ["alice", "dave"]
      ps <- list $ filter_ (\p -> _postScore p >*. allOf_ (fmap _postScore (filter_ (\q -> _postAuthor q ==. UserId 1) (all_ (_posts testDb))))) (all_ (_posts testDb))
      sort (map _postTitle ps) `shouldBe` ["bob's post", "dave 1", "dave 2"]
    it "uses the current timestamp" $ do
      Just t <- one (pure currentTimestamp_)
      now <- getCurrentTime
      abs (diffUTCTime (localTimeToUTC utc t) now) < 86400 * 2 `shouldBe` True
    it "extracts date parts" $ do
      r <- one $ pure ( extract_ year_ (lit (LocalTime (fromGregorian 2026 12 13) (TimeOfDay 10 20 30)))
                      , extract_ month_ (lit (fromGregorian 2026 12 13))
                      , extract_ day_ (lit (fromGregorian 2026 12 13))
                      , extract_ hour_ (lit (TimeOfDay 10 20 30))
                      , extract_ minutes_ (lit (TimeOfDay 10 20 30)) )
      r `shouldBe` Just (2026, 12, 13, 10, 20)

  describe "joins" $ do
    it "joins with related_" $ do
      rs <- list $ orderBy_ (\(u, p) -> (asc_ (_userName u), asc_ (_postTitle p))) $ do
        p <- all_ (_posts testDb)
        u <- related_ (_users testDb) (_postAuthor p)
        pure (u, p)
      map (\(u, p) -> (_userName u, _postTitle p)) rs `shouldBe`
        [("alice", "again"), ("alice", "hello"), ("bob", "bob's post"), ("dave", "dave 1"), ("dave", "dave 2")]
    it "joins with join_ and a condition" $ do
      rs <- list $ do
        u <- allUsers
        p <- join_ (_posts testDb) (\p -> _postAuthor p ==. primaryKey u &&. _postScore p >. 3)
        pure (_userName u, _postTitle p)
      sort rs `shouldBe` [("bob", "bob's post"), ("dave", "dave 2")]
    it "left joins" $ do
      rs <- list $ do
        u <- allUsers
        p <- leftJoin_ (all_ (_posts testDb)) (\p -> _postAuthor p ==. primaryKey u)
        pure (_userName u, _postTitle p)
      sort rs `shouldBe` sort [("alice", Just "hello"), ("alice", Just "again"), ("bob", Just "bob's post"), ("carol", Nothing), ("dave", Just "dave 1"), ("dave", Just "dave 2")]
    it "left joins on a nullable key" $ do
      rs <- list $ do
        p <- all_ (_posts testDb)
        e <- leftJoin_ allUsers (\u -> _postEditor p ==. just_ (primaryKey u))
        pure (_postTitle p, _userName e)
      sort rs `shouldBe` sort [("hello", Nothing), ("again", Just "bob"), ("bob's post", Nothing), ("dave 1", Just "alice"), ("dave 2", Nothing)]
    it "full outer joins" $ do
      -- Both sides are tables: with two subqueries beam-core 0.11.1 gives both
      -- the same alias, which fails on every backend.
      rs <- list $ outerJoin_ allUsers (all_ (_posts testDb)) (\(u, p) -> _postEditor p ==. just_ (primaryKey u))
      sort (map (\(u, p) -> (fmap _userName u, fmap _postTitle p)) rs) `shouldBe`
        sort [ (Nothing, Just "hello"), (Just "bob", Just "again"), (Nothing, Just "bob's post")
             , (Just "alice", Just "dave 1"), (Nothing, Just "dave 2"), (Just "carol", Nothing), (Just "dave", Nothing) ]
    it "full outer joins two subqueries (haskell-beam/beam#832)" $ do
      rs <- list $ outerJoin_ (filter_ (\u -> _userName u /=. "carol") allUsers) (filter_ (\p -> _postScore p >. 1) (all_ (_posts testDb)))
                              (\(u, p) -> _postEditor p ==. just_ (primaryKey u))
      sort (map (\(u, p) -> (fmap _userName u, fmap _postTitle p)) rs) `shouldBe`
        sort [ (Nothing, Just "hello"), (Just "bob", Just "again"), (Nothing, Just "bob's post")
             , (Just "alice", Just "dave 1"), (Nothing, Just "dave 2"), (Just "dave", Nothing) ]
    it "cross joins" $ do
      rs <- list $ (,) <$> fmap _userName allUsers <*> fmap _pairV (all_ (_pairs testDb))
      length rs `shouldBe` 20
    it "joins a subquery" $ do
      rs <- list $ do
        u <- allUsers
        (a, n) <- aggregate_ (\p -> let UserId x = _postAuthor p in (group_ x, as_ @Int32 countAll_)) (all_ (_posts testDb))
        guard_ (a ==. _userId u)
        pure (_userName u, n)
      sort rs `shouldBe` [("alice", 2), ("bob", 1), ("dave", 2)]

  describe "aggregates" $ do
    it "counts, sums, averages" $ do
      r <- one $ aggregate_ (\p -> (as_ @Int32 countAll_, as_ @Int32 (count_ (_postScore p)), sum_ (_postScore p), avg_ (_postScore p), min_ (_postScore p), max_ (_postScore p))) (all_ (_posts testDb))
      r `shouldBe` Just (5, 5, Just 16, Just 3.2, Just 1.5, Just 5)
    it "groups and filters groups" $ do
      rs <- list $ orderBy_ (asc_ . fst) $ filter_ (\(_, n) -> n >=. 2) $
              aggregate_ (\p -> let UserId x = _postAuthor p in (group_ x, as_ @Int32 countAll_)) (all_ (_posts testDb))
      rs `shouldBe` [(SqlSerial 1, 2), (SqlSerial 4, 2)]
    it "groups by an expression with a value" $ do
      rs <- list $ orderBy_ (asc_ . fst) $
              aggregate_ (\p -> (group_ (_postScore p + 1), as_ @Int32 countAll_)) (all_ (_posts testDb))
      map fst rs `shouldBe` [2.5, 3.5, 4, 5, 6]
    it "uses DISTINCT aggregates" $ do
      one (aggregate_ (\p -> let UserId a = _postAuthor p in as_ @Int32 (countOver_ distinctInGroup_ a)) (all_ (_posts testDb)))
        `shouldReturn` Just 3
    it "uses every_ and any_" $ do
      r <- one $ aggregate_ (\u -> (possiblyNullBool_ (every_ (sqlBool_ (_userActive u))), possiblyNullBool_ (any_ (sqlBool_ (_userActive u))), possiblyNullBool_ (every_ (sqlBool_ (_userAge u >. just_ 20))))) allUsers
      r `shouldBe` Just (Just False, Just True, Just True)
    it "aggregates an empty table" $
      one (aggregate_ (\p -> (as_ @Int32 countAll_, sum_ (_postScore p))) (filter_ (\p -> _postScore p >. 100) (all_ (_posts testDb))))
        `shouldReturn` Just (0, Nothing)

  describe "set operations" $ do
    it "UNION, UNION ALL, INTERSECT, EXCEPT" $ do
      let ns = fmap _userName allUsers
          a = fmap _userName (filter_ (\u -> _userActive u) allUsers)
          b = fmap _userName (filter_ (\u -> _userAge u >. just_ 26) allUsers)
      (sort <$> list (union_ a b)) `shouldReturn` ["alice", "carol", "dave"]
      (sort <$> list (unionAll_ a b)) `shouldReturn` ["alice", "alice", "carol", "dave", "dave"]
      (sort <$> list (intersect_ a b)) `shouldReturn` ["alice", "dave"]
      (sort <$> list (except_ ns b)) `shouldReturn` ["bob", "carol"]
    it "nests and orders set operations" $ do
      let n f = fmap _userName (filter_ f allUsers)
      rs <- list $ orderBy_ desc_ $ (n (\u -> _userName u ==. "alice") `union_` n (\u -> _userName u ==. "bob")) `except_` n (\u -> _userName u ==. "alice")
      rs `shouldBe` ["bob"]
      rs' <- list $ limit_ 2 $ orderBy_ asc_ $ n _userActive `union_` limit_ 1 (orderBy_ desc_ (n (not_ . _userActive)))
      rs' `shouldBe` ["alice", "bob"]

  describe "common table expressions" $ do
    it "selects with a CTE" $ do
      rs <- run $ runSelectReturningList $ selectWith $ do
        active <- selecting (filter_ _userActive allUsers)
        pure $ orderBy_ asc_ $ fmap _userName (reuse active)
      rs `shouldBe` ["alice", "carol", "dave"]
    it "selects with a recursive CTE" $ do
      rs <- run $ runSelectReturningList $ selectWith $ do
        rec descendants <- selecting $
              fmap (\n -> (_nodeId n, _nodeLabel n)) (filter_ (\n -> _nodeId n ==. 2) (all_ (_nodes testDb)))
              `unionAll_`
              (do (i, _) <- reuse descendants
                  n <- filter_ (\n -> _nodeParent n ==. just_ i) (all_ (_nodes testDb))
                  pure (_nodeId n, _nodeLabel n))
        pure $ orderBy_ (asc_ . fst) (reuse descendants)
      map snd rs `shouldBe` ["a", "a1", "a1x"]

  describe "window functions" $ do
    it "uses ROW_NUMBER, RANK and aggregates over partitions" $ do
      rs <- list $ orderBy_ (\(t, _, _, _) -> asc_ t) $ withWindow_
        (\p -> (frame_ (partitionBy_ (_postAuthor p)) (orderPartitionBy_ (asc_ (_postScore p))) noBounds_, frame_ noPartition_ (orderPartitionBy_ (desc_ (_postScore p))) noBounds_))
        (\p (byAuthor, all') -> (_postTitle p, as_ @Int32 (rowNumber_ `over_` byAuthor), as_ @Int32 (rank_ `over_` all'), sum_ (_postScore p) `over_` byAuthor))
        (all_ (_posts testDb))
      rs `shouldBe` [ ("again", 2, 4, Just 4.0), ("bob's post", 1, 2, Just 4.0), ("dave 1", 1, 3, Just 3.0)
                    , ("dave 2", 2, 1, Just 8.0), ("hello", 1, 5, Just 1.5) ]
    it "uses LAG and LEAD and frame bounds" $ do
      rs <- list $ orderBy_ (\(t, _, _, _) -> asc_ t) $ withWindow_
        (\p -> ( frame_ noPartition_ (orderPartitionBy_ (asc_ (_postScore p))) noBounds_
               , frame_ noPartition_ (orderPartitionBy_ (asc_ (_postScore p))) (bounds_ (nrows_ 1) (Just (nrows_ 1))) ))
        (\p (w, w3) -> (_postScore p, lag1_ (_postScore p) `over_` w, lead1_ (_postScore p) `over_` w, sum_ (_postScore p) `over_` w3))
        (all_ (_posts testDb))
      rs `shouldBe` [ (1.5, Nothing, Just 2.5, Just 4.0), (2.5, Just 1.5, Just 3.0, Just 7.0)
                    , (3.0, Just 2.5, Just 4.0, Just 9.5), (4.0, Just 3.0, Just 5.0, Just 12.0)
                    , (5.0, Just 4.0, Nothing, Just 9.0) ]

  describe "insert" $ do
    it "inserts with DEFAULT for the identity column" $ do
      run $ runInsert $ insert (_users testDb) $ insertExpressions [User default_ "erin" "erin@example.com" nothing_ (val_ True)]
      Just u <- one $ filter_ (\u -> _userName u ==. "erin") allUsers
      _userId u `shouldBe` SqlSerial 5
    it "inserts rows with defaults in different columns" $ do
      run $ runInsert $ insert (_users testDb) $ insertExpressions
        [ User default_ "f1" default_ nothing_ default_
        , User default_ "f2" "f2@example.com" nothing_ (val_ False)
        , User default_ "f3" default_ nothing_ default_ ]
      rs <- list $ orderBy_ (asc_ . fst) $ fmap (\u -> (_userName u, (_userEmail u, _userActive u))) $ filter_ (\u -> _userName u `like_` "f%") allUsers
      rs `shouldBe` [("f1", ("none", True)), ("f2", ("f2@example.com", False)), ("f3", ("none", True))]
    it "inserts only some columns" $ do
      run $ runInsert $ insert (_users testDb) (insertExpressions [User default_ (val_ "g") (val_ "g@example.com") default_ default_])
      Just u <- one $ filter_ (\u -> _userName u ==. "g") allUsers
      (_userAge u, _userActive u) `shouldBe` (Nothing, True)
    it "inserts from a select" $ do
      run $ runInsert $ insert (_pairs testDb) $ insertFrom $ do
        p <- all_ (_pairs testDb)
        pure (Pair (_pairA p + 10) (_pairB p) (_pairV p * 2))
      ps <- list $ filter_ (\p -> _pairA p >. 10) (all_ (_pairs testDb))
      sort (map _pairV ps) `shouldBe` [20, 40, 60, 80, 100]
    it "inserts and returns the rows" $ do
      us <- run $ runInsertReturningList $ insert (_users testDb) $ insertExpressions
        [ User default_ "h1" "h1@example.com" (just_ 1) (val_ True)
        , User default_ "h2" default_ nothing_ (val_ False) ]
      map (\u -> (_userId u, _userName u, _userEmail u)) us `shouldBe`
        [(SqlSerial 5, "h1", "h1@example.com"), (SqlSerial 6, "h2", "none")]
    it "inserts many rows (more than 1000 rows, more than 2100 values)" $ do
      let rows = [ Pair (100 + i) (T.pack (show i)) i | i <- [1 .. 2500] ]
      run $ runInsert $ insert (_pairs testDb) $ insertValues rows
      one (aggregate_ (\p -> (as_ @Int32 countAll_, sum_ (_pairV p))) (filter_ (\p -> _pairA p >. 100) (all_ (_pairs testDb))))
        `shouldReturn` Just (2500, Just (sum [1 .. 2500]))
      -- more than 2000 values in one statement: written as literals
      ps <- list $ filter_ (\p -> _pairA p >. 100 &&. _pairV p `in_` map (lit @Int32) [1 .. 2100]) (all_ (_pairs testDb))
      length ps `shouldBe` 2100

  describe "update and delete" $ do
    it "updates" $ do
      run $ runUpdate $ update (_users testDb) (\u -> _userAge u <-. just_ 99) (\u -> _userName u ==. "bob")
      Just u <- one $ filter_ (\u -> _userName u ==. "bob") allUsers
      _userAge u `shouldBe` Just 99
    it "updates with current_ and a bit condition" $ do
      run $ runUpdate $ update (_users testDb) (\u -> _userAge u <-. unsafeRetype (unsafeRetype @_ @_ @_ @_ @Int32 (current_ (_userAge u)) + 1)) (\u -> _userActive u)
      rs <- list $ orderBy_ (asc_ . fst) $ fmap (\u -> (_userName u, _userAge u)) allUsers
      rs `shouldBe` [("alice", Just 31), ("bob", Just 25), ("carol", Nothing), ("dave", Just 42)]
    it "saves a row" $ do
      Just u <- one $ filter_ (\u -> _userName u ==. "carol") allUsers
      run $ runUpdate $ save (_users testDb) u { _userAge = Just 50, _userActive = False }
      Just u' <- run $ runSelectReturningOne $ lookup_ (_users testDb) (primaryKey u)
      (_userAge u', _userActive u') `shouldBe` (Just 50, False)
    it "updates and returns the rows" $ do
      us <- run $ runUpdateReturningList $ update (_users testDb) (\u -> _userActive u <-. val_ False) (\u -> _userAge u >. just_ 29)
      sort (names us) `shouldBe` ["alice", "dave"]
      all (not . _userActive) us `shouldBe` True
    it "deletes" $ do
      run $ runDelete $ delete (_posts testDb) (\p -> _postScore p <. 3)
      length <$> list (all_ (_posts testDb)) `shouldReturn` 3
    it "deletes and returns the rows" $ do
      ps <- run $ runDeleteReturningList $ delete (_posts testDb) (\p -> _postAuthor p ==. UserId 4)
      sort (map _postTitle ps) `shouldBe` ["dave 1", "dave 2"]
      length <$> list (all_ (_posts testDb)) `shouldReturn` 3

  describe "upsert (MERGE)" $ do
    let pairs = _pairs testDb
    it "does nothing on a conflict" $ do
      run $ runInsert $ insertOnConflict pairs (insertValues [Pair 1 "a" 999, Pair 7 "x" 70]) (conflictingFields primaryKey) onConflictDoNothing
      ps <- list $ orderBy_ (\p -> (asc_ (_pairA p), asc_ (_pairB p))) (all_ pairs)
      map _pairV ps `shouldBe` [10, 20, 30, 40, 50, 70]
    it "updates on a conflict" $ do
      run $ runInsert $ insertOnConflict pairs (insertValues [Pair 1 "a" 11, Pair 8 "y" 80])
        (conflictingFields primaryKey) (onConflictUpdateSet (\p new -> _pairV p <-. _pairV new + current_ (_pairV p)))
      ps <- list $ orderBy_ (\p -> (asc_ (_pairA p), asc_ (_pairB p))) (all_ pairs)
      map _pairV ps `shouldBe` [21, 20, 30, 40, 50, 80]
    it "updates all columns on a conflict" $ do
      run $ runInsert $ insertOnConflict pairs (insertValues [Pair 2 "a" 300]) (conflictingFields primaryKey) onConflictUpdateAll
      (map _pairV <$> list (filter_ (\p -> _pairA p ==. 2 &&. _pairB p ==. "a") (all_ pairs))) `shouldReturn` [300]
    it "updates on a conflict when a condition holds" $ do
      run $ runInsert $ insertOnConflict pairs (insertValues [Pair 1 "a" 5, Pair 1 "b" 500])
        (conflictingFields primaryKey) (onConflictUpdateSetWhere (\p new -> _pairV p <-. _pairV new) (\p new -> _pairV new >. current_ (_pairV p)))
      (sort . map _pairV <$> list (filter_ (\p -> _pairA p ==. 1) (all_ pairs))) `shouldReturn` [10, 500]
    it "upserts with an identity column and returns the rows" $ do
      us <- run $ runInsertReturningList $ insertOnConflict (_users testDb)
        (insertExpressions [ User default_ "alice" "new@example.com" (just_ 1) (val_ True)
                           , User default_ "zoe" "zoe@example.com" nothing_ (val_ True) ])
        (conflictingFields _userName) (onConflictUpdateSet (\u new -> _userEmail u <-. _userEmail new))
      sort (map (\u -> (_userName u, _userEmail u)) us) `shouldBe` [("alice", "new@example.com"), ("zoe", "zoe@example.com")]
      length <$> list allUsers `shouldReturn` 5

  describe "types" $ do
    let zoned = ZonedTime (LocalTime (fromGregorian 2026 12 13) (TimeOfDay 9 30 15.1234567)) (hoursToTimeZone 9)
        row = Types 1 (-128) (-32768) (-9223372036854775808) 255 65535 4294967295 18446744073709551615
                    1.0e-300 3.5 12345678901234567890.0123456789 True
                    "日本語 'quoted' \"double\" ]" (B.pack [0, 1, 255, 39]) (fromGregorian 1 1 1)
                    (TimeOfDay 23 59 59.9999999) (LocalTime (fromGregorian 9999 12 31) (TimeOfDay 23 59 59.9999999))
                    (UTCTime (fromGregorian 2026 1 2) 3723.5) zoned
                    (fromMaybe UUID.nil (UUID.fromText "0f1e2d3c-4b5a-6978-8796-a5b4c3d2e1f0")) Nothing
    it "round-trips every type through parameters" $ do
      run $ runInsert $ insert (_types testDb) $ insertValues [row, row { _tId = 2, _tMaybe = Just "x", _tDecimal = -0.5, _tText = "" }]
      [r1, r2] <- list $ orderBy_ (asc_ . _tId) (all_ (_types testDb))
      checkTypes r1 row
      checkTypes r2 row { _tId = 2, _tMaybe = Just "x", _tDecimal = -0.5, _tText = "" }
    it "filters on every type" $ do
      run $ runInsert $ insert (_types testDb) $ insertValues [row]
      n <- one $ aggregate_ (\_ -> as_ @Int32 countAll_) $ filter_ (\t ->
             _tInt8 t ==. lit (_tInt8 row) &&. _tInt64 t ==. lit (_tInt64 row) &&. _tWord64 t ==. lit (_tWord64 row) &&.
             _tDecimal t ==. lit (_tDecimal row) &&. _tText t ==. lit (_tText row) &&. _tBytes t ==. lit (_tBytes row) &&.
             _tDay t ==. lit (_tDay row) &&. _tTime t ==. lit (_tTime row) &&. _tLocal t ==. lit (_tLocal row) &&.
             _tUtc t ==. lit (_tUtc row) &&. _tUuid t ==. lit (_tUuid row) &&. _tBool t ==. val_ True &&.
             _tMaybe t ==. val_ Nothing) (all_ (_types testDb))
      n `shouldBe` Just 1
    it "reads the same values written as literals" $ do
      -- more than 2000 values: the statement is sent with literals
      let filler = map (lit @Int32) [1 .. 2100]
      rs <- list $ filter_ (\_ -> lit (1 :: Int32) `in_` filler) $ pure
        ( lit (_tInt64 row), lit (_tWord64 row), lit (_tDecimal row), lit (_tText row), lit (_tBytes row)
        , (lit (_tTime row), lit (_tLocal row), lit (_tUtc row), lit (_tUuid row), lit (_tDay row)) )
      rs `shouldBe` [ ( _tInt64 row, _tWord64 row, _tDecimal row, _tText row, _tBytes row
                      , (_tTime row, _tLocal row, _tUtc row, _tUuid row, _tDay row) ) ]
      [z] <- list $ filter_ (\_ -> lit (1 :: Int32) `in_` filler) $ pure (lit zoned)
      zonedTimeToUTC z `shouldBe` zonedTimeToUTC zoned
    it "reads decimals of several scales" $ do
      rs <- list $ pure (lit (1.5 :: Scientific), lit (-123456789012345678901234567.89 :: Scientific), lit (0 :: Scientific), lit (1e20 :: Scientific))
      rs `shouldBe` [(1.5, -123456789012345678901234567.89, 0, 1e20)]

  describe "errors" $ do
    it "reports a type mismatch as BeamRowReadError" $ do
      r <- try $ run $ runSelectReturningList $ select $ pure (unsafeRetype (lit ("x" :: Text)) :: QExpr MSSQL QBaseScope Int32)
      case r of
        Left (BeamRowReadError (Just 0) (ColumnTypeMismatch {})) -> pure ()
        other -> expectationFailure ("unexpected: " ++ show other)
    it "reports NULL in a non-Maybe column" $ do
      r <- try $ run $ runSelectReturningList $ select $ pure (customExpr_ "CAST(NULL AS int)" :: QExpr MSSQL QBaseScope Int32)
      case r of
        Left (BeamRowReadError _ ColumnUnexpectedNull) -> pure ()
        other -> expectationFailure ("unexpected: " ++ show other)
    it "throws SqlError from the server" $ do
      r <- try $ run $ runInsert $ insert (_pairs testDb) $ insertValues [Pair 1 "a" 0]
      case r of
        Left e -> sqlErrorNumber e `shouldBe` 2627
        Right () -> expectationFailure "inserted a duplicate key"

  describe "transactions" $ do
    it "rolls back with mssql-simple's withTransaction" $ do
      r <- try $ withTransaction conn $ run $ do
        runUpdate $ update (_users testDb) (\u -> _userName u <-. "changed") (\_ -> val_ True)
        _ <- runSelectReturningList $ select $ fmap (\_ -> cast_ (lit ("x" :: Text)) int :: QExpr MSSQL QBaseScope Int32) allUsers
        pure ()
      case r of
        Left (_ :: SomeException) -> pure ()
        Right () -> expectationFailure "no error"
      (sort . names <$> list allUsers) `shouldReturn` ["alice", "bob", "carol", "dave"]

checkTypes :: Types -> Types -> Expectation
checkTypes a b = do
  (_tId a, _tInt8 a, _tInt16 a, _tInt64 a, _tWord8 a, _tWord16 a, _tWord32 a, _tWord64 a)
    `shouldBe` (_tId b, _tInt8 b, _tInt16 b, _tInt64 b, _tWord8 b, _tWord16 b, _tWord32 b, _tWord64 b)
  (_tDouble a, _tFloat a, _tDecimal a, _tBool a, _tText a, _tBytes a)
    `shouldBe` (_tDouble b, _tFloat b, _tDecimal b, _tBool b, _tText b, _tBytes b)
  (_tDay a, _tTime a, _tLocal a, _tUtc a, _tUuid a, _tMaybe a)
    `shouldBe` (_tDay b, _tTime b, _tLocal b, _tUtc b, _tUuid b, _tMaybe b)
  zonedTimeToUTC (_tZoned a) `shouldBe` zonedTimeToUTC (_tZoned b)
  timeZoneMinutes (zonedTimeZone (_tZoned a)) `shouldBe` timeZoneMinutes (zonedTimeZone (_tZoned b))
