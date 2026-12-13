{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-missing-signatures -Wno-orphans #-}

-- | The statements beam-mssql writes for a set of queries, with the schema
-- they use.
module Cases
  ( UserT (..), PostT (..), PairT (..), TestDb (..), testDb, PrimaryKey (..)
  , selectSql, selectParams, insertSql, updateSql, deleteSql
  , allUsers
  ) where

import           Data.Int
import           Data.Text (Text)

import           Database.Beam
import           Database.Beam.Backend.SQL (SqlSerial (..))
import           Database.Beam.MSSQL
import           Database.Beam.MSSQL.Syntax
import           Database.MSSQLServer.Query.Param (Param)

data UserT f = User
  { _userId     :: C f (SqlSerial Int32)
  , _userName   :: C f Text
  , _userAge    :: C f (Maybe Int32)
  , _userActive :: C f Bool
  } deriving (Generic, Beamable)
instance Table UserT where
  data PrimaryKey UserT f = UserId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = UserId . _userId

data PostT f = Post
  { _postId     :: C f (SqlSerial Int32)
  , _postAuthor :: PrimaryKey UserT f
  , _postTitle  :: C f Text
  , _postScore  :: C f Double
  } deriving (Generic, Beamable)
instance Table PostT where
  data PrimaryKey PostT f = PostId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = PostId . _postId

data PairT f = Pair
  { _pairA :: C f Int32
  , _pairB :: C f Text
  , _pairV :: C f Int32
  } deriving (Generic, Beamable)
instance Table PairT where
  data PrimaryKey PairT f = PairKey (C f Int32) (C f Text) deriving (Generic, Beamable)
  primaryKey p = PairKey (_pairA p) (_pairB p)

data TestDb f = TestDb
  { _users :: f (TableEntity UserT)
  , _posts :: f (TableEntity PostT)
  , _pairs :: f (TableEntity PairT)
  } deriving (Generic, Database be)

testDb :: DatabaseSettings be TestDb
testDb = defaultDbSettings `withDbModification` dbModification
  { _users = setEntityName "users"
  , _posts = setEntityName "posts" <> modifyTableFields tableModification { _postAuthor = UserId "author_id" }
  , _pairs = setEntityName "pairs"
  }

allUsers :: Q MSSQL TestDb s (UserT (QExpr MSSQL s))
allUsers = all_ (_users testDb)

-- | A SELECT with its values written as literals.
selectSql :: SqlSelect MSSQL a -> Text
selectSql (SqlSelect (MSSQLSelectSyntax s)) = renderLiteral s

-- | A SELECT as sent: text and parameters.
selectParams :: SqlSelect MSSQL a -> (Text, [Param])
selectParams (SqlSelect (MSSQLSelectSyntax s)) = renderParameterized s

-- | The statements of an INSERT (more than one for large inserts and for
-- rows with different DEFAULT columns).
insertSql :: SqlInsert MSSQL t -> [Text]
insertSql (SqlInsert _ i) = map renderLiteral (formatInsert Nothing i)
insertSql SqlInsertNoRows = []

updateSql :: SqlUpdate MSSQL t -> Text
updateSql (SqlUpdate _ u) = renderLiteral (formatUpdate Nothing u)
updateSql SqlIdentityUpdate = ""

deleteSql :: SqlDelete MSSQL t -> Text
deleteSql (SqlDelete _ d) = renderLiteral (formatDelete Nothing d)
