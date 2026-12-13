-- | A beam backend for Microsoft SQL Server, on mssql-simple.
--
-- > import Database.Beam
-- > import Database.Beam.MSSQL
-- > import Database.MSSQLServer.Connection (connect, close)
-- >
-- > users <- runBeamMSSQL conn $ runSelectReturningList $ select (all_ (_users db))
--
-- See "Database.Beam.MSSQL.Syntax" for how beam's SQL is written for
-- SQL Server.
module Database.Beam.MSSQL
  ( -- * Backend
    MSSQL (..)
  , MSSQLM (..)
  , runBeamMSSQL
  , runBeamMSSQLDebug
  , runBeamMSSQLWith

    -- * Syntax
  , MSSQLCommandSyntax
  , MSSQLSyntax
  , renderLiteral
  , renderParameterized

    -- * Data types
  , mssqlDataType
  , mssqlIdentityType, mssqlBigIdentityType
  , mssqlNVarCharMax, mssqlVarBinaryMax
  , mssqlDateTime2Type, mssqlDateTimeOffsetType
  , mssqlUniqueIdentifierType
  ) where

import Database.Beam.MSSQL.Connection
import Database.Beam.MSSQL.Syntax
