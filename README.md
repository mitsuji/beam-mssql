# beam-mssql

A [beam](https://haskell-beam.github.io/beam/) backend for Microsoft SQL Server
and Azure SQL, built on [mssql-simple](https://hackage.haskell.org/package/mssql-simple):
pure Haskell TDS, no ODBC, no FreeTDS.

* beam-core queries: joins, aggregates, window functions, set operations,
  CTEs (including recursive ones), subqueries, paging
* INSERT / UPDATE / DELETE, `RETURNING` (as `OUTPUT`), upserts (as `MERGE`)
* beam-migrate: `autoMigrate`, `verifySchema`, migration steps, scripts, and
  the schema of a database read from its catalog
* Values are sent as parameters of `sp_executesql`

## Quick start

```haskell
{-# LANGUAGE DeriveAnyClass, DeriveGeneric, OverloadedStrings, TypeFamilies #-}

import Data.Int (Int32)
import Data.Text (Text)
import Database.Beam
import Database.Beam.Backend.SQL (SqlSerial)
import Database.Beam.MSSQL
import Database.MSSQLServer.Connection

data UserT f = User
  { _userId   :: C f (SqlSerial Int32)
  , _userName :: C f Text
  } deriving (Generic, Beamable)

instance Table UserT where
  data PrimaryKey UserT f = UserId (C f (SqlSerial Int32)) deriving (Generic, Beamable)
  primaryKey = UserId . _userId

newtype AppDb f = AppDb { _users :: f (TableEntity UserT) } deriving (Generic, Database be)

appDb :: DatabaseSettings be AppDb
appDb = defaultDbSettings

main :: IO ()
main = do
  conn <- connectWith defaultConnectSettings
    { csHost = "localhost", csDatabase = "mydb"
    , csAuthentication = SqlPassword "sa" "<password>"
    , csTrustServerCertificate = True }   -- development only
  runBeamMSSQL conn $ do
    runInsert $ insert (_users appDb) $ insertExpressions [User default_ "alice"]
    users <- runSelectReturningList $ select $
      filter_ (\u -> _userName u `like_` "a%") (all_ (_users appDb))
    liftIO (mapM_ (print . _userName) users)
  close conn
```

`runBeamMSSQLDebug putStrLn conn` prints each statement with its values.
Transactions are those of mssql-simple: `withTransaction conn (runBeamMSSQL conn ...)`.

## How beam's SQL is written for SQL Server

| beam | T-SQL |
| --- | --- |
| `limit_` without `orderBy_` | `SELECT TOP (n)` |
| `orderBy_` with `limit_` / `offset_` | `ORDER BY ... OFFSET m ROWS FETCH NEXT n ROWS ONLY` |
| `offset_` without `orderBy_` | `ORDER BY (SELECT NULL) OFFSET ...` |
| `nullsFirst_` / `nullsLast_` | an extra `CASE WHEN x IS NULL` key |
| a condition as a value (`select (pure (a ==. b))`) | `CASE WHEN ... THEN CAST(1 AS bit) ...` |
| a `Bool` column as a condition | `col = 1` |
| `in_` on rows (composite keys) | `EXISTS (SELECT 1 FROM (VALUES ...))` |
| `charLength_`, `octetLength_`, `trim_` | `LEN`, `DATALENGTH`, `LTRIM(RTRIM(..))` |
| `extract_` | `DATEPART` (as `float`) |
| `every_` / `any_` | `MIN` / `MAX` of `CASE` |
| `concat_` | `+` |
| `runInsertReturningList`, `runUpdateReturningList`, `runDeleteReturningList` | `OUTPUT INSERTED.*` / `DELETED.*` |
| `insertOnConflict` | `MERGE ... WITH (HOLDLOCK)` |
| `selectWith` | `WITH` (no `RECURSIVE` keyword) |

Statements are sent with parameters (`@p1`, `@p2`, ...); equal values share a
parameter. A statement with more than 2000 distinct values (SQL Server accepts
2100 parameters) is sent with literals instead. Large inserts are split into
statements of at most 1000 rows and 2000 values. Rows of an insert that give
`default_` for different columns are inserted by separate statements.

### Types

| Haskell | SQL Server (beam-migrate default) |
| --- | --- |
| `Int16`, `Int32`, `Int64` | `SMALLINT`, `INT`, `BIGINT` |
| `SqlSerial Int32` / `SqlSerial Int64` | `INT IDENTITY(1,1)` / `BIGINT IDENTITY(1,1)` |
| `Word8` | `TINYINT` |
| `Double`, `Float` | `FLOAT`, `REAL` |
| `Scientific` | `NUMERIC(20, 10)` (any `decimal` / `numeric` can be read) |
| `Bool` | `BIT` |
| `Text` | `NVARCHAR(MAX)` |
| `ByteString` | `VARBINARY(MAX)` |
| `Day`, `TimeOfDay` | `DATE`, `TIME(7)` |
| `LocalTime`, `UTCTime` | `DATETIME2(7)` |
| `ZonedTime` | `DATETIMEOFFSET(7)` |
| `UUID` | `UNIQUEIDENTIFIER` |

`Database.Beam.MSSQL.Migrate` has `datetime2`, `datetimeoffset`, `tinyint`,
`uniqueidentifier`, `nvarcharMax` and `varbinaryMax`; `mssqlDataType "MONEY"`
gives any other type.

## beam-migrate

```haskell
import Database.Beam.Migrate
import Database.Beam.Migrate.Simple
import Database.Beam.MSSQL.Migrate (migrationBackend)

checkedDb :: CheckedDatabaseSettings MSSQL AppDb
checkedDb = defaultMigratableDbSettings

runBeamMSSQL conn $ do
  autoMigrate migrationBackend checkedDb
  verifySchema migrationBackend checkedDb
```

`autoMigrate` makes the whole database match the schema (and refuses to drop
data): give the application a database of its own. The connection string of
`backendConnect` (used by the `beam-migrate` tool) is that of
Microsoft.Data.SqlClient, e.g.
`Server=localhost,1433;Database=mydb;User Id=sa;Password=...;TrustServerCertificate=True`.

`NVARCHAR(MAX)`, the default type of `Text`, cannot be a key of an index: give
indexed text columns a length (`varchar (Just 100)`) in a migration.

## Limitations

* Not supported (an error when the statement is written): `filterWhere_`
  (`FILTER`), `nthValue_`, the regression and covariance aggregates,
  `similarTo_`, `unique_`, `distinct_` subquery predicates,
  `intersectAll_` / `exceptAll_`, array and row types, `anyConflict` in
  upserts (`MERGE` needs the columns of the conflict).
* `RESTRICT` foreign key actions are written as `NO ACTION`.
* Bugs of beam itself (all backends), fixed in beam-core 0.11.2.0 and
  beam-migrate 0.6.1.0:
  * `position_` writes `LIKE` (beam-core 0.11.1;
    [haskell-beam/beam#831](https://github.com/haskell-beam/beam/issues/831), fixed by
    [haskell-beam/beam#834](https://github.com/haskell-beam/beam/pull/834));
  * `outerJoin_` of two subqueries gives both the same alias (beam-core
    0.11.1;
    [haskell-beam/beam#832](https://github.com/haskell-beam/beam/issues/832), fixed by
    [haskell-beam/beam#835](https://github.com/haskell-beam/beam/pull/835));
  * `renameTableTo` keeps the old name in the checked table (beam-migrate 0.6;
    [haskell-beam/beam#833](https://github.com/haskell-beam/beam/issues/833), fixed by
    [haskell-beam/beam#836](https://github.com/haskell-beam/beam/pull/836)).

## Tests

```bash
cabal test beam-mssql-test
```

The unit tests check the SQL written, without a server. The integration tests
run against SQL Server; they are skipped unless `MSSQL_HOST` is set:

```bash
MSSQL_HOST=localhost MSSQL_PASSWORD='...' cabal test beam-mssql-integration
```

Other settings: `MSSQL_PORT`, `MSSQL_USER`, `MSSQL_DATABASE`, `MSSQL_CA_FILE`
(validate the server certificate with this CA; otherwise it is trusted),
`MSSQL_MIGRATE_DATABASE` (the database for the beam-migrate tests, created if
missing; `beam_mssql_migrate` by default) and `BEAM_DEBUG` (print statements).

## License

BSD-3-Clause
