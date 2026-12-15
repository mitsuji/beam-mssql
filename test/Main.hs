{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | The SQL beam-mssql writes, without a server.
module Main (main) where

import           Data.Int
import           Data.Scientific (Scientific)
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as B
import           Data.Time
import qualified Data.UUID.Types as UUID
import           Data.Word
import           Test.Hspec

import           Database.Beam
import           Database.Beam.Backend.SQL
import           Database.Beam.Backend.SQL.BeamExtensions
import           Database.Beam.MSSQL
import           Database.Beam.MSSQL.Syntax hiding (insertValues, insertOnConflict)
import           Database.MSSQLServer.Query.Param (Param (..), ParamValue (..))
import           Database.Tds.Message (TypeInfo (..))

import           Database.Beam.Haskell.Syntax (HsDataType (..))
import           Database.Beam.MSSQL.Migrate (mssqlDataTypeFromCatalog, mssqlTypeToHs)
import           Data.List (isInfixOf)

import           Cases

lit :: forall a s. BeamSqlBackendCanSerialize MSSQL a => a -> QExpr MSSQL s a
lit = val_

-- | A value as a literal.
valueLit :: HasSqlValueSyntax MSSQLValueSyntax a => a -> Text
valueLit = renderLiteral . fromMSSQLValue . sqlValueSyntax

-- | The type of a value's parameter.
valueType :: HasSqlValueSyntax MSSQLValueSyntax a => a -> String
valueType x = case renderParameterized (fromMSSQLValue (sqlValueSyntax x)) of
  (_, [Param _ _ (ParamValue ti _)]) -> show ti
  r -> error ("not one parameter: " ++ show r)

dataType :: MSSQLDataTypeSyntax -> Text
dataType = renderLiteral . fromMSSQLDataType

main :: IO ()
main = hspec $ do
  describe "select" $ do
    it "reads a table" $
      selectSql (select allUsers) `shouldBe`
        "SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0]"
    it "quotes identifiers" $
      selectSql (select (fmap _userName (filter_ (\u -> _userName u ==. "a]b") allUsers))) `shouldBe`
        "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE ([t0].[name]) = (N'a]b')"
    it "uses a bit column as a condition" $
      selectSql (select (fmap _userName (filter_ _userActive allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE ([t0].[active]) = 1"
    it "selects a condition as a value" $
      selectSql (select (fmap (\u -> _userName u ==. "x") allUsers)) `shouldBe` "SELECT CASE WHEN ([t0].[name]) = (N'x') THEN CAST(1 AS bit) WHEN NOT (([t0].[name]) = (N'x')) THEN CAST(0 AS bit) END AS [res0] FROM [users] AS [t0]"
    it "negates a bit column" $
      selectSql (select (fmap _userName (filter_ (not_ . _userActive) allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE NOT (([t0].[active]) = 1)"
    it "selects literal booleans" $
      selectSql (select (pure (lit True, lit False))) `shouldBe` "SELECT CAST(1 AS bit) AS [res0], CAST(0 AS bit) AS [res1]"
    it "writes FETCH for a limit with an order" $
      selectSql (select (limit_ 10 (orderBy_ (asc_ . _userName) allUsers))) `shouldBe` "SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0] ORDER BY [t0].[name] ASC OFFSET 0 ROWS FETCH NEXT 10 ROWS ONLY"
    it "writes TOP for a limit without order" $
      selectSql (select (limit_ 10 allUsers)) `shouldBe` "SELECT TOP (10) [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0]"
    it "writes OFFSET for an offset" $
      selectSql (select (offset_ 5 (orderBy_ (asc_ . _userName) allUsers))) `shouldBe` "SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0] ORDER BY [t0].[name] ASC OFFSET 5 ROWS"
    it "writes OFFSET and FETCH for both" $
      selectSql (select (limit_ 10 (offset_ 5 (orderBy_ (desc_ . _userName) allUsers)))) `shouldBe` "SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0] ORDER BY [t0].[name] DESC OFFSET 5 ROWS FETCH NEXT 10 ROWS ONLY"
    it "orders by (SELECT NULL) to page without an order" $
      selectSql (select (limit_ 10 (offset_ 5 allUsers))) `shouldBe` "SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0] ORDER BY (SELECT NULL) OFFSET 5 ROWS FETCH NEXT 10 ROWS ONLY"
    it "pages DISTINCT in a subquery" $
      selectSql (select (limit_ 2 (offset_ 1 (nub_ (fmap _userName allUsers))))) `shouldBe` "SELECT * FROM (SELECT DISTINCT [t0].[name] AS [res0] FROM [users] AS [t0]) AS [t__paged] ORDER BY (SELECT NULL) OFFSET 1 ROWS FETCH NEXT 2 ROWS ONLY"
    it "pages a UNION in a subquery" $
      selectSql (select (limit_ 2 (offset_ 1 (union_ (fmap _userName allUsers) (fmap _postTitle (all_ (_posts testDb))))))) `shouldBe` "SELECT * FROM (SELECT [t0].[name] AS [res0] FROM [users] AS [t0] UNION SELECT [t0].[title] AS [res0] FROM [posts] AS [t0]) AS [t__paged] ORDER BY (SELECT NULL) OFFSET 1 ROWS FETCH NEXT 2 ROWS ONLY"
    it "writes NULLS FIRST / LAST with CASE" $
      selectSql (select (orderBy_ (\u -> (nullsFirst_ (asc_ (_userAge u)), nullsLast_ (desc_ (_userName u)))) allUsers)) `shouldBe` "SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0] ORDER BY CASE WHEN ([t0].[age]) IS NULL THEN 0 ELSE 1 END, [t0].[age] ASC, CASE WHEN ([t0].[name]) IS NULL THEN 1 ELSE 0 END, [t0].[name] DESC OFFSET 0 ROWS"
    it "selects without FROM" $
      selectSql (select (pure (lit (1 :: Int32)))) `shouldBe` "SELECT 1 AS [res0]"
    it "writes IS NULL for Maybe comparisons with Nothing" $
      selectSql (select (fmap _userName (filter_ (\u -> _userAge u ==. nothing_) allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE (CASE WHEN (([t0].[age]) IS NULL) AND ((NULL) IS NULL) THEN CAST(1 AS bit) WHEN (([t0].[age]) IS NULL) OR ((NULL) IS NULL) THEN CAST(0 AS bit) ELSE CASE WHEN ([t0].[age]) = (NULL) THEN CAST(1 AS bit) WHEN NOT (([t0].[age]) = (NULL)) THEN CAST(0 AS bit) END END) = 1"
    it "writes SQL comparisons for ==?." $
      selectSql (select (fmap (\u -> possiblyNullBool_ (_userAge u ==?. just_ 1)) allUsers)) `shouldBe` "SELECT CASE WHEN ([t0].[age]) = (1) THEN CAST(1 AS bit) WHEN NOT (([t0].[age]) = (1)) THEN CAST(0 AS bit) END AS [res0] FROM [users] AS [t0]"

  describe "expressions" $ do
    it "writes string functions" $
      selectSql (select (pure ( as_ @Int32 (charLength_ (lit ("ab" :: Text))), as_ @Int32 (octetLength_ (lit ("ab" :: Text)))
                              , trim_ (lit ("ab" :: Text)), concat_ [lit ("a" :: Text), lit "b"]
                              , lower_ (lit ("A" :: Text))))) `shouldBe` "SELECT (LEN((N'ab') + N'.') - 1) AS [res0], DATALENGTH(N'ab') AS [res1], LTRIM(RTRIM(N'ab')) AS [res2], ((N'a') + (N'b')) AS [res3], LOWER(N'A') AS [res4]"
    it "writes position_ with CHARINDEX (haskell-beam/beam#831)" $
      selectSql (select (pure (as_ @Int32 (position_ (lit ("b" :: Text)) (lit "abc"))))) `shouldBe` "SELECT CHARINDEX(N'b', N'abc') AS [res0]"
    it "writes LIKE, BETWEEN and IN" $
      selectSql (select (fmap _userName (filter_ (\u -> (_userName u `like_` "a%") &&. between_ (_userId u) 1 3 &&. _userName u `in_` ["a", "b"]) allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE (([t0].[name]) LIKE (N'a%')) AND ((([t0].[id]) BETWEEN (1) AND (3)) AND (([t0].[name]) IN (N'a', N'b')))"
    it "writes a row IN with EXISTS" $
      selectSql (select (fmap _pairV (filter_ (\p -> primaryKey p `in_` [PairKey 1 "a", PairKey 2 "b"]) (all_ (_pairs testDb))))) `shouldBe` "SELECT [t0].[v] AS [res0] FROM [pairs] AS [t0] WHERE EXISTS (SELECT 1 FROM (VALUES (1, N'a'), (2, N'b')) AS [r__]([c0], [c1]) WHERE ([t0].[a]) = [r__].[c0] AND ([t0].[b]) = [r__].[c1])"
    it "writes a row comparison" $
      selectSql (select (fmap _pairV (filter_ (\p -> primaryKey p ==. PairKey 1 "a") (all_ (_pairs testDb))))) `shouldBe` "SELECT [t0].[v] AS [res0] FROM [pairs] AS [t0] WHERE (([t0].[a]) = (1)) AND (([t0].[b]) = (N'a'))"
    it "writes CASE" $
      selectSql (select (fmap (\u -> if_ [_userActive u `then_` lit (1 :: Int32)] (else_ 0)) allUsers)) `shouldBe` "SELECT CASE WHEN ([t0].[active]) = 1 THEN 1 ELSE 0 END AS [res0] FROM [users] AS [t0]"
    it "writes COALESCE" $
      selectSql (select (fmap (\u -> fromMaybe_ 0 (_userAge u)) allUsers)) `shouldBe` "SELECT COALESCE([t0].[age], 0) AS [res0] FROM [users] AS [t0]"
    it "writes CAST" $
      selectSql (select (pure (cast_ (lit (1 :: Int32)) (varchar (Just 10)) :: QExpr MSSQL QBaseScope Text))) `shouldBe` "SELECT CAST((1) AS NVARCHAR(10)) AS [res0]"
    it "writes EXTRACT with DATEPART" $
      selectSql (select (pure (extract_ year_ (lit (fromGregorian 2026 1 2)), extract_ seconds_ (lit (TimeOfDay 1 2 3.5))))) `shouldBe` "SELECT CAST(DATEPART(year, CAST('2026-01-02' AS date)) AS FLOAT) AS [res0], CAST((DATEPART(second, CAST('01:02:03.5' AS time(7))) + DATEPART(nanosecond, CAST('01:02:03.5' AS time(7))) / 1000000000.0) AS FLOAT) AS [res1]"
    it "writes the current time" $
      selectSql (select (pure currentTimestamp_)) `shouldBe` "SELECT SYSDATETIME() AS [res0]"
    it "writes isTrue_ and friends" $
      selectSql (select (fmap (\u -> (isTrue_ (sqlBool_ (_userActive u)), isNotFalse_ (_userAge u ==?. just_ 1))) allUsers)) `shouldBe` "SELECT CASE WHEN COALESCE([t0].[active], 0) = 1 THEN CAST(1 AS bit) ELSE CAST(0 AS bit) END AS [res0], CASE WHEN COALESCE(CASE WHEN ([t0].[age]) = (1) THEN CAST(1 AS bit) WHEN NOT (([t0].[age]) = (1)) THEN CAST(0 AS bit) END, 1) <> 0 THEN CAST(1 AS bit) ELSE CAST(0 AS bit) END AS [res1] FROM [users] AS [t0]"
    it "writes EXISTS" $
      selectSql (select (fmap _userName (filter_ (\u -> exists_ (filter_ (\p -> _postAuthor p ==. primaryKey u) (all_ (_posts testDb)))) allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE EXISTS (SELECT [sub_t0].[id] AS [res0], [sub_t0].[author_id] AS [res1], [sub_t0].[title] AS [res2], [sub_t0].[score] AS [res3] FROM [posts] AS [sub_t0] WHERE ([sub_t0].[author_id]) = ([t0].[id]))"
    it "writes a condition that is never unknown once, as a value" $ do
      selectSql (select (fmap (\u -> (exists_ (filter_ (\p -> _postAuthor p ==. primaryKey u) (all_ (_posts testDb))), isNothing_ (_userAge u) &&. not_ (isJust_ (_userAge u)))) allUsers)) `shouldBe` "SELECT CASE WHEN EXISTS (SELECT [sub_t0].[id] AS [res0], [sub_t0].[author_id] AS [res1], [sub_t0].[title] AS [res2], [sub_t0].[score] AS [res3] FROM [posts] AS [sub_t0] WHERE ([sub_t0].[author_id]) = ([t0].[id])) THEN CAST(1 AS bit) ELSE CAST(0 AS bit) END AS [res0], CASE WHEN (([t0].[age]) IS NULL) AND (NOT (([t0].[age]) IS NOT NULL)) THEN CAST(1 AS bit) ELSE CAST(0 AS bit) END AS [res1] FROM [users] AS [t0]"
    it "writes quantified comparisons" $
      selectSql (select (fmap _userName (filter_ (\u -> _userAge u >*. anyOf_ (fmap _userAge allUsers)) allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE ([t0].[age]) > ANY (SELECT [sub_t0].[age] AS [res0] FROM [users] AS [sub_t0])"
    it "writes quantified comparisons on a list" $
      selectSql (select (fmap _userName (filter_' (\u -> _userAge u ==*. anyIn_ [just_ 1, just_ 2]) allUsers))) `shouldBe` "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] WHERE ([t0].[age]) = ANY (SELECT [q__].[v] FROM (VALUES (1), (2)) AS [q__]([v]))"

  describe "joins and grouping" $ do
    it "writes an inner join" $
      selectSql (select (do { u <- allUsers; p <- join_ (_posts testDb) (\p -> _postAuthor p ==. primaryKey u); pure (_userName u, _postTitle p) })) `shouldBe` "SELECT [t0].[name] AS [res0], [t1].[title] AS [res1] FROM [users] AS [t0] INNER JOIN [posts] AS [t1] ON ([t1].[author_id]) = ([t0].[id])"
    it "writes a left join" $
      selectSql (select (do { u <- allUsers; p <- leftJoin_ (all_ (_posts testDb)) (\p -> _postAuthor p ==. primaryKey u); pure (_userName u, _postTitle p) })) `shouldBe` "SELECT [t0].[name] AS [res0], [t1].[title] AS [res1] FROM [users] AS [t0] LEFT JOIN [posts] AS [t1] ON ([t1].[author_id]) = ([t0].[id])"
    it "writes a full outer join of two subqueries with two aliases (haskell-beam/beam#832)" $
      selectSql (select (outerJoin_ (filter_ (\u -> _userId u >. 1) allUsers) (filter_ (\p -> _postScore p >. 1) (all_ (_posts testDb)))
                                    (\(u, p) -> _postAuthor p ==. primaryKey u))) `shouldBe` "SELECT [t0].[res0] AS [res0], [t0].[res1] AS [res1], [t0].[res2] AS [res2], [t0].[res3] AS [res3], [t1].[res0] AS [res4], [t1].[res1] AS [res5], [t1].[res2] AS [res6], [t1].[res3] AS [res7] FROM (SELECT [t0].[id] AS [res0], [t0].[name] AS [res1], [t0].[age] AS [res2], [t0].[active] AS [res3] FROM [users] AS [t0] WHERE ([t0].[id]) > (1)) AS [t0] FULL OUTER JOIN (SELECT [t0].[id] AS [res0], [t0].[author_id] AS [res1], [t0].[title] AS [res2], [t0].[score] AS [res3] FROM [posts] AS [t0] WHERE ([t0].[score]) > (CAST(1.0 AS float))) AS [t1] ON ([t1].[res1]) = ([t0].[res0])"
    it "writes a cross join" $
      selectSql (select ((,) <$> fmap _userName allUsers <*> fmap _pairV (all_ (_pairs testDb)))) `shouldBe` "SELECT [t0].[name] AS [res0], [t1].[v] AS [res1] FROM [users] AS [t0] CROSS JOIN [pairs] AS [t1]"
    it "groups" $
      selectSql (select (aggregate_ (\p -> let UserId a = _postAuthor p in (group_ a, as_ @Int32 countAll_, sum_ (_postScore p))) (all_ (_posts testDb)))) `shouldBe` "SELECT [t0].[author_id] AS [res0], COUNT(*) AS [res1], SUM([t0].[score]) AS [res2] FROM [posts] AS [t0] GROUP BY [t0].[author_id]"
    it "writes HAVING" $
      selectSql (select (filter_ (\(_, n) -> n >. 1) (aggregate_ (\p -> let UserId a = _postAuthor p in (group_ a, as_ @Int32 countAll_)) (all_ (_posts testDb))))) `shouldBe` "SELECT [t0].[author_id] AS [res0], COUNT(*) AS [res1] FROM [posts] AS [t0] GROUP BY [t0].[author_id] HAVING (COUNT(*)) > (1)"
    it "writes every_ / any_ with MIN / MAX" $
      selectSql (select (aggregate_ (\u -> (every_ (sqlBool_ (_userActive u)), any_ (sqlBool_ (_userActive u)))) allUsers)) `shouldBe` "SELECT CAST(MIN(CASE WHEN ([t0].[active]) = 1 THEN 1 WHEN NOT (([t0].[active]) = 1) THEN 0 END) AS bit) AS [res0], CAST(MAX(CASE WHEN ([t0].[active]) = 1 THEN 1 WHEN NOT (([t0].[active]) = 1) THEN 0 END) AS bit) AS [res1] FROM [users] AS [t0]"
    it "writes window functions" $
      selectSql (select (withWindow_ (\u -> frame_ (partitionBy_ (_userActive u)) (orderPartitionBy_ (asc_ (_userName u))) noBounds_)
                                     (\u w -> (_userName u, as_ @Int32 (rowNumber_ `over_` w))) allUsers)) `shouldBe` "SELECT [t0].[name] AS [res0], ROW_NUMBER() OVER (PARTITION BY [t0].[active] ORDER BY [t0].[name] ASC) AS [res1] FROM [users] AS [t0]"

  describe "set operations and CTEs" $ do
    it "writes UNION, INTERSECT and EXCEPT" $ do
      let a = fmap _userName allUsers
          b = fmap _postTitle (all_ (_posts testDb))
      map selectSql [select (union_ a b), select (unionAll_ a b), select (intersect_ a b), select (except_ a b)] `shouldBe` ["SELECT [t0].[name] AS [res0] FROM [users] AS [t0] UNION SELECT [t0].[title] AS [res0] FROM [posts] AS [t0]", "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] UNION ALL SELECT [t0].[title] AS [res0] FROM [posts] AS [t0]", "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] INTERSECT SELECT [t0].[title] AS [res0] FROM [posts] AS [t0]", "SELECT [t0].[name] AS [res0] FROM [users] AS [t0] EXCEPT SELECT [t0].[title] AS [res0] FROM [posts] AS [t0]"]
    it "writes a CTE without RECURSIVE" $
      selectSql (selectWith (do { us <- selecting (filter_ _userActive allUsers); pure (fmap _userName (reuse us)) })) `shouldBe` "WITH [cte0]([res0], [res1], [res2], [res3]) AS (SELECT [cte0_0].[id] AS [res0], [cte0_0].[name] AS [res1], [cte0_0].[age] AS [res2], [cte0_0].[active] AS [res3] FROM [users] AS [cte0_0] WHERE ([cte0_0].[active]) = 1) SELECT [t0].[res1] AS [res0] FROM [cte0] AS [t0]"

  describe "parameters" $ do
    it "numbers values and shares equal ones" $
      selectParams (select (fmap _userName (filter_ (\u -> _userName u ==. "x" ||. _userName u ==. "y" ||. _userName u ==. "x") allUsers)))
        `shouldSatisfy` (\(t, ps) -> length ps == 2 && "@p1" `T.isInfixOf` t && "@p2" `T.isInfixOf` t && not ("@p3" `T.isInfixOf` t))
    it "writes literals above 2000 values" $ do
      let (t, ps) = selectParams (select (fmap _userName (filter_ (\u -> _userId u `in_` map (lit . SqlSerial) [1 .. 2001]) allUsers)))
      length ps `shouldBe` 0
      "2001" `T.isInfixOf` t `shouldBe` True
    it "keeps parameters up to 2000 values" $ do
      let (_, ps) = selectParams (select (fmap _userName (filter_ (\u -> _userId u `in_` map (lit . SqlSerial) [1 .. 2000]) allUsers)))
      length ps `shouldBe` 2000

  describe "values" $ do
    it "writes literals" $ do
      [ valueLit (1 :: Int32)
        , valueLit (-5 :: Int64)
        , valueLit True
        , valueLit (1.5 :: Double)
        , valueLit ("it's" :: Text)
        , valueLit (B.pack [0, 255])
        , valueLit (fromGregorian 1 2 3)
        , valueLit (TimeOfDay 1 2 3.25)
        , valueLit (LocalTime (fromGregorian 2026 1 2) (TimeOfDay 3 4 5))
        , valueLit (UTCTime (fromGregorian 2026 1 2) 0)
        , valueLit (ZonedTime (LocalTime (fromGregorian 2026 1 2) (TimeOfDay 3 4 5)) (hoursToTimeZone 9))
        , valueLit UUID.nil
        , valueLit (Nothing :: Maybe Int32)
        , valueLit (12.50 :: Scientific)
        , valueLit (maxBound :: Word64)
        ] `shouldBe` ["1", "-5", "CAST(1 AS bit)", "CAST(1.5 AS float)", "N'it''s'", "0x00ff", "CAST('0001-02-03' AS date)", "CAST('01:02:03.25' AS time(7))", "CAST('2026-01-02 03:04:05' AS datetime2(7))", "CAST('2026-01-02 00:00:00' AS datetime2(7))", "CAST('2026-01-02 03:04:05 +09:00' AS datetimeoffset(7))", "CAST('00000000-0000-0000-0000-000000000000' AS uniqueidentifier)", "NULL", "CAST(12.5 AS decimal(3, 1))", "CAST(18446744073709551615.0 AS decimal(20, 0))"]
    it "chooses parameter types" $ do
      valueType (1 :: Int8) `shouldBe` show (TIIntN2)
      valueType (1 :: Int16) `shouldBe` show (TIIntN2)
      valueType (1 :: Int32) `shouldBe` show (TIIntN4)
      valueType (1 :: Int64) `shouldBe` show (TIIntN8)
      valueType (1 :: Word8) `shouldBe` show (TIIntN1)
      valueType (1 :: Word16) `shouldBe` show (TIIntN4)
      valueType (1 :: Word32) `shouldBe` show (TIIntN8)
      valueType True `shouldBe` show (TIBitN)
      valueType (1 :: Double) `shouldBe` show (TIFltN8)
      valueType (1.25 :: Scientific) `shouldBe` show (TIDecimalN 3 2)
      valueType (-0.5 :: Scientific) `shouldBe` show (TIDecimalN 1 1)
      valueType (1e3 :: Scientific) `shouldBe` show (TIDecimalN 4 0)
      valueType (fromGregorian 2026 1 1) `shouldBe` show (TIDate)
      valueType UUID.nil `shouldBe` show (TIGUID)

  describe "data types" $ do
    it "writes SQL Server types" $ do
      [ dataType (varCharType (Just 10) Nothing)
        , dataType (varCharType Nothing Nothing)
        , dataType (charType (Just 3) Nothing)
        , dataType booleanType
        , dataType doubleType
        , dataType (timestampType Nothing False)
        , dataType (timestampType Nothing True)
        , dataType binaryLargeObjectType
        , dataType characterLargeObjectType
        , dataType (numericType (Just (10, Just 2)))
        , dataType mssqlIdentityType
        ] `shouldBe` ["NVARCHAR(10)", "NVARCHAR(MAX)", "NCHAR(3)", "BIT", "FLOAT", "DATETIME2(7)", "DATETIMEOFFSET(7)", "VARBINARY(MAX)", "NVARCHAR(MAX)", "NUMERIC(10, 2)", "INT IDENTITY(1,1)"]

  describe "types read from the catalog" $ do
    let cat t l p s = mssqlDataTypeFromCatalog t l p s False 1 1
    it "equal the types of a schema" $ do
      cat "nvarchar" (-1) 0 0 `shouldBe` varCharType Nothing Nothing
      cat "nvarchar" 200 0 0 `shouldBe` varCharType (Just 100) Nothing
      cat "nchar" 2 0 0 `shouldBe` charType Nothing Nothing
      cat "int" 4 10 0 `shouldBe` intType
      cat "bigint" 8 19 0 `shouldBe` bigIntType
      cat "float" 8 53 0 `shouldBe` doubleType
      cat "real" 4 24 0 `shouldBe` floatType (Just 10)
      cat "decimal" 9 18 0 `shouldBe` decimalType Nothing
      cat "numeric" 13 20 10 `shouldBe` numericType (Just (20, Just 10))
      cat "datetime2" 8 27 7 `shouldBe` timestampType Nothing False
      cat "datetimeoffset" 10 34 3 `shouldBe` timestampType (Just 3) True
      cat "time" 5 16 7 `shouldBe` timeType Nothing False
      cat "varbinary" (-1) 0 0 `shouldBe` binaryLargeObjectType
      cat "bit" 1 1 0 `shouldBe` booleanType
      cat "uniqueidentifier" 16 0 0 `shouldBe` mssqlUniqueIdentifierType
      cat "tinyint" 1 3 0 `shouldBe` mssqlDataType "tinyint"
      mssqlDataTypeFromCatalog "int" 4 10 0 True 1 1 `shouldBe` mssqlIdentityType
    it "keeps other types as they are" $ do
      dataType (cat "varchar" 10 0 0) `shouldBe` "VARCHAR(10)"
      dataType (cat "money" 8 19 4) `shouldBe` "MONEY"
      dataType (mssqlDataTypeFromCatalog "int" 4 10 0 True 100 5) `shouldBe` "INT IDENTITY(100,5)"
    it "convert to Haskell" $ do
      fmap (show . hsDataTypeType) (mssqlTypeToHs (numericType (Just (20, Just 10)))) `shouldSatisfy` maybe False ("Scientific" `isInfixOf`)
      fmap (show . hsDataTypeType) (mssqlTypeToHs mssqlIdentityType) `shouldSatisfy` maybe False ("SqlSerial" `isInfixOf`)
      fmap (show . hsDataTypeType) (mssqlTypeToHs (timestampType (Just 3) False)) `shouldSatisfy` maybe False ("LocalTime" `isInfixOf`)
      fmap (show . hsDataTypeType) (mssqlTypeToHs (mssqlDataType "money")) `shouldBe` Nothing

  describe "insert" $ do
    it "writes VALUES" $
      insertSql (insert (_pairs testDb) (insertValues [Pair 1 "a" 2, Pair 3 "b" 4])) `shouldBe` ["INSERT INTO [pairs] ([a], [b], [v]) VALUES (1, N'a', 2), (3, N'b', 4)"]
    it "leaves out DEFAULT columns" $
      insertSql (insert (_users testDb) (insertExpressions [User default_ "a" nothing_ (val_ True)])) `shouldBe` ["INSERT INTO [users] ([name], [age], [active]) VALUES (N'a', NULL, CAST(1 AS bit))"]
    it "splits rows with different DEFAULT columns" $
      insertSql (insert (_users testDb) (insertExpressions [ User default_ "a" nothing_ (val_ True)
                                                           , User (val_ 5) "b" nothing_ default_ ])) `shouldBe` ["INSERT INTO [users] ([name], [age], [active]) VALUES (N'a', NULL, CAST(1 AS bit))", "INSERT INTO [users] ([id], [name], [age]) VALUES (5, N'b', NULL)"]
    it "writes DEFAULT VALUES" $
      insertSql (insert (_users testDb) (insertExpressions [User default_ default_ default_ default_, User default_ default_ default_ default_]))
        `shouldBe` ["INSERT INTO [users] DEFAULT VALUES", "INSERT INTO [users] DEFAULT VALUES"]
    it "splits more than 1000 rows" $
      map (T.count "),") (insertSql (insert (_pairs testDb) (insertValues [ Pair i "a" i | i <- [1 .. 2500] ])))
        `shouldBe` [665, 665, 665, 501]
    it "keeps statements to 2000 values" $
      length (insertSql (insert (_users testDb) (insertExpressions [ User default_ (val_ (T.pack (show i))) (val_ (Just i)) (val_ True) | i <- [1 .. 1000 :: Int32] ])))
        `shouldBe` 2
    it "inserts from a SELECT" $
      insertSql (insert (_pairs testDb) (insertFrom (fmap (\p -> p { _pairV = _pairV p + 1 }) (all_ (_pairs testDb))))) `shouldBe` ["INSERT INTO [pairs] ([a], [b], [v]) SELECT [t0].[a] AS [res0], [t0].[b] AS [res1], ([t0].[v]) + (1) AS [res2] FROM [pairs] AS [t0]"]
    it "writes MERGE for an upsert" $
      insertSql (insertOnConflict (_pairs testDb) (insertValues [Pair 1 "a" 2]) (conflictingFields primaryKey)
                   (onConflictUpdateSet (\p new -> _pairV p <-. _pairV new + current_ (_pairV p)))) `shouldBe` ["MERGE INTO [pairs] WITH (HOLDLOCK) AS [target] USING (VALUES (1, N'a', 2)) AS [excluded] ([a], [b], [v]) ON ([target].[a]) = ([excluded].[a]) AND ([target].[b]) = ([excluded].[b]) WHEN MATCHED THEN UPDATE SET [v] = ([excluded].[v]) + ([target].[v]) WHEN NOT MATCHED THEN INSERT ([a], [b], [v]) VALUES ([excluded].[a], [excluded].[b], [excluded].[v]);"]
    it "writes MERGE with a condition" $
      insertSql (insertOnConflict (_pairs testDb) (insertValues [Pair 1 "a" 2]) (conflictingFields primaryKey)
                   (onConflictUpdateSetWhere (\p new -> _pairV p <-. _pairV new) (\p _ -> current_ (_pairV p) <. 10))) `shouldBe` ["MERGE INTO [pairs] WITH (HOLDLOCK) AS [target] USING (VALUES (1, N'a', 2)) AS [excluded] ([a], [b], [v]) ON ([target].[a]) = ([excluded].[a]) AND ([target].[b]) = ([excluded].[b]) WHEN MATCHED AND (([target].[v]) < (10)) THEN UPDATE SET [v] = [excluded].[v] WHEN NOT MATCHED THEN INSERT ([a], [b], [v]) VALUES ([excluded].[a], [excluded].[b], [excluded].[v]);"]
    it "writes MERGE that does nothing on a conflict" $
      insertSql (insertOnConflict (_pairs testDb) (insertValues [Pair 1 "a" 2]) (conflictingFields primaryKey) onConflictDoNothing) `shouldBe` ["MERGE INTO [pairs] WITH (HOLDLOCK) AS [target] USING (VALUES (1, N'a', 2)) AS [excluded] ([a], [b], [v]) ON ([target].[a]) = ([excluded].[a]) AND ([target].[b]) = ([excluded].[b]) WHEN NOT MATCHED THEN INSERT ([a], [b], [v]) VALUES ([excluded].[a], [excluded].[b], [excluded].[v]);"]

  describe "update and delete" $ do
    it "writes UPDATE" $
      updateSql (update (_users testDb) (\u -> _userAge u <-. just_ 1) (\u -> _userName u ==. "a")) `shouldBe` "UPDATE [users] SET [age] = 1 WHERE ([name]) = (N'a')"
    it "writes UPDATE with a bit condition" $
      updateSql (update (_users testDb) (\u -> _userActive u <-. val_ False) _userActive) `shouldBe` "UPDATE [users] SET [active] = CAST(0 AS bit) WHERE ([active]) = 1"
    it "writes save" $
      updateSql (save (_pairs testDb) (Pair 1 "a" 5)) `shouldBe` "UPDATE [pairs] SET [v] = 5 WHERE ((1) = ([a])) AND ((N'a') = ([b]))"
    it "writes DELETE" $
      deleteSql (delete (_users testDb) (\u -> _userName u ==. "a")) `shouldBe` "DELETE FROM [users] WHERE ([name]) = (N'a')"
