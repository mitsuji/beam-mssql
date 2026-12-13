-- | Connection strings of Microsoft.Data.SqlClient (ADO.NET) and of the
-- ODBC driver, as 'ConnectSettings'.
module Database.Beam.MSSQL.Internal.ConnectionString
  ( parseConnectionString
  , connectionStringPairs
  ) where

import Control.Monad (foldM)
import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd)
import Text.Read (readMaybe)

import Database.MSSQLServer.Connection
  ( ConnectSettings (..), defaultConnectSettings, Authentication (..)
  , Encrypt (..), ApplicationIntent (..) )


-- | The settings of a connection string, on top of 'defaultConnectSettings'
-- (TLS with certificate validation, @Encrypt=True@ as in
-- Microsoft.Data.SqlClient 4.0 or later):
--
-- > Server=tcp:myserver.database.windows.net,1433;Database=mydb;User Id=me;Password=secret;Encrypt=True
-- > Driver={ODBC Driver 18 for SQL Server};Server=localhost;UID=sa;PWD={p;w};TrustServerCertificate=yes
--
-- Keywords (case-insensitive, with or without spaces):
--
-- * @Server@ / @Data Source@ / @Address@ / @Addr@ / @Network Address@:
--   @host@, @host,port@, @tcp:host,port@; @.@ and @(local)@ are localhost.
--   Named instances (@host\\instance@) are not supported (they need the SQL
--   Server Browser): give the port.
-- * @Port@, @Database@ / @Initial Catalog@, @User Id@ / @UID@ / @User@,
--   @Password@ / @PWD@
-- * @Encrypt@: @True@ / @Yes@ / @Mandatory@, @False@ / @No@ / @Optional@,
--   @Strict@ (TDS 8.0)
-- * @TrustServerCertificate@, @HostNameInCertificate@
-- * @Application Name@ / @App@, @ApplicationIntent@ (@ReadOnly@ /
--   @ReadWrite@), @Current Language@ / @Language@
-- * @Connect Timeout@ / @Connection Timeout@ / @Timeout@, @Command Timeout@
--   (seconds), @Packet Size@, @ConnectRetryCount@, @ConnectRetryInterval@
-- * @Authentication@: @SqlPassword@ only (for Microsoft Entra ID, set
--   'csAuthentication' to an 'AccessToken', e.g. from mssql-simple-entra)
--
-- @Driver@ and the keywords of connection pooling are ignored; any other
-- keyword is an error, as are integrated security and MARS.
parseConnectionString :: String -> Either String ConnectSettings
parseConnectionString s = do
  pairs <- connectionStringPairs s
  (settings, (user, pass)) <- foldM set (defaultConnectSettings, (Nothing, Nothing)) pairs
  let auth = case (csAuthentication settings, user, pass) of
        (SqlPassword u p, _, _) -> SqlPassword (maybe u id user) (maybe p id pass)
        (a, _, _) -> a
  return settings { csAuthentication = auth }
  where
    set (cs, up@(u, p)) (key, value) = case normalize key of
      k | k `elem` ["server", "datasource", "address", "addr", "networkaddress"] -> do
            (host, port) <- server value
            return (cs { csHost = host, csPort = maybe (csPort cs) id port }, up)
        | k == "port" -> (\n -> (cs { csPort = n }, up)) <$> number value
        | k `elem` ["database", "initialcatalog"] -> return (cs { csDatabase = value }, up)
        | k `elem` ["userid", "uid", "user", "username"] -> return (cs, (Just value, p))
        | k `elem` ["password", "pwd"] -> return (cs, (u, Just value))
        | k == "encrypt" -> (\e -> (cs { csEncrypt = e }, up)) <$> encrypt value
        | k == "trustservercertificate" -> (\b -> (cs { csTrustServerCertificate = b }, up)) <$> bool value
        | k == "hostnameincertificate" -> return (cs { csHostNameInCertificate = Just value }, up)
        | k `elem` ["applicationname", "app"] -> return (cs { csApplicationName = value }, up)
        | k == "applicationintent" -> (\i -> (cs { csApplicationIntent = i }, up)) <$> intent value
        | k `elem` ["currentlanguage", "language"] -> return (cs { csLanguage = value }, up)
        | k `elem` ["connecttimeout", "connectiontimeout", "timeout"] ->
            (\n -> (cs { csConnectTimeout = if n == 0 then Nothing else Just n }, up)) <$> number value
        | k `elem` ["commandtimeout"] ->
            (\n -> (cs { csCommandTimeout = if n == 0 then Nothing else Just n }, up)) <$> number value
        | k == "packetsize" -> (\n -> (cs { csPacketSize = fromIntegral n }, up)) <$> number value
        | k == "connectretrycount" -> (\n -> (cs { csConnectRetryCount = n }, up)) <$> number value
        | k == "connectretryinterval" -> (\n -> (cs { csConnectRetryInterval = n }, up)) <$> number value
        | k == "authentication" -> case normalize value of
            "sqlpassword" -> return (cs, up)
            _ -> Left ("Authentication=" ++ value ++ " is not supported (set csAuthentication to an AccessToken for Microsoft Entra ID)")
        | k `elem` ["integratedsecurity", "trustedconnection"] -> do
            b <- bool' value
            if b then Left "integrated security is not supported" else return (cs, up)
        | k `elem` ["multipleactiveresultsets", "mars", "marsconnection"] -> do
            b <- bool value
            if b then Left "MARS is not supported" else return (cs, up)
        | k `elem` ignored -> return (cs, up)
        | otherwise -> Left ("unknown keyword: " ++ key)

    ignored = [ "driver", "pooling", "minpoolsize", "maxpoolsize", "connectionlifetime"
              , "loadbalancetimeout", "persistsecurityinfo", "persistsensitiveinfo"
              , "multisubnetfailover", "transparentnetworkipresolution", "enlist" ]

    server v = do
      let v1 = maybe v id (stripPrefixCI "tcp:" v)
          (h, rest) = break (== ',') v1
          host = trim h
      host' <- if '\\' `elem` host
                 then Left ("named instances are not supported (give the port): " ++ v)
                 else return (if host `elem` [".", "(local)", "(localdb)"] then "localhost" else host)
      case rest of
        [] -> return (host', Nothing)
        _ : p -> (\n -> (host', Just n)) <$> number p

    number v = maybe (Left ("not a number: " ++ v)) Right (readMaybe (trim v) :: Maybe Int)

    bool v = case normalize v of
      b | b `elem` ["true", "yes"] -> Right True
        | b `elem` ["false", "no"] -> Right False
      _ -> Left ("not a boolean: " ++ v)
    -- also SSPI for integrated security
    bool' v = if normalize v == "sspi" then Right True else bool v

    encrypt v = case normalize v of
      e | e `elem` ["true", "yes", "mandatory"] -> Right EncryptMandatory
        | e `elem` ["false", "no", "optional"] -> Right EncryptOptional
        | e == "strict" -> Right EncryptStrict
      _ -> Left ("Encrypt: unknown value: " ++ v)

    intent v = case normalize v of
      "readonly" -> Right ReadOnly
      "readwrite" -> Right ReadWrite
      _ -> Left ("ApplicationIntent: unknown value: " ++ v)

    normalize = map toLower . filter (\c -> not (isSpace c) && c /= '_')

    stripPrefixCI p t
      | map toLower (take (length p) t) == p = Just (drop (length p) t)
      | otherwise = Nothing

-- | The keywords and the values of a connection string: @key=value@
-- separated by @;@, values optionally quoted with @'@ or @"@ (doubled to
-- escape) or in braces (@}}@ to escape).
connectionStringPairs :: String -> Either String [(String, String)]
connectionStringPairs = go
  where
    go s = case dropWhile (\c -> isSpace c || c == ';') s of
      [] -> Right []
      s' -> do
        let (k, rest) = break (== '=') s'
        case rest of
          [] -> Left ("no value for " ++ trim k)
          _ : r -> do
            (v, r') <- value (dropWhile isSpace r)
            ((trim k, v) :) <$> go r'

    value s = case s of
      '{' : r -> quoted '}' r
      '\'' : r -> quoted '\'' r
      '"' : r -> quoted '"' r
      _ -> let (v, r) = break (== ';') s in Right (trim v, r)

    quoted close = loop []
      where
        loop acc s = case s of
          c : d : r | c == close && d == close -> loop (c : acc) r
          c : r | c == close -> let r' = dropWhile isSpace r in case r' of
                    [] -> Right (reverse acc, [])
                    ';' : _ -> Right (reverse acc, r')
                    _ -> Left ("unexpected text after a quoted value: " ++ r')
                | otherwise -> loop (c : acc) r
          [] -> Left "unterminated quoted value"

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
