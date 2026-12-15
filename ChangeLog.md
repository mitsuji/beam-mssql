# Revision history for beam-mssql

## 0.1.1.0

* Requires mssql-simple 0.8 and ms-tds 0.6, which read the rows faster.
  Their `RawBytes` is a strict `ByteString` (the internal modules that use
  it changed with it).

## 0.1.0.0

* First version: a beam backend for Microsoft SQL Server built on mssql-simple.
