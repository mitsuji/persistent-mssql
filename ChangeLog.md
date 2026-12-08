# Changelog for persistent-mssql

## 0.1.0.0

First release: a Microsoft SQL Server backend for persistent (2.14 - 2.18),
built on mssql-simple (>= 0.7.2) and ms-tds, without ODBC.

- The `SqlBackend`: `?` placeholders as parameters of `sp_executesql` (NULL
  inline; the values of a statement of more than 2100 parameters written in
  its SQL), streamed result sets, transactions with isolation levels,
  `OUTPUT INSERTED` keys, `OFFSET ... FETCH`, `[name]` escaping;
  `withMSSQLPool`, `withMSSQLConn`, `createMSSQLPool`, `openMSSQLConn`.
- Migration: tables, columns, defaults, computed columns, unique
  constraints and foreign keys, read from the catalog views. A unique key
  with a nullable column is a filtered unique index.
- `upsert`, `putMany` and `repsertMany` by `MERGE`; `IDENTITY_INSERT` for
  the inserts with a key.
- Passes the tests of persistent-test (but those that do not apply to SQL
  Server: see the README).
