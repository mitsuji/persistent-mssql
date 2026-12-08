# Changelog for persistent-mssql

## Unreleased changes

- Project skeleton: cabal package, unit / integration test suites, CI.
- The `SqlBackend`: `?` placeholders as parameters of `sp_executesql` (NULL
  inline), streamed result sets, transactions with isolation levels,
  `OUTPUT INSERTED` keys, `OFFSET ... FETCH`, `[name]` escaping;
  `withMSSQLPool`, `withMSSQLConn`, `createMSSQLPool`, `openMSSQLConn`.
- Migration: tables, columns, defaults, computed columns, unique
  constraints and foreign keys, read from the catalog views. A unique key
  with a nullable column is a filtered unique index.
- `upsert`, `putMany` and `repsertMany` by `MERGE`; `IDENTITY_INSERT` for
  the inserts with a key.
- The tests of persistent-test.
- `limitOffset` takes only an `ORDER BY` of the query itself (not one in a
  literal, a comment, a subquery or `OVER (...)`).
- The values of a statement of more than 2100 parameters are written in its
  SQL.
- `upsert` with a NULL in a unique key inserts the record (it failed).
- `putMany` updates the columns of the unique keys too, as MySQL.
