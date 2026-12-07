# Changelog for persistent-mssql

## Unreleased changes

- Project skeleton: cabal package, unit / integration test suites, CI.
- The `SqlBackend`: `?` placeholders as parameters of `sp_executesql` (NULL
  inline), streamed result sets, transactions with isolation levels,
  `OUTPUT INSERTED` keys, `OFFSET ... FETCH`, `[name]` escaping;
  `withMSSQLPool`, `withMSSQLConn`, `createMSSQLPool`, `openMSSQLConn`.
