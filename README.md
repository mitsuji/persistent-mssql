# persistent-mssql

Microsoft SQL Server backend for [persistent](https://hackage.haskell.org/package/persistent),
written in Haskell: no ODBC driver or C library is needed.

It is built on [mssql-simple](https://github.com/mitsuji/mssql-simple) and
[ms-tds](https://github.com/mitsuji/ms-tds), so it supports what they support:
SQL Server and Azure SQL Database (TDS 7.4), TLS with certificate validation,
TDS 8.0 strict encryption and Microsoft Entra ID tokens.

**Status: work in progress** (not on Hackage yet): the `SqlBackend` (queries,
CRUD, transactions, streaming) works; migration and upsert are not done yet.
See [docs/plan.md](docs/plan.md) (in Japanese).

## Usage

```haskell
import Control.Monad.Logger (runStdoutLoggingT)
import Database.Persist.Sql
import Database.Persist.MSSQL

main :: IO ()
main = runStdoutLoggingT $ withMSSQLPool settings 10 $ \pool ->
  liftIO $ flip runSqlPool pool $ do
    ...
  where
    settings = defaultConnectSettings
      { csHost = "localhost"
      , csDatabase = "test"
      , csAuthentication = SqlPassword "sa" "..."
      }
```

- `PersistNull` is sent as the SQL `NULL` (not as a parameter), so it fits
  columns of every type.
- `UTCTime` is a `datetime2` in UTC; `Text` is `nvarchar`; `Rational` is
  `decimal(38, s)` (`float` when it has no finite decimal expansion).
- The rows of a query are streamed (`selectSource`): other queries can run
  on the connection meanwhile (the rest of the rows are then read into
  memory).
- `exists` / `existsBy` are rewritten to `SELECT CASE WHEN EXISTS(...)`.
- Tables must exist: migration is not supported yet.

## Build and test

```
cabal build
cabal test persistent-mssql-test
```

The integration tests need a SQL Server, e.g. in docker:

```
docker run -d --name mssql -e ACCEPT_EULA=Y -e 'MSSQL_SA_PASSWORD=Passw0rd!x' -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest
MSSQL_HOST=localhost MSSQL_PASSWORD='Passw0rd!x' cabal test persistent-mssql-integration
```

Set `MSSQL_CA_FILE` to validate the server certificate
(`scripts/mssql-test-cert.sh` installs one from a throw-away CA); otherwise the
certificate is trusted. To build against local checkouts of mssql-simple /
ms-tds, put them next to this repository (`../mssql-simple`, `../ms-tds`).

## License

BSD-3-Clause
