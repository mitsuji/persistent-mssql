# persistent-mssql 計画

persistent のバックエンド（`SqlBackend`）を、mssql-simple の上に直接作る。
ODBC も HDBC も使わない。

## 既存のもの

- Hackage に SQL Server 用の persistent バックエンドはない。
- persistent-odbc 0.2.1.1 は HDBC-odbc 経由で MSSQL などに対応するが、
  persistent < 2.11 で止まっている。その MigrateMSSQL（約 660 行）は
  migration の参考になる。
- persistent-mysql（1 ファイル約 1800 行）、persistent-postgresql の構成を
  参考にする。
- persistent-test（Stackage nightly にある）を SQL Server で流して品質を
  確かめる（HDBC-mssql で HDBC-postgresql のテストを使ったのと同じ）。

## 対象

- persistent >= 2.14（`MkSqlBackendArgs` の形）、mssql-simple >= 0.7.2
  （raw results、ストリーミング）。
- SQL Server 2012 以降（`OFFSET ... FETCH`）、Azure SQL Database。
- GHC 9.2 - 9.14。

## 設計

### SqlBackend

- `connPrepare`: `?` を `@P1`, `@P2`, ... にして `sp_executesql` で送る
  （パラメータなしは SQL バッチ）。HDBC-mssql の Placeholder と同じ。
- `stmtQuery`: 行はストリーミング（`Acquire` + conduit）。HDBC-mssql の
  Stream と同じ設計（ワーカースレッドが先読み、バッチで受け渡し）。
  ストリーミング中に同じ接続で別の文が走るとき（`selectSource` の中で `get`
  する、など。MARS がないので）は、残りの行をメモリに読み込んでから走らせる。
- `stmtExecute`: 行数（DONE の count）。
- トランザクション: `BEGIN TRANSACTION`（分離レベルは `SET TRANSACTION
  ISOLATION LEVEL`）、`COMMIT`、`ROLLBACK`。persistent が `runSqlConn` で
  begin / commit するので、接続は autocommit のまま。
- 識別子は `[name]`（`]` は `]]`）。
- `connLimitOffset`: `OFFSET n ROWS FETCH NEXT m ROWS ONLY`。ORDER BY が
  ないと書けないので、そのときは `ORDER BY (SELECT NULL)` を足す。
- `connInsertSql`: `INSERT ... OUTPUT INSERTED.[id] VALUES (...)`
  （トリガーのあるテーブルでは使えない: 要検討、`SCOPE_IDENTITY()` 案）。
  主キーが自然キーのときは `ISRManyKeys`。
- `connInsertManySql`: 複数行の `VALUES`（1 文 1000 行、パラメータ 2100 個
  の上限で分ける: `connMaxParams`）。
- `connRepsertManySql` / upsert: `MERGE`。

### 値（PersistValue）

- Text: nvarchar、ByteString: varbinary、Int64: bigint、Double: float、
  Rational: decimal(38, s)（有限小数でないときは float）、Bool: bit、
  Day: date、TimeOfDay: time、UTCTime: datetime2（UTC）。
- 結果: TDS の型から PersistValue へ。varchar はコードページ
  （HDBC-mssql の CodePage と同じ）。
- NULL: パラメータにせず SQL の `NULL` を `?` の位置に埋める（決定）。
  NULL のパラメータはどの型でもどこかの列型に暗黙変換できない
  （nvarchar → varbinary 不可、varbinary → date 等不可、int → date 等不可、
  sql_variant は全滅）。Unescaped なリテラルも同様に埋め込む。
- `SELECT EXISTS(...)`（exists / existsBy）は SQL Server にないので
  prepare で `SELECT CASE WHEN EXISTS(...) THEN 1 ELSE 0 END` に書き換える。

### migration

- `INFORMATION_SCHEMA.COLUMNS`、`sys.indexes`、`sys.foreign_keys` などから
  今の表を読み、EntityDef と比べて CREATE / ALTER を作る。
- 型: Text は `nvarchar(max)` だとインデックスも UNIQUE も作れない。
  既定の長さを決める（persistent-mysql の `VARCHAR(n)` と同じ問題。
  `maxlen` 属性があればそれ、なければ要検討）。
- 主キー: `BIGINT IDENTITY(1,1) PRIMARY KEY`。

### esqueleto

対象外（動く範囲で試す）。SQL Server に boolean 型がないので、bool の列を
そのまま WHERE に書くと SQL にならない。

## 共有するコード

HDBC-mssql の Placeholder、Stream、CodePage はほぼそのまま使える。最初は
写して使い、後で mssql-simple（カーソル API）か小さな共有パッケージに
移すことを検討する。

## フェーズ

0. 骨組み: cabal、CI、テストの土台、この計画。
1. SqlBackend と CRUD: 接続（`withMSSQLPool` / `withMSSQLConn`）、値の
   変換、insert / get / select / update / delete、トランザクション、
   ストリーミング、LIMIT / OFFSET。統合テスト。
2. migration。
3. persistent-test を通す。upsert、putMany など。
