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
- GHC 9.2 - 9.12（9.14 は persistent 2.18.1.0 が template-haskell 2.24 を許さないので、persistent の対応待ち）。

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

- `sys.columns`、`sys.default_constraints`、`sys.computed_columns`、
  `sys.key_constraints`、`sys.foreign_keys` から今の表を読み（既定の
  スキーマ）、EntityDef と比べて CREATE / ALTER を作る（実装済み）。
- 型: Text は `nvarchar(max)` だとインデックスも UNIQUE も作れないので、
  主キー・UNIQUE の列で `maxlen` がなければ `NVARCHAR(450)`（決定）。
  外部キーの列は参照先の列の長さに合わせる（長さが違うと作れない）。
- 主キー: `BIGINT IDENTITY(1,1) PRIMARY KEY`。
- 既定値は SQL Server が名前を付ける制約。変更は DROP CONSTRAINT と
  ADD DEFAULT。カタログの定義は `((0))`、`(getdate())` のように書き直され
  ているので、括弧・角括弧・空白・大小文字を無視して比べる。
- 外部キー・UNIQUE は名前と中身で比べ、違えば作り直す（列の変更より先に
  DROP、後に ADD）。RESTRICT は NO ACTION。
- 未対応: インデックスや外部キーに入っている列の型の変更、既定以外の
  スキーマ。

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
2. migration。（済）
3. persistent-test を通す。upsert、putMany など。（済）

フェーズ 1 - 3 は済み。

## フェーズ 3 で決めたこと

- upsert: `MERGE ... OUTPUT INTO @表変数` のあと、その表変数から一意キーの
  値で行を返す（persistent はパラメータを「レコード、更新、一意キー」の
  順に渡すので、一意キーの値を最後の SELECT で使う）。NULL を SQL で
  埋めるため、ソースの値は `CAST(? AS 型)`。
- putMany / repsertMany: 全レコードを 1 つの `MERGE` で（パラメータは
  2100 個まで。persistent は分割しない）。
- insertKey など、キーを指定する insert（`INSERT INTO [t]([id],...)`）は
  最初の列が IDENTITY のとき `SET IDENTITY_INSERT ON`（TRY / CATCH で
  必ず OFF に戻す）。
- NULL を含みうる一意キーは、NULL を除くフィルター付き一意インデックス
  （SQL Server の UNIQUE 制約は NULL を 1 行しか許さない）。
- SafeToRemove の列は migration で（安全な変更として）DROP。
- persistent-test: 202 件通過。スキップは LIMIT を使う生 SQL（3 件）、
  maxlen を超える値の切り詰め（1 件、SQL Server ではエラー）、自己参照の
  カスケード外部キー（4 件、SQL Server が作れない）。MigrationIdempotencyTest
  は MySQL の型を使うので対象外。
