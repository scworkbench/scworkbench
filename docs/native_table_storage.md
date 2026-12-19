# Native observation and feature tables

Set `options(scworkbench.native_tables = TRUE)` **before constructing new table
primitives** in R to use this format. Deploy matching core and PyBench readers
together. Leave this option off for recipients using earlier releases. Their
typed getters reject the new marker, and direct queries against the old row
store miss the payload. SQLite must support STRICT tables (3.37 or later).
This change performs no migration. Existing primitives, checkpoints and stored
tables keep their original declaration even across changes to this option.
Target replay selects the recorded terminal table scheme during dispatch,
then restores the caller's setting. Exact comparisons remain mandatory.
A custom operation that forces two different storage schemes on otherwise
eligible outputs must reproduce that choice itself.

Use the existing getters and SDK readers. The R writer selects
`scworkbench.table.sql.v1` for one to 400 uniquely named ordinary scalar
integer, logical, character or double columns when the metadata envelope has a
stable JSON round trip. Empty tables with declared columns are supported.
Row names are outside the table contract. Keep scientific keys as columns.
Unsupported columns and metadata use existing typed JSON rules, including their
existing rejections. PyBench's scoped writer continues to produce typed JSON.
Both old row JSON identity schemes retain their existing preimages and hashes.

## Storage and verification

Each new artifact owns a STRICT SQLite relation in the bundle database.
The generated name is `scwb_tab_` followed by the lowercase SHA-256 of the UTF-8
artifact ID. Field names use positions. The artifact header carries the
ordered column names, declared types and metadata. No scientific rows are
duplicated in JSON. Publication, rollback and payload deletion include this
relation. Header and provenance markers, exact DDL, absence of legacy rows,
ordinal continuity, scalar encodings, artifact digest and producer claims are
checked on read. This detects corruption against recorded evidence. It does
not authenticate a database against a party able to replace all evidence.

The content scheme is `scworkbench.content.table.sql-column-fold.v1`.
Changing representation deliberately creates a different content identity.
The artifact ID and run ID are outside the content digest.

1. Hash the successive UTF-8 strings for format, kind, table type, entity kind
   and exact persisted metadata envelope. Each ends with a zero byte.
2. Visit ascending contiguous ordinals starting at one in frames of 1,000
   rows, except for a possible shorter last frame. Hash the concatenation of
   the previous 32 raw digest bytes, the 32-bit little-endian frame row count
   and each physical column in schema order excluding the ordinal.
3. Integers and logicals use signed little-endian 32-bit words. Missing
   integers use the minimum signed word. Character and double columns each
   start with one missing byte per row (one for SQL NULL, zero otherwise).
   Strings use zero-terminated UTF-8, with empty bytes for NULL. Doubles use
   binary64 little-endian, with positive zero for NULL. Each double has an
   integer tag column after the value columns, in double column order.
   Tag zero denotes ordinary values including missing. Tags one through four
   denote NaN, positive infinity, negative infinity and negative zero, each
   stored with NULL. SQL NULL and NaN remain distinguishable.
4. Report the last digest as lowercase hexadecimal. For zero rows use the
   header digest. Verification streams frames. Full loads also assemble the
   decoded table. Filtered queries verify all frames in their read snapshot.

## Reproduce the checks

Install this core and scwbStatistics. Run these commands from the core root
in a disposable working environment as an unprivileged user. The Python check
requires the companion PyBench checkout at e72b94d on PYTHONPATH.

```bash
root=$(mktemp -d)
Rscript scripts/reports/native_tables/check.R "$root/bundle"
python "$PYBENCH/tests/check_sql_tables.py" "$root/bundle"
mkdir "$root/session"
Rscript scripts/reports/native_tables/recovery.R writer "$root/session"
Rscript scripts/reports/native_tables/recovery.R resume "$root/session"
bash scripts/reports/native_tables/sdk.sh
Rscript scripts/reports/native_tables/bench.R
```

## Measurements

Three alternating synthetic replicates per representation in one installed
Linux SIF environment. The core installation disabled byte compilation and
other tests ran concurrently. Times below are medians in seconds. Growth is
SQLite page count delta times page size, excluding the WAL and auxiliary files.
Raw measurements are in `scripts/reports/native_tables/bench.tsv`.

| Fixture | Format | Bytes | Identity | Publish | Load | Verify | Filter 10 |
|---|---|---:|---:|---:|---:|---:|---:|
| 26,723 observations | typed JSON | 7,254,016 | .610 | 2.151 | 1.827 | .420 | .009 |
| 26,723 observations | native | 1,679,360 | .076 | 1.256 | .169 | .155 | .175 |
| 11,633 features | typed JSON | 4,100,096 | .284 | 1.437 | .852 | .155 | .006 |
| 11,633 features | native | 991,232 | .047 | 1.042 | .131 | .133 | .119 |

The synthetic tables used about 76% fewer database bytes. Full loads include
native verification. Slice latency increased because the native reader
checks the entire artifact before returning a subset. Consider that cost for
interactive workloads. This benchmark measures table operations only.
It does not measure bundle startup, peak RAM, thousands of relations in one
database, or complete scientific workflows.
