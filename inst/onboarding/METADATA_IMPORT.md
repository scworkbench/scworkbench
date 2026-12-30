# Add cell metadata

[Start here](START_HERE.md) · [Import measurements](IMPORT_DATA.md)

Use `wb$import_metadata()` to add supplied facts such as a sample or donor
to cells already in a bundle. Name the column containing the full cell IDs.
Rows can be in any order. Keep barcode suffixes and leading zeros.

## Import a sample column

For your own data, set `path` to your bundle directory and `tsv` to your
file. To try the example from scratch, create this small fixture first.

```r
path <- tempfile("metadata-bundle-")
b <- scworkbench::wb_init_bundle(path)
scworkbench::wb_define_cells(b, c("AA-1", "AA-2", "CC-1"))
scworkbench::wb_close_bundle(b)
tsv <- tempfile(fileext = ".tsv")
writeLines(c("cell_id\tsample", "CC-1\tA", "AA-2\tB", "AA-1\tA"), tsv)
```

With a writable client and no active session, import the field and check
the matched count. If the client is already open, use the same handle.

```r
wb <- scwbClient::scwb_open(path)
result <- wb$import_metadata(tsv, cell_id_col = "cell_id", fields = "sample")
result$counts
wb$close()
```

The example matches three cells. The import is committed immediately.
Keep `result$run_id` and `result$report_artifact_id` to locate the evidence.
The client uses the filename as the source label unless you supply
`source_id`. The file checksum identifies its contents.

## Check coverage or preview an update

- The client requires one row per cell by default. Duplicate, missing or
  unknown IDs fail. A matched row can still have a missing measurement.
- For a planned subset, use `require_complete = FALSE`. Check
  `result$counts$unsupplied_known`. Existing values in omitted rows remain
  unchanged.
- Omit `fields` to import all non-ID columns. A compatible existing field
  with the same name can be updated. Before writing, add
  `validate_only = TRUE` and inspect the returned `fields` for each action
  and missing count. Repeat without that argument to import the current file.
- To use a supplied checksum, target a field by stable identity or explicitly
  drop unknown IDs, use the core API described in
  `help("wb_metadata_import", package = "scworkbench")`. Core permits
  partial coverage by default.

## Provenance and alignment

scworkbench preserves lineage from declared bundle inputs onward. It verifies
the imported metadata file, alignment, field identities, and downstream
filtering, but does not claim to have executed the external process that
produced the metadata values.

The claim-supporting route is:

```text
checksummed metadata table
  -> metadata import
  -> registered metadata field
  -> metadata_cell_vector when reusable scientific identity is needed
  -> selector recipe
  -> durable named cell set
  -> downstream registered operation
```

Ordinary source facts may remain metadata. Claim-supporting computed fields
should be materialized as typed vectors before broad downstream reuse. A
capsule is terminal evidence, not an intermediate metadata-import mechanism.
External-method scripts and parameters remain the supplier's responsibility
unless the method becomes an engine op. Direct SQLite mutation is never an
acceptable import route.

CSV uses comma separation and TSV/TAB uses tab separation according to the
filename extension; arbitrary content sniffing is not performed. Empty fields
and the exact token `NA` parse as missing. `fields=NULL` retains source column
order. Explicit `fields` are order-preserving and must be unique and
unambiguous. `field_refs` are position-aligned stable identities for explicit
compatible updates.

In the core API, unknown imported cell IDs fail by default. `unknown_cell_policy="warn_drop"`
is an explicit opt-in that emits a warning and records counts plus at most 100
rejected row identities. Known bundle cells absent from a partial table are
reported as `unsupplied_known`; they are not an alignment error and existing
values are not cleared.

`validate_only=TRUE` performs source preflight, checksum verification, parsing,
alignment, coercion checks, and field-action planning without acquiring the
writer lock or changing SQLite, WAL, manifest, or filesystem inventory. An
accepted import publishes registry changes, values, provenance, report
artifact, and field bindings in one SQLite transaction under the exclusive
writer lock, then atomically refreshes the bundle manifest.
