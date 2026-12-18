# Checksummed cell-metadata import

[Start here](START_HERE.md)

Close any writable scwbClient session with `wb$close()` before opening a core writer. After import, reopen the client and verify the field and the number of matched cells before using it.

Use `wb_metadata_import()` to add ordinary externally supplied per-cell facts
from a CSV or TSV to an existing bundle. The cell-ID column is always named
explicitly. The importer verifies a structured `wb_source_input()` declaration
and full file SHA-256, aligns exact cell IDs, resolves stable metadata-field
identities, writes through the canonical scalable metadata writer, and records
one durable ingestion run and loadable evidence artifact.

## Import a complete sample column

This example uses three full barcodes in a deliberately different row order.
For real data, replace the temporary bundle and file setup with your existing
bundle path and TSV. Keep the complete barcode, including any sample suffix.

```r
library(scworkbench)
path <- tempfile("metadata-bundle-")
b <- wb_init_bundle(path)
wb_define_cells(b, c("AA-1", "AA-2", "CC-1"))
wb_close_bundle(b)
tsv <- tempfile(fileext = ".tsv")
writeLines(c("cell_id\tsample", "CC-1\tLSK", "AA-2\tFLT3", "AA-1\tLSK"), tsv)

src <- wb_source_input(path = tsv, source_id = "sorted_samples",
  role = "cell_metadata", format = "tsv", scope = "external_file")
stopifnot(identical(src$sha256, wb_source_sha256(tsv)))
b <- wb_open_bundle(path)
tryCatch({
  plan <- wb_metadata_import(b, tsv, "cell_id", src, fields = "sample",
                             validate_only = TRUE)
  print(plan$counts)
  stopifnot(plan$valid, plan$counts$unknown == 0L,
            plan$counts$unsupplied_known == 0L,
            plan$counts$matched == length(wb_cells(b, cell_set = "all")))
  imported <- wb_metadata_import(b, tsv, "cell_id", src, fields = "sample")
  print(imported$report_artifact_id)
}, finally = wb_close_bundle(b))
b <- wb_open_bundle(path, read_only = TRUE)
observed <- tryCatch(wb_meta(b, cols = c("cell_id", "sample")),
                     finally = wb_close_bundle(b))
expected <- read.delim(tsv, colClasses = "character")
stopifnot(!anyDuplicated(expected$cell_id),
          setequal(observed$cell_id, expected$cell_id),
          identical(observed$sample, expected$sample[match(observed$cell_id, expected$cell_id)]))
print(table(observed$sample))
```

For a local external file, `wb_source_input()` computes SHA-256 automatically.
The validation above requires full coverage because every cell needs a sample.
For a planned partial import, review the unsupplied cells explicitly.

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

Unknown imported cell IDs fail by default. `unknown_cell_policy="warn_drop"`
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
