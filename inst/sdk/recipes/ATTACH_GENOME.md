# Attach counts with an explicit matrix genome

`wb_attach_apply()` accepts matrix genome declarations inside its existing
atomic ingestion transaction, including after recipient finalization and reopen.
No separate bundle or mutation context is required.

```r
spec <- list(
  mat = counts, layer = "counts", feature_type = "peak",
  organism = "Mus musculus", genome_build = "mm10",
  genome_provider = "BSgenome.Mmusculus.UCSC.mm10",
  feature_intervals = data.frame(
    feature_id = rownames(counts), chr = chromosomes,
    start = starts, end = ends
  ),
  coordinate_system = "1-based-closed"
)
wb_attach_apply(b, matrices = list(ATAC_counts = spec), validate_only = TRUE)
wb_attach_apply(b, matrices = list(ATAC_counts = spec), source = "my counts source")
wb_matrices(b)
wb_features(b, "ATAC_counts")
```

The caller supplies the actual build and coordinate convention. No build is
inferred from names or a provider string. `0-based-half-open` is also supported;
its starts are explicitly converted to one-based closed on publication to the
existing feature registry, as required by genomic-source readers and chromVAR.
The original declaration is retained in the ingestion provenance output
`genome_declarations` (`matrix_genome_declarations` table). This is a matrix
association, not a global feature-genome attribution.

The interval table must contain exactly `feature_id`, `chr`, `start`, `end`,
cover the complete matrix feature axis once, and have finite integer bounds.
Rows may be reordered. Original feature IDs remain opaque and unchanged;
explicit coordinates take precedence over their spelling. Distinct overlapping
intervals are allowed. Coordinates must fit the existing integer feature schema.
Peak genome declarations require this table; the legacy matrix-only route is
unchanged. Unknown matrix declaration fields are rejected, including typos.

Known genome metadata and feature coordinates cannot be replaced. An append to
an existing declared matrix must preserve its layer/type and existing metadata;
explicit intervals must describe its exact feature axis. Matrix fragments still
require disjoint cell identities: attachment cannot replace counts. Uncovered
cells remain uncovered. `missing="NA"` distinguishes coverage from observed zeros.
Genome-bearing plans require `apply_mode="atomic"`, including raw count
fragments targeting a matrix with an existing genome association. Existing
immutable source identity may also reject an append even when fragment cell
identities are disjoint; use a new matrix ID for new scientific content.
Failed publication rolls
back registry, provenance and newly written payloads. `wb_ingest_apply()` shares
these declaration checks for new cells. The low-level genome setter retains its
assembly/ingestion guard.

This change uses the existing schema and getters, with no ABI or schema floor
change. Matrix numerical identity remains separate from genomic-source snapshot
identity; coordinate and genome declarations are authenticated by the existing
source-bound genomic reader.

## Bind an already ingested matrix without supplying counts

For an existing current matrix, omit `mat` from the same declaration. No count
getter, copy, reattachment or new bundle is required:

```r
existing <- list(
  organism = "Mus musculus", genome_build = "mm10",
  genome_provider = "BSgenome.Mmusculus.UCSC.mm10",
  feature_intervals = data.frame(
    feature_id = original_feature_ids, chr = chromosomes,
    start = starts, end = ends
  ),
  coordinate_system = "1-based-closed"
)
wb_attach_apply(b, matrices = list(ATAC_counts = existing), validate_only = TRUE)
wb_attach_apply(b, matrices = list(ATAC_counts = existing), source = "my interval declaration")
wb_matrices(b)
wb_features(b, "ATAC_counts")
```

The target must already exist and have a content-verified count/matrix producer.
Publication verifies its existing payload certificate and fragment feature
membership. `validate_only` checks declaration/axis compatibility; the payload
certificate is rechecked under the writer lock during actual publication.
The complete feature axis must be covered exactly once. `layer` and
`feature_type` may be omitted to use the existing values; supplied values must
match. Existing known genome/coordinate metadata cannot be replaced. Missing
fields may be filled. Unspecified `genome_provider=NULL` cannot clear a known
provider. Description changes and new-cell ingestion are not part of this route.

A metadata-only declaration applies to the entire matrix. Omit `cell_ids`, or
include every intrinsic matrix cell; a subset cannot define a partial genome
association. This does not pad missing coverage or register another fragment.
Counts, payload paths/files, feature and cell identities/order, existing source
identity and the original count producer/history remain intact.

The metadata transaction consumes the existing matrix with its verified content
identity and retains the original declaration as the typed `genome_declarations`
artifact. It does not emit the matrix as a new output or replace its producer.
The artifact is discoverable through `wb_art_list()`/`wb_art_load()` and the
annotation event through ordinary provenance getters. Identical reapplication
records another annotation event with the same values, not another count import.
Both metadata updates and retained declaration/provenance roll back together.
The guarded low-level setter remains unavailable as a standalone bypass.
