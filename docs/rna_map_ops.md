# RNA Map Ops

For a runnable scwbClient example, [fit two maps from one RNA matrix](../inst/onboarding/RNA_MAP_TUTORIAL.md). The reference below uses the direct core API.

The independently installed `scwbRNA` operation pack supplies
`scwbrna::matrix_log_normalize` and `scwbrna::hvg_select`; the
`scwbRepresentation` pack supplies `scwbrepresentation::pca_fit`,
`scwbrepresentation::umap_fit`, and `scwbrepresentation::umap_transform`.
Core scworkbench supplies the generic authenticated slice, contained-model,
staged publication, parameter-axis, promotion, and provenance boundaries. Pack
activation is process-local. For the calls below, load scworkbench and use
`wb_operation_pack_load("scwbRNA")` and
`wb_operation_pack_load("scwbRepresentation")`.

Together they support a first-pass RNA map workflow for matrix-only bundles:

```text
RNA_counts -> matrix_log_normalize -> hvg_select -> pca_fit -> umap_fit
```

This is platform infrastructure. It creates inspectable PCA/UMAP spaces from a
typed bundle; it does not perform cell-type annotation or biological
interpretation.

## hvg_select

`hvg_select` selects highly variable features from a matrix and returns a
promotable `feature_table`.

```r
rr <- wb_session_run_op(
  session,
  bundle,
  "scwbrna::hvg_select",
  inputs = list(
    matrix = "RNA_log_norm",
    n_features = 2000,
    method = "vst"
  )
)
```

The output `selected_features` table has `feature_id`, `rank`, `mean`,
`variance`, `dispersion`, `score`, `detected_cells`, `detected_fraction`,
`selected`, `method`, and `matrix_id`.

The current `method = "vst"` is a lightweight stabilized dispersion score:

```text
score = log1p(variance / mean)
```

This is intentionally chunk-compatible and suitable for BPCells-backed
matrices. It is not a full Seurat VST clone. `method = "dispersion"` and
`method = "variance"` are also available. Batch-aware HVG selection is reserved
but not implemented; passing `batch_key` fails explicitly.

## pca_fit

`pca_fit` computes PCA from a matrix and selected features, then persists the
coordinates as a normal scworkbench `space`.

```r
rr_pca <- wb_session_run_op(
  rr$session,
  bundle,
  "scwbrepresentation::pca_fit",
  inputs = list(
    matrix = "RNA_log_norm",
    features = wb_ref_run(rr$run$run_id, "selected_features"),
    n_components = 50,
    backend = "irlba",
    space_id_out = "rna.pca",
    center = TRUE,
    scale = TRUE,
    seed = 1
  )
)
```

If the HVG table is promoted, use:

```r
features = wb_ref_artifact("<hvg_feature_table_artifact>", "selected_features")
```

For explicit feature vectors, use:

```r
feature_ids = c("geneA", "geneB", "geneC")
```

The op outputs:

- `space`: symbolic reference to the persisted PCA space.
- `loadings`: `feature_table` with feature loadings per PC.
- `variance`: `obs_table` with per-PC variance explained.
- `fit_summary`: `obs_table` with matrix, feature, backend, and output-space parameters.

The PCA space can be consumed by UMAP:

```r
wb_session_run_op(
  rr_pca$session,
  bundle,
  "scwbrepresentation::umap_fit",
  inputs = list(
    space = wb_ref_run(rr_pca$run$run_id, "space"),
    dims = 1:30,
    space_id_out = "rna.umap",
    seed = 1
  )
)
```

`scwbrepresentation::umap_fit` defaults to `nn_method = "nndescent"`, which requires the R package
`rnndescent`. The op preflights this dependency before calling `uwot`. Supported
nearest-neighbor backends are:

- `nndescent`: default, requires `rnndescent`.
- `annoy`: uses uwot's Annoy backend.
- `fnn`: requires `FNN`.

Choose an explicit `nn_method` when running in a container or cluster runtime
where optional packages differ from the development workstation.

## Scale Behavior

`hvg_select` reads the input matrix in feature chunks and avoids full matrix
materialization.

`scwbrna::matrix_log_normalize` supports both single-fragment and
multi-fragment BPCells matrices. The pack chooses bounded output fragments;
core validates the exact authenticated axes, source-fragment parentage,
complete ordered manifest, content identities, and add/replace preimage before
atomic promotion with the terminal summary.

`scwbrepresentation::pca_fit` reads only the selected feature block. The
requested component axis is bounded by authenticated matrix rank and closes
the space, loadings, variance, and summary outputs together. The default backend is
`irlba::prcomp_irlba()`, which is the intended path for large sparse/backed
matrices. The selected block size is recorded in `fit_summary` as
`approx_dense_gb`; dense backends are guarded by `max_dense_gb`.

The implementation removes constant features before PCA so scaling does not
fail on zero-variance columns.

## Claim Boundary

Allowed claim:

```text
scworkbench can ingest a multi-library 10x Matrix Market dataset and derive
inspectable RNA PCA/UMAP spaces from the resulting typed bundle.
```

Not claimed:

- cell-type annotation;
- developmental trajectory;
- species-specific biology;
- batch-corrected integration.
