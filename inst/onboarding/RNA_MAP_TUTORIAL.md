# Make and revise an RNA map

Import real RNA counts, fit a PCA and UMAP, then reopen the bundle and fit a
second branch with PCA feature scaling disabled. Both maps remain available.
This tutorial follows [First analysis](FIRST_ANALYSIS.md).

Use the full scworkbench container, or an R environment with scworkbench,
scwbRNA, scwbRepresentation, SeuratObject and SingleCellExperiment installed.
Run the blocks in order in a fresh R process with a writable working directory.
The [operator guide](AGENT_OPERATOR_GUIDE.md) shows how to bind a writable
parent directory when running in a container. No GPU or network is needed once
the environment is installed.

## 1. Import raw counts

Use the RNA counts from SeuratObject's
[`pbmc_small`](https://satijalab.github.io/seurat-object/reference/pbmc_small.html),
a subset of the 10x Genomics PBMC dataset. The example contains 80 cells and
230 genes. Import the counts only: the example's precomputed representations
are not inputs to this workflow.

```r
library(scworkbench)
wb_operation_pack_load("scwbRNA")
wb_operation_pack_load("scwbRepresentation")

counts <- SeuratObject::LayerData(
  SeuratObject::pbmc_small, assay = "RNA", layer = "counts"
)
stopifnot(identical(dim(counts), c(230L, 80L)))
sce <- SingleCellExperiment::SingleCellExperiment(assays = list(counts = counts))
bundle_dir <- tempfile("scworkbench-pbmc-", tmpdir = getwd())
b <- wb_bundle_from_sce(sce, bundle_dir, assays = "counts")
counts_id <- wb_matrices(b)$matrix_id
stopifnot(length(counts_id) == 1L)
```

## 2. Normalize once and select features

Normalize each cell's counts to a total of 10,000 and apply `log1p`. Retain the
normalized matrix by promoting the operation's summary. Select 50 variable
genes from that matrix; the feature table will be the common input to both
PCA fits.

```r
norm <- wb_session_run_op(wb_session_new(), b, "scwbrna::matrix_log_normalize",
  inputs = list(matrix = counts_id, output_matrix_id = "pbmc_log",
                scale_factor = 10000))
saved_norm <- wb_session_promote_current(b, norm$session, outputs = "summary")
s <- wb_session_discard(norm$session)

hvg <- wb_session_run_op(wb_session_new(), b, "scwbrna::hvg_select",
  inputs = list(matrix = "pbmc_log", n_features = 50L, method = "vst"))
```

## 3. Fit and retain the first map

Pass the staged feature table to PCA, then pass the staged PCA coordinates to
UMAP. The function below uses the same dimensions, UMAP settings and seed for
both branches. Its arguments identify the feature table and the output spaces
and specify whether PCA scales the features. Select the UMAP and feature table
for promotion so the receipt gives you an explicit identifier to reuse.

```r
fit_map <- function(bundle, session, features, pca_id, umap_id, scale) {
  pca <- wb_session_run_op(session, bundle, "scwbrepresentation::pca_fit",
    inputs = list(matrix = "pbmc_log", features = features, n_components = 10L,
                  center = TRUE, scale = scale, seed = 1L, space_id_out = pca_id))
  wb_session_run_op(pca$session, bundle, "scwbrepresentation::umap_fit",
    inputs = list(space = wb_ref_run(pca$run$run_id, "space"), dims = 1:10,
                  n_neighbors = 10L, nn_method = "annoy",
                  seed = 1L, space_id_out = umap_id))
}

original <- fit_map(b, hvg$session,
  wb_ref_run(hvg$run$run_id, "selected_features"),
  "pbmc_pca_scaled", "pbmc_umap_scaled", scale = TRUE)
saved <- wb_session_promote_current(b, original$session, outputs = list(
  wb_ref_run(hvg$run$run_id, "selected_features"),
  wb_ref_run(original$run$run_id, "space_2d")
))
s <- wb_session_discard(original$session)
feature_id <- saved$promoted$artifact_id[
  saved$promoted$run_id == hvg$run$run_id &
    saved$promoted$output == "selected_features"
]
stopifnot(length(feature_id) == 1L, !is.na(feature_id), nzchar(feature_id))
original_map <- wb_space(b, "pbmc_umap_scaled")
wb_close_bundle(b)
```

## 4. Reopen and change the PCA scaling choice

Reuse the retained normalized matrix and feature table in a new session.
Use distinct output IDs so the new PCA and UMAP are retained alongside, not
in place of, the first branch.

```r
b <- wb_open_bundle(bundle_dir)
revised <- fit_map(b, wb_session_new(),
  wb_ref_artifact(feature_id, "selected_features"),
  "pbmc_pca_unscaled", "pbmc_umap_unscaled", scale = FALSE)
saved_revision <- wb_session_promote_current(b, revised$session, outputs = "space_2d")
s <- wb_session_discard(revised$session)

stopifnot(wb_finalize_recipient_bundle(b)$ready)
wb_close_bundle(b)
```

## 5. Inspect and plot both maps

Read both spaces from a read-only handle. Check that the first map is
unchanged and that the second map covers the same cells. Each UMAP has its own
coordinate system: compare the maps as two retained outputs, not as evidence
that one PCA setting is biologically preferable.

```r
recipient <- wb_open_bundle(bundle_dir, read_only = TRUE, validate = FALSE)
stopifnot(wb_bundle_validation_report(bundle_dir, level = "recipient")$ok)
scaled <- wb_space(recipient, "pbmc_umap_scaled")
unscaled <- wb_space(recipient, "pbmc_umap_unscaled")
stopifnot(
  identical(scaled[c("cell_id", "x", "y")], original_map[c("cell_id", "x", "y")]),
  identical(scaled$cell_id, unscaled$cell_id),
  nrow(scaled) == 80L
)
print(wb_spaces(recipient))
lineage <- wb_prov_bundle_dag(recipient)
wb_close_bundle(recipient)

plot_file <- paste0(bundle_dir, "-maps.pdf")
grDevices::pdf(plot_file, width = 8, height = 4)
par(mfrow = c(1, 2))
plot(scaled$x, scaled$y, asp = 1, pch = 16, main = "Scaled PCA",
     xlab = "UMAP 1", ylab = "UMAP 2")
plot(unscaled$x, unscaled$y, asp = 1, pch = 16, main = "Unscaled PCA",
     xlab = "UMAP 1", ylab = "UMAP 2")
invisible(grDevices::dev.off())
message("Bundle: ", bundle_dir, "\nMaps: ", plot_file)
```

The bundle contains both PCA and UMAP branches and their shared inputs. The
PDF beside the bundle is a view of the retained coordinates, not an input to
either branch.

![Two PBMC UMAP scatterplots from the verified tutorial run: scaled PCA
on the left and unscaled PCA on the right.](rna-map-preview.png)
