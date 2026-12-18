# Make and revise an RNA map

[Start here](START_HERE.md)

Import real RNA counts, fit a PCA and UMAP, then reopen the bundle and fit a
second branch with PCA feature scaling disabled. Both maps remain available.
This tutorial follows [First analysis](FIRST_ANALYSIS.md).

Use the full scworkbench container, or an R environment with scworkbench,
scwbClient, scwbRNA, scwbRepresentation, SeuratObject and SingleCellExperiment installed.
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

counts <- SeuratObject::LayerData(
  SeuratObject::pbmc_small, assay = "RNA", layer = "counts"
)
stopifnot(identical(dim(counts), c(230L, 80L)))
sce <- SingleCellExperiment::SingleCellExperiment(assays = list(counts = counts))
bundle_dir <- tempfile("scworkbench-pbmc-", tmpdir = getwd())
b <- wb_bundle_from_sce(sce, bundle_dir, assays = "counts")
counts_id <- wb_matrices(b)$matrix_id
stopifnot(length(counts_id) == 1L)
wb_close_bundle(b)
```

## 2. Choose the shared input

We will vary one decision, whether PCA scales each gene. Hold the cells,
normalization, feature selection, dimensions and random seeds fixed. Inspect
the available inputs before fitting. Check the assay and its scale even when
the client finds a compatible matrix.

```r
packs <- c("scwbRNA", "scwbRepresentation")
wb <- scwbClient::scwb_open(bundle_dir, packs = packs)
wb$inputs("matrix_log_normalize")
wb$guide("pca_fit")$call
norm <- wb$ops$scwbrna$matrix_log_normalize(
  matrix = counts_id, output_matrix_id = "pbmc_log", scale_factor = 10000
)
hvg <- wb$ops$scwbrna$hvg_select(
  matrix = norm$matrix, n_features = 50L, method = "vst"
)
```

## 3. Keep the first map and the inputs for the next analyst

The client passes references between operations. The feature table and
normalized matrix will be reused. Give the two branches distinct space IDs.
Names in `keep()` label the references returned to R. Save their full keys
to identify the results after closing.

```r
fit_map <- function(client, matrix, features, label, scale) {
  ops <- client$ops$scwbrepresentation
  pca <- ops$pca_fit(matrix = matrix, features = features, n_components = 10L,
                     center = TRUE, scale = scale, seed = 1L,
                     space_id_out = paste0("pbmc_pca_", label))
  map <- ops$umap_fit(space = pca$space, dims = 1:10, n_neighbors = 10L,
                      nn_method = "annoy", seed = 1L,
                      space_id_out = paste0("pbmc_umap_", label))
  map$space_2d
}
first <- fit_map(wb, norm$matrix, hvg$selected_features, "scaled", TRUE)
print(wb$staged())
saved <- wb$keep(matrix = norm$matrix, genes = hvg$selected_features, map = first)
print(wb$receipt())
keys <- list(matrix = saved$matrix$key, genes = saved$genes$key, map = saved$map$key)
original_map <- wb$load(saved$map)
wb$close()
```

## 4. Reopen and change the PCA scaling choice

In a fresh R process, restore `bundle_dir`, `packs`, `keys` and the function
above. The code here continues in the same R process so it can also check
the original coordinates. Each open client needs its own references.

```r
wb <- scwbClient::scwb_open(bundle_dir, packs = packs)
genes <- wb$get(keys[["genes"]])
print(wb$history(genes))
second <- fit_map(wb, wb$get(keys[["matrix"]]), genes, "unscaled", FALSE)
revision <- wb$keep(map = second)
second_key <- revision$map$key
wb$close()
```

## 5. Check the original and plot the two maps

```r
wb <- scwbClient::scwb_open(bundle_dir, read_only = TRUE)
scaled <- wb$load(wb$get(keys[["map"]]))
unscaled <- wb$load(wb$get(second_key))
stopifnot(identical(scaled, original_map), identical(scaled$cell_id, unscaled$cell_id),
          nrow(scaled) == 80L, all(is.finite(unscaled$x)), all(is.finite(unscaled$y)))
print(wb$history(wb$get(second_key)))
wb$close()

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

Each UMAP has its own coordinate system. A rotation or shift alone says nothing about which representation better supports a biological claim.
