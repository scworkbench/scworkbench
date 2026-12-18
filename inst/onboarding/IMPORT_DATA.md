# Import data into a new bundle

[Start here](START_HERE.md) · Next [run an analysis](ANALYSIS_WORKFLOW.md)

Use a fresh directory name. `scwb_open()` expects a bundle that already exists. If you have one, [inspect it first](CONTINUE_ANALYSIS.md).

## Seurat

The example uses a small installed object. For your own file replace the first two assignments with `source <- "input/sample.rds"` and `path <- "study.bundle"`. The importer accepts either an object or an RDS path. Passing the path lets the importer identify the source file.

```r
source <- SeuratObject::pbmc_small
path <- "example.bundle"
b <- scworkbench::wb_bundle_from_seurat(
  input = source, bundle_dir = path, assays = "RNA", layers = "counts"
)
tryCatch({
  matrices <- scworkbench::wb_matrices(b)
  print(matrices)
  stopifnot(nrow(matrices) == 1L)
}, finally = scworkbench::wb_close_bundle(b))
```

For paired RNA and chromatin counts, inspect the object with `names(object@assays)` and `SeuratObject::Layers(object[["RNA"]])`. If the assays are named RNA and peaks and share the same ordered cell IDs, use `assays = c("RNA", "peaks")` above and expect two matrices. Verify the count layers in both assays. Check that the peak rows have feature type `peak` and inspect their coordinates with `wb_features(b, matrix_id = "peaks_counts")` while the handle is open. The importer recognizes ranges such as `chr1:100-200` and `chr1-100-200`. It preserves the original identifiers. Keep full barcode suffixes. When assays have different coverage, resolve the cell correspondence before combining them.

## Other starting materials

| Input | Public core entry point |
|---|---|
| SingleCellExperiment | `wb_bundle_from_sce(sce, path, assays = "counts")` |
| Sparse genes-by-cells matrix `m` with feature and cell names | Construct `sce <- SingleCellExperiment::SingleCellExperiment(assays = list(counts = m))` and use the preceding call |
| AnnData file | `wb_bundle_from_h5ad("sample.h5ad", path)`. Check where raw counts are stored and select assays accordingly |
| 10x Matrix Market directory | `wb_bundle_from_10x_mtx("filtered_feature_bc_matrix", path)` |

These calls assume `library(scworkbench)` and return a bundle handle. Inspect `wb_matrices(b)` and close the handle before opening a client. For format-specific arguments use `help("wb_bundle_from_seurat", package = "scworkbench")` or substitute the relevant function name.

## Before fitting

Compare cell and feature counts, unique identifiers, assay scales and sample totals against the source. Save the actual matrix IDs. Resolve discrepancies before fitting. Check which reductions were imported before relying on an existing embedding. See [metadata import](METADATA_IMPORT.md) for additional annotations and the [RNA tutorial](RNA_MAP_TUTORIAL.md) for a complete counts-to-map example.
