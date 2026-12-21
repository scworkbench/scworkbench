# Primitives • how to connect operations

[Start here](START_HERE.md) · [Find methods](DISCOVERY.md) · [Read results](RESULTS.md)

**A primitive is a typed piece of scientific data.** Operations take primitives as inputs and return named outputs. In scwbClient you work with references to those outputs. A reference tells the bench exactly which result to use and lets it record the dependency.

Use `scwbClient::scwb_methods()` to list the reference methods for every primitive kind before opening a bundle. With an open client, `wb$methods("space")` shows descriptions and availability for spaces. For a particular result, start with `ref$methods()`. A method may require a particular column or binding. Use `ref$history()` for an unresolved result.

**Follow the IDs the result actually represents.** For a retained graph, `graph$nodes()` includes isolated nodes. Use `graph$bindings()` to see which scientific entities they represent. For a family, `$cells()` and `$keys()`, where available, return distinct IDs. Use `$data()` to keep repeated observations aligned. On a model reference, `$parameters()` reports settings for the operation that produced it.

Suppose PCA has finished. Which output should go into UMAP?

| Expression | Meaning | Use |
|---|---|---|
| `fit` | All outputs of the PCA run | Pass as `space = fit` or print it to see the choices |
| `fit$space` | Reference to the cell coordinates | Pass to UMAP or a neighbor search |
| `fit$loadings` | Reference to the feature loadings | Inspect how genes contribute to components |
| `fit$space$data()` | Coordinates read into R | Inspect or plot values |
| `saved$pca$key` | Full key after retention below | Reopen with `wb$get(key)` in a new client |

**A collection is a set of candidate references.** For a supported input, the bench selects one reference only when it can rule out every alternative. The run records the same input as an explicit call. If multiple outputs match or evidence is missing, read the candidate reasons and select a suitable output explicitly. If none fits, use another result. Explicit references still undergo the method's checks.

Ask a reference about its own axes. `norm$matrix$features()` returns features in matrix order. A marker table can contain several rows per gene. Use `markers$columns()` to inspect the fields and `markers$features()` for distinct feature IDs on a feature table with a declared feature ID column. The populations compared belong to the analysis history.

Use `wb$keep()` with named references such as `pca = fit$space`. Reading values into R and attaching them again can lose the connection to the run that produced them. Use `wb$preview()` before loading large results.

## Try it across two R sessions

Run this example once in an empty working directory. It uses the small RNA dataset in SeuratObject and the scwbRNA and scwbRepresentation packs. For an existing bundle, start by [inspecting saved results](CONTINUE_ANALYSIS.md).

### First session • counts to PCA

```r
path <- "primitives.bundle"
b <- scworkbench::wb_bundle_from_seurat(
  input = SeuratObject::pbmc_small, bundle_dir = path,
  assays = "RNA", layers = "counts")
ids <- scworkbench::wb_matrices(b)$matrix_id
scworkbench::wb_close_bundle(b)
stopifnot(length(ids) == 1L)

wb <- scwbClient::scwb_open(path, packs = c("scwbRNA", "scwbRepresentation"))
norm <- wb$ops$scwbrna$matrix_log_normalize(
  matrix = ids[[1]], output_matrix_id = "logrna")
fit <- wb$ops$scwbrepresentation$pca_fit(
  matrix = norm, n_components = 5L, seed = 1L)
print(fit)
print(fit$space$methods())
print(fit$space$describe())
print(fit$space$dimensions())
stopifnot(identical(fit$space$cells(), norm$matrix$cells()))
print(fit$space$preview(n = 3L))
plan <- wb$plan_keep(normalized = norm$matrix, pca = fit$space)
print(plan[, c("operation", "output", "kind", "selected")])
saved <- wb$keep(normalized = norm$matrix, pca = fit$space,
                 norm_summary = norm$summary, loadings = fit$loadings,
                 variance = fit$variance, pca_summary = fit$fit_summary)
saveRDS(saved$pca$key, "space-key.rds")
wb$close()
```

The input matrix already had an ID. Normalization produced another `matrix` and PCA consumed it directly. The initial plan selects two results. Once we see what would be omitted, we include the summaries, loadings and variance as well. Choose outputs for your own handoff deliberately. The saved key file points to the PCA space in the bundle.

### Second session • saved PCA to UMAP

Restart R in the same directory. The key identifies the retained space inside this bundle. The old client reference expires when the client closes.

```r
wb <- scwbClient::scwb_open("primitives.bundle", packs = "scwbRepresentation")
space <- wb$get(readRDS("space-key.rds"))
print(space$history())
print(wb$suggest(from = space, limit = 5L))
print(wb$inputs("umap_fit"))
guide <- wb$guide("scwbrepresentation::umap_fit", format = "list")
print(guide$call_text)
map <- wb$ops$scwbrepresentation$umap_fit(
  space = space, dims = 1:5, n_neighbors = 10L, seed = 41L,
  space_id_out = "demo_umap")
xy <- map$space_2d$data()
stopifnot(all(c("cell_id", "x", "y") %in% names(xy)), !anyDuplicated(xy$cell_id))
print(head(xy))
print(wb$plan_keep(map = map$space_2d, model = map$model))
kept <- wb$keep(map = map$space_2d, model = map$model)
print(kept$map$key)
wb$close()
```

Use `wb$suggest(from = space)` to find candidate methods by input kind. Use `wb$guide()` to check what each method expects and returns. In the example, `space` is the input argument and `space_2d` is the output name.

The second session uses the saved coordinates without refitting PCA. A PeakVI fit also yields a `space`. For either method, check cell coverage, dimensions and biological meaning before using the result.

## Recognize the twelve kinds

For the installed definitions, inspect `scworkbench::wb_primitive_catalog_semantic()$primitives`.

| Kind | What it represents | Example |
|---|---|---|
| `matrix` | Features by cells | RNA counts or normalized expression |
| `space` | Cells by dimensions | PCA or PeakVI coordinates |
| `space_2d` | Two display coordinates per cell | UMAP |
| `cell_vector` | One value per cell | Cluster label or a single pseudotime |
| `cell_vector_family` | Several keyed vectors over cells | Pseudotime for each lineage |
| `relation_family` | Keyed memberships with optional weights or distances | Cells assigned to branches |
| `feature_table` | Rows identified by feature | Loadings or a feature ranking |
| `obs_table` | Typed records for a particular purpose | Neighbors, community memberships or a fit summary |
| `graph` | Nodes and edges with attributes | Weighted neighbor graph |
| `model_ref` | Reference to a fitted model | A PeakVI model for later projection |
| `path_2d_family` | Ordered curves in two dimensions | Trajectories projected onto a map |
| `space_path_family` | Paths in a specified multidimensional space | A route through latent coordinates |

## Before connecting two steps

1. **Find the input.** Use `wb$search()`, then `wb$guide()` and `wb$inputs()` for the chosen operation. Inspect `wb$results()` for retained outputs and `wb$staged()` for current work. Use the exact output name and the full retained key.
2. **Check the meaning.** A neighbor table and a fit summary are both `obs_table`. Only the neighbor records can supply edges to `graph_from_neighbors`. Counts and log expression are both `matrix`. Check the scale required by the method.
3. **Check the scope.** Selectors choose cells or features. Sets preserve membership in a particular universe. Preserve full cell IDs and check alignment. If the analysis needs rank or weight, a list of IDs alone loses information.
4. **Preserve the source.** When a previous result determines the selection, use its reference where the guide supports it. A pasted list cannot prove where it came from. For a method that accepts literal IDs only, document the source and limitation in a [decision capsule](ANALYSIS_CAPSULES.md). A note cannot restore a computational link.
5. **Configure the method.** A seed, resolution or number of components is a parameter. A lineage key selects a member of a family. Check the available keys and the method's accepted inputs before choosing one. A family may contain overlapping lineages.

## Reuse a feature selection

Suppose a previous operator registered the top genes from a retained VST ranking as `ranked` on matrix `rna`. For PCA on that matrix, pass `feature_ids = scworkbench::wb_ref_feature_set("rna", "ranked")` to `wb$ops$scwbrepresentation$pca_fit()`. The bench resolves the IDs in registered order. For a selection recorded with revision history, the run also records the exact revision used. If a method needs the ranking table itself, pass that table's reference instead. Membership alone does not carry scores.

When defining a selection from a retained ranking, see `?scworkbench::wb_feature_set_register` for the ranked recipe. It checks ordered membership against the source. Use `scworkbench::wb_selection_history(b, "ranked", "rna")` with an open core bundle handle `b` to inspect recorded revisions. Older sets can lack a recorded history.

## Match the measurement to the method

Supply an imported matrix by its exact ID. Check `scworkbench::wb_matrices(b)` on the open core bundle for the layer and feature type. A matrix name alone cannot establish what its values mean.

| Method | Input |
|---|---|
| PeakVI and ATAC operations | Peak counts |
| scVI and RNA QC | Gene counts |
| `matrix_log_normalize` | Counts |
| `de_wilcox_seurat` and `markers_wilcox_seurat` | Library-normalized gene expression on the natural log1p scale |

For either Seurat-style test pass `matrix = norm` from `matrix_log_normalize` on gene counts. For equivalent imported values declare `layer = "log1p_relative_counts"` and `feature_type = "gene"` at intake. Raw counts use `layer = "counts"` with `feature_type = "gene"` or `"peak"` as appropriate. The bench checks the declared measurement of computed outputs. Giving a rescaled matrix a different layer label cannot certify library normalization.

## Follow a clustering result across packs

Use the [clustering recipe](RECIPES.md) for the complete calls. Each row below names the result to pass forward.

| Operation | Named output | Next input |
|---|---|---|
| `knn_neighbors` | `neighbors` (neighbor table) | `graph_from_neighbors(neighbors = ...)` |
| `graph_from_neighbors` | `result` (graph) | `graph_communities(source = ...)` |
| `graph_communities` | `memberships` (node assignments) | `communities_to_cells(memberships = ..., space = ...)` with the matching space |
| `communities_to_cells` | `clusters` (cell vector) | Color a map or group cells for a comparison |

Check all cell labels with `table(wb$data(labels$clusters), useNA = "ifany")` if you named the last return value `labels`. The first few rows cannot establish the number or size of clusters.
