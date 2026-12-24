# Primitives • how to connect operations

[Start here](START_HERE.md) · [Find methods](DISCOVERY.md) · [Read results](RESULTS.md)

**A primitive is a typed piece of scientific data.** Operations take primitives as inputs and return named outputs. In scwbClient you work with references to those outputs. A reference tells the bench exactly which result to use and lets it record the dependency.

Use `scwbClient::scwb_methods()` to list the reference methods for every primitive kind before opening a bundle. With an open client, `wb$methods("space")` shows descriptions and availability for spaces. For a particular result, start with `ref$methods()`. Use `ref$next_ops()` to discover downstream operations and their input requirements. A method may require a particular column or binding. Use `ref$history()` for an unresolved result.

**Follow the IDs the result actually represents.** For a retained graph, `graph$nodes()` includes isolated nodes. Use `graph$bindings()` to see which scientific entities they represent. For a family, `$cells()` and `$keys()`, where available, return distinct IDs. Use `$data()` to keep repeated observations aligned. On a model reference, `$parameters()` reports settings for the operation that produced it.

Suppose PCA has finished. Which output should go into UMAP?

| Expression | Meaning | Use |
|---|---|---|
| `fit` | All outputs of the PCA run | Pass as `space = fit` or print it to see the choices |
| `fit$space` | Reference to the cell coordinates | Pass to UMAP or a neighbor search |
| `fit$loadings` | Reference to the feature loadings | Inspect how genes contribute to components |
| `fit$space$data()` | Coordinates read into R | Inspect or plot values |
| `saved$pca$key` | Full key after retention | Reopen with `wb$get(key)` in a new client |

**A collection is a set of candidate references.** For a supported input, the bench selects one reference only when it can rule out every alternative. The run records the same input as an explicit call. If multiple outputs match or evidence is missing, read the candidate reasons and select a suitable output explicitly. If none fits, use another result. Explicit references still undergo the method's checks.

Ask a reference about its own axes. `norm$matrix$features()` returns features in matrix order. A marker table can contain several rows per gene. Use `markers$columns()` to inspect the fields and `markers$features()` for distinct feature IDs on a feature table with a declared feature ID column. The populations compared belong to the analysis history.

Use `wb$keep()` with named references such as `pca = fit$space`. Reading values into R and attaching them again can lose the connection to the run that produced them. Use `wb$preview()` before loading large results.

## Try it across two R sessions

Create a small synthetic bundle in a fresh directory. This uses only core and scwbClient.

```r
path <- "primitives.bundle"
b <- scworkbench::wb_init_bundle(path)
ids <- paste0("cell", 1:12)
scworkbench::wb_define_cells(b, ids, metadata = data.frame(
  cell_id = ids, group = rep(c("control", "treated"), each = 6L)))
scworkbench::wb_close_bundle(b)
wb <- scwbClient::scwb_open(path)
out <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
print(out$vector$methods())
stopifnot(identical(ids, out$vector$cells()))
saved <- out$vector$keep()
saveRDS(saved$key, "label-key.rds")
wb$close()
```

Restart R in the same directory.

```r
wb <- scwbClient::scwb_open("primitives.bundle", read_only = TRUE)
ref <- wb$get(readRDS("label-key.rds"))
print(ref$history())
print(ref$preview())
stopifnot(length(ref$cells()) == 12L)
wb$close()
```

## Recognize the twelve kinds

For the installed definitions, inspect `scworkbench::wb_primitive_catalog_semantic()$primitives`.

| Kind | What it represents | Example |
|---|---|---|
| `matrix` | Features by cells | RNA counts or normalized expression |
| `space` | Cells by dimensions | Latent coordinates |
| `space_2d` | Two display coordinates per cell | UMAP |
| `cell_vector` | One value per cell | Cluster label or a single pseudotime |
| `cell_vector_family` | Several keyed vectors over cells | Pseudotime for each lineage |
| `relation_family` | Keyed memberships with optional weights or distances | Cells assigned to branches |
| `feature_table` | Rows identified by feature | Loadings or a feature ranking |
| `obs_table` | Typed records for a particular purpose | Neighbors, community memberships or a fit summary |
| `graph` | Nodes and edges with attributes | Weighted neighbor graph |
| `model_ref` | Reference to a fitted model | A fitted model for later projection |
| `path_2d_family` | Ordered curves in two dimensions | Trajectories projected onto a map |
| `space_path_family` | Paths in a specified multidimensional space | A route through latent coordinates |

## Before connecting two steps

1. **Find the input.** Use `wb$search()`, then `wb$guide()` and `wb$inputs()` for the chosen operation. Inspect `wb$results()` for retained outputs and `wb$staged()` for current work. Use the exact output name and the full retained key.
2. **Check the meaning.** A neighbor table and a fit summary are both `obs_table`. A graph builder needs the neighbor records. Counts and log expression are both `matrix`. Check the scale required by the method.
3. **Check the scope.** Selectors choose cells or features. Sets preserve membership in a particular universe. Preserve full cell IDs and check alignment. If the analysis needs rank or weight, a list of IDs alone loses information.
4. **Preserve the source.** When a previous result determines the selection, use its reference where the guide supports it. A pasted list cannot prove where it came from. For a method that accepts literal IDs only, document the source and limitation in a [decision capsule](ANALYSIS_CAPSULES.md). A note cannot restore a computational link.
5. **Configure the method.** A seed, resolution or number of components is a parameter. A lineage key selects a member of a family. Check the available keys and the method's accepted inputs before choosing one. A family may contain overlapping lineages.

## Reuse a feature selection

Suppose a previous operator registered the top genes from a retained VST ranking as `ranked` on matrix `rna`. Where an operation accepts a feature set, pass `feature_ids = scworkbench::wb_ref_feature_set("rna", "ranked")`. The bench resolves the IDs in registered order. For a selection recorded with revision history, the run also records the exact revision used. If a method needs the ranking table itself, pass that table's reference instead. Membership alone does not carry scores.

When defining a selection from a retained ranking, see `?scworkbench::wb_feature_set_register` for the ranked recipe. It checks ordered membership against the source. Use `scworkbench::wb_selection_history(b, "ranked", "rna")` with an open core bundle handle `b` to inspect recorded revisions. Older sets can lack a recorded history.

## Match the measurement to the method

Supply an imported matrix by its exact ID. Check `scworkbench::wb_matrices(b)` on the open core bundle for the layer and feature type. A matrix name alone cannot establish what its values mean.

Inspect the [owning pack’s guide](DISCOVERY.md) for accepted measurements, schemas and selectors. Preserve the true source scale when importing values.

## Derive cells from a retained vector

When membership determines which cells a later operation uses, preserve the selector recipe. Passing only literal IDs can give the same numbers while losing the link to the source run. Start with the exact key of the retained vector, the desired value and a new set name. Finish any pending work and close the writer before opening the selector reader.

```r
library(scworkbench)
library(scwbClient)
w <- scwb_open(path, read_only = TRUE)
rows <- w$results()
m <- rows[rows$key == membership_key, ]
w$close()
stopifnot(nrow(m) == 1L, m$storage == "artifact")
b <- wb_open_bundle(path, read_only = TRUE, immutable = FALSE)
picked <- tryCatch(
  wb_sel_vector_values(b, paste0("artifact:", m$id), values = "assigned"),
  finally = wb_close_bundle(b))
w <- scwb_open(path)
saved <- w$keep(w$ops$core$cell_set_derive(
  target_cell_set = "set:assigned_primary", cell_ids = as.character(picked),
  recipe = wb_recipe(picked), origin = "derived", created_by = "analyst"))
keys <- w$keys(saved)
w$close()
```

Check the selected barcodes against the intended population. A set gives membership in bundle order. Keep the ordered table separately when rank matters. Supply `cell_set = "set:assigned_primary"` to operations supporting that argument. After reopening, inspect `result$ancestry()` for the upstream vector and the selection revision. The set registration run may be absent from the step list. Use `wb_selection_history()` for the verified recipe and source reference.
