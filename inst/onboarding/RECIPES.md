# Agent Recipes

[Start here](START_HERE.md)

For a runnable example, follow the [RNA map tutorial](RNA_MAP_TUTORIAL.md).
For the patterns below, open your bundle as described in the
[operator guide](AGENT_OPERATOR_GUIDE.md). Activate the named pack with
`scwb_open(path, packs = ...)` after loading scwbClient, or add it to an
open client with `wb$refresh("scwbStatistics")` for example. Use `wb$guide(operation)$call` to see
which choices remain. With core alone use `wb_operation_pack_load()`
and `wb_op_interface()`.

## 0. Mount a Bundle in a Container

Writable workflow:

```bash
singularity exec --cleanenv \
  --bind "/host/project:/work/project" \
  "/path/to/scworkbench.sif" \
  Rscript --vanilla /work/project/run_analysis.R
```

Inside `run_analysis.R`, open a bundle below the mounted parent, for example
`/work/project/example.bundle`. scworkbench creates the exclusive sibling
writer lock beside the bundle, at
`/work/project/.example.bundle.scworkbench-writer-lock`.
Binding only the bundle to `/bundle` is therefore not a valid writable
scworkbench topology, even when the bind itself lacks `:ro`.

Recipient audit:

```bash
singularity exec --cleanenv \
  --bind "/host/project/example.bundle:/bundle:ro" \
  "/path/to/scworkbench.sif" \
  Rscript --vanilla -e '
    local({
      library(scworkbench)
      b <- wb_open_bundle("/bundle", read_only = TRUE, validate = TRUE)
      on.exit(wb_close_bundle(b), add = TRUE)
    })
  '
```

## 1. Compare two cell populations

Activate `scwbStatistics`. Inspect `wb$inputs("de_wilcox")` and
`wb$guide("de_wilcox")`. Check the expression scale, which group defines
the direction of change, membership, sample balance and the unit of
replication. For two existing named sets and a suitable matrix, the call
has this form. Replace all three IDs before running it.

```r
de <- wb$ops$scwbstatistics$de_wilcox(
  matrix = "logrna", group_a = "set:treated", group_b = "set:control"
)
print(wb$staged())
```

Check the output names and the multiple-testing correction. Retain the
table you report and record its full key. A cell-level comparison alone
cannot establish reproducibility across donors.

## 2. Explore pathways

Activate `scwbGenePrograms` and inspect `wb$guide("pathway_enrich")`.
Verify gene identifiers, the tested background and the definition of each
gene list. Record how you selected genes and whether you separated the
two directions. A ranked enrichment analysis uses a different input.
Search the catalog for `"gsea"` with the relevant pack activated.

## 3. Cluster and inspect markers

With `scwbRepresentation`, inspect `wb$guide("leiden", from = pca)`
where `pca` is a space reference. Record which dimensions, neighbor settings
and seed were used. With `scwbStatistics`, inspect `wb$guide("markers_topn")`.
Check that the cluster vector and expression matrix cover the same cells.
Use `wb$plot(map, color_by = groups)` and
`wb$dotplot(matrix, features, group_by = groups)` with your own references.
The plots use the supplied values. Verify the matrix scale and missing
observations before comparing groups. Save the input keys and plot settings
alongside exported figures.

## 4. Diagnose an empty neighbor search

With `scwbRepresentation`, inspect `wb$help("knn_neighbors")`.
When `include_query = FALSE`, **all query cells** are excluded from the
candidate pool. If all cells are queries, this can leave no candidates.
Use `include_query = TRUE` for overlapping populations and check for
self matches. For pseudobulk, inspect `wb$guide("knn_pseudobulk")` and
verify the aggregation and candidate population separately.

## 5. Hand off a decision

Record the result key, run ID, population, assumptions and unresolved
question. Include a script or figure when it helps the next reader.
A saved PDF does not update when another branch is retained. Use
[analysis capsules](ANALYSIS_CAPSULES.md) to associate a decision or a
custom report with its exact inputs. Check the recorded keys against
`wb$results()` and `wb$history(wb$get(key))` on reopening.

## 6. Set Recovery

If a set was deleted but cells still exist:
- inspect `wb_op_interface("cell_set_derive")` and reconstruct through the
  registered core operation and promotion, preserving declared source inputs.
- if needed, derive from `all` minus baseline/core set or dataset filters.
- do not call a registry writer on a committed handle or silently revive an
  immutable historical identifier; use an explicit new identity/revision.
