# Agent Recipes

[Start here](START_HERE.md)

For a runnable example, follow the [RNA map tutorial](RNA_MAP_TUTORIAL.md).
For the patterns below, open your bundle as described in the
[operator guide](AGENT_OPERATOR_GUIDE.md). Activate the named pack with
`scwb_open(path, packs = ...)` after loading scwbClient, or add it to an
open client with `wb$refresh("scwbStatistics")` for example. Use `wb$guide(operation, format = "list")$call_text` to see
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

With scwbRepresentation and scwbNetworks active, start from a space
reference `space` with more than 21 cells. For example, use the fitted
PeakVI space. Choose the dimensions and settings for your question.

```r
ids <- rownames(wb$data(space))
nets <- wb$ops$scwbnetworks
nn <- wb$ops$scwbrepresentation$knn_neighbors(space = space,
  query_cells = ids, candidate_cells = ids, k = 21L,
  include_query = TRUE, backend = "rann_exact")
g <- nets$graph_from_neighbors(neighbors = nn, k = 20L,
  symmetrize = "union", weighting = "inverse_distance")
cl <- nets$graph_communities(source = g, weight_attribute = "weight",
  resolution = 1.2, iterations = 2L, seed = 4L)
groups <- nets$communities_to_cells(memberships = cl,
                                     space = space)$clusters
plan <- wb$plan_keep(graph = g$result, groups = groups)
print(plan[!plan$selected, c("operation", "output", "key")])
extra <- plan$key[plan$output %in% c("memberships", "communities", "run_summary")]
saved <- wb$keep(graph = g$result, groups = groups, .include = extra)
saveRDS(wb$keys(saved), "cluster-keys.rds")
wb$export(saved$graph, "edges.tsv.gz")
```

Use `source = g` for this ordinary undirected graph without bindings. For a directed graph, select `source = g$result` explicitly and check the operation's projection requirements. Choose the weight attribute and resolution deliberately.

The extra candidate allows removal of self matches. For another resolution,
supply `saved$graph` as `source` and keep the weight choice fixed. Record
the retained keys. In a new client on the same bundle use
`saved <- wb$reopen(readRDS("cluster-keys.rds"))`. A saved reference belongs
to its original client. The graph export includes both endpoint IDs, edge
ID, direction and recorded weights and distances. Isolated nodes remain
in the bundle. For large graphs check the memory limit in the guide.

With scwbStatistics active, use `de_wilcox_seurat` for two groups and
`markers_wilcox_seurat` for each cluster against the rest when your RNA
matrix has Seurat LogNormalize values. Both use a two-sided test and
Bonferroni correction across all features. The earlier `de_wilcox` has
different conventions. Check `wb$method("markers_wilcox_seurat")`
for the precise fold change, filtering and direction. Check that the
cluster vector and expression matrix cover the same cells.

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

After the graph example, record the choice that affects the next analyst.
Use real names and reasons when applying this pattern.

```r
note <- wb$decide(
  title = "Keep the current partition for review",
  rationale = "Compare a second resolution on this same weighted graph.",
  evidence = list(graph = saved$graph, partition = saved$groups),
  decided_by = "Tutorial analyst",
  uncertainty = "Population exclusions still need review.")
print(wb$decisions(for_result = saved$groups))
print(wb$decision(note$capsule_id)$reports$decision)
```

The report and its evidence links travel with the bundle. A later branch
leaves this decision attached to the original results. See
[decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes).

## 6. Set Recovery

If a set was deleted but cells still exist:
- inspect `wb_op_interface("cell_set_derive")` and reconstruct through the
  registered core operation and promotion, preserving declared source inputs.
- if needed, derive from `all` minus baseline/core set or dataset filters.
- do not call a registry writer on a committed handle or silently revive an
  immutable historical identifier; use an explicit new identity/revision.
