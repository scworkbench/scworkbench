# Read, plot and export results

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [prepare a handoff](SCIENTIFIC_RECORD.md)

This example reopens the PCA key saved in the [workflow](ANALYSIS_WORKFLOW.md). For another result, inspect `wb$results()` and choose its actual key. Recreate the reference on each new client.

```r
wb <- scwbClient::scwb_open("example.bundle", read_only = TRUE)
ref <- wb$reopen(readRDS("pca-key.rds"))
print(wb$history(ref))
choices <- wb$decisions(for_result = ref)
print(choices)
for (id in choices$capsule_id) {
  note <- wb$decision(id)
  print(note$inputs)
  print(note$reports)
}
print(wb$describe(ref))
print(wb$preview(ref, n = 3L))
coords <- wb$data(ref)
stopifnot(is.matrix(coords), ncol(coords) == 5L, !anyDuplicated(rownames(coords)))
wb$export(ref, "pca-coordinates.tsv")
wb$close()
```

| Need | Use on the open client |
|---|---|
| Input for another operation | Pass the reference itself |
| Summary or observation table | `wb$data(fit$fit_summary)` returns a data frame for PeakVI |
| Cluster labels | `wb$data(cl$clusters)` gives values named by cell ID |
| UMAP coordinates | `wb$data(map$space_2d)` gives cell_id, x and y |
| Labelled plot | `wb$plot(map$space_2d, color_by = cl$clusters, labels = TRUE)` with ggplot2 |
| Retained ordinary graph | `wb$edges(ref)` returns an edge list. Use `wb$export(ref, "edges.tsv.gz")` for a file. |
| Low-level typed result | `wb$load(ref)` for supported types |

Preview can read the entire table or space before subsetting. Large count matrices can stay disk-backed. Models remain references. Match by full cell ID before combining results. Choose a new export path outside the bundle and its workspace. Keep the underlying result separately. If a plot needs to travel with the analysis, see [external analysis](EXTERNAL_ANALYSIS.md).

## Hand off a selection

Use `wb$handoff()` before closing and again after reopening. For a specific
delivery, pass its saved keys to `wb$handoff(required = keys)`. Check each
required key for availability. Staged outputs belong to the current session.
Unresolved outputs are historical records without a reusable binding. They
can be intentional omissions. A closed session's unresolved outputs cannot
be recovered by calling `keep()` on their history rows. The inventory also
shows decisions and session states. It does not validate scientific claims
or replace recipient integrity validation.

Before publication use `wb$plan_keep(...)` with the same references you intend to keep. Check the unselected outputs across the entire session. Add the exact staged keys you want with `.include`, as in the [graph recipe](RECIPES.md). The warning lists unselected outputs that may remain unresolved. Core can retain required dependencies or companions automatically. Check `wb$receipt()` and `wb$results()` after publication.

Save `wb$keys(saved)` for the complete named collection returned by `keep()`. Use `wb$reopen(keys)` with the same bundle in a fresh R process. Keys locate results in the bundle. They do not contain the data or the reasoning behind an analysis choice. Record that reasoning with the retained evidence in a [decision capsule](ANALYSIS_CAPSULES.md).
