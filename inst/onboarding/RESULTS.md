# Read, plot and export results

[Start here](START_HERE.md) · Next [prepare a handoff](SCIENTIFIC_RECORD.md)

This example reopens the PCA key saved in the [workflow](ANALYSIS_WORKFLOW.md). For another result, inspect `wb$results()` and choose its actual key. Recreate the reference on each new client.

```r
wb <- scwbClient::scwb_open("example.bundle", read_only = TRUE)
ref <- wb$get(readRDS("pca-key.rds"))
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
| Low-level typed result | `wb$load(ref)` for supported types |

Preview can read the entire table or space before subsetting. Large count matrices can stay disk-backed. Models remain references. Match by full cell ID before combining results. Choose a new export path outside the bundle and its workspace. Keep the underlying result separately. If a plot needs to travel with the analysis, see [external analysis](EXTERNAL_ANALYSIS.md).
