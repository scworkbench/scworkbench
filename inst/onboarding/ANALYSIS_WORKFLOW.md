# Run an analysis and retain results

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [read results](RESULTS.md)

Run this example once in an empty directory with core and scwbClient. It creates a separate twelve-cell bundle. To work with an imported bundle, skip creation and choose a verified source column from your metadata.

```r
path <- "labels.bundle"
b <- scworkbench::wb_init_bundle(path)
ids <- paste0("cell", 1:12)
scworkbench::wb_define_cells(b, ids, metadata = data.frame(
  cell_id = ids, group = rep(c("control", "treated"), each = 6L)))
scworkbench::wb_close_bundle(b)
wb <- scwbClient::scwb_open(path)
out <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
print(wb$staged())
print(out$vector$preview())
print(wb$plan_keep(labels = out$vector))
saved <- wb$keep(labels = out$vector)
print(wb$receipt())
note <- wb$decide(title = "Use recorded treatment groups",
  rationale = "Keep the original assignments for comparison with later annotations.",
  evidence = list(baseline = saved$labels), decided_by = "Tutorial analyst",
  uncertainty = "Treatment groups alone do not describe individual responses.")
saveRDS(wb$keys(saved$labels), "labels-key.rds")
wb$close()
```

Pass references between operations. Before keeping a result check its coverage, units, completion and warnings. Inspect unselected outputs and include any required summaries in the same publication. Keeping ends the active session. When you make a scientific choice, record the decision maker and evidence in a [decision capsule](ANALYSIS_CAPSULES.md). [Reopen and verify the saved labels](RESULTS.md).

For a figure or table, first compute any derived values with operations and keep them. Render from those retained results. Preserve the files and generating scripts in an [analysis capsule](ANALYSIS_CAPSULES.md#external-analyses-and-reports). Reopen the bundle and check the capsule inputs and outputs before handoff.
