# Run an analysis and retain results

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [read results](RESULTS.md)

This example continues the [single-assay Seurat import](IMPORT_DATA.md). It needs scwbRNA and scwbRepresentation. The first step checks the matrix ID. For multiple matrices select the verified RNA counts explicitly.

```r
path <- "example.bundle"
b <- scworkbench::wb_open_bundle(path)
ids <- scworkbench::wb_matrices(b)$matrix_id
scworkbench::wb_close_bundle(b)
stopifnot(length(ids) == 1L)
wb <- scwbClient::scwb_open(path, packs = c("scwbRNA", "scwbRepresentation"))
wb$guide("scwbrna::matrix_log_normalize")
norm <- wb$ops$scwbrna$matrix_log_normalize(
  matrix = ids[[1]], output_matrix_id = "logrna"
)
fit <- wb$ops$scwbrepresentation$pca_fit(
  matrix = norm$matrix, n_components = 5L, seed = 1L
)
print(wb$staged())
print(wb$preview(fit$space, n = 3L))
plan <- wb$plan_keep(normalized = norm$matrix, pca = fit$space)
print(plan[!plan$selected, c("operation", "output")])
saved <- wb$keep(normalized = norm$matrix, pca = fit$space)
print(wb$receipt())
note <- wb$decide(
  title = "Keep the five-component PCA as an exploratory baseline",
  rationale = "We need a fixed comparison for a later choice of dimensions.",
  evidence = list(baseline = saved$pca), decided_by = "Tutorial analyst",
  uncertainty = "The number of useful components remains open.")
print(note$capsule_id)
saveRDS(wb$keys(saved$pca), "pca-key.rds")
wb$close()
```

Use output references such as `norm$matrix` as inputs. For a real analysis inspect the staged outputs before keeping them. Check coverage, units, completion and any warnings. Keeping ends the active session. Inspect the receipt for dependencies and skipped outputs. If the fitted model or a summary matters, select it explicitly in the same call.

Record consequential choices after retention, such as selecting a reference population or choosing a primary branch. Give the actual decision maker and evidence. An agent recording a colleague's choice should set `recorded_by` separately. Leave pending judgments open until a reviewer decides. [Read about decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes).

Record the full returned keys before exporting files. A failed export can then be retried without repeating the fit. [Reopen and verify the PCA](RESULTS.md). For a second branch, follow the [RNA map tutorial](RNA_MAP_TUTORIAL.md).
