# Create, revise and reaffirm a decision

[Decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes) · [Read results](RESULTS.md)

| What changed? | What to do |
|---|---|
| You made a choice | Record the reason and evidence with `wb$decide()`. |
| Your judgment changed | Replace the decision with `wb$revise_decision()`. |
| New evidence supports the same judgment | Review the change and reaffirm with `wb$resolve_decision()`. |
| The new result belongs to a separate branch | Choose `action = "preserve"` to keep the current decision and its original evidence. |

The example follows a reviewer deciding where to present a PCA plot.
Run the blocks in order with the current scwbClient and scwbRepresentation.
Use the actual reviewer and observations in your own analysis.

## Prepare a small example

Create simulated counts. If you already have retained evidence, start
at step 1 with your bundle path and result key.

```r
path <- tempfile("decision-example-")
b <- scworkbench::wb_init_bundle(path)
cells <- paste0("cell", 1:40)
set.seed(37)
counts <- matrix(rpois(1600, 4), 40, 40,
                 dimnames = list(paste0("G", 1:40), cells))
scworkbench::wb_define_cells(b, cells)
scworkbench::wb_attach_matrix(b, "rna", counts, feature_type = "gene")
scworkbench::wb_close_bundle(b)
```

Keep all outputs of the first fit. Close the client to simulate a handoff.

```r
wb <- scwbClient::scwb_open(path, packs = "scwbRepresentation")
fit <- wb$ops$pca_fit(matrix = "rna", n_components = 5L, seed = 1L)
key <- wb$keep(fit)$space$key
wb$close()
```

## 1. Create a decision

Reopen the retained space and check its history. Decision writes persist
immediately. Only staged calculation results need `wb$keep()`.

```r
wb <- scwbClient::scwb_open(path, packs = "scwbRepresentation")
space <- wb$get(key)
space$dimensions()
original <- wb$decide(
  title = "Show PCA in the main report",
  rationale = "Readers can inspect the first two components before comparing methods.",
  evidence = list(pca = space),
  decided_by = "Tutorial analyst")
```

## 2. Revise the judgment

The reviewer changes where to show the plot. Supply the complete replacement,
including evidence and any optional details you still want to keep. The
original remains available through its capsule ID.

```r
revised <- wb$revise_decision(
  current_decision_id = original$capsule_id,
  title = "Move PCA to the methods appendix",
  rationale = "The counts are simulated, so the plot illustrates the method only.",
  evidence = list(pca = space),
  decided_by = "Tutorial analyst")
```

## 3. Reaffirm after reviewing new evidence

Fit four components on the same simulated counts. Keep the new fit separately.

```r
fit <- wb$ops$pca_fit(matrix = "rna", n_components = 4L, seed = 2L,
                      space_id_out = "four_pc")
updated <- wb$keep(fit)$space
```

Check which decision cites the first space. Compare both runs and their
populations. For a scientific claim, inspect the relevant values too.

```r
item <- wb$review_decisions(revised$capsule_id, original = space, candidate = updated)
print(item)
identical(space$cells(), updated$cells())
space$history()$run$params[c("n_components", "seed")]
updated$history()$run$params[c("n_components", "seed")]
```

The cell IDs agree in order. The component count changed from five to four
and the seed from one to two. The reviewer still wants the plot in the appendix. Reaffirmation
keeps the original rationale, records why the new evidence is suitable
and replaces the selected evidence in a new decision version.

```r
confirmed <- wb$resolve_decision(
  item, action = "reaffirm",
  reason = "Both fits use the same simulated counts. Four components still illustrate PCA.",
  decided_by = "Tutorial analyst")
wb$decisions(include_history = TRUE)
wb$close()
```

Only the reaffirmed decision is current. The two earlier versions still cite
the first fit. To list all pending changes, use `wb$review_decisions()`.
Resolution requires exactly one current row. If several match, filter by the
evidence label, for example `evidence = "pca"`. If none match, check the
decision and its inputs directly. [How reviews are detected](ANALYSIS_CAPSULES.md#review-possible-changes-to-decision-evidence).
