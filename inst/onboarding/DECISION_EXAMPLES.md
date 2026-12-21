# Create, revise and reaffirm a decision

[Decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes) · [Read results](RESULTS.md)

Run the four R blocks in order in one process with scworkbench, scwbClient
0.2.7 or later and scwbRepresentation installed. The temporary bundle
contains simulated counts. The example reviewer is deciding how to present
a PCA plot. Use the actual decision maker and observations in your own work.

## Prepare retained evidence

Only staged outputs need `wb$keep()`. Select the outputs you want together
because keeping ends the active session. Both fits leave the variance
output unselected, so a message about that output is expected.
Save the key and close the writer
to simulate a handoff.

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

wb <- scwbClient::scwb_open(path, packs = "scwbRepresentation")
fit <- wb$ops$scwbrepresentation$pca_fit(
  matrix = "rna", n_components = 5L, seed = 1L)
first <- wb$keep(space = fit$space, loadings = fit$loadings,
                 summary = fit$fit_summary)
key <- first$space$key
wb$close()
```

## 1. Create a decision from existing evidence

Reopen the retained space by key. Inspect its history and record the
choice directly. Decision writes persist immediately. There is no second
keep step for the evidence or the decision.

```r
wb <- scwbClient::scwb_open(path, packs = "scwbRepresentation")
space <- wb$get(key)
print(wb$history(space))
original <- wb$decide(
  title = "Show PCA in the main report",
  rationale = "Readers can inspect the first two components before comparing methods.",
  evidence = list(pca = space),
  decided_by = "Tutorial analyst")
stopifnot(identical(wb$decisions(for_result = space)$capsule_id,
                    original$capsule_id))
```

## 2. Revise the judgment

The reviewer decides to limit the plot to a technical illustration.
Inspect the current note, then provide the full replacement, including
the evidence that stays the same.

```r
current <- wb$decision(original$capsule_id)
print(current$reports)
revised <- wb$revise_decision(
  current_decision_id = current$capsule_id,
  title = "Move PCA to the methods appendix",
  rationale = "The counts are simulated, so the plot illustrates the method only.",
  evidence = list(pca = space),
  decided_by = "Tutorial analyst")
stopifnot(identical(wb$decision(original$capsule_id)$superseded_by,
                    revised$capsule_id),
          identical(wb$decisions(space)$capsule_id, revised$capsule_id))
```

## 3. Reaffirm the judgment after a new fit

Fit four components on the same simulated matrix. The pause separates
commit timestamps in this short example. Select the review by decision ID
and both keys. Compare the runs before accepting the new space as evidence.

```r
Sys.sleep(1.1)
fit <- wb$ops$scwbrepresentation$pca_fit(
  matrix = "rna", n_components = 4L, seed = 2L, space_id_out = "four_pc")
second <- wb$keep(space = fit$space, loadings = fit$loadings,
                  summary = fit$fit_summary)
pending <- wb$review_decisions()
item <- pending[pending$capsule_id == revised$capsule_id &
                pending$original == key &
                pending$candidate == second$space$key, , drop = FALSE]
stopifnot(nrow(item) == 1L)
print(wb$history(wb$get(item$original)))
print(wb$history(wb$get(item$candidate)))
confirmed <- wb$resolve_decision(
  item, action = "reaffirm",
  reason = "Both fits use the same simulated counts. Four components still illustrate PCA.",
  decided_by = "Tutorial analyst")

history <- wb$decisions(include_history = TRUE)
print(history)
stopifnot(nrow(history) == 3L,
          identical(wb$decision(revised$capsule_id)$superseded_by,
                    confirmed$capsule_id),
          identical(confirmed$rationale, revised$rationale),
          identical(wb$decisions(second$space)$capsule_id, confirmed$capsule_id),
          nrow(wb$decisions(space)) == 0L,
          nrow(wb$decisions(space, include_history = TRUE)) == 2L,
          nrow(wb$review_decisions()) == 0L)
wb$close()
```

Only the reaffirmed decision is current. The two earlier versions still
cite the first fit. In a shared bundle, other judgments may need review.
Refresh the list after each action and inspect each remaining row separately.
