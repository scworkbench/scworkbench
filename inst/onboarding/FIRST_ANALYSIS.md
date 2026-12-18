# First analysis: continue from a bundle

[Start here](START_HERE.md)

This walkthrough teaches the direct core API. For scwbClient, start with the [RNA map tutorial](RNA_MAP_TUTORIAL.md). To inspect the finished example through either interface, keep the bundle path printed by `print(bundle_dir)`.

Create a bundle, stage two operations, and retain their results. Then reopen
the bundle and use a retained score to define a new cell set. The example uses
12 synthetic cells and scworkbench core: no downloads, GPU, Python or operation
pack activation are needed.

Run the R blocks below in order in an environment with scworkbench installed.
The [operator guide](AGENT_OPERATOR_GUIDE.md) describes the container route.

## 1. Create a bundle

A bundle is a directory that holds data, retained results, and the records that
connect them. Use a new directory so the tutorial cannot alter an existing
analysis.

```r
library(scworkbench)

bundle_dir <- tempfile("scworkbench-first-analysis-", tmpdir = getwd())
b <- wb_init_bundle(bundle_dir)
cells <- paste0("c", seq_len(12L))
wb_define_cells(b, cells, metadata = data.frame(
  cell_id = cells, score = seq_len(12L)
))
```

## 2. Run two operations in a session

First define a cell set. Then turn its metadata column into a cell-aligned
score vector. The second operation uses a cell set that is still staged:
neither result needs to enter the retained bundle before the second operation
can run.

```r
s <- wb_session_new()
all_cells <- wb_session_run_op(s, b, "cell_set_derive", inputs = list(
  cell_ids = cells, target_cell_set = "set:tutorial_all", min_cells = 1L
))
s <- all_cells$session

score <- wb_session_run_op(s, b, "metadata_cell_vector", inputs = list(
  source_column = "score", vector_name = "tutorial_score",
  value_type = "continuous", cell_set = "set:tutorial_all", min_cells = 1L
))
s <- score$session
```

## 3. Promote and close

*Promotion* retains selected outputs and their required dependencies. Keep the
cell set and score vector. Save the vector's published identifier: it is how a
later operator can refer to the result after the staging session is gone.

```r
saved <- wb_session_promote_current(b, s, outputs = list(
  wb_ref_run(all_cells$run$run_id, "manifest"),
  wb_ref_run(score$run$run_id, "vector")
))
score_id <- saved$promoted$artifact_id[
  saved$promoted$run_id == score$run$run_id & saved$promoted$output == "vector"
]
stopifnot(length(score_id) == 1L, !is.na(score_id), nzchar(score_id))
s <- wb_session_discard(s)
wb_close_bundle(b)
```

## 4. Continue from the retained score

Open the bundle for writing and start a fresh session. The new operation uses
the published score, not the original metadata operation or its staging
handle. A new operator can find the score's identifier in `wb_art_list(b)`.
Change the threshold to explore a different selection; use a different target
set name to retain that selection alongside this one.

```r
b <- wb_open_bundle(bundle_dir)
stopifnot(score_id %in% wb_art_list(b)$artifact_id)
selection <- wb_sel_vector(
  wb_sel_all(b), vector_id = paste0("artifact:", score_id), min = 7
)
s <- wb_session_new()
high <- wb_session_run_op(s, b, "cell_set_derive", inputs = list(
  cell_ids = as.character(selection), target_cell_set = "set:tutorial_high",
  recipe = wb_recipe(selection), min_cells = 1L
))
s <- high$session
continued <- wb_session_promote_current(
  b, s, outputs = c("manifest", "rule_table")
)
s <- wb_session_discard(s)
stopifnot(wb_finalize_recipient_bundle(b)$ready)
wb_close_bundle(b)
```

## 5. Inspect the finished bundle read-only

The original set still has 12 cells. The new set has six cells, `c7` through
`c12`. The bundle also carries the recorded runs that produced the results.

```r
recipient <- wb_open_bundle(bundle_dir, read_only = TRUE, validate = FALSE)
report <- wb_bundle_validation_report(bundle_dir, level = "recipient")
stopifnot(report$ok)
stopifnot(setequal(wb_cells(recipient, "set:tutorial_all"), cells))
high_cells <- wb_cells(recipient, "set:tutorial_high")
stopifnot(setequal(high_cells, paste0("c", 7:12)))
print(high_cells)
lineage <- wb_prov_bundle_dag(recipient)
wb_close_bundle(recipient)
print(bundle_dir)
```

You continued from a saved result without recomputing it, and checked that
the old and new results coexist. Next, see [recipes](RECIPES.md) for analysis
patterns or the [operator guide](AGENT_OPERATOR_GUIDE.md) for importing your
own data and activating scientific operation packs.
