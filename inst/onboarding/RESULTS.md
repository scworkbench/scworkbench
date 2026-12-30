# Read, plot and export results

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [prepare a handoff](SCIENTIFIC_RECORD.md)

This example reopens the label key saved in the [workflow](ANALYSIS_WORKFLOW.md). For another result, inspect `wb$results()` and choose its actual key. Recreate the reference on each new client.

```r
wb <- scwbClient::scwb_open("labels.bundle", read_only = TRUE)
ref <- wb$reopen(readRDS("labels-key.rds"))
ref$history()
wb$decisions(for_result = ref)
ref$preview(n = 3L)
values <- ref$data()
stopifnot(length(values) == 12L, identical(names(values), ref$cells()))
wb$export(ref, "labels.tsv")
wb$close()
```

The decision index shows the rationale and capsule ID. Use `wb$decision(id)`
to inspect one record in detail. See [Inspect a bundle](INSPECT_BUNDLE.md)
to follow a decision back to its evidence.

| Need | Use on the open client |
|---|---|
| Input for another operation | Pass the reference itself |
| Summary or observation table | `fit$fit_summary$data()` returns a data frame |
| Cluster labels | `cl$clusters$data()` gives values named by cell ID |
| UMAP coordinates | `map$space_2d$data()` gives cell_id, x and y |
| Labelled plot | `wb$plot(map$space_2d, color_by = cl$clusters, labels = TRUE)` with ggplot2 |
| Retained ordinary graph | `ref$edges()` returns an edge list. Use `wb$export(ref, "edges.tsv.gz")` for a file. |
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

Before publication use `wb$plan_keep(...)` with the same references you intend to keep. Check the unselected outputs across the entire session. Add the exact staged keys you want with `.include`, as in the [selection recipe](RECIPES.md). Unselected outputs stay staged. Use `wb$keep(.all = TRUE)` to save everything still pending or resume the checkpoint later. Core can retain required dependencies or companions automatically. Check `wb$receipt()` and `wb$results()` after publication.

Save `wb$keys(saved)` for the complete named collection returned by `keep()`. Use `wb$reopen(keys)` with the same bundle in a fresh R process. Keys locate results in the bundle. They do not contain the data or the reasoning behind an analysis choice. Record that reasoning with the retained evidence in a [decision capsule](ANALYSIS_CAPSULES.md).

## Prepare a copy for a recipient

A successful local read can still leave SQLite journal files. Close all
clients and writers. On the quiet copy to be transferred, run the following
after checking your required keys locally with `wb$handoff()`. Finalization needs write access.

```r
path <- "labels.bundle"
b <- scworkbench::wb_open_bundle(path)
tryCatch(scworkbench::wb_finalize_recipient_bundle(b),
         finally = scworkbench::wb_close_bundle(b))
stopifnot(isTRUE(scworkbench::wb_recipient_readiness(path)$ready))

reader <- scwbClient::scwb_open(path, read_only = TRUE, immutable = TRUE)
check <- tryCatch(reader$handoff(readRDS("labels-key.rds")),
                  finally = reader$close())
stopifnot(all(check$required$status == "available"))
```

Use immutable mode only on an unchanging copy. If work resumes, finalize
again before the next transfer.
