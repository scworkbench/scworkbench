# Inspect a bundle

[Start here](START_HERE.md) · [Read result data](RESULTS.md) · [Continue an analysis](CONTINUE_ANALYSIS.md)

**What happened here?** Find the report or decision about your question. Start from its exact evidence. Run history also lists alternatives that contributed nothing to that result.

## Find a report and trace one input

Set `path` to the bundle directory. The example uses the [workshop bundle](UNDERSTANDING_SCWORKBENCH.md) from the book. For your own bundle, choose a report from `wb$reports()` and use the exact title displayed there.

```r
wb <- scwbClient::scwb_open(path, read_only = TRUE)
wb$handoff()
reports <- wb$reports()
id <- reports$capsule_id[reports$name == "Workshop handout"]
stopifnot(length(id) == 1L)
report <- wb$report(id)
print(report)
```

If several reports share a title, inspect their IDs and bindings before choosing one. While the client is open, follow a named input printed by the report. Here the input is `neighbors` and the exported table is `handout`.

```r
ref <- report$inputs$neighbors
stopifnot(!is.null(ref))
ref$ancestry()
ref$descendants()
wb$decisions(for_result = ref)
readLines(report$path("handout"), n = 2L)
wb$close()
```

Open only text outputs with `readLines()`. The file resolver verifies the registered copy. Paths printed in the original prose may refer to another machine. An unresolved binding remains in `report$bindings` with `resolved = FALSE` and a NULL input. Check that evidence before proceeding. Close readers promptly to avoid delaying publication. [Check status first](SESSION_RECOVERY.md) if a job might still be running.

## Start from a scientific choice

For example, find the neighborhood size a colleague chose, read their reason and follow the evidence that informed the choice. Review the matching titles before selecting an ID. Search checks decision metadata and direct evidence labels and identifiers. It cannot search prose inside report files.

```r
wb <- scwbClient::scwb_open(path, read_only = TRUE)
hits <- wb$decisions(query = "neighbors", include_history = TRUE)
print(hits[c("capsule_id", "title", "status", "superseded_by")])
if (nrow(hits) == 1L) {
  choice <- wb$decision(hits$capsule_id)
  print(choice$rationale)
  print(names(choice$evidence))
}
wb$close()
```

`wb$decisions()` lists current decisions. An earlier choice can remain relevant to a historical branch. A review notice signals that evidence may have changed. Only an explicit revision supersedes a decision. Read [decision examples](DECISION_EXAMPLES.md).

## Inspect the computational record

Start with `h <- ref$history()` and `print(h)`. The preview shows the
producer and selected settings. Use `names(h$run$params)` to find available
settings and read one value, for example `h$run$params$seed`. Long lists
are abbreviated only in the preview. The underlying record is unchanged.

History and result indexes display up to twelve rows. Search all rows with
`subset(wb$results(), kind == "space")` or request a full display with
`print(x, full = TRUE)` for an index, a run history or a certificate.
R’s own print limits still apply. Avoid printing entire records in logs.
One input can contain an explicit identifier for every cell.


While the client is open, use `ref <- wb$get(key)` with a full retained key from `wb$results()`, or take a named reference from a report or decision. When several outputs have the same name, verify the run and its inputs before choosing. A storage ID alone is not a result key.

- **Which inputs fed this comparison?** Use `a <- ref$ancestry()`. Inspect `a$bindings` for named input slots and keys. These are explicit provenance references. Check `a$details[[ref$run]]$run$symbolic_inputs` for additional selectors and bindings. Use `a$edges` for actual dependencies. Adjacent steps can be parallel branches.
- **Which settings were recorded?** Use `ref$history()$run$params` for this output or `a$steps$params[[i]]` for step i. `wb$history()` prints a compact index. Its underlying columns can include very large input lists. Select fields before exporting them.
- **Which results might change?** Use `d <- ref$descendants()` and inspect `d$steps` and `unique(d$capsules$capsule_id)`. Check each output separately. A downstream link alone cannot tell you whether a value will change.
- **Where does the trace stop?** Registered selections can have separate derivation runs outside the step list. Match the exact revision in `a$nodes` to [selection history](PRIMITIVES.md) before treating a set as an independent input. Files or judgments outside the recorded links may require confirmation.

Cite the result key, run ID or capsule ID supporting each claim. State what was observed, what was imposed and what is unknown. To make changes, [continue on a writable copy](CONTINUE_ANALYSIS.md).
