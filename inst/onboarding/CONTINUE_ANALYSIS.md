# Continue an existing analysis

[Inspect a bundle](INSPECT_BUNDLE.md) to trace a report or decision before revising an analysis.

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [read results](RESULTS.md)

If a job might still be running, [check its status first](SESSION_RECOVERY.md). The example below reads committed results on a local Linux working bundle.
You can read retained results during session snapshots and private computation.
Close promptly because publication can time out while a reader is open.
If the bundle requires exclusive access, retry once the writer finishes. In a dashboard, close
the client before drawing each refresh. On a finalized, unchanging copy
received from someone else, add `immutable = TRUE`. No operation packs are required for the initial inventory.

```r
path <- "example.bundle"
wb <- scwbClient::scwb_open(path, read_only = TRUE)
print(wb$summary())
print(wb$results())
print(wb$decisions())
print(wb$history())
print(wb$sessions())
wb$close()
```

**Before revising the analysis**, check [decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes). While the client is open, use `wb$decision(id)` with a listed capsule ID. Read the report, inspect its inputs and check for later corrections. An empty list means no decisions were registered under this convention. It says nothing about whether a reviewer approved an analysis.

**Found a retained result?** Match its full key and run history to the question. Check the original cell population, matrix scale, dimensions, parameters and seed. [Retrieve it](RESULTS.md) on the client you intend to use.

**Expected a result that is absent?** The previous analyst may have closed a session before keeping the output. [Look for the checkpoint](SESSION_RECOVERY.md). Ask for the working bundle and workspace together if the checkpoint was left behind.

**Which results need review?** While the client is open, use `ref <- wb$get(key)` with a retained key and check `ref$methods()`. With scwbClient 0.2.10 or later, `ref$ancestry()` traces how it was produced and `impact <- ref$descendants()` follows recorded uses of this particular output. Inspect `impact$steps` in dependency order and `unique(impact$capsules$capsule_id)` for linked evidence. If replacing a whole run, check each retained output. A model and its predictions may have different users. External work without recorded links is invisible to this check.

**Ready to change something?** Use a writable copy with its dependencies available. Reopen with the appropriate trusted packs and retrieve the original inputs again by key. Give the alternative distinct output IDs. [Compare the saved branches](SCIENTIFIC_RECORD.md) before updating any interpretation.
