# Discover a method before running it

[Start here](START_HERE.md) · Next [run an analysis](ANALYSIS_WORKFLOW.md)

Use the [pack inventory](SYSTEM_OVERVIEW.md) to choose trusted packages. Activation runs package code. An installed pack can be absent from the current client until activated. This example needs scwbRepresentation and an existing bundle.

```r
wb <- scwbClient::scwb_open("example.bundle",
  packs = "scwbRepresentation", read_only = TRUE)
print(wb$search("leiden"))
print(wb$inputs("leiden"))
guide <- wb$guide("leiden")
print(guide$call)
print(wb$method("leiden"))
wb$close()
```

- **Can I call it?** Check exact parameter names, defaults, required inputs and returned fields. A compatible type alone says little about scientific suitability.
- **Does it answer my question?** Inspect the algorithm, units and conventions. For marker testing check the effect definition, direction, detection filter and genes included in the adjustment. With scwbStatistics active, try `wb$search(test = "wilcoxon")` and `wb$method("de_wilcox")`.
- **Does it save what I need?** The representation pack's Leiden method builds a graph internally and returns cluster labels. A prior neighbour call repeats the search. If the graph itself matters, check the graph inputs and outputs of candidate methods before committing to a route.

Only declared capabilities appear in capability searches. If no match appears, check active packs, search by name, and read `wb$help("leiden")` or the example exposed by the guide. On a working client use `wb$refresh("scwbRepresentation")` to activate a trusted pack and reacquire its functions. Qualify ambiguous names, for example `scwbrepresentation::leiden`.

If a required convention or output remains unavailable, [handle that gap explicitly](EXTERNAL_ANALYSIS.md).
