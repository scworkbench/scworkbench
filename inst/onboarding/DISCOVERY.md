# Discover a method before running it

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [run an analysis](ANALYSIS_WORKFLOW.md)

Use the exact qualified operation name from `wb$search()` when several packs offer the same short name. The ambiguity error includes runnable suggestions and a `candidates` field. Use `wb$guide(operation, format = "compact")` for required arguments, defaults, a call template, named outputs and the pack's algorithm and definition when declared. Some placeholders illustrate optional choices. Check the Required line for mandatory arguments. Use `wb$method(operation)` for full conventions and limitations. In a script, `format = "list"` returns a guide quietly. Read `call_text` for the template and exact output names such as `result$space_2d` for UMAP, `call` for the R expression and `interface` for the complete contract.

When the installed contract supplies `guide$interface$scientific_arguments`, inspect each argument's role, scope, origin and accepted forms. For example, a list of named signatures carries group membership. Keep the names and feature IDs together. If this field is absent, check the operation's inputs and parameter help.

Use the [pack inventory](SYSTEM_OVERVIEW.md) to choose trusted packages. Activation runs package code. Search and guides include installed pack declarations before activation. Only active operations are callable through `wb$ops`. Use `wb$search(scope = "active")` for that smaller list. Suggestions start with active operations. Use `wb$suggest(from = space, scope = "all")` to include installed alternatives.

```r
wb <- scwbClient::scwb_open("example.bundle",
  packs = "scwbRepresentation",
  read_only = TRUE)
print(wb$overview())
print(wb$search("leiden"))
wb$guide("scwbnetworks::graph_communities", format = "compact")
wb$activate("scwbNetworks", "scwbStatistics")
print(wb$inputs("graph_from_neighbors"))
wb$guide("markers_wilcox_seurat", format = "compact")
guide <- wb$guide("scwbnetworks::graph_communities", format = "list")
print(guide$call_text)
print(names(guide$parameters))
print(names(guide$outputs))
print(wb$method("graph_from_neighbors", section = "definition"))
print(wb$search(test = "wilcoxon", fold_change = "seurat_lognormalize",
                adjustment_scope = "all_features", explain = TRUE))
print(wb$method("markers_wilcox_seurat"))
print(wb$validation("markers_wilcox_seurat"))
print(wb$example("markers_wilcox_seurat"))
wb$close()
```

- **Can I call it?** With an open client and a space reference named `space`, try `wb$search("neighbor", from = space, produces = "obs_table")`. Check the guide for the required columns, population, defaults and returned fields.
- **Does it answer my question?** Check the effect definition, direction, detection filter and genes included in the adjustment. Validation records describe specific checks. An absent record leaves that comparison unverified.
- **Can I reuse the graph?** Follow the [clustering recipe](RECIPES.md) and retain the graph. The deprecated `scwbrepresentation::leiden` builds a private graph. Use `wb$search("leiden", include_deprecated = TRUE)` to investigate older runs.

Only declared capabilities appear in capability searches. If no match appears, check which packs are installed, search by name and read the guide. On a working client use `wb$activate("scwbRepresentation")` to activate a trusted pack and reacquire its functions. Qualified names identify operations in the catalog. Call the corresponding functions through `wb$ops`.

If a required convention or output remains unavailable, [handle that gap explicitly](EXTERNAL_ANALYSIS.md).
