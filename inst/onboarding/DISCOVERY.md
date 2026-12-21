# Discover a method before running it

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [run an analysis](ANALYSIS_WORKFLOW.md)

Inspect the installed catalog when you open the bundle. After each pack activation, including through `packs =`, check the callable operations. You can scan the names without loading every guide.

```r
# With an open client
catalog <- wb$search()
print(catalog[c("package", "operation", "active")])
# After activating the trusted packs you need
active <- wb$search(scope = "active")
print(active[c("package", "operation")])
```

Search the installed catalog for each transformation, including intermediate summaries used only in figures. An empty active search can mean that the relevant pack is inactive. To narrow candidates, supply a search term, a desired output kind with `produces`, or a reference with `from`. A matching kind alone cannot establish scientific suitability.

```r
wb <- scwbClient::scwb_open("example.bundle", read_only = TRUE)
print(wb$search("metadata"))
op <- "metadata_cell_vector"
guide <- wb$guide(op, format = "list")
print(guide$call_text)
print(names(guide$outputs))
print(wb$inputs(op))
wb$close()
```

For a pack operation use its qualified name from the search results. On an open client, `g <- wb$guide(op, format = "list")` provides structured information without printing or running the operation.

| Question | Where to look |
|---|---|
| What is the input contract? | `g$interface`, `g$required`, `g$parameters` and `g$outputs` |
| Which package owns this? | `g$package`, `g$active` and `g$activate` |
| Is there a worked guide? | If `g$walkthrough` is present, read it with `cat(readLines(g$walkthrough), sep = "\n")`. |
| What conventions and limits apply? | `wb$method(op)` and `wb$validation(op)` where declared |
| Is there a runnable example? | `wb$example(op)` shows the template and any installed teaching script. Inspect before running. |

Choose a trusted package before using `wb$activate(g$package)`. Activation runs package code and lasts for the R process. Reacquire operation functions after refreshing. Substitute scientific choices for placeholders and check the recorded units, population, direction, defaults and adjustment scope.

For a new step try `wb$suggest(from = ref, scope = "all")`. Use `wb$search(include_deprecated = TRUE)` to investigate older runs. If a method is missing, [record the gap](EXTERNAL_ANALYSIS.md).
