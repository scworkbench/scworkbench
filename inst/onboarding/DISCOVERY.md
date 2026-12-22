# Discover a method before running it

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · Next [run an analysis](ANALYSIS_WORKFLOW.md)

Inspect the installed catalog when you open the bundle. After each pack activation, including through `packs =`, check the callable operations. You can scan the names without loading every guide.

```r
wb <- scwbClient::scwb_open("example.bundle", read_only = TRUE)
catalog <- wb$search()
print(catalog[c("package", "operation", "active")])
# After activating the trusted packs you need
active <- wb$search(scope = "active")
print(active[c("package", "operation")])
```

Search the installed catalog for each transformation, including intermediate summaries used only in figures. An empty active search can mean that the relevant pack is inactive. To narrow candidates, supply a search term, a desired output kind with `produces`, or a reference with `from`. A matching kind alone cannot establish scientific suitability.

```r
print(wb$search("metadata"))
op <- "metadata_cell_vector"
g <- wb$guide(op, format = "compact")
print(wb$inputs(op))
wb$close()
```

The compact guide prints a call template, inputs, defaults and outputs. It also returns the guide invisibly. Inspect individual fields such as `g$required` or `names(g$outputs)` when you need more detail. Use `format = "list"` for silent programmatic access.

For a pack operation, use its qualified name from the search results. On an open client, call `wb$method(op)` directly to read the scientific conventions. Wrapping it in `print()` also dumps the returned list. To inspect just one section, try `wb$method(op, section = "definition")` where declared.

| Question | Where to look |
|---|---|
| What is the input contract? | `g$required`, `names(g$interface$inputs)`, `names(g$parameters)` and `names(g$outputs)` |
| Which package owns this? | `g$package`, `g$active` and `g$activate` |
| Is there a worked guide? | If `g$walkthrough` is present, read it with `cat(readLines(g$walkthrough), sep = "\n")`. |
| What conventions and limits apply? | `wb$method(op)` and `wb$validation(op)` where declared |
| Is there a runnable example? | `wb$example(op)` shows the template and any installed teaching script. Inspect before running. |

Choose a trusted package before using `wb$activate(g$package)`. Activation runs package code and lasts for the R process. Reacquire operation functions after refreshing. Substitute scientific choices for placeholders and check the recorded units, population, direction, defaults and adjustment scope.

## Continue from a result

When a result lacks the output you wanted, inspect its downstream operations before repeating the calculation. Use a single staged or retained reference.

```r
hits <- ref$next_ops()
print(hits)
print(hits, full = TRUE)
```

Search by purpose with `ref$next_ops("project")`. A compatible row confirms at least one input slot for this reference. Inspect `hits$reason` for individual slots. Unknown means that the contract check was inconclusive. Inactive packs are checked using their installed declarations. Activate a trusted pack before execution. Other inputs are inventoried by kind only. Check the population and remaining requirements with `wb$guide(operation, from = ref, format = "compact")`. For an older client use `wb$suggest(from = ref, scope = "all")`.

Use `wb$search(include_deprecated = TRUE)` to investigate older runs. If a method is missing, [record the gap](EXTERNAL_ANALYSIS.md).
