# Graph callbacks

Declare the graph input, output, binding policy and resource budgets in the
operation manifest. A callback consumes each graph input exactly once.

```r
copy_graph <- function(readers, writers, params, context) {
  source <- readers$source()$read_columns()
  writers$write_graph("result", source)
  list(status = "ok")
}
```

Construct a new graph with `wb_prim_graph(nodes, edges, src, dst, direction_mode)`.
Node and edge IDs are character vectors. Both endpoint vectors contain one-based
integer positions. Choose directed or undirected. Include isolated nodes explicitly.
Optional graph, node and edge fields are ordered lists of declarations with
name, type, nullable and values. Use bool, float64, utf8 or int64_decimal_string
and typed NA for missing values. Use `wb_graph_binding_from_source` with
`context$graph_source_axes$result` entries to declare mappings. Core verifies the
source, closure and membership. Use `wb_graph_collect` for a smaller collection cap.

The engine seals one HDF5 file and retains its exact bytes. Files and manual
storage descriptors are outside the callback API. For retained access use
`wb_art_graph_columns`, `wb_art_graph_edges`, `wb_art_graph_info` or
`wb_art_graph_slice`. The latter bounds returned records and still validates
the whole graph in memory. See docs/graph_primitive.md for the identity contract.

When a downstream operation accepts a graph, use the named graph output.
For a staged run called `subgraph`, pass `wb_ref_run(subgraph$run$run_id, "result")`
in the same session. For an already retained graph, pass
`wb_ref_artifact(graph_id, "result")` with its artifact ID.
