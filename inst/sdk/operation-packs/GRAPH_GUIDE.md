# Current native graph I/O

Install and activate scwbNetworks to run the public caller example. In an R
library that includes scworkbench and scwbNetworks, run the installed launcher.

```sh
Rscript --vanilla -e 'source(system.file("sdk", "operation-packs", "scripts", "current_graph_tutorial.R", package = "scworkbench"))'
```

The launcher runs scwbNetworks' installed `examples/edge_table.R`. Pass a new
bundle path as the first script argument to keep the bundle. The example imports
edge and node tables, produces a graph, runs a subgraph and consumes the
subgraph in a connectivity test. The staged reference is
`wb_ref_run(subgraph$run$run_id, "result")`. It promotes that exact output,
discards the working session, inspects the retained nodes with
`wb_art_graph_slice()`, then repeats the test in a fresh session using
`wb_ref_artifact(graph_id, "result")`. Both references name the producer's
declared output `result`.

## Author callbacks

Declare a reference `graph` input, its `source_policy` and `binding_policy`.
For a `graph` output, declare its `binding_policy`, `axis_sources` and
`resource_budgets` in the current operation schema. The installed Networks
manifest contains working declarations for both directions.

Call `readers[[input_name]]()` once. It yields `header` and `next_part()`.
The header summary has `direction_mode`, `component_counts` and content,
binding and descriptor identities. A partition carries `schema`, `component`,
zero-based `first_ordinal` and `row_count` as decimal strings, `rows` and
`partition_identity`. The first partition is `header`. Continue calling `next_part()` until it returns `NULL`. That EOF completes
the admitted read. Empty components produce no partitions.

Call `writers$open_graph(name, header)` once for a declared output. Pass a
header with exactly `schema` and `direction_mode`. The handle provides
`write_part(component, rows)` and `finish()`. Use row lists and emit
`nodes`, `edges`, `incidences`, `attribute_fields`, `attribute_values`,
`bindings` and `binding_mappings` in that order. Omit empty components and keep
each component's row order across successive bounded partitions. The open
call supplies the output header, so skip the input header partition. Call
`finish()` once after the complete output has been written.

This callback copies an unbound graph declared with input and output binding
policy `forbidden`, using compatible read and write partition budgets.

```r
copy_graph <- function(readers, writers, params, context) {
  src <- readers$source()
  out <- writers$open_graph("result", list(
    schema = "scworkbench.graph.content.v1",
    direction_mode = src$header$direction_mode
  ))
  repeat {
    part <- src$next_part()
    if (is.null(part)) break
    if (part$component != "header") out$write_part(part$component, part$rows)
  }
  out$finish()
}
```

For a bound graph, the input policy must allow its bindings. Declare the
output's `axis_sources` and use the core-issued `context$graph_source_axes[[output_name]]`
authorities. `wb_graph_binding_from_source(axis, binding_id, mapping)`
constructs a binding from an issued axis and ordered node/axis pairs. Output binding rows must match the authorized source kind,
reference, snapshot identity, content identity and order identity. Preserve
or rebuild the corresponding node mappings consistently with the emitted
nodes. A graph input alone supplies no implicit output-axis grant. Finish
validates topology, mappings, binding policy, source currentness and budgets.

Resolve the graph content schema with
`system.file("protocol", "graph-v1.schema.json", package = "scworkbench")`.
See `$defs.header_row` for the two writer-header fields and
`$defs.component_partition` for the reader partition and per-component row
schemas. Resolve operation declarations from `protocol/operation-contract.schema.json`
under the package root.

The older GraphPilot integration recipe remains in the source checkout under
`archive/operation-packs/current_graph_pilot_integration.R` and uses a separately
installed test fixture.

## Automatic graph input selection

Set `"graph_contract": "ordinary_undirected_auto_v1"` on a graph reference
input accepting completed staged and retained sources and forbidding bindings.
This opts into collection selection for unbound, homogeneous ordinary
undirected graphs. Core checks graph provenance and graph topology without
materializing edge lists in the client. A directed alternative blocks automatic
selection because it may require a projection. Pass an explicit reference
when the analysis depends on such a choice. The runner still checks attributes,
weights, parameters and node correspondence.

### Optional native column callbacks

A native undirected graph writer may expose `write_columns(x)`. The single
argument is a plain list of UTF-8 node IDs (`nodes`), one-based integer
endpoint vectors (`src`, `dst`) and finite double edge columns (`weight`,
`distance`). The graph is unbound with ordinary member incidences and
one-based generated IDs formatted as `edge.%09d` and `incidence.%09d`.
Use the row writer for other schemas or when the callback returns false.
Finish either route with the issued writer's `finish()`. A matching reader
offers `read_columns()` as an exclusive, once-only alternative to iterating
`next_part()`. The existing component reader works for both layouts.
