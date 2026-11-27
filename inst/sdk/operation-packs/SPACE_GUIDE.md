# Current coordinate space I/O

Matrix values are feature × cell. Space values are cell × dimension.
For example, convert the six-cell SDK fixture's matrix into a labelled,
registered space with `wb_add_space(f$bundle, "frame", t(f$values))`.

Run the complete author example with installed scworkbench.

```sh
Rscript --vanilla -e 'source(system.file("sdk", "operation-packs", "scripts", "space_tutorial.R", package = "scworkbench"))'
```

It extends the SDK scaffold with a centering operation and qualifies the
example in a private library. The callback uses the ordinary readers for a
three-cell query and an aligned display space, and a role-scoped reader for the
six-cell reference frame. It publishes and checks both coordinate outputs.

## Ordinary readers and named roles

For `space` or `space_2d`, declare a named input and its participation.
`readers[[input_name]]()` returns a primitive with `kind`, `space_id`,
`values`, `cell_id`, `dimensions`, `storage_profile` and `meta`. Both
kinds return values as a matrix whose rows follow the admitted cell order.
Selected inputs use the effective selection. A reference input uses its own
admitted axis. Ordinary space readers accept zero arguments.

Declare the following role on a reference `space` input named `space_role`,
with a positive integer parameter `chunk_size`.

```json
{
  "space_reads": [
    {
      "name": "candidate",
      "input": "space_role",
      "role": "candidate",
      "selection": {"policy": "full_input_axis_v1"},
      "chunk_size_parameter": "chunk_size"
    }
  ]
}
```

The declaration replaces `readers$space_role` with
`readers$candidate(cells)`. `context$space_reads$candidate` describes
`name`, `input_name`, `role`, ordered `cells`, `dimension_count` and
`requested_chunk_size`. Use consecutive nonempty blocks within the bound,
with exact coverage from first to last cell. Each block contains all admitted
dimensions. A skipped, reordered, repeated or oversized block rejects.
The selection policy can use the full admitted input axis or a declared
ordered cell parameter. See the `space_reads` contract in the installed
`protocol/operation-contract.schema.json`.

```r
query <- readers$query()
grant <- context$space_reads$candidate
parts <- wb_partition_axis(grant$cells, grant$requested_chunk_size)
reference <- do.call(rbind, lapply(parts, function(cells) {
  readers$candidate(cells)$values
}))
values <- sweep(query$values, 2L, colMeans(reference))
writers$write_space("result", wb_prim_space_values(values))
```

## Output axes and native getters

Declare each output's `axis_source` and `space_id_parameter`. Use
`writers$write_space(name, value, semantic_metadata = list())` for
`wb_prim_space_values()` and
`writers$write_space_2d(name, value, semantic_metadata = list())` for
`wb_prim_space_2d_values()`. Match the exact declared cell and component
order. For inherited axes, preserve physical dimension labels and leave
primitive metadata empty. Use columns `x`, `y` in that order for an
ordinary 2D output. A learned component axis requires its own declaration.

The staged run's output descriptor has `space_id`, cell axis and shape.
Fetch coordinates with `wb_space(run$session$staging_bundle, space_id, cells = output$cell_id)`
when reproducing the exact output row order.
After promotion use `wb_space(bundle, space_id)` for the retained native
space. Directly materialized spaces use their native IDs.

For canonical file-backed spaces `wb_space(..., cells = ids, dims = c(3L, 1L))`
returns a matrix in the requested cell and dimension order, with physical
labels. An intrinsically 2D space returns a `cell_id, x, y` data frame
for omitted `dims` or `1:2`. Use `2:1` or a single index to get a matrix
with those physical labels. See installed help `?wb_space`.
