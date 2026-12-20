# Current logical matrix selections

Declare a selected or reference matrix input. A
`feature_selection_parameter` can specify the admitted ordered features.
`context$inputs[[input_name]]` gives the admitted `features`, `cells`,
`chunk_axis`, `requested_chunk_size`, `max_block_cells` and `call_discipline`.
Selected inputs follow the session's effective cell order. Explicit
`cell_ids` supply the requested order. Otherwise the session uses the
requested cell set in bundle order. Coverage drops unavailable cells while
preserving that order. A matrix stored in a different column order is read
by cell ID. Its stored axis stays unchanged. Reference inputs retain their
own admitted axis. Callback blocks follow the logical axes across fragments.

For numerical modes the signature is
`readers[[reader_name]](features = NULL, cells = NULL)`. Set `reader_name`
on the matrix input declaration to replace the reader's name. It defaults
to the input name. The input's own name still keys `context$inputs` and
declarations that refer to that input, such as output `axis_source`.
The reader returns a matrix primitive with feature × cell `values`,
ordered `feature_id` and `cell_id`, `matrix_id`, `dimensions`,
`storage_profile` and `meta`.

| `read_mode` | Call schedule and bound | Completion |
| --- | --- | --- |
| `ordered_cells` (default) | All admitted features in order, next contiguous block of admitted cells, at most the admitted block size. | Cover every cell once in order. |
| `ordered_features` | Next contiguous block of admitted features, at most the declared block size, with all admitted cells in order. Declare `block_size_parameter`. `max_block_cells` is the full admitted cell count. | Cover every feature once in order. |
| `indexed_selection` | Choose a nonempty unique slice of admitted features and cells in the requested order. The cell count is bounded by the block size. | Issue one read. A repeat or disjoint second read rejects. |
| `indexed_multipass` | Same per-call membership and cell bound as `indexed_selection`. Repeats and overlaps across calls are allowed. | Issue at least one read. Full-axis coverage is optional. |
| `metadata_only` | Call `readers[[reader_name]]()` with zero arguments to get a descriptor with axes and no values. The admitted axes are also available in context. | No numerical reads. |

The block size comes from the effective `block_size_parameter` when present.
For cell-bounded modes that omit it, the default bound is the full admitted
cell count. Passing explicit axes makes the intended schedule visible.

## Ordered features and a bounded indexed read

This input declaration adapts the installed tutorial's selected matrix and
uses the same declared parameters `chunk_size` and `features`.

```json
{
  "name": "matrix",
  "kind": "matrix",
  "participation": "selected",
  "read_mode": "ordered_features",
  "reader_name": "read_block",
  "block_size_parameter": "chunk_size",
  "feature_selection_parameter": "features"
}
```

For a matrix output inheriting this input's full admitted axes, combine
successive feature blocks by rows and use the owned writer.

```r
axis <- context$inputs$matrix
parts <- wb_partition_axis(axis$features, axis$requested_chunk_size)
blocks <- lapply(parts, function(features) {
  block <- readers$read_block(features, axis$cells)
  block$values * params$factor + params$offset
})
writers$write_matrix("matrix", wb_prim_matrix_values(do.call(rbind, blocks)))
```

For `indexed_selection`, a single read can request reordered features
for one cell and write a summary table. A matrix output inheriting the
entire input would still require the entire declared output shape.

```r
axis <- context$inputs$matrix
block <- readers$read_block(rev(axis$features), axis$cells[1L])
writers$write_terminal_primitive("summary",
  wb_prim_obs_table(data.frame(feature_id = block$feature_id,
    value = as.numeric(block$values[, 1L]))))
```

## Write and read back the result

Use `writers$write_matrix(name, wb_prim_matrix_values(values))` for owned
writes. For a cell-block stream use `writers$open_matrix(name)`, then
`handle$write_block(values, feature_ids = rownames(values), cell_ids = colnames(values))`
for every admitted block and `handle$finish(semantic_metadata = list())`.
The output inherits its declared logical axes and declares a target ID
parameter and layer. Core allocates and materializes it.

A callback block contains numerical values. After execution the staged matrix
output at `result$run$outputs$matrix` is a descriptor with `matrix_id`,
`feature_id`, `cell_id`, `dimensions` and fragment metadata; fetch values via
`wb_slice(result$session$staging_bundle, descriptor$matrix_id, ...)`. After
promotion read from the source bundle by native matrix ID, including in a
fresh session. Promotion of a directly materialized matrix does not allocate
an artifact ID for it.

The installed [tutorial](scripts/tutorial.R) checks both matrix output modes,
ordered feature blocks, an indexed summary, promotion and fresh continuation.
