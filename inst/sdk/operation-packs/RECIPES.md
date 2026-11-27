# Current SDK recipes

The single shipped scaffold is a real R package implementing `scale_matrix`. Run `scripts/tutorial.R <new-output-root>` with installed scworkbench to exercise public author checks, explicit activation, owned and streamed matrix IO, promotion and relocation. The generated package's contract test uses fragmented input and noncanonical selected axes.

`scripts/installed_check.R <package> <private-library>` proves namespace loading is inert, validates the exact installed package and explicitly activates it. `scripts/recipient.R` supports the fresh producer-hidden recipient subprocess used by the SDK helper.

[Graph tutorial](GRAPH_GUIDE.md) uses the installed scwbNetworks edge-table
example for staged graph transformation, promotion and fresh retained reuse.

[Coordinate-space tutorial](SPACE_GUIDE.md) publishes spaces from ordinary and
role-scoped reads. [Family I/O](FAMILY_IO.md) covers sparse and rectangular
scores, relations and paths. [Model composition](MODEL_COMPOSITION_GUIDE.md)
links to the installed Representation fit and transform example.

For other current primitive kinds, declare the actual scientific IO using the canonical schema and implement the corresponding issued callbacks. Inspect `CAPABILITIES.md`, `capabilities-current.json`, `interface.json` and `callbacks.json`. These inventories describe existing owners and constraints; they do not implement a method or confer grants. See [GUIDE.md](GUIDE.md) for the complete author workflow.

## Read and write a table

For a table-only operation, declare a reference `obs_table` input and a
generic `obs_table` output. This form does not require a cell selection.
These are the input, output and parameter fields of the operation record:

```json
{
  "inputs": [
    {"name": "source", "kind": "obs_table", "participation": "reference"}
  ],
  "outputs": [
    {"name": "result", "kind": "obs_table", "table_type": "generic", "entity_kind": "generic"}
  ],
  "params_schema": {
    "type": "object",
    "additionalProperties": false,
    "properties": {"column": {"type": "string", "minLength": 1}, "threshold": {"type": "number"}},
    "required": ["column", "threshold"]
  }
}
```

The named reader takes no arguments and returns a complete primitive. Use
`wb_primitive_to_table(..., include_context = FALSE)` to get its data frame.
Write the output once with `write_terminal_primitive()`, using the exact
manifest output name. The runner's return value is not the output.

```r
filter_numeric_rows <- function(readers, writers, params, context) {
  source <- readers$source()
  rows <- scworkbench::wb_primitive_to_table(source, include_context = FALSE)
  values <- rows[[params$column, exact = TRUE]]
  if (!is.numeric(values)) stop("Expected a numeric column: ", params$column)
  kept <- rows[which(values >= params$threshold), , drop = FALSE]
  writers$write_terminal_primitive("result", scworkbench::wb_prim_obs_table(kept))
  invisible(NULL)
}
```

This keeps input order and column types, including when no rows match.
The callback is a whole-table read, not a streaming API. For a
`feature_table`, use the same callback forms with `wb_prim_feature_table()`
for output and declare the appropriate feature-axis binding in the manifest.
