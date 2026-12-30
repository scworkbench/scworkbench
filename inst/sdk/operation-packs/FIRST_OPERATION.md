# First operation: declaration and execution checks

See the [documentation standard](DOCUMENTATION.md) for public_interface help, examples and checks.

Start from the scaffold, edit its declaration and callback together, then run
the public static check before installing. The current schema is installed at
`protocol/operation-contract.schema.json`. JSON schema validation alone does not
establish that declared inputs, output axes and promotion groups agree.

## Declare output axes and mandatory siblings

For a numeric cell vector calculated from a matrix, `axis_source` names that
matrix input. A vector has one value per distinct selected cell, not one value
per matrix element. The relevant output declaration is:

```json
{"name": "score", "kind": "cell_vector", "axis_source": "matrix",
 "cell_axis": "distinct_input_cells", "value_kind": "continuous"}
```

Use the issued `context$inputs$matrix$cells` order when building the vector.
Do not infer the cell axis from physical matrix fragments or from weight-table
row order. A feature-keyed weight table and a matrix can have different row
orders; join them by their declared feature identifiers.

If publishing `score` also requires `summary`, the operation-level declaration
is:

```json
"promotion_closure": {
  "score": ["score", "summary"],
  "summary": ["summary"]
}
```

Each listed closure includes its own output and all transitive requirements.
This example deliberately allows the summary to be published alone. If neither
output is meaningful without the other, both closures must contain both names.
These fragments illustrate fields within a complete operation, not a standalone
manifest. The schema and static semantic check remain authoritative for each
primitive's permitted axes and roles.

## Inspect names instead of guessing aliases

Activate the intended installed pack explicitly, inspect `wb_list_ops()`, and
call `wb_op_interface(qualified_name, bundle = bundle)` before writing its driver.
All operation arguments go in the single `inputs` list. The engine's explicit
cell selection is `cell_ids`, not `cells`. For tiny fixtures, set `min_cells = 1L`
when appropriate; the ordinary selection default is ten cells. A callback's
issued reader has its own named arguments, which are not operation-input aliases.

Assemble and register the fixture's matrix and metadata before creating a durable
session. A registered matrix, for example through `wb_attach_matrix()`, is the
getter-backed input used by the current matrix reader. An arbitrary in-memory
matrix primitive is not a substitute for that registered source. Changing the
source bundle after a durable checkpoint can invalidate its source observation;
use a separate fixture for unrelated negative cases.

## Assert dispatch success, not just process exit

`wb_operation_pack_sdk_run()` captures dispatch errors in its result so a negative
test can inspect them. An R process that merely prints that result can exit zero
even when dispatch failed. For an expected success, call:

```r
scworkbench::wb_operation_pack_sdk_assert(checked)
run <- checked$result$run
```

Here `checked` is the returned SDK result. For an expected rejection, assert
`identical(checked$ok, FALSE)` and check the expected error and rollback evidence;
do not count an unrelated error as the intended rejection. Public
`wb_session_run_op()` instead raises execution errors. Public pack checks report
`qualified`; preserve their child command exits as well as the outer exit.

Continuous cell vectors use the native primitive representation; do not infer
their scientific type solely from the raw `$value` carrier. For a retained vector,
use `wb_read_cell_vector()` to obtain the supported numeric view and check its
ordered cell names. Typed table columns should be checked through public table
readback too. Do not coerce an entire `wb_primitive` directly to a data frame.

## Finish both lifecycle paths

Follow the [lifecycle section](GUIDE.md#session-lifecycle-at-the-author-boundary)
and executable lifecycle examples for the correct promotion and cleanup handles.
Reopening a durable checkpoint or reading a retained artifact is not the same
test as running a new operation from that artifact. To demonstrate continuation,
start a new session and execute a consumer with the actual retained output ID.
Test each session form you claim to support. Retain failed attempts and state
which checks actually executed; successful publication is not itself replay proof.

## Test a small fixture

For a four-cell metadata fixture, pass `min_cells = 1L` to
`wb$ops$core$metadata_cell_vector()` along with the metadata arguments.
Keep the usual minimum of ten unless a smaller selection is intentional.
Use the exact registered selector from `wb$summary()$cell_sets`, for example
`cell_set = "set:query"`. Give same-slot results distinct labels with
`wb$keep(donor = a$vector, condition = b$vector)`.

The SDK defaults to `ordered_cells`. Read contiguous blocks in the issued
order with all selected features. For deliberate cell reordering across
bounded reads, set `mode = "indexed_multipass"` in `matrix_input()` and
check membership, coverage and ordering explicitly in the runner.
See [matrix selections](MATRIX_SELECTIONS.md). Include BPCells in Suggests
if the test uses it for matrix attachment.

If shipping methods.json, also install scworkbench/examples.tsv (tab-separated
operation, file, arguments) and the indexed R scripts under examples/.
Each method needs purpose, assumptions, algorithm, definition, outputs,
computation, reproducibility, compatibility, limitations, references and a
named capabilities object. See [documentation](DOCUMENTATION.md).

## Enforce a table guarantee

A declared array of strings arrives at the R runner as a character vector.
The stored invocation retains its JSON representation. For an SDK table port,
use the existing column type vocabulary in an executable output declaration
before passing the port to `operation()`.

```r
port$spec$table_contract <- list(
  columns = list(lineage = "character", donor = "character"),
  optional = list(score = "numeric"),
  key = list("lineage", "donor"),
  closed = TRUE
)
```

Only columns is required. Numeric accepts integer or double. Optional fields
are checked when present. Leave the schema open (the default) for generated
or inherited columns with unknown names or types. A key uses required columns,
must be unique per row and cannot contain missing values or blank strings.
The public column descriptions, templates and free-text conditions remain
documentation. A new contract changes the pack definition and needs a core
that supports this schema. Regenerate and test the pack before distribution.
