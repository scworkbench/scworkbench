# Current typed primitive examples

This package uses `scworkbench.operation_pack.current`, the same current
declaration as the matrix scaffold. Generate it with
`wb_operation_pack_scaffold(..., template="primitives")`. Installation is inert;
activate explicitly with `wb_operation_pack_load()`.

The unchanged keyed contrast callback reads `readers$left()` and
`readers$right()`, matches exact character key tuples, subtracts the selected
finite numeric column, and writes `contrast` through the granted typed writer.
Composite keys containing delimiters remain distinct. Left row/column order and
other columns survive. Duplicate/missing keys, unequal key sets and nonfinite
values reject. This method does not define subtraction of missing values.

Current table inputs/outputs are `obs_table` or `feature_table` with scalar integer, double,
logical and character columns. The existing typed table codec preserves types,
binary double precision and typed missing values. List/matrix/attributed columns
are outside this bounded current route. `table_type` and `entity_kind` are
declared scientific output semantics. The engine infers no cell axis; bundles
with zero cells work, and explicit cell selection rejects.

Invoke through `wb_session_run_op()` with `keys` and `value`. Consume a staged
result with `wb_ref_run(run_id,"contrast")`; after promotion/discard use
`wb_ref_artifact(artifact_id,"contrast")`. The canonical run records full effective params
and exact input content/occurrences. Owned inputs honestly have no retained
producer occurrence. No copies of source tables, numerical read proofs or
request/receipt/state hierarchy are needed. Scientific output RDS supports
transient staging and retry. After the typed artifact and canonical output
association durably commit, core retires that RDS and uses the exact published
typed getter for committed inspection and recovery.

Run `wb_operation_pack_check(path,"static")`, then the installed contract test
in `tests/run_contract_tests.R`. See `scripts/tutorial.R` for staged chaining,
promotion, discard and fresh-session artifact reuse through public APIs.
Finalized recipients support pack-free inspection; new execution requires
explicit compatible pack activation. Scientific validation remains the author's
responsibility.

`produce_features` reuses the existing feature shift and summary callback. It
adds the required explicit `delta` to `value` (the original schema annotates 1),
emits `features` plus their `summary` sum,
and propagates missing numeric values according to ordinary R addition/sum.
Its feature output declares `axis_source="x"`. Core inherits a missing
`feature_id` column from that input, checks any returned ordered IDs and
preserves an explicit `meta$matrix_id` registry link. It never guesses a registry
from equal feature names. Registered linked IDs are checked through getters;
unscoped owned feature tables remain lawful without a fabricated cell universe.
Feature IDs must be unique nonmissing character keys. Both output artifacts
use the same typed getter and durable retirement owners as observation tables.

`shift_vector` reuses the existing finite numeric shift unchanged. It adds
optional `delta` (default 1), returns a continuous cell vector, and rejects
NA/NaN/Inf inputs. Core supplies the exact ordered selected-cell axis to its
reader, inherits omitted output IDs, and rejects contradictory returned IDs.
Declare `participation="selected"` and output `axis_source="x"` plus
`value_kind="continuous"`. Use real bundle cells and `cell_ids` or `cell_set`;
no matrix or space is needed. This method keeps its historical primitive
representation: `wb_prim_cell_vector()` stores values as character strings,
with continuous semantics. Its conversion and precision behavior are unchanged.
Typed vector publication and exact producer associations become authoritative
after commit; the same current retirement/recovery owner removes staging RDS.

`shift_family` reuses the existing numeric family shift unchanged. It adds
optional `delta` (default 1), allows `NA_real_`, and rejects NaN/Inf input.
Declare selected participation and an output `axis_source` of the same family
kind, with `value_kind="continuous"`. Core preserves runtime key order and
supplies each member's ordered intersection with selected cells. Absent member
memberships stay absent; no zero/NA Cartesian padding is introduced. Keys with
no selected rows have no output rows. Core inherits omitted key/cell fields
and rejects provided keys or membership/order that contradict the source.
The full family is one typed artifact with one exact producer occurrence;
staged/retained chaining uses the same current owners as vectors and tables.

`shift_space` reuses the existing registered multidimensional coordinate shift.
Its original required `delta` and `target_id` and optional adversarial `attack`
default are unchanged. Declare a `space` input with selected or reference
participation and a `space` output with `axis_source` and `space_id_parameter`.
Selected inputs read exact effective cells; reference inputs retain their full
registered source frame independently of query selection. Core carries cell
and component axes and rejects returned axis contradictions/nonfinite values.
Current registered outputs use empty primitive metadata; frame/component
semantics reside in their declared input relationship and exact labels.
Output identities must be new. The existing HDF5 writer/materializer owns the
scientific data; after canonical retention commits, the same current retirement
owner removes the transient coordinate RDS. Fresh reuse names the exact retained
space identity; no artifact surrogate or historical proof envelope is required.

`shift_2d` uses that same helper for a registered `space_2d` input and output.
The actual source must have exactly two components. Core preserves ordered
cells and components; the public `wb_space()` getter presents these as
`cell_id`, `x`, `y` in their existing component positions. Request `cells=` for
an explicit returned order. The scientific kind stays `space_2d`; only its
canonical registry entity is `space`. Selected/reference participation,new
identity,finite real values,empty metadata,HDF5 materialization and metadata
header/coordinate-RDS retirement rules are shared with multidimensional spaces.
This recipe does not introduce projection,merge or cross-frame model semantics.

The `scale_relation` example multiplies finite relation values by `delta`
(default 1), preserving optional weights/distances and actual ordered sparse
key/cell tuples. Declare `axis_source = "x"` so omitted output keys/cell IDs
inherit the issued tuple axis. Keys may be opaque labels; selection filters the
cell endpoint while retaining source row order. It does not reorder by query
order, regroup by key or fill missing pairs. Auxiliary NA/NaN/Inf retain their
native meaning. The original callback creates empty output metadata.

For the public staged/retained recipe, scaffold this template as package
`scwbRelationPilot`, namespace `relationpilot`, install it into a private library,
and run the installed core `sdk/operation-packs/scripts/relation_tutorial.R`
with a new output root and that library path. It demonstrates reciprocal keys,
a sparse selected endpoint, nonidentity scaling, staged reuse and a fresh
retained consumer using the ordinary typed reader and terminal writer.

`@NAMESPACE@::shift_path` accepts an owned `path_2d_family` and applies the
original finite-coordinate method `x + delta`, `y - delta` (optional delta1).
Its output inherits the exact ordered sparse key/point axis. These display
paths do not require cells or imply a linked space/frame. The public
`scripts/path_2d_tutorial.R` demonstrates staged and fresh retained reuse when
this scaffold is installed as `scwbPathPilot/pathpilot`.

`@NAMESPACE@::shift_space_path` applies the original `value + delta` method
(optional delta1) in an existing registered analytical space. It inherits the
exact ordered sparse space/path/point/dimension tuples; associated-cell queries
never become a path-row axis. The public `scripts/space_path_tutorial.R` shows
staged and fresh retained reuse as `scwbSpacePathPilot/spacepathpilot`.

The unchanged affine methods `fit_numeric_model`, `transform_numeric_model`, and
`inspect_numeric_model` demonstrate current managed model capabilities. Fit and
transform retain the actual model plus prediction sibling atomically; the
inspector reads retained primary bytes through a scoped handle and emits the
original summary. Fitted source axes/labels and file format remain unchanged.
See `scripts/model_tutorial.R` using `scwbModelPilot/modelpilot`.
