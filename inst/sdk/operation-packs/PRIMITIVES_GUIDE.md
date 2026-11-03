# Current cell-independent tables

The `primitives` scaffold now uses `scworkbench.operation_pack.current`.
Its keyed contrast callback is unchanged. Follow the generated README and
`scripts/tutorial.R` for two-input exact-key transforms, staged chaining and
fresh retained artifact reuse. Typed integer/double/logical/character columns,
precision and missingness use the existing table codec. Owned inputs have no
retained occurrence; run and artifact references preserve their exact producer.
No cells or versioned reference envelopes are needed.

The sections below document historical unmigrated matrix/space routes.

## Logical matrix IO

Create an executable example with
`wb_operation_pack_scaffold(path, package, namespace, author, email, template="native_matrix")`.
Call `wb_operation_pack_capabilities(pack_abi_version="5")` for the support inventory.
The manifest declares scientific input/output kinds and axes; core derives storage,
source binding, output grants and publication dependencies. Authors do not construct
receipts, hashes, source paths, parent schedules or database records.

A matrix input declares `alignment="cell_and_feature_ordered"`,
`participation="cell_filter"` (intersects operation cell selection) or `"reference"`
(does not reduce the operation cell selection), `access="logical_cell_blocks_v1"`,
`reference_policy="optional_current_provenance_v1"`, and a `block_size_parameter`
naming a positive integer parameter. Use `cell_axis_policy="selected"` for selected
cell operations. `context$inputs[[name]]` supplies `features`, `cells`, their counts
and order identities. These are the resolved logical axes, independent of physical
fragment layout. All reads must consume the full feature order and consecutive,
nonempty ordered cell blocks no larger than the declared block size, exactly once.

```r
input <- context$inputs$matrix
output <- writers$open_matrix("matrix")
for (cells in scworkbench::wb_partition_axis(input$cells, params$chunk_size)) {
  block <- readers$matrix(features=input$features, cells=cells)
  result <- as.matrix(block$values) * params$factor
  output$write_block(result, block$feature_id, block$cell_id)
}
output$finish()
```

An output declares `kind="matrix"`, `axis_source` naming a matrix input,
`matrix_id_parameter` naming a required nonempty string parameter, `layer` naming
its scientific layer, and `depends_on` naming scientific inputs. The target must
be new and distinct from all inputs. Replacement and partial output axes are
unsupported. Values must be finite real doubles with exact dimensions and axes;
NA, NaN and infinity reject the run. Output block boundaries need not match input
or physical source boundaries. Core streams completed blocks into its continuous
double codec and registers the final logical matrix through existing owners.

For an already owned output, call
`writers$write_matrix(name, wb_prim_matrix_values(values, feature_ids, cell_ids))`.
This uses the same writer and validation; it does not require fabricated durable
identifiers. Owned inputs use the same public constructor; backed inputs use a
matrix identifier or `wb_prim_matrix(id)`. Core retains an owned intake once as a
native payload. The returned `run$inputs$user_inputs[[name]]` is an opaque reusable
input reference: pass it as an input in later sessions or use `wb_slice(bundle,
reference, ...)` to inspect it. Reuse requires the original retained invocation
and payload. Do not construct or modify these reference objects.

A matrix-only method returns only its matrix. Promote it directly with
`wb_session_promote_current(bundle, session, outputs="matrix")`; a sole matrix
output is also the default selection. Existing materialization, commit and DAG
owners retain its registered payload and invocation without inventing a public
table or scientific artifact. Its promotion row has `status="ok"` and no artifact
ID; inspect/reuse the registered matrix through existing getters and references.
Methods declaring scientific summary tables retain their existing summary-led
promotion closure and default behavior. Emit a summary when the method needs one.
The matrix scaffold contains only a scientific matrix output and an executable
selected-cell lifecycle test.
`wb_operation_pack_sdk_matrix_fixture(path, "fragmented")` creates a small public
fixture whose selected cells cross physical boundaries.

The trust policy is stable foundations, deliberately supersedable. Core binds the
source occurrence and selection once, checks source-state consistency at dispatch
and publication, checks read completion and output coverage/validity, and seals the
new output. Ordinary reads do not repeatedly hash source values or carry numerical
JSON/per-block axis proofs. Invocation records retain method/version, input and
output references, selections, parameters, runtime and completion in the existing
DAG. Original owned intake and output payloads are inspected against their recorded
seals at explicit retained-record/recipient boundaries. Changed bytes are detectable
there when the recorded identity and bytes remain available. Transient changes
restored before inspection are outside this guarantee. A missing or superseded
basis can make reproduction unavailable; an identity cannot restore missing data.
Matrix inputs have artifact reference status `unavailable` with reason
`not_an_artifact_reference`; this does not imply missing matrix data or authenticate
an artifact producer. Table artifact ancestry facts above remain separate.

ABI2/3/4 continue to use their existing adapters. Native matrix correctness and
performance evidence is candidate-specific; capability admission alone does not
establish performance, broad backend parity or fresh-author acceptance.

## Optional current-source association assertions

A verified retained table reference may include `source_associations`, derived
from its actual producer occurrence's existing output-space bindings. Each fact
contains `kind`, `source_id`, the original `source_content_identity`, the
`current_content_identity`, and status `current`, `changed`, `not_current`, or
`unavailable`. Existing promotion records original output identities;
records without those identities remain unavailable. It never fills an
unknown historical identity from a current logical name or matching dimensions.
These are bounded association facts, not space coordinates or scientific validity.

A method optionally asserting a current fitted-space basis can match the requested
ID to this fact and require `current` plus identical original/current identities.
Both sibling table references still need the same verified producer occurrence and
invocation scope. Omitting that current-basis assertion can leave the original
current artifact pair eligible after the logical space's content changes; it does
not validate that pair against the replacement. Core binds these facts into the
invocation and checks their consistency at dispatch and publication.

This does not add ABI5 space/model primitive IO or relax existing public space
replacement policy. The bounded replacement discriminator uses the existing
space owner in an isolated negative fixture; it changes real same-ID payload
content without manufacturing a model_ref or producer-label table.

The generated ABI5 inventory's `schema_sha256` identifies the native manifest;
`transition_schema_sha256` identifies its actual request and receipt schemas.
Candidate source hashes are separate from independent review status. Historical
ABI3 audit records do not certify the native ABI5 fields or read policy.

Existing authenticated replacement can retire a logical space's old name-to-content
binding while retaining its immutable producer output record and materialization.
The old artifacts remain independently inspectable. Missing association facts after
that retirement cannot be filled from the new current producer by name or shape;
a requested current-basis assertion must fail closed. The bounded B case exercises
this lawful public ABI3 replacement and promotion as well as isolated source faults.

A native method can coexist with unchanged ABI3 methods in its owning R package
using the explicit ABI6 container (core>=0.1.2). See COEXISTENCE_GUIDE.md and the
`coexistence` scaffold. This preserves each method's own declaration/execution
contract; it does not widen ABI5's native primitive support.

## Replacement and historical basis

Native matrix ABI5 and native space ABI7 outputs retain their add-only policies.
Existing ABI3 methods can declare authenticated same-ID replacement; this does
not require migrating the native methods or changing their scientific callbacks.
The caller can also retain a real native successor under a new identifier and
then call `wb_entity_supersede(bundle, kind, successor_id, predecessor_id,
reason=...)`. Supersession requires an already durable, current,
provenance-bound successor. Its relationship transaction is separate from
promoting the successor. A failed relationship transaction can be retried without
rerunning the scientific operation.

These routes have different historical consequences. Distinct-ID supersession
keeps the predecessor payload and immutable producer output occurrence; its
lifecycle becomes `superseded`, and its continued getter readability does not
make it current. New invocations must honor the selected method's source policy.
A plain matrix ID is a logical current-name request, not a historical occurrence.
An authenticated original space handle rejects changed same-ID content.

Same-ID replacement retires current output-name authority and lifecycle state;
it preserves historical input bindings, including their original SQL NULLs.
New native invocations record the actual source producer snapshot/run/output
when the unique current authority matches the issued source identity, or an
explicit unknown association. The immutable call also records its existing
transition/receipt owner once. These are invocation dependencies, not per-read
scientific proofs, and they do not change older request/receipt schemas.

The DAG projects an old source through its recorded materialization occurrence,
separately from the current logical-name node. A replacement producer must not
become an ancestor of an earlier child, even when both producers have identical
content. `SUPERSEDES` remains visible as lifecycle history and does not introduce
a scientific causal ancestor. Certificates expose recorded source occurrence,
content identity and availability separately. Recorded historical identity does
not certify that the old numerical payload is still available or current.
Projection does not reopen old numerical payloads or deserialize model/RDS data.

The earlier replacement implementation could delete historical input bindings,
lose DAG dependencies and report finalizer readiness while full recipient
validation failed with `RUN_TYPED_INPUT_BINDING_MISSING`. The correction does
not reconstruct rows already deleted from older bundles or rewrite old proofs.
Older/ambiguous ownership remains explicitly unknown rather than being inferred
from a current name, shape, equal values or newest producer. Full validation and
historical audit availability still have to be reported on their own merits;
expected failures must not be hidden or described as passes. No automatic copies
of every historical foundation are promised.

## Finite R primitive routes

These twelve existing kinds have different public routes and policies. An ABI
number describes a method contract; it is not a requirement to migrate working
methods in the same package. Use the declaration and reader/writer schedule for
the selected method.

| Kind | Public route | Qualified boundary |
| --- | --- | --- |
| matrix | Native5 logical reader; owned values or logical cell-block writer | Full source feature axis and declared cells; a universal feature-subset/ABI9 route is not qualified |
| feature_table | Ordinary typed reader and terminal writer; native7 staged/retained references | Actual feature order and selected producer output; retained/current and staged policies stay distinct |
| obs_table | Ordinary typed reader and terminal writer; native7 staged/retained references | Genuine non-cell tables and zero-cell operations; incidental cell columns do not define a fitted axis |
| cell_vector | Existing ordinary3/4 reader and terminal writer | Exact real cell order and categorical/continuous metadata; continuous canonical storage is character |
| cell_vector_family | Existing ordinary family reader and declared sparse-family writer | Real cell/key order, nullable values and the selected family layout policy |
| relation_family | Existing ordinary relation reader and declared relation writer | Real endpoints, key/cell order and optional weight/value/distance fields |
| space | Native7 registered getter-backed reader and owned-space output | Real cell/dimension axes, add-only native output, reference-only use and explicit source association |
| space_2d | Native7 registered/computed two-dimensional route | Real selected cells and coordinate meaning; older unsupported combinations are not silently widened |
| model_ref | Existing ABI3 scoped contained-model reader and model-tree writer | Finite fixture read/transform/new-write/staged+retained reuse; actual retained producer link, no arbitrary engine/deserialization claim |
| path_2d_family | Existing ordinary reader and path writer | Genuine non-cell ordered paths, exact key/point tuples and finite coordinates |
| space_path_family | Existing ordinary reader and associated-space path writer | Actual registered source space, dimension labels and ordered points |
| graph | Native8 typed graph cursor and owned/streamed graph writer | Actual completed staged or retained graph, real structure/bindings and completion; older retained graph contracts remain available |

Read [MODEL_COMPOSITION_GUIDE.md](MODEL_COMPOSITION_GUIDE.md) for the finite model
composition recipe and [GRAPH_GUIDE.md](GRAPH_GUIDE.md) for graph participation.
The table distinguishes kind support from selection, reference participation,
staged/retained authority and output policy. It does not promise every backend,
storage layout, model engine or combination of policies.

## Retained scientific payloads

Promotion records each actual producer run and output slot against its canonical
artifact or native entity and scientific content identity. It does not create a
second full primitive RDS under `provenance/materializations`. Reuse and recipient
validation read the published payload through its existing owner. Unselected
outputs do not become retained scientific foundations merely because their call
is an ancestor. Missing foundations remain unavailable for replay. Managed model
files remain primary model science; their lifecycle checks use the real native
model path and exact committed output binding. Invocation staging and its own
retirement contracts remain separate from this generic materialization removal.

Relation numeric fields retain absent, present `NA`, and present `NaN` as distinct
states. Native relation SQL carries per-field NaN flags beside its numeric values;
`Inf` and `-Inf` remain numeric values. Getters reject contradictory missingness
flags and restore the original tuple order and optional-field presence.

## Current relation families

The primitives scaffold's `scale_relation` uses the current contract and the
same native artifact/publication/source owners as other current typed outputs.
Its one relation input declares selected or reference participation; its one
relation output declares `axis_source`. Selected participation stably filters
actual rows by the cell endpoint. Reference participation retains all source
rows. Ordered `(key, cell_id)` tuples, opaque key domains, sparse membership and
optional numeric-field presence remain intact; no graph/frame is inferred.
Writers inherit omitted tuple axes and reject contradictory axes or numeric
field shape/presence. Scientific numeric transformations remain callback-owned.
The original finite-value input guard and optional delta default 1 are unchanged.
Auxiliary NULL, NA, NaN and infinities use the accepted native relation codec.
Retained outputs use canonical SQL and exact producer/output facts, with no
permanent generic or current-invocation scientific RDS copy.

Relation SQL also retains the sign of zero in each numeric field. The original
scaling method can produce `-0` from `0 * negative_delta`; its native signed-zero
flag restores that value exactly. Contradictory flags reject. Comparisons intended
to check this distinction should use raw binary64 bytes or `1/x`, since R's
ordinary numeric equality considers positive and negative zero equal.

The current `primitives` scaffold also includes the original `shift_path` method
for `path_2d_family`: finite x/y coordinates become `x + delta`, `y - delta`,
with optional `delta` defaulting to 1. Run `scripts/path_2d_tutorial.R` after
installing the scaffold as `scwbPathPilot/pathpilot`. It demonstrates an owned,
cell-free two-call chain, explicit retention, and a fresh retained consumer.
The ordered sparse `(key, point)` tuples keep their supplied order, even when
keys are interleaved and point indices have gaps. Omitted writer key/point axes
inherit their declared input; supplied contradictory axes fail. No cell,
space, or frame is inferred. Input metadata remains part of source identity;
the unchanged method's output constructor supplies empty metadata. Retained
science lives in the native path rows, and can be read without the pack.

`space_path_family` uses the same current owners with the original
`shift_space_path` method: finite input values become `value + delta`, with
optional delta1. Install the public scaffold as `scwbSpacePathPilot/spacepathpilot`
and run `scripts/space_path_tutorial.R` for staged and fresh retained reuse.
The actual ordered `(space_id, path_id, point, dim)` rows and dimension indices
stay in their one registered analytical space. The existing registered-space
coverage owner supplies associated cells; selecting cells does not project or
pad the path rows. Omitted tuple fields inherit the exact input axes; supplied
frame/order/dimension contradictions fail. Sparse layouts stay sparse, with no
invented full grid or frame. Source metadata remains identity-bearing; the
original output constructor supplies empty metadata. Retained native rows and
registered frame remain readable without the producer pack.

The current `primitives` scaffold includes the original finite affine fixture
`fit_numeric_model`, `transform_numeric_model`, and `inspect_numeric_model`.
The first two write a managed model tree and its required real prediction
sibling. Selecting either terminal retains their complete atomic group. The
transform consumes an actual staged model through the existing scoped
`fitted_model` reader; a fresh inspector reads a retained model and its original
registered source and emits the unchanged coefficient summary. Run
`scripts/model_tutorial.R` with the scaffold installed as `scwbModelPilot/modelpilot`.

Declare the existing `contained_model_sibling_closure_policy` on a model output
and `self_linked_contained_model_reads` on a consumer. Core issues managed
FILE/TREE read/write capabilities directly within the current invocation; pack
callbacks compute and write through those handles. Source snapshot, fitted
cell/dimension order, engine/type and primary entry remain bound by the existing
native model linkage. The same declaration/executor/retention owners keep the
prediction and summary science; no versioned request/receipt envelope is needed.
Required managed primary files remain in native model storage. Once the native
closure is durably verified, invocation output trees, transient private read
trees and scientific primitive RDS copies retire. Reopen and native getters do
not require the producer pack.
