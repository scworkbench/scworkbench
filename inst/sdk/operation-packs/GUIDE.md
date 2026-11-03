Current matrix and owned primitive slices use one current declaration and invocation facts.
Use the default `current` scaffold for [logical matrix selections](MATRIX_SELECTIONS.md),
or `template="primitives"` for the cell-independent keyed table recipe and its
public `scripts/tutorial.R`. The current table route supports typed `obs_table`
and `feature_table` inputs/outputs without a cell axis. Feature outputs inherit
their declared input axis and explicit registry link through core. The same scaffold
also includes the existing finite numeric `shift_vector` method. Its current
`cell_vector` input declares selected participation; core carries the ordered
selected-cell axis to the output declared with `axis_source` and `value_kind`.
The public tutorial demonstrates staged and retained reuse for all three methods.
The same owners also support `cell_vector_family`: `shift_family` preserves
runtime keys and each member's sparse selected-cell axis without padding.
Its unchanged numeric science allows `NA_real_` and rejects NaN/Inf. The full
family retains one exact input/output occurrence and one typed artifact.
Registered multidimensional `space` uses these owners with the existing HDF5
getter/materializer. `shift_space` inherits ordered cell/component axes and
creates a new declared target. Selected inputs project query cells; reference
inputs retain their full source frame. Transient coordinate RDS retires after
registered payload and canonical provenance commit. The shared public tutorial
also demonstrates this space chain; `wb_space(...,cells=)` requests an explicit
returned cell order.
The same native owners admit `space_2d` for actual two-component sources.
`shift_2d` preserves its scientific kind,ordered cells and x/y component roles;
canonical entity bindings remain `space`. The shared tutorial includes its
selected/reference-compatible staged and retained path without a new adapter.
Versioned recipes below describe unmigrated
routes; their historical reference envelopes are not the current table API.

# Authoring ABI-v3 operation packs (SDK 1.0.0)

See [REFERENCE_CONTEXT.md](REFERENCE_CONTEXT.md) for exact public reference fields,
staged versus retained authority, and the ABI7 native-space recipe.

Reusable continuous matrices use the native R versioned semantics recipe in
[MATRIX_PUBLICATION_GUIDE.md](MATRIX_PUBLICATION_GUIDE.md).

The additive ABI4 graph reference is documented in [GRAPH_GUIDE.md](GRAPH_GUIDE.md).
Use `template = "graph"` when scaffolding and `pack_abi_version = "4"` when
inspecting capabilities. Existing ABI3 defaults and authority remain unchanged.

The native R table and matrix routes use `template = "primitives"` or
`"native_matrix"` and `pack_abi_version = "5"`. See
[PRIMITIVES_GUIDE.md](PRIMITIVES_GUIDE.md) for explicit participation and retained
reference facts. `template="native_space"` provides ABI7 computed spaces and
distinct staged-table authority; [REFERENCE_CONTEXT.md](REFERENCE_CONTEXT.md)
documents every reference field and its limits. ABI7 owning packs can explicitly
delegate existing ABI3, ABI4 graph and ABI5 operations without rewriting them.

## Quick start and trust

The installed [system overview](../../onboarding/SYSTEM_OVERVIEW.md) maps the
core/pack architecture and analyst workflow. This guide is for pack authors;
the source-distributed engine-extension loop is not required for a new method
over supported primitives.

For an explicitly ordered real feature subset with owned or streamed matrix-only
output, use `template="matrix_subset"`, `pack_abi_version="9"`, and
[MATRIX_SELECTIONS.md](MATRIX_SELECTIONS.md). Owning9 retains existing3/4/5/7/8
operation selections; the new native9 contract adds declared matrix selection.

Use `wb_operation_pack_scaffold(path, package, namespace, author, email)` into
a nonexistent directory with an existing parent. Spaces work; traversal,
reserved namespaces, overwrite and malformed maintainer metadata reject.
Generation stages then publishes with Linux `renameat2(RENAME_NOREPLACE)`:
even a destination created at the final boundary is preserved and rejected.
Unsupported OS/kernel/filesystem combinations fail closed, with no replacing
rename fallback. The core package now contains a small registered C component
and requires an R-compatible C toolchain for source installation; the scaffold
does not depend on Python. Generation performs no installation, network,
activation or Git changes. The MIT template is a real one-operation R package.
Its manifest is plain JSON validated by `wb_operation_pack_manifest_validate`.
There is no parallel SDK validator. Inspect/edit the runner and manifest as a
pair. Installed validation verifies the installed manifest, entry point and
package identity. New execution/replay requires explicit activation and the
proper compatible pack, source/parameters/runtime. Retained-output inspection
does not. Installation, entry points, tests and model deserialization execute
trusted code; checksums are not a sandbox.

Ordinary execution verifies the selected dependencies, not every unrelated
historical output. Recovery and selected promotion still verify their complete
required closures. Fresh ordinary RDS outputs retain final-byte verification
while avoiding duplicate semantic decoding only when the native writer has
sealed the complete payload and no special manifest or registry mutation is
involved. Eligibility is per output; special outputs in a mixed native-R
transition retain their deep checks and complete receipt/seal closure still
runs. Source associations, alignment, receipts and atomic rollback remain
core responsibilities; SQLite counters and file observations are not payload
content authority.

Registry readers retain an invocation-private, validated issued snapshot. Core
still obtains the actual registry snapshot before dispatch and publication.
Only exact equality of that value, its declaration, input descriptors and the
complete privately issued registry descriptor permits reuse of its already
computed canonical identities. This avoids re-encoding unchanged values, not
fresh registry reads. The private observation is not part of the protocol;
recovered and retained requests independently validate their persisted data.

Run `scripts/tutorial.R` with an installed scworkbench from any directory.
The script scaffolds, checks, installs into an isolated library, proves inert
namespace loading, validates then explicitly loads, inspects the interface,
assembles data, runs, promotes both terminals, finalizes, relocates, reopens
pack-free in a fresh process, verifies no writes, proves missing-pack failure,
then explicitly reruns the same source/parameters with the compatible pack.
This demonstrates replay prerequisites/canonical output values, not replay
across incompatible methods or reproduction of arbitrary allocated IDs.

## Runner contract

`function(readers, writers, params, context)` receives copied effective params
and read-only-by-contract context. Ordinary readers use input names; granted
readers use declaration names; G4/G5/G6 use their global named callbacks.
See `callbacks.json` for every field, signature, absence rule and return
channel, and `capabilities.json` for every accepted ABI constant/enum branch,
all eleven primitives/profiles, recipe and independent backend statuses.
Calls use exact authenticated cell/feature order. Typed matrix descriptors and
ordered cell-metadata snapshots share the effective session cell axis, including
its selected order. Backed matrices keep their source authentication and project
reads through that axis; ordinary in-memory carriers are sliced to it before
grant creation. Grants still reject duplicate, foreign or misaligned axes. Numeric chunk sizes resolve
from admitted params. `wb_operation_pack_map_partitions` only delegates
`wb_partition_axis` and the issued reader; it supplies no new reader authority.
Never reslice storage using SQL or paths; never construct receipt hashes.

### Trusted in-process R matrix streaming

Matrix callbacks retain bounded selections and exact partition/coverage checks.
Core prepares physical readers once per invocation; feature-partitioned scans
may build one disposable row-major BPCells index, removed on success or failure.
This does not add a logical source fragment or change scientific parameters.
Matrix-slice content identities stream the existing canonical JSON v1 bytes;
they do not allocate a dense complete fragment or one R list per nonzero.
On Linux/glibc 2.34 or newer, an optional core-private SHA-256 sink can consume
those exact bytes without writing and rereading a temporary canonical JSON
file. It uses public EVP functions from the already loaded OpenSSL dependency,
with owned lifetime and checked completion. Unsupported builds/providers retain
the original file-based path. This is not a different identity scheme, reader
contract or source-authentication policy, and requires no pack changes.

Already-owned ordinary `dgCMatrix` projections can feed the same formatter
directly from validated sparse slots. This avoids temporary column copies and
coordinate vectors; its extra formatter workspace is constant, not the size of
the already-owned matrix. It does not request or materialize a whole source.
Unsupported, deferred, custom or malformed carriers retain the original bounded
callback/coercion path. Scientific reads, identities and authentication remain
unchanged; this is not a new public reader or storage contract.

The same applies when core already owns an ordinary double-valued R matrix:
its identity formatter can read that matrix directly without temporary sparse
or coordinate representations. This does not allocate a new dense source or
change a reader's bounded schedule. The existing canonical bytes, missing/zero
policy, value checks and source/publication authentication remain unchanged.
The input matrix still occupies its existing memory; only the extra formatter
workspace is constant. Opaque, classed or deferred carriers use the old path.

For trusted in-process R packs, complete source bytes are authenticated during
request preparation and independently before publication. For a fresh core-issued
backed-matrix request only, the middle predispatch check reuses the original
lightweight observation captured before, and checked after, initial full
authentication. Every private grant/input/source/ordered-selection binding,
issuing connection and bundle root remains checked, along with the actual
scientific registry state. Between chunks, core uses that same original guard
to check source registry and file inventory/size/timestamps/resolved paths,
not repeated whole-file hashes. An enduring source change rejects and rolls
back publication. A transient in-process mutation restored before final
authentication is **not guaranteed to be detected**. This approved trust model
is not a sandbox against malicious R code or concurrent host writers. Python's
non-mixed typed-matrix broker uses the same boundary-authentication model, with
independent response/acknowledgement validation. Small private Matrix Market
inputs may use an admitted in-memory cache; larger inputs use bounded BPCells
import and an owned temporary double-valued spill. Mixed graph/matrix requests
also prepare scoped readers rather than reauthenticate the complete matrix on
each block. Existing aggregate graph budgets admit caches, source axes, spills
and response carriers. These are scoped resource admissions, not an OS-level
quota or a global combined R/Python peak-RSS guarantee.
Alignment, source provenance, receipt verification and atomic publication remain
enforced.

Core's zero-filled public matrix selections also keep partial fragment blocks
sparse, including overlap replacement; complete disjoint typed-reader blocks
are assembled one fragment at a time. Explicit `missing = "NA"` reads retain
their dense output contract: they are not a bounded sparse alternative.

Repeated retained-graph inspection on one live connection can reuse a bounded
independently verified content observation while exact database epochs, relevant
table definitions and effective budgets remain unchanged. Headers, all retained
certificates and source associations are still checked freshly. Reopening,
recovery and explicit deep validation do not inherit a previous connection's
observation. This is not authority based on timestamps or a persistent cache.

### Native R typed-space streaming

For symbolic registered HDF5 spaces on the native POSIX R path, core issues a
metadata-only reader plan and reads coordinates in bounded row/dimension tiles.
The existing generic input identity and selected-space identity are streamed
with their distinct original canonical preimages; they are not new schemes.
Ordered cells and dimension labels are retained under aggregate admission.
HDF5 UTF-8 variable-length axes from Python remain supported, including the
existing HDF5/R-order portability boundary. Registered producer bytes are
authenticated before axis decoding; each block checks the source binding and
independent final authentication remains required. File observations are only
lightweight invalidation signals, never content authority.

Each issued typed-space plan admits the current schema and migration ledger
observationally once. Block reads freshly compare the exact registered binding
and issuing connection, without repeating complete schema admission. A new final
plan repeats full admission and content authentication. A freshly issued native-R
plan uses its original lightweight guard at the middle predispatch boundary,
while still checking every private grant/input/selection, connection and bundle
root binding. Initial and final full-byte authentication compare complete
logical/payload registry and ordered-axis authority; the same numerical JSON
need not be reconstructed again. Default/full helper calls, Python, recovered,
transferred and no-issued-plan requests retain their full existing checks;
no prior invocation inherits the native middle-boundary exemption. Canonical numeric tokens
may be formatted in bounded native batches; byte rules and identity schemes are
unchanged, and unsupported carriers retain the existing encoder and diagnostics.

Large already-owned ordinary numeric vectors and matrices use bounded
65,536-element batches for the existing flat canonical representation. Numeric
storage and propagated name metadata must be ordinary, not deferred/custom
carriers; otherwise the original encoder remains authoritative. This changes no
ordering, numeric precision, schema or identity scheme. The complete ordinary
canonical JSON result is still materialized: bounded intermediate numeric
slices do not make that general serializer a streaming-output interface.

This is not a Python typed-space execution capability: schema parity does not
supply a Python reader transport. Ordinary full-value readers, caller-provided
coordinate matrices, legacy storage and non-POSIX compatibility paths retain
their materialized contracts. Existing native RDS transport can likewise require
materializing a retained primitive on reopen; a bounded getter does not make RDS
a streaming format. Plans, scratch files and connection handles are private to
core and do not enter pack context, primitives, receipts or checkpoints.

Declare required outputs, allocation keys, dimension policies and complete
promotion closures. Writer calls use fixed methods plus declared output names,
and return opaque acknowledgments, not receipts. Finish all handles and reads
before returning `list(status = 'ok')`. Declared retained_parameters select
specific effective parameters or output observations. Arbitrary return fields
are not retained. G3 returns separate TRUE source-association/no-refit
attestations; G7 returns declared cell axes, which core seals and audits.
Runtime family, sparse family, relation layout and derived fitted-axis policies
require their declaration-before-write methods. No copying/modification of a
context grant changes authenticated authority.

## Primitive recipes

Symbolic `wb_prim_matrix('counts')`, `wb_prim_space('pca')` and model refs
identify registered inputs, not newly computed outputs. For terminal payloads
use public `wb_prim_cell_vector`, `wb_prim_cell_vector_family`,
`wb_prim_feature_table`, `wb_prim_obs_table`, `wb_prim_relation_family`,
`wb_prim_path_2d_family`, `wb_prim_space_path_family` with exact declared types,
axes and metadata. Continuous cell vectors use the established character
storage plus explicit continuous value_type; compare numeric scientific values
separately from their canonical storage. Metadata object keys must be unique.

Computed ordinary matrix/space envelopes are wb_primitive lists with kind,
values, dimensions, cell_id and (matrix) feature_id; spaces are cell-major,
matrices feature-major. Declare dimension labels/semantics through the accepted
output/axis policy, not a symbolic ref. Core validates these envelopes. Models
use `open_model_tree(output)` and its scoped path/write_bytes/finish handle.
For composed model read/transform/write and staged/fresh reuse, see
[MODEL_COMPOSITION_GUIDE.md](MODEL_COMPOSITION_GUIDE.md).
Private staging paths are lawful for external libraries; durable bundle paths
are not. Only admitted contained entries may be used; reject traversal and
symlinks. A verified RDS/pickle may still be malicious. Some nested model
closures do not universally enforce retirement: saving/reusing any capability
or private path after return is prohibited, not claimed sandbox-safe.

For recipe-specific fields, inspect each catalog entry's manifest locations,
call discipline, source bindings, limits, empty/NA rule, seal timing and evidence.
The existing protocol documentation remains normative. G7 ordered union keeps
pack-declared order; display-path composition does not imply a fitted model.
G3 byte-unavailable admission is only manifest-authorized; an observed checksum
mismatch always rejects. Python shared-schema parity is not executable G3/G7
authority. Python's exact accepted/rejected policy table is embedded separately.

## Author tests and diagnostic tiers

Use `wb_operation_pack_sdk_fixture`, `sdk_run`, `sdk_assert`, `sdk_state`,
`sdk_cases`, `sdk_skip`, `sdk_recipient` (each prefixed wb_operation_pack_).
Scaffold author tests have no core-internal access. The run helper uses public
dispatch; core-owned test seams inject invalid reader schedules, reordered
outputs, incomplete closure, partial write and publication failures. All hooks
and runner wrappers restore on exit; these are isolated-test tools, not a
production authority interface. Durable state asserts registry and payload
identities, not mutable SQLite page layout. Recipient audit additionally checks
the complete filesystem fingerprint around read-only inspection.

Static mode never imports target code. Installed/contract modes require
`trusted = TRUE`, perform local installation without downloads, retain logs and
numeric exits, and test identity-bound explicit activation in fresh processes.
Contract counts reflect author cases; malicious author tests are not certified.
Missing fixtures/dependencies, invalid reports or skips make the tier
unqualified. Run R CMD check separately. Scientific correctness, total memory,
safe deserialization, pinned environment and method-specific numeric tolerance
remain author responsibilities. Use a separate process for conflicting pack
versions; unloading a used pack is deliberately prohibited.

The report's `diagnostics` retains complete command text in memory; save the
report for lasting evidence. Its `logs` and isolated library are temporary and
may disappear when the R process exits. Static mode has no author test counts.

## Checklist

During development use static checks and focused author tests. Qualify the
frozen installed candidate once across the required lifecycle; a documentation
correction does not require unrelated complete scientific suites. Keep method
tests pack-owned and real-pack composites explicitly invoked. Save check
diagnostics and any temporary logs before process exit.

- Match package/version/namespace/qualified operation/entry point.
- Declare closed input/output/schema/profile tuples, defaults and dependencies.
- Pick the correct backend-supported capability recipe and bounds.
- Define finite/missing/empty behavior and scientific comparison criteria.
- Finish reader schedules, handles, terminals and complete promotion closure.
- Test absent pack/dependencies, stale/wrong axes, rollback and retry.
- Inspect finalized relocated outputs in a fresh pack-free process.
- Record exact identities, counts, skips, exits and trust decisions.
- Run independent author review and package qualification before distribution.

For an existing R package adding native methods alongside unchanged ABI3 methods,
see [COEXISTENCE_GUIDE.md](COEXISTENCE_GUIDE.md). The ABI6 container selects each
operation's existing ABI3/5 contract explicitly; it requires core>=0.1.2.

## Completed staged graphs

Native R ABI8 (core 0.1.4) accepts actual completed graph run outputs before
promotion. See [STAGED_GRAPHS.md](STAGED_GRAPHS.md) for source policies, exact
occurrence binding, unchanged graph writers and full recovery validation.
ABI4 retained-only operations remain supported without migration.

The current primitives scaffold also carries the original finite graph chain
`matrix_to_topology -> transform_graph -> staged_graph_to_table`.
Run `scripts/current_graph_tutorial.R` with its installed `scwbGraphPilot`
scaffold. Graph declarations retain explicit binding/source policies, source
axis selectors and the existing native graph resource budgets. The finite
producer reads its complete admitted matrix selection without a new scientific
parameter. Graph readers consume every ordered component exactly once; writers
use the existing graph SDK. A current declaration admits at most one graph input
and one graph output, including the existing graph plus metadata/table closure.
Primary graph records remain native SQL with distinct content, binding and
descriptor identities. Completed staged inputs name the actual producer output;
retained inputs use independently verified native getters and provenance.
After durable publication, transient graph partitions and custody headers retire
through the existing publication workspace. Historical versioned graph recipes
retain their own original contracts.

For a current `matrix` input, `block_size_parameter` is optional and describes
input read scheduling. When present, it must name a declared scientific
parameter; that value bounds each next ordered cell partition. When absent,
there is no parameterized input partition discipline: the ordinary logical
reader may return the whole admitted selection, or successive ordered parts of
it. This convention applies to matrix inputs independently of the output kind
or operation name. It uses the same selected getter and existing dense/memory,
source-axis and read-completion limits. It does not request a larger source,
waive getter admission, or establish a total-memory guarantee. Authors should
use an explicit block parameter for methods that need bounded input partitions.

Current declarations also admit named heterogeneous inputs and outputs. Every
port is required at execution; `promotion_closure` may name each output's
transitive required siblings (each entry includes itself). Omitting it retains
independent outputs. Existing graph/model sibling requirements remain mandatory.
Scientific public parameter metadata, matrix cell-set/feature bindings and required
R-package dependencies use the existing catalog, resolver and dependency preflight.

A feature table normally inherits the exact ordered `axis_source`. To supply its
actual scientific rows instead, declare `feature_associations: {"policy":"supplied"}`
and omit `axis_source`. `feature_id` remains a nonmissing character association;
subsets, sorted rows, repeated IDs and empty tables retain their supplied row order
through native `row_idx`. Optional `registry_source` names an actual matrix or
feature-table input; only that declared source constrains membership and its matrix
link. Core does not infer a registry link from feature labels. Feature-table inputs
may declare the same supplied-association rule. Matrix axes remain unique.
An observation table with branch-dependent semantics declares `table_semantics`
as exact `table_type`/`entity_kind` pairs instead of one fixed pair.

Matrix `read_mode` defaults to `ordered_cells` as described above.
`indexed_selection` permits one nonempty unique feature/cell selection, in supplied
order, within the admitted input projection; its cell width is bounded by the
optional block parameter. `ordered_features` requires a block parameter and consumes
successive bounded feature partitions with the complete admitted ordered cell axis.
Its logical `context$inputs` plan works with `wb_operation_pack_map_partitions`.
Optional `reader_name` renames the granted reader without retaining an ordinary
alias. All modes use the same getter and source guards. Returned matrix primitives
carry the logical matrix ID, and invocation facts record actual call dimensions and
completion. These modes do not promise bounded total algorithm memory.

Current declarations can name single-use logical `registry_reads` for the selected
`session_cell_axis` or a declared matrix's `matrix_feature_annotations` (explicit
`feature_type` field). An operation with zero primitive inputs requires the selected
session axis dependency. These readers use the existing registry getters and
source checks; they create no retained registry payload/request/receipt tree.
Actual dependency references, content identities, counts and completion are invocation
facts. A vector may inherit that declared session axis. A family over matrix cells
may declare bounded `key_groups` (required keys and whole optional groups); the
writer enforces declared key-major/cell order and complete participation. Ordinary
inherited family axes retain their existing exact tuple contract.

A current matrix output may declare `overwrite_parameter` to authorize exact-preimage
replacement through the existing publication/promotion transaction. Absence retains
add-only behavior. `layer` remains a fixed string or explicitly names a parameter
and optional prefix; core resolves it and validates the writer metadata. Logical
matrix callbacks use `open_matrix` / `write_block` over ordered admitted cells,
independent of physical source fragment boundaries. Block counters in scientific
summaries count authored blocks; native physical consolidation remains core-owned.

Current declarations may mark an input `required: false`. Its reader is issued
only when the primitive is supplied. Scientific array defaults project to the
ordinary R vector types expected at the public operator boundary; the complete
parameter schema remains authoritative. `context$effective_cells` carries the
admitted ordered session axis, while each input plan carries its actual axis.

Matrix `read_mode: indexed_multipass` explicitly admits repeated bounded indexed
reads within its selected feature/cell universe. Existing `indexed_selection`
remains single-read. `metadata_only` binds the logical matrix and source without
requiring a numerical read; its no-argument reader exposes only logical metadata.
The invocation distinguishes bound metadata from numerical reader completion.

Family outputs may declare `key_axis` from `feature_groups` (parameter, optional
name_parameter and empty_groups policy) or `input_keys` (optional selector_parameter).
The existing writer checks the exact key-major Cartesian output over logical
source cells. `cell_axis: distinct_input_cells` permits vectors to inherit the
first-occurrence cell axis of a sparse family. An optional key_selector_parameter
links that cell axis to a declared scientific key selection. Sparse input tuples
are preserved; these declarations do not create another axis store.

Current single-use registry readers also support matrix-bound feature_set_registry
selection and conditional artifact_ancestry for a retained artifact input. The
ancestry getter enforces current provenance-bound lifecycle and declared parameter
assertions. Only actual dependency references/counts/identities are recorded, with
no persisted registry or ancestry snapshot tree.

A cell_set_family_admission output uses the existing registry family normalizer,
staging journal, atomic promotion and recipient owners. Declare its required
closure with the scientific manifest table. The canonical invocation records its
output identity; committed membership resides in the existing registry journal
and cell-set owner. Transient admission payloads retire after successful promotion.

Current operations can declare `space_reads` with a name, space input, scientific
role, cell-selection parameter and chunk-size parameter. The issued named readers
consume each selected ordered cell axis exactly once in bounded blocks; logical
plans are available in `context$space_reads`. Query and candidate selectors use
the existing selector owner, including the declared include-query control.
A matrix may name its independent `cell_selection_parameter` for a reference view.

`parameter_axes` declare integer counts, fitted rank bounds and ordered labels.
`dimension_policies` connect those axes to coordinates, loading rows, component
summaries and singleton counts. They also connect sparse membership siblings and
pseudobulk rows to their actual query/candidate/matrix axes. Existing validators
check the scientific outputs; these declarations create no extra persisted proof
or axis store. A PCA fit remains a space plus its loading/variance/summary tables.

A table input can require `reference_policy: current_provenance_bound_v1`.
Its logical `context$inputs[[name]]$reference` contains actual retained producer,
invocation-scope and source-association facts from the existing lifecycle owner.
Owned or merely staged inputs cannot claim that retained status. Currentness is
checked again before publication; no ancestry snapshot tree is retained.

`contained_model_policy` pairs a managed model tree with its scientific coordinate
output. `contained_model_reads` names the existing scoped, read-only, single-use
payload reader and its actual query-space/dimension binding. An omitted optional
query space resolves from the model's fitted source through normal input and DAG
resolution. Required siblings publish together. Declared `publication_policies`
use existing exact-preimage transactions for add, replacement or selected-cell
merge. New computed axes retain their declared order, and a selected merge keeps
the existing stored axis followed by newly selected cells. Space callbacks use
issued readers and logical axes; display getters may request a different view.

A managed model writer's `finish()` closes the complete tree. The current
publisher compares that closed manifest with the actual tree before accepting
it; files cannot be added or changed after close.

Retired invocation references preserve a space's intrinsic logical ID. If a
later complete producer replaces that same ID, the old ID must still match its
immutable output summary and the replacement must validate independently.
The historical invocation then reports that old space output as unavailable,
without reading replacement coordinates as the old result. Other surviving
outputs, including its native model, retain their own exact producer authority.
Missing or incorrect replacement bindings remain invalid.

Current R declarations also carry the existing scientific roles for retained
artifact collections, named checkpoint axes, optional display/endpoints,
source-relative fitted subsets, sparse families and sealed relation rows.
Declare only the roles the callback consumes. The shared semantic validators,
native source owners and existing writers enforce their limits; these fields
require no author-generated declaration hashes or persisted read witnesses.
An operation whose sources are explicit retained artifact collections needs no
redundant primitive input. A source-free operation remains invalid.

For a selected `matrix`, logical `context$inputs[[name]]$features` is the issued
complete feature axis. `read_mode="ordered_features"` and its block-size
parameter require a complete ordered partition; scientific feature filtering
can remain inside the callback. A model input with `read_mode="metadata_only"`
returns logical model metadata through its ordinary reader and issues no model
payload/path authority. A scientific model consumer declares its scoped
contained-model read instead.

`writers$declare_cell_output_axis(name, cells, member_selections=NULL)` submits
ordered derived segment cells against the source-bound axis role issued by
core. It carries no author hash or receipt. Existing fit, sparse-family and
relation writer declarations retain their original schedules, including fitting
before writing cell-indexed siblings. Fit, display and query spaces keep their
own axes. Current optional display context exposes only the logical group name,
key, scope, display cells and endpoint roles required by its readers.

Collection, named-axis and display readers keep invocation-local values and
actual native source facts. They do not persist input payload copies or per-read
numerical proof trees. Their completion facts and actual retained producer refs
join the ordinary invocation ledger and provenance DAG. Validation uses the
session's bound snapshot; it does not continuously cancel work when a separate
live bundle changes during or after the callback.

A model fitted from a matrix declares the existing
`matrix_trained_contained_model_closure_policy`: its actual matrix input,
latent-dimension parameter, paired fitted space and mandatory terminal siblings.
A paired fitted space may omit `space_id_parameter`; core allocates its ID and
returns it from the space writer. The callback emits its learned component
labels, while core checks their uniqueness and declared dimension count. Query
outputs still declare their target parameter. Contained model readers retain
complete fitted feature order and fitted-cell/model/space bindings; loading a
pickle-capable scientific model still requires the method's explicit trust
input. Native fitted-space authority comes from the actual complete producer
and output bindings, without constructing a legacy request or receipt.

`ordered_cell_metadata` registry reads resolve the declared field parameters
against the admitted matrix cell order using the existing typed snapshot owner.
Complete space unions declare current `space_reads` with `full_input_axis_v1`;
the existing derived-axis owner checks their dimensions, disjointness, exact
membership and method-emitted final order. Producer-lineage reads require their
actual retained model, projection summary and query-space producer. A staged
value alone does not establish that lineage.

Declare pre-encoded JSON table fields as character scalar columns. A `json`
class attribute is not a typed scalar storage declaration. Current
`retained_parameters` may preserve an effective parameter value or actual
output metadata such as a matrix layer's semantics; these derived facts are
retained invocation parameters, not additional scientific callback inputs.
A matrix input's optional `nonnegative_integer_v1` value policy applies only
to that input. Continuous decoder outputs use the logical matrix writer and
retain their values without integer conversion, renormalization or implicit
log transformation. Required device dependencies use the existing core device
preflight owner.
