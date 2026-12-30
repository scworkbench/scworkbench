# Authoring current operation packs

See the [documentation standard](DOCUMENTATION.md) for public_interface help, examples and checks.

Use `wb_operation_pack_scaffold(path, package, namespace, author, email)` to create the current R matrix example in a new directory. Its parent must exist. Generation validates the declaration and publishes with a non-replacing directory rename. It performs no installation or activation. There is one template and one declaration contract: `scworkbench.operation_pack.current`.

Edit `<project>/inst/scworkbench/operation-pack.json` and the callback together. Declare named scientific inputs and outputs, parameter constraints, selected or reference participation, source axes and any mandatory promotion closure. Resolve the declaration schema with `system.file("protocol", "operation-contract.schema.json", package = "scworkbench")`. JSON paths in the SDK inventories are relative to the installed package root. `wb_operation_pack_capabilities()` inventories all twelve primitive kinds; it does not grant execution authority. The example implements matrix scaling; support for other kinds does not imply additional scaffold templates.

## Selecting one output from a collection

A client may offer every output of an earlier operation to one named input.
Core selects a reference only when exactly one output qualifies and it can
rule out every alternative. An unresolved sibling prevents automatic selection.
The runner receives the same bound input as an explicit call and still checks
axes, values and parameter-dependent conditions.

For a selected `cell_vector` or `cell_vector_family` input, declare
`"vector_contract": {"role":"any","value_kinds":["continuous"]}` when
any continuous measurement is meaningful. Use `"categorical"` for labels
or list both kinds if the method accepts both. Declare the output
`value_kind` on the producer.

When a particular role matters, producers can declare `"vector_role": "clustering"`
alongside `"value_kind": "categorical"`. A consumer can request
`"vector_selection": {"role":"clustering","value_kind":"categorical"}`.
This authorizes selection from a collection only when the exact producer
definition certifies the role. An unlabelled categorical vector needs a human
or agent to select it explicitly. Roles describe what the operation produces.
Never assign a role based on a key name or on an expected downstream use.

Packs define roles without registering them in core. Use a stable identifier
such as `example.signal_strength`. Each dot-separated segment starts with a
lowercase ASCII letter and contains only lowercase ASCII letters, digits
and underscores. The identifier `any` is reserved for general vector contracts.
Prefix new roles with your pack namespace to avoid accidental collisions.
Document the meaning, units and conventions in the pack. Other packs may
use the same identifier when those semantics agree. Core compares the
entire identifier exactly. It does not infer a role from a shared suffix
or require the producer and consumer to belong to the same pack.

When more than one role is scientifically valid for the same value kind,
include the alternatives in `additional_roles`. For example, an ordering
method may accept `{"role":"pseudotime","additional_roles":["path_scores"],"value_kind":"continuous"}`.
All listed roles have equal standing. Two matching outputs require an explicit choice.
An assignment status such as `unassigned` is distinct from membership in a lineage.
Declare either `vector_selection` or `vector_contract` on an input.
The former only narrows collection candidates. The latter also validates
explicit references at execution.

## Table inputs

When the caller chooses columns on an observation or feature table,
declare their parameter names in `column_parameters`. Discovery will
require explicit selection until the mapping is known.

Declare `table_contract` on an `obs_table` input when your runner requires a
specific scientific role and named columns. For example, a consumer of a
weighted edge table could declare this input in the manifest.

```json
{
  "name": "edges",
  "kind": "obs_table",
  "participation": "reference",
  "table_contract": {
    "type": "weighted_edges",
    "columns": {"source": "character", "target": "character", "weight": "numeric"}
  }
}
```

The type matches the actual primitive's `table_type` exactly. Declare at least
one column. Plain `character`, `integer`, `double` and `logical` columns match
their storage type. `numeric` accepts either integer or double. Extra columns
and other column orders are allowed. Core checks these requirements before
the callback, including on an explicitly selected input. A missing declaration
leaves scientific compatibility unspecified.

For an observation or feature table that also permits custom explicit inputs,
use `table_selection` with a list of acceptable type and column specifications.
For example, PCA can recognize a ranked feature selection from a collection
using the following declaration.

```json
"table_selection": [{
  "type": "feature_selection_table",
  "columns": {"feature_id": "character", "rank": "numeric", "selected": "logical"}
}]
```

A single matching schema permits a candidate. Two distinct matching outputs
require a choice. The ordinary method checks always apply to the selected
reference. If your observation table uses caller-defined columns, declare
`"column_parameters": ["feature_col","value_col"]` with the actual parameter
names instead. Core checks that the parameters exist and reports them when
the caller needs to select the table explicitly. Use only one of these three
table declarations per input.

Inspect `wb_op_interface(name)$inputs` for consumer requirements and
`wb_op_interface(name)$produces` for declared table roles. Producers with
multiple allowed roles require inspection of the actual result. Keep checking
values, missingness, ordering, cell alignment and cross-input constraints in
the runner. The column contract alone cannot establish these.

## Matrix inputs

A method with a single matrix input that accepts any numeric layer can
declare `"matrix_contract": {"layers": "any"}` on that input. PCA uses this
contract. It allows selection from a result group when exactly one computed
matrix has verified producer and layer evidence and all other candidates
are incompatible. Imported matrices still need explicit selection. The
runner remains responsible for selected cells, features and numeric checks.

For a method requiring a specific measurement, declare it on the consuming
matrix input. For example, a test of log-normalized gene expression uses

```json
"matrix_contract": {"measurement":"log1p_relative_counts","feature_types":["gene"]}
```

On the producing matrix output, use `"measurement":"log1p_relative_counts"`
only when the method guarantees that transformation. Core seals this fact
and the inherited feature type with the completed matrix. A parameterized
layer such as `log1p_cp10000` remains a display label. A generic transform
whose caller names its layer cannot claim the semantics of that name.

For an explicit import, record the measurement in `wb_attach_matrix(layer=...)`
and the feature domain in `feature_type`. For example, peak counts use
`layer="counts", feature_type="peak"`. Ensure the supplied data actually
has that scale. Core checks both explicit and automatically selected inputs
at execution. A count value policy still checks actual numbers, and cannot
be combined with unrestricted acceptance. Omit a contract if the required
measurement depends on a parameter or a relationship with another input.

## Resource estimates and optional limits

Keep memory policies explicit. Omit the schema default for a working-memory
ceiling such as `memory_bytes`. An omitted parameter should allow execution
without a pack-imposed ceiling. When a caller supplies a budget, validate
the units and range, check the estimate before expensive allocation where
possible, and report the estimate and limit if the operation cannot proceed.
Document what the estimate covers and whether inputs have already been read.
Peak process memory can differ from an estimate.

Use sparse or chunked processing where appropriate. Preserve identity checks,
numeric validity, reader and writer grants, output quotas and scheduler limits.
Test omitted, sufficient and insufficient budgets. Confirm that accepted runs
produce the same scientific outputs. Keep explicit limits out of introductory
examples unless the example teaches resource management.

## First extension

For a first extension, see [declaration and execution checks](FIRST_OPERATION.md):
matrix-derived vector axes, self-inclusive output closures, exact input names,
registered fixtures and assertions that distinguish a successful process from a
successful dispatch.

Callbacks have the signature `function(readers, writers, params, context)`. Use only the issued named readers and writers. Parameters are the validated effective values. Return values do not publish outputs. Core owns input binding, bounded native access, output allocation, source checks, publication, provenance and rollback. Authors do not construct requests, receipts, hashes, storage paths or SQL updates.

For ordinary tables, see [the table-only recipe](RECIPES.md#read-and-write-a-table)
and the exact reader and writer signatures in [callbacks.json](callbacks.json).

Run `wb_operation_pack_check(project, "static")` first. Static checks execute no package code. `wb_operation_pack_check(project, "contract", trusted=TRUE)` installs into a private library and runs the package's declared contract tests. Installation, entry points, tests and model deserialization require trusted code. Loading a namespace is inert; use `wb_operation_pack_load(package, lib.loc=...)` for explicit process activation. `wb_operation_pack_validate()` authenticates the installed package without activating it.

Run installed `scripts/tutorial.R` for scaffold, private installation, noncanonical matrix selection, owned and streamed publication, promotion and relocated recipient inspection. Retained native outputs can be inspected without their producer pack. New execution requires the compatible producer package. See the author guides for [matrix selections](MATRIX_SELECTIONS.md),
[coordinate spaces](SPACE_GUIDE.md), [families](FAMILY_IO.md),
[graphs](GRAPH_GUIDE.md), [fitted models](MODEL_COMPOSITION_GUIDE.md)
and [reference context](REFERENCE_CONTEXT.md).

## Session lifecycle at the author boundary

Always retain the operation-returned `$session`. In-memory promotion does not
return a session; durable promotion returns a new terminal `$session` and makes
the earlier handle stale. The shipped matrix template/tutorial uses in-memory
sessions and correctly discards its operation-returned handle. Do not replace
that handle with a durable-only promotion idiom. See the separate
[executable lifecycle examples](../../examples/public_session_lifecycles.R)
and installed help `?wb_session_promote_current` for both forms, cleanup and
continuation from retained IDs. A source checkout also contains
`docs/sessions_and_ops.md`. The caller owns this lifecycle.

## Complete runtime-key family capacity

The existing `runtime_ordered_cell_family_v1` policy requires a finite
`maximum_rows` for each of its two continuous families. The declaration ceiling
is 33,554,432 (2^25) rows per family. Both policies must agree; the actual
ordered cell/key axes still seal the exact product, with at most 10,000 keys.
The row count remains safely below the signed 32-bit integer representation.
This is an output capacity declaration, not an input cell cap or a memory grant.

These complete families are materialized. Key/cell/value vectors alone use
roughly 24 bytes per row on a 64-bit R build, before string contents, scientific
matrices, validation copies, staging serialization and publication. Two families
at the ceiling therefore need about 1.5 GiB for these base vectors alone.
Publication binds database rows in bounded batches, but the incoming primitive
and its publication data frame are complete. Qualify actual memory and I/O for
large workloads; schema admission does not establish physical capacity.

## Matrix-trained models without an embedding

See the [self-linked model signature card](MODEL_COMPOSITION_GUIDE.md#signature-card-for-a-self-linked-matrix-trained-model)
for the declaration and callback fields, including the model-ID form with no
latent space.

### Scoped artifact producer consumed-space binding

Core 0.1.12 admits this additional entry in the existing `producer_lineage_reads`
array, using the same exactly-once reader and publication-audit lifecycle:

```json
{
  "name": "source_binding",
  "reader": "read_artifact_producer_input_binding",
  "artifact_input": "artifact",
  "space_input": "reference_space",
  "producer_input": "space",
  "source_policy": "accepted_staged_or_retained_v1",
  "call_discipline": "exactly_once"
}
```

`artifact_input` names a declared native artifact input. `space_input` names a
reference `space` input. `producer_input` is one static input slot of that
artifact's actual completed producer, required to be a space. The runner calls
`readers$source_binding()` once. Core verifies the selected staged or retained
artifact/output and complete native closure, the original consumed-space input
fact, and the selected current space's exact full content. It repeats the check
at the existing final source-current check before transition publication.

The issued value exposes the artifact content/descriptor identity and producer
occurrence, native receipt/definition identity, the declared consumed input's
space ID and original content identity, and the matched current reference-space
content, descriptor, physical ordered dimension labels/identity and count.
`reference_space$status` is `current_exact_match`. Missing/ambiguous native
producers, inline artifacts, a wrong source slot/kind or reference, replaced
content/axes, and inconsistent output closure fail closed. No raw ledger,
other input map, database handle or storage path is exposed.

Historical native ledgers retain a complete consumed-input fact; they do not
necessarily retain a separate historical descriptor or dimension-axis
certificate. `consumed_input$native_input_record_identity` identifies that
actual recorded fact. The descriptor and dimension-axis identity under
`reference_space` describe the current authenticated space. Exact full-content
matching establishes its equality to the consumed source; these fields must
not be presented as independently recorded historical descriptor/axis fields.

A scientific pack must still validate its own geometry and method semantics.
This capability proves one declared producer/input association; it does not
supply an arbitrary transitive coordinate-frame or method-correctness claim.

## Independent reference score families

A `cell_vector_family` input may declare `participation: "reference"`. Its
complete ordered source axes remain available independently of the selected
query/session cells; this does not change selected-family behavior or admit
reference `cell_vector` inputs. Declare the scientific domain explicitly and
use `context$inputs[[name]]$keys`/`$cells` with
`readers[[name]](keys = selected_keys, cells = bounded_cells)`. Reference access
still rejects out-of-source slices and uses the existing source/currentness
and publication owners. A no-argument family read explicitly materializes the
full logical family; reference participation supplies no unbounded-memory waiver.
Missing sparse family tuples are absent, not numeric zeros. Final publication
rechecks each distinct backed reference payload once through the existing
integrity verifier; this is invocation-local validation, not a persistent cache.

### Matrix traversal hint (core 0.1.14)

Numeric matrix inputs may declare `access_pattern: "feature_tiled"` when the
runner revisits the admitted cell axis in feature tiles. Core reuses its existing
feature-oriented private physical plan, including selected-axis projection,
temporary index construction and close/failure cleanup. The hint does not change
authenticated axes, `read_mode`, logical block limits or completion checks.
Omission (or `cell_tiled`) preserves the existing cell-oriented plan. Storage
paths and index details remain core-owned and are never supplied to the pack.

## Scientific descriptors on contained models

Before closing a model tree, assign a named list to the model reference.
For example, use `ref$meta <- list(fit_id = "run-a", iterations = 5L, converged = TRUE, tolerance = 1e-8)`
and then `tree$finish(ref)`. Use up to 64 unique names matching
`^[A-Za-z][A-Za-z0-9._]{0,63}$`. Each value must be one plain character
string (up to 1024 UTF-8 bytes), logical, integer or double. Missing and
nonfinite values, attributes, vectors of multiple values, tables and nested
objects are unsupported. Keep cell data and native fits out of descriptors.

Core reserves model identifiers, storage fields, provenance and axis names.
For new adopted models, read the registered capture from
`ref$model_source_ref` (source_id and sha256). A native fit digest can be a
separate scientific descriptor with its own documented hashing convention.
For models with a sealed derived axis, read `ref$fitted_cell_ids` in order.
These fields are absent when no corresponding evidence exists.

Core binds descriptors and capture evidence to the contained tree, including
its file and byte limits. Reserve space for one additional core record when
using descriptors or adoption. Descriptors retain order and scalar types on
staged and reopened references. Omitting metadata or providing an empty list
leaves `ref[["meta"]]` NULL, as on previous models without descriptors.
Client `model$metadata()` exposes absence as an empty list.

## Optional inputs and paired matrices in core 0.1.15

Current operation packs receive optional scientific inputs only through explicit arguments and declared defaults. An omitted or NULL optional port no longer inherits an active output with a matching name. Supply a reference explicitly to reuse it. Required input resolution is unchanged. The declared fitted-space default of a model reader still applies.

Declare a matrix port with `paired_matrix = list(input = "expression", output = "precision", peer_output = "expression")` to require both roles from one recorded run whenever the port is present. Unknown or mismatched origins fail before the runner. The reader can inspect `context$inputs$weights$producer_association$producer_occurrence` for the recorded run and output. Matching axes alone cannot establish that origin.
