# Agent Engineer Onboarding

[Start here](START_HERE.md)

scwbClient generates callable functions from the activated catalog. Pack authors own the argument descriptions, output meanings and installed examples. Follow the [documentation standard](../sdk/operation-packs/DOCUMENTATION.md) and check discovery, execution and readback after installation. Keep scientific logic in the pack.

## Op-first durable evidence policy

Ad hoc analysis is permitted; unrecorded durable evidence is not. A capsule
contains only the irreducibly dataset- or question-specific terminal portion.
Inspect registered ops, wranglers, and plots first; authoritative or reusable
state requires a typed operation or adoption boundary. See
`ANALYSIS_CAPSULES.md` for the five-step law and trust model.

Role: extend and stabilize engine + thin clients. For new scientific methods,
use the [SDK guide](../sdk/operation-packs/GUIDE.md) and its pack-author loop
instead. Read [SYSTEM_OVERVIEW.md](SYSTEM_OVERVIEW.md) for current boundaries.

## Responsibilities

- Add/maintain ops, wranglers, selectors, identity-card issuers, navigation
  resolvers, and contracts.
- Keep clients thin and engine-first.
- Prevent stale/duplicate code paths.
- Harden provenance/replay/deletion safety.
- Keep new methods pack-owned and extend core only for a missing generic contract.

## Development Rules

1. Contract-first changes
- Define primitive IO and op interface before implementation.
- Register ops in one canonical place.
- For independently distributed reusable methods, use the public operation-pack
  ABI rather than patching the core catalog. Packs are explicitly activated and
  feed the same canonical catalog and executor; see `docs/operation_packs.md`.
- All packs use the same installation and activation rules. A [distribution manifest](../distribution/README.md) records the versions in a build.
- Choose among the eleven existing primitive kinds using the
  [primitive exchange inventory](../phase8/primitive_exchange_inventory.csv).
  For advanced v3 policies, distinguish shared schema/identity parity from
  runtime support: G3 adoption, G7 output axes, derived fitted axes, standalone
  sparse cell families, and sealed relation families are currently R-only;
  unsupported Python declarations fail closed before analytical mutation.
- Treat named cell-set parameters as typed scientific dependencies. The central
  executor owns their role, membership identity, graph binding, and replay
  preflight; operation runners must not write or infer provenance separately.

2. One-path policy
- There should be one canonical way to add ops/wranglers.
- Avoid parallel implementations of same behavior.
- New extensibility surfaces should follow registry/contract patterns, not one-off
  special cases.
- Follow `docs/source_ownership.md`: every runtime function and SQLite table
  constructor has one canonical source owner, and generated references never
  contain manual runtime implementations.

3. Thin-client compliance
- Client collects inputs and renders outputs.
- Client must not replicate engine decision logic.
- Plot compatibility, identity-card semantics, and navigation/handoff logic belong
  in the engine.

4. Test discipline
- Add/extend contract tests for each new capability.
- Validate on real bundle smoke runs.

5. Mutation safety
- Provide plan APIs for destructive actions.
- Require explicit recursive/force semantics where relevant.
- Treat an opened bundle as committed state. Mutating `wb_op_*` implementations,
  registry writers, and matrix/space/model payload writers do not accept direct
  committed calls. Run registered analysis with `wb_session_run_op()` (or
  `wb_client_run()`) and commit it with `wb_session_promote_current()` (or
  `wb_client_promote()`).
- Use `wb_attach_apply()`, `wb_ingest_apply()`, or `wb_bundle_from_*()` only for
  declared ingestion. The handle returned by `wb_init_bundle()` is the bounded
  assembly transaction; reopening that path returns a committed handle and does
  not restore low-level writer authority.
- Do not emulate engine authority with options or flags. The writer capability
  is package-private, connection-bound, and dynamically scoped to the registered
  runner, promotion, or ingestion transaction.
- Dense-space code must cross the central payload resolver/writer boundary.
  SQLite stores registry and provenance rows, while contained HDF5 files store
  coordinates. Consumers use `wb_space()` so partial row/dimension requests
  remain bounded; no operation may restore a relational coordinate writer.

## Standard Engineer Loop

This loop changes engine contracts. Pack development has its own installed SDK
tutorial: scaffold, declare, calculate, emit, check, activate, and audit. Public
exports do not override transaction restrictions; callback grants are the lawful
runner interface. Scientific tests follow their pack, not the core suite.

1. Inspect existing contract (`wb_op_interface`, relevant wrangler contracts).
2. Implement engine change.
3. Add tests.
4. Smoke-run on bundle.
5. Update client only if needed (thin adapter only).
6. Update semantic catalogs and docs.
7. Run `wb_refresh_semantic_catalogs()` and fix any audit failure.

For pack work, use `wb_operation_pack_manifest_validate()` for non-executing
structural validation of the current R declaration. Authenticate an installed
package with `wb_operation_pack_validate()` and activate it by exact package
name with `wb_operation_pack_load()`. Installed validation/loading can execute
trusted package code. Inspect state with `wb_operation_packs()` and
`wb_operation_pack_inspect()`.

The current declaration is R-only; historical operation ABI routing and native
Python distribution activation are retired. An R-owned method can use its
explicitly declared Python scientific dependencies. Standalone PyBench APIs
and the independent bridge retain their separate contracts. Neither shared
schemas nor an arbitrary import string provide native pack authority.
Conformance is not scientific validation or host-code sandboxing. Packs cannot
add primitive kinds, storage, getters, promoters or validation hooks.

Use the existing registry and issued callbacks. Publication failures must not
partially commit scientific output closure. Durable recovery records and
failed-attempt facts follow the session contract; this is not a promise that
every workspace byte remains unchanged. Scientific payload references use the
bundle containment contract; external-source attribution and runtime evidence
retain their explicitly documented scope.

## Long-running operation safety

Native R packs are trusted scientific software, not hostile-code sandboxes.
Core authenticates sources at lifecycle boundaries and enforces exact alignment,
declared reads, complete output closures and atomic scientific publication.
Ordinary matrix/typed-space blocks do not trigger whole-dataset verification.
Lightweight intervening file observations cannot prove content identity or
guarantee detection of a transient mutation restored before final verification.
Recovery, transferred inputs and explicit deep/recipient validation retain
independent verification; fresh invocation seals are not recovery authority.

Registry boundary checks still read actual current values. Exact equality with
the privately issued validated snapshot and all its bindings can avoid another
canonical encoding within that invocation. No private observation is accepted
from a pack or carried into recovery. Recipient validation can compute one
actual stored-table identity for multiple claims within its fresh immutable
report; every claim is compared independently, filesystem fingerprints remain
mandatory, and the next report starts without those observations.
Recipient file claims can likewise share bounded actual observations from the
initial full fingerprint; fresh path/type/tree checks remain, and the final
fingerprint still hashes every file independently. No expected digest or file
timestamp becomes content authority. Ordinary fresh initialization can retain
its just-migrated connection under exact database/publication guards; this does
not bypass ordinary opening or recovery. Model-path repair planning (`dry_run =
TRUE`) observes current schema without migration or publication; a real repair
retains explicit migration and committed publication boundaries.

Successful writer scopes publish committed manifest state. An unchanged close
may reuse only the same live connection/writer ownership, exact SQL/schema epoch
and exact already-published manifest bytes. Explicit refresh and migration stay
fresh; SQL writes, reconnects, observation invalidation or manifest changes force
reconstruction. A manifest publication error is not public success: retain its
diagnostic and use guarded refresh/recovery rather than assuming committed SQL
was rolled back. Closing an assembly with an open transaction refuses to publish
uncommitted state. Read-only inspection does not refresh or migrate the bundle.

`wb_session_run_op()` returns a list containing `session`, `run`, and `result`.
`run` is a structured `wb_run`, not a `data.frame` or `data.table`: do not
coerce or serialize it wholesale while a result is still staged. For expensive
work, retain `session <- result$session` immediately and promote the intended
terminal output(s) before writing reports, JSON, CSV, plots, identity cards,
or diagnostics. Before promotion, extract only stable scalar IDs if needed and
inspect staged entities with documented session interfaces such as
`wb_session_view(session)`.

```r
# Assume the bundle contains a verified group metadata column.
session <- wb_session_new()
result <- wb_session_run_op(
  session, bundle, "metadata_cell_vector",
  inputs = list(source_column = "group", vector_name = "condition")
)
session <- result$session

promotion <- wb_session_promote_current(
  bundle, session, outputs = "vector",
  created_by = "operator"
)

# Only after promotion: inspect durable artifacts and emit reports/exports.
artifacts <- wb_art_list(bundle)
run_details <- wb_prov_run_details(bundle, result$run$run_id)
```

`wb_prov_run_details()` preserves exact nested storage shapes. Use the public
`wb_prov_run_replay_inputs()` getter when values will be supplied to
`wb_session_run_op()` or changed to create a sibling branch; it performs typed
contract rehydration and compatibility diagnostics without bundle mutation.

Use ephemeral `wb_session_new()` only for bounded, cheaply repeatable chains.
Expensive PyBench training and large embeddings require
`wb_session_create()` on machine-persistent storage, checkpoint after each
successful operation, and `wb_session_resume()` after process replacement.

Use `wb_op_interface()` to select valid terminal `outputs=` values. Promotion
commits the required provenance closure; staged session state is ephemeral if
the R process exits.

Targeted reproduction uses a narrower public executor. Generate a plan with
`wb_target_reproduction_plan()`, emit it with `wb_target_emit_r_script()`, and
run the script against a separate source-only writable clone. Generated code
must contain no private namespace access. `wb_target_execute_plan()` owns
preflight, topological staged execution, pre-promotion semantic/loadability
verification, and one observable-atomic promotion commit containing the
selected outputs and complete durable replay-equivalence receipt set.

Manifest schema 2.3 separates immutable `creation` identity from authoritative
`current_state`. Successful outermost writer scopes publish a flushed,
validated same-filesystem temporary JSON file with one atomic rename before
releasing the writer lock. `wb_manifest(bundle)` is the durable view;
`wb_manifest(bundle, view = "reconstructed")` is explicitly diagnostic.
Feature summaries use `counts$feature_registry_records` and the deterministic
`counts$feature_counts_by_matrix` map. There is no bundle-level biological
`n_features`; `counts$bundle_unique_feature_count` explains why cross-matrix
identities cannot be deduplicated safely.

Before distributing a bundle, call
`wb_bundle_validation_report(path, level = "recipient")`. Content validation
recomputes persisted run and typed content-identity contracts; recipient adds
finalized-transfer and byte-nonmutation invariants. Do not describe
`structural` as content integrity. An untagged legacy digest is explicitly
unverifiable, and an active non-empty SQLite WAL fails closed because opening it
by path can mutate shared-memory lock bytes. See
`docs/bundle_integrity_validation.md` for the proof taxonomy and diagnostic
contract.

When the change is not an op, map it to the right surface first:

- new compute -> op
- new display normalization -> wrangler / plot mapper
- new human summary -> identity-card issuer
- new cross-surface handoff -> navigation contract
- new storage access path -> getter only

## Semantic Catalog Discipline

Semantic catalogs are not optional documentation. Agents and planning helpers use
them to discover engine capabilities.

When adding or changing a surface, update the corresponding semantic contract:

- ops: op interface and generated op catalog
- getters: getter semantic catalog
- plot mappers: plot/wrangler semantic catalogs
- primitives: primitive catalog and promotion coverage
- promoted table outputs: artifact type catalog / known table-type coverage
- recurring parameters: parameter semantics catalog
- reusable workflows: recipe semantics catalog
- scientific mutation ownership: mutation route catalog

Run this before considering the change complete:

```r
wb_refresh_semantic_catalogs()
```

The command regenerates semantic docs/JSON, validates generated JSON, and fails
if the coverage audit detects a missing op, plot mapper, primitive constructor,
known table type, required parameter/recipe, or invalid graph edge.

`wb_mutation_catalog_semantic()` separately inventories every exported
`wb_op_*`, registry writer, matrix/space/model writer, attachment API, and
  primitive payload writer. Its invariant requires exactly one supported
provenance-producing route for each meaningful public transformation.

## Done Criteria

- Primitive contracts are coherent.
- Extension-point contracts are coherent.
- Promotion works for produced primitives.
- Provenance/DAG remain valid.
- Semantic catalog audit passes via `wb_refresh_semantic_catalogs()`.
- No thin-client violations introduced.
# RNG and administrative identifiers

Operation-pack authoring starts at the installed `sdk/operation-packs/GUIDE.md`
and `wb_operation_pack_scaffold()`. The executable installed tutorial uses only
public orchestration and invocation-scoped capabilities. Do not copy core SQL,
storage paths or receipt hashing into a pack. See `docs/operation_pack_sdk.md`.

Scientific RNG parameters control numerical methods only. Administrative
identifiers and ownership tokens use operating-system cryptographic entropy,
do not touch `.Random.seed`, and are collision-checked with bounded retries.
Never call `set.seed()` merely to obtain a different run, artifact, snapshot,
commit, payload, or lock identity. Entropy failure, collision exhaustion, and
conflicting explicit identities fail with the typed diagnostics documented in
`docs/sessions_and_ops.md` and leave the operation retryable.
