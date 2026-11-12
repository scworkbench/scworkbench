# Engine Extension Patterns

This is the practical guide for extending `scworkbench` without breaking the
engine/client boundary.

Use it when adding new capabilities.

For a scientific method over existing primitives, first use the installed
[SDK guide](../inst/sdk/operation-packs/GUIDE.md). This document covers engine
changes; the standard author route does not require private catalog, storage,
promotion, or provenance implementation.

## Core Rule

Put each change in the correct engine surface.

Do not start from the client and work backward.

## Decision Table

If you are adding:

- new analysis compute -> add an SDK operation in a pack
- new normalized display dataset -> add a wrangler / plot mapper
- new artifact summary text -> add an identity-card issuer
- new cross-surface handoff -> add a navigation resolver / handoff contract
- new storage/query access -> add or extend a getter

## 1. Adding an Op

Canonical method path:

- SDK scaffold with the current R declaration and namespace
- `function(readers, writers, params, context)` pack runner
- primitive inputs/outputs, dependencies, grants, and publication closure
- method tests in the pack and separately invoked installed composites

Only an engine-owned registry/ingestion/adoption operation belongs in
`R/op_catalog.R`. A missing primitive or generic capability requires a core
contract, not an operation-name exception.

Read:

- [Operation Pack SDK](operation_pack_sdk.md)
- [Source ownership](source_ownership.md)

Do:

- publish declared primitives through the issued writers; returning an R value
  does not publish a pack output
- make promotable outputs explicit
- keep params explicit for provenance

Do not:

- add parallel interface/dispatch registries
- hide substantial compute inside a wrangler or client

## 2. Adding a Plot Contract / Mapper

Use when you need:

- a new plot type
- a new normalization path from primitive/artifact to display dataset

Canonical files:

- `R/wrangler_plots_contracts.R`
- possibly a dedicated wrangler helper file

Do:

- define the contract first
- keep mappers thin when possible
- let the engine answer compatibility queries

Do not:

- infer scientific inputs in the client
- let a plot mapper become a hidden analysis op; record scientific derivations
  through registered operations or declared provenance-aware contracts

Rule of thumb:

- if it chooses matrices/features/lineages and derives new analysis summaries,
  it probably wants to be an op
- if it reshapes an existing primitive for rendering, it is a mapper

## 3. Adding an Identity-Card Issuer

Use when the default artifact summary is too generic.

Canonical file:

- `R/artifacts.R`

Do:

- keep the birth certificate canonical
- add human explanation in the issuer
- make the card explain the artifact in domain terms

Good use cases:

- trajectory artifacts
- multi-output workflow artifacts
- domain-specific tables where generic chips are not enough

Do not:

- encode client-specific presentation assumptions
- change provenance structure just to improve the card text

## 4. Adding Navigation / Handoff

Use when a source should lead to another source or plot.

Canonical files:

- `R/navigation.R`
- related artifact helpers in `R/artifacts.R`

Public navigation contract:

- `wb_nav_entities()`
- `wb_nav_targets()`
- `wb_nav_handoff()`

Do:

- define explicit entity kinds
- define explicit compatible targets
- return handoff payloads from the engine

Do not:

- guess friendships from arbitrary column names in the client
- encode target selection logic only in Shiny

## 5. Adding Getter Behavior

Use when you need new logical access to bundle data.

Canonical area:

- getter functions in `R/getters.R` and related files

Do:

- preserve ordering and logical-view guarantees
- keep storage details behind getters

Do not:

- let ops, wranglers, or clients read storage internals directly

## 6. Semantic Catalogs And Graph Views

When you add or change an op, getter, primitive, artifact type, plot mapper, or
wrangler, update the relevant semantic catalog record and run:

```r
wb_refresh_semantic_catalogs()
```

This regenerates searchable catalog docs/JSON and the SVG/DOT graph views in
`docs/semantic_graphs/`.

Use:

- `wb_semantic_catalog_audit()` to catch missing semantic records
- `wb_semantic_graph_tables()` to inspect node/edge tables
- `wb_semantic_graph_dot()` for an ad hoc Graphviz DOT view
- `wb_write_semantic_graph_views()` to refresh standard SVG/DOT/CSV graph exports

Open the SVG files directly, or render DOT files with Graphviz, for example:

```sh
dot -Tpng docs/semantic_graphs/semantic_graph_artifact_plotting.dot -o artifact_plotting.png
```

The graph is for planning and inspection. It says what is technically
compatible; it does not prove biological appropriateness.

## 7. Client Work

Clients are allowed to:

- collect inputs
- render outputs
- orchestrate existing engine workflows
- manage local UI state

Clients are not allowed to:

- redefine compute semantics
- redefine plot compatibility
- redefine artifact identity semantics
- redefine navigation compatibility

If a client needs more intelligence, add an engine contract first.

## 8. Tests

Every new extension should have contract tests.

Typical targets:

- op contract test
- plot wrangler contract test
- navigation contract test
- real bundle smoke verification

Prefer:

- one focused contract test for the new surface
- one real-bundle smoke check for confidence

## 9. Docs To Update

At minimum, consider:

- roxygen on exported functions
- [Shared foundation](../inst/onboarding/SHARED_FOUNDATION.md)
- onboarding/playbook docs if the extension surface is important
- dedicated draft contract docs for new surfaces
- staged assembly docs if the change touches bundle creation / ingest / attach

## 10. Semantic Catalog Updates

Semantic catalogs are part of the engine contract. They are used by agents,
docs, and planning helpers. If you add or change any of the surfaces below,
update the semantic layer in the same change.

Update these when adding:

- new pack op -> manifest/runner and pack tests; inspect its activated interface
  (no-pack generated catalogs do not list inactive packs)
- new engine-owned op -> `R/op_catalog.R`; refresh `op_catalog_semantic.json`
- new getter or inspection helper -> `R/getter_catalog.R`
- new plot contract or plot mapper -> `R/wrangler_plots_contracts.R` and, if needed, `R/semantic_contract_catalogs.R`
- new primitive kind or primitive constructor -> `R/primitives.R`, promotion support, and `wb_primitive_catalog_semantic()`
- new promoted `table_type` -> `R/semantic_contract_catalogs.R` artifact type catalog / known table-type coverage
- new recurring biological parameter -> `wb_parameter_semantics_catalog()`
- new reusable workflow -> `wb_recipe_semantics_catalog()`
- new graph-backed planning behavior -> `R/semantic_planning.R`

After semantic changes, run:

```r
wb_refresh_semantic_catalogs()
```

This single command regenerates semantic Markdown/JSON files, validates all
generated JSON, and fails if the semantic coverage audit fails.

The audit currently checks:

- registered ops are represented in the semantic op catalog
- registered plot mappers are represented in wrangler records
- primitive promoters and primitive constructors are represented in primitive records
- cataloged getter functions and semantic public functions are exported
- known source `table_type` values are represented in artifact-type records
- required parameter and recipe records are present
- op IO kinds resolve to known primitive kinds
- compatibility graph edges point to existing records

## 11. Common Failure Modes

- putting compute in the client because it is faster to prototype
- adding a second registration path
- letting a plot convenience function become the real compute path
- writing artifact-specific UI logic instead of an engine resolver
- skipping docs because “the code is clear enough”
- adding an op/wrangler/table type without updating semantic catalogs and
  refreshing generated docs

## 12. Current Important Surfaces

Today the main extensibility surfaces are:

- methods through the SDK; core-owned operations through `op_catalog`
- plot contracts / mappers
- identity-card issuers
- navigation contract
- staged bundle assembly / source adapters
- semantic catalogs / compatibility graph / planning helpers

If a new feature does not fit one of these cleanly, stop and decide whether the
surface model needs to expand before implementing it ad hoc.
