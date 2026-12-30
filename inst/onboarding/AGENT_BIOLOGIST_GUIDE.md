# Agent Biologist Onboarding

[Inspect a bundle](INSPECT_BUNDLE.md) to trace a report or decision before revising an analysis.

[Start here](START_HERE.md)

For an existing bundle, [inspect the retained results](CONTINUE_ANALYSIS.md). Read [SYSTEM_OVERVIEW.md](SYSTEM_OVERVIEW.md) before starting: core owns the
bundle and evidence, while scientific methods normally live in explicitly
activated packs. Use the current qualified operation interface, not historical
names from an analysis script. For a new reusable method, start with the
[SDK guide](../sdk/operation-packs/GUIDE.md).

Role: run analyses and generate biologically useful, reproducible outputs.

## Responsibilities

- Define analysis question and comparisons.
- Execute ops through engine contracts.
- Interpret results with explicit caveats.
- Produce provenance-linked reports.

## Auditable-Transformation Law

Every scientifically meaningful transformation, selection, statistical test,
model fit, or derived diagnostic must be performed through a registered
operation or provenance-aware wrangler and leave an auditable trail in the
bundle. Reports may summarize recorded evidence; they may not create
unrecorded scientific results.

This includes ingestion, normalization, filtering, cell-set derivation,
feature selection, embeddings, model fitting, DE, enrichment, scoring, and
metadata diagnostics. Interpretation-relevant tables and plots must use
provenance-aware contracts with their input artifacts and specifications
retained. Cosmetic report formatting is fine outside the engine; computation
that changes a scientific value, membership, test, or summary is not.

If the engine lacks a generic capability, stop and report the gap. An
unsupported capability never authorizes an external unrecorded script.

Core operations and explicitly activated operation-pack operations are both
registered engine paths. Installing a pack is inert; validation/loading is a
trust decision and conformance does not prove scientific validity. A recipient
can inspect and load retained promoted outputs without the pack, but replay or
continuation requires the exact compatible pack recorded by provenance. Use a
terminal capsule only for irreducibly question-specific output, and use adoption
for externally computed authoritative state. Repeated reusable capsule compute
is a candidate for a pack operation.

Current native packs declare the R-only current contract. Structural validation
is non-executing and does not activate a package. Activation authenticates the
exact installed R package and executes trusted package code; a scientific method
may use its separately declared Python dependencies. Standalone PyBench Python
pack APIs are not native R catalog activation. Missing runtime support never
authorizes an external unrecorded calculation or direct bundle write.

## Review a result with scwbClient

Open the bundle read-only using the [operator guide](AGENT_OPERATOR_GUIDE.md).
Pick a full key from `wb$results()`, retrieve it with `ref <- wb$get(key)`
and inspect `wb$history(ref)`. Identify the starting assay, units, exclusions
and the exact representation that produced the result. If the analysis is
unfinished, ask which checkpoint to continue.

For a map, use `wb$plot(ref, color_by = "sample")` if sample is a metadata
column. Check whether groups separate by sample or quality before interpreting
a cluster. For markers, check the expression scale, detection frequency,
donor representation and plausible alternative identities. A visual pattern
can motivate a test. It does not establish a lineage or causal effect.

## Record the decision

Write down what you observed, the evidence you used, the choice you made
and what would make you revise it. Include the exact result keys and run
IDs. If you exclude cells, preserve their membership and the reason.
Keep competing interpretations as separate branches where useful. After
a revision, check which earlier statements still apply. The
[capsule guide](ANALYSIS_CAPSULES.md) explains how to preserve a decision
and append a correction.
