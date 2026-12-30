# Running an analysis with scworkbench

[Inspect a bundle](INSPECT_BUNDLE.md) to trace a report or decision before revising an analysis.

[Start here](START_HERE.md) · [Primitives](PRIMITIVES.md) · [Import a source file](IMPORT_DATA.md) · [Continue a bundle](CONTINUE_ANALYSIS.md) · [Recover a session](SESSION_RECOVERY.md)

Use **scwbClient** for discovery, execution, plots and handoffs when it is
installed. Core creates or imports bundles and owns the scientific record.
The same bundle works through either interface. To check your installation,
run `requireNamespace("scwbClient", quietly = TRUE)`. With core alone, start
with [First analysis](FIRST_ANALYSIS.md).

**Before repeating a calculation, locate the last successful step.** Check `wb$results()` and `wb$history()`. Compare the inputs, selected cells and features, settings and seed with the current question. Reuse a matching result by key. If a save was interrupted, [check the session](SESSION_RECOVERY.md) before deciding the calculation is missing. A new output name alone is no reason to repeat a fit.

**Pass result collections between operations.** Try `matrix = norm` for PCA after library normalization and `space = fit` for UMAP after PCA. When selection stops, inspect the candidate reasons. Choose a named output such as `fit$space` only if it matches the intended input. Inspect `fit$space$methods()`, retrieve ordered cell IDs with `fit$space$cells()` and read coordinates with `fit$space$data()`. Use `scwbClient::scwb_help("primitives")` for the twelve kinds and an example across two R sessions.

## If an operation may still be running

In a second R process, first use `scwbClient::scwb_status(path)` with the
bundle path and the writer's custom `workspace_root` if applicable. This reads
session metadata without opening the database. Match the session and operation
to the job you launched. For a live operation, wait with
`scwbClient::scwb_wait(path, session_id = id, timeout = 600)`, using its
session ID and the same workspace root. An unknown writer may be running on
another host. A timeout, a WAL file or a locked database does not establish a
failure. Avoid removing locks or launching a second fit.

Between operations an active session can still have work to save. Check the
background process exit and its logs, then inspect saved keys and history
before repeating work. If exporting a table failed after retention, use the
saved key to retry just the export. See the recovery steps below for an
interrupted session. These monitoring functions require a client and core
with live inspection support.

## Inspect an existing project

Start a fresh R process. Replace the path below and choose trusted installed
packs for your question from the [pack table](SYSTEM_OVERVIEW.md).
You can omit `packs` to inspect retained results without activating a method.
Inspect `wb$search()` before selecting trusted packs. After `wb$activate(package)`
or opening with `packs =`, inspect `wb$search(scope = "active")`. Search all
installed packs for each transformation and check its guide before use.
Activation runs package code and lasts for the R process.

```r
path <- "example.bundle"
wb <- scwbClient::scwb_open(path, read_only = TRUE)
print(wb$summary())
print(wb$results())
print(wb$decisions())
print(wb$history())
print(wb$sessions())
print(wb$search("metadata"))
op <- "metadata_cell_vector"
guide <- wb$guide(op, format = "compact")
print(wb$inputs(op))
if (!is.null(guide$example)) cat(readLines(guide$example$path), sep = "\n")
wb$close()
```

Read the assay, scale, cell population and upstream decisions before choosing
an input. A suggested input has a matching type. Its scientific suitability
is your decision. Review examples before running them separately. Discovery
does not run them. If a method is missing, check the owning package, activate
it with `wb$activate(package)`. Reacquire functions after activation. Use the exact qualified names shown by search to resolve ambiguity.

## Run, check and retain a result

[Make and revise an RNA map](RNA_MAP_TUTORIAL.md) is a runnable example
from raw counts through two saved branches. For an existing project, follow
the same sequence.

1. Close the inspection client. Reopen a writable working copy with
   `wb <- scwbClient::scwb_open(path)` and activate the packs you trust. Keep the parent
   directory writable. The default checkpoint location is `paste0(path, ".sessions")`.
2. Use the exact field names shown by `wb$guide()`. Call the method under
   `wb$ops` using its registered namespace. Core operations live under
   `wb$ops$core`. See [the workflow](ANALYSIS_WORKFLOW.md) for an example.
3. Inspect `wb$staged()`. Pass the collection to a supported input
   or supply a specific reference. Use `fit$space$next_ops()` for candidate operations and
   `wb$plot(fit$space)` for a visual check with ggplot2. Check cell coverage
   and parameters before continuing. Loading a large space can use substantial memory.
4. Keep selected results together, for example `saved <- wb$keep(pca = fit$space)`.
   Check `wb$receipt()` for dependencies and skipped outputs. Continue with the original references.
   Save alternatives separately or use `wb$keep(.all = TRUE)` to save
   every remaining promotable output. Give independent fits distinct IDs.
5. Record `saved$pca$key` and the reason for choosing it. Close with
   `wb$close()`. After reopening, use `ref <- wb$get(key)` with the recorded
   key, inspect `wb$history(ref)` and verify the result with `wb$load(ref)`.
   A reference belongs to the client that created it. The label `pca` in
   `keep()` only names the returned list entry.

## Check the method and retrieve results

Read the [discovery guide](DISCOVERY.md). Call `wb$method(op)` directly for scientific details. It prints its own summary. Check the pack walkthrough before deciding whether the method matches your scientific question.

Use `wb$describe(ref)` for metadata and `wb$preview(ref)` for a sample.
Pass references to the next operation. Use `wb$data(ref)` when an R value
is needed. For example, `wb$data(fit$fit_summary)` gives the fit summary
as a data frame. Use `wb$export(ref, "summary.tsv")` to create a new file
outside the bundle. Keep the saved key so the table can be traced to its run.

## Resume unfinished work

A checkpoint lets another process continue unfinished work while the
workspace remains available. A portable bundle alone carries retained
results. For a handoff, specify which of those two situations applies.

- **Retained result.** Give the next analyst the bundle, full result keys,
  relevant run IDs, assumptions and unresolved questions. Check the keys
  and their histories against the bundle before relying on a written note.
- **Open investigation.** Preserve the working bundle, session directory and
  link targets together. Keep the same mounted paths for absolute links.
  Reopen with compatible packs, inspect `wb$sessions()` and choose the
  intended workspace explicitly. Call `wb$resume(workspace)`, then inspect
  `wb$staged()` and recover references with `wb$get(key)`. Closing alone
  leaves the checkpoint available. Avoid concurrent writers.
- **Interrupted run.** Inspect the error and `wb$summary()$paused`. If a
  save may have completed, check the retained results and history before
  retrying. Use `wb$resume()` to revalidate a paused checkpoint. Resolve
  the cause before repeating a call. See [the playbook](PLAYBOOK.md) for
  recovery and recipient checks.

## When to use core directly

For source import, metadata, adoption, custom report registration, validation or
explicit session control, use the public core APIs below. Close any writable
client before opening another writer. After a core mutation, reopen the
client and inspect the new state. For a Python-backed operation, inspect
the pack's runtime requirements. The client calls its registered method
through the same interface as other packs.


## Op-first durable evidence policy

Use operations for every scientific transformation, including totals, grouped
summaries, percentages and values used only to draw plots. Keep the results
and link rendered files and scripts to them in an analysis capsule. For an
operations-only assignment, stop and report a missing capability. A capsule
cannot substitute for the missing operation.

When the assignment permits external terminal analysis, follow the
five-step op-first decision law and minimum-custom-surface rule in
`ANALYSIS_CAPSULES.md` before writing a custom terminal script. Standard
normalization, PCA, UMAP, scVI, differential expression, and other catalogued
methods remain registered operations. Use a capsule for question-specific
terminal evidence or a documentary decision. Registration alone cannot
establish that a computation is reproducible.

## The Operating Model

An scworkbench analysis has one durable state model:

```text
source data and imported state
-> bundle
-> getters and selectors
-> explicit operations
-> session outputs
-> promoted artifacts
-> provenance graph and report
```

The bundle is the unit of exchange. It can hold matrices, embeddings, cell
sets, feature sets, fitted models, artifacts, reports, and provenance. A
result should remain understandable after the original operator, notebook, or
user interface is gone.

### Core Terms

| Term | Meaning |
| --- | --- |
| Bundle | Portable persistent analysis state. |
| Getter | Stable read API for bundle state. Getters, not direct storage access, define the supported view of data. |
| Selector | Reproducible rule for choosing cells or features. |
| Primitive | Typed computational input/output, such as a matrix, space, cell vector, feature table, model reference, or path family. |
| Operation (op) | Explicit computation with declared inputs, parameters, outputs, and provenance. |
| Session | Exploratory chain of operation runs. Outputs are held in a session-local staging view until promotion. |
| Promotion | Atomically committing selected terminal outputs as typed artifacts plus their required ancestral provenance/materializations. |
| Artifact | A promoted result that can be loaded, inspected, plotted, cited, or used by later operations. |
| Provenance graph | The bundle-level graph linking source state, runs, artifacts, inputs, parameters, and derived results. |

## Non-Negotiable Rules

1. **Preserve an auditable scientific trail.** Every scientifically meaningful
   transformation, selection, statistical test, model fit, or derived
   diagnostic must be performed through a registered operation or
   provenance-aware wrangler and leave an auditable trail in the bundle.
   Reports may summarize recorded evidence; they may not create unrecorded
   scientific results.
2. **Use documented engine interfaces.** Do not read SQLite tables, matrix
   files, or artifact payload files directly when a getter or artifact API
   exists.
3. **Discover before executing.** Inspect bundle state and operation interfaces
   before choosing an analysis method or constructing inputs.
4. **Do not overwrite scientific alternatives.** A changed upstream choice is
   a sibling branch, not a replacement for an earlier map, model, or result.
5. **Use named, durable selections.** When a scientific group matters to a
   result, materialize or record its selector/cell-set definition rather than
   passing an unexplained literal vector.
6. **Promote intentionally.** Do not promote every exploratory object. Promote
   results that support a conclusion, a reusable workflow, or a meaningful
   branch point.
7. **Keep claims proportional to evidence.** Distinguish an observed pattern,
   an interpretation, and a causal hypothesis.
8. **Report gaps honestly.** If the documented substrate cannot express a
   required step, stop at the boundary and describe the missing capability.
   Do not hide an external workaround inside the bundle.

### What the auditable-transformation law covers

This rule covers source ingestion, normalization, filtering, cell-set
derivation, feature selection, embeddings, model fitting, differential
expression, enrichment, scoring, and metadata diagnostics. It also covers
table and plot views that support a conclusion: use provenance-aware plot or
wrangler contracts and retain their input artifacts and specifications.

Reports and narrative consume recorded evidence; they are not a place to run
hidden analysis. Cosmetic report formatting is exempt, but any computation
that changes a scientific value, membership, test, or
interpretation-relevant summary must be an auditable engine transformation.

## Core reference and container setup

Before asking a biological question, establish what the bundle actually
contains.

### Container mount topology

For any operation that can mutate a bundle, bind the bundle's **parent
directory**, not only the bundle directory. scworkbench serializes mutation
with a sibling lock named `.BUNDLE.scworkbench-writer-lock`, so both the bundle
and its parent must be writable inside the container.

```bash
IMAGE=/path/to/scworkbench.sif
HOST_PARENT=/path/to/directory-containing-bundle
BUNDLE_NAME=example.bundle

singularity exec --cleanenv \
  --env BUNDLE_NAME="${BUNDLE_NAME}" \
  --bind "${HOST_PARENT}:/work/bundles" \
  "${IMAGE}" \
  Rscript --vanilla -e '
    local({
      library(scworkbench)
      b <- wb_open_bundle(file.path("/work/bundles", Sys.getenv("BUNDLE_NAME")))
      on.exit(wb_close_bundle(b), add = TRUE)
      # Explicitly activate trusted packs before scientific operations.
      # Run documented mutation/session operations here.
    })
  '
```

Equivalently, put `BUNDLE_NAME` in the R script. The important invariant is
that the container path has a writable parent.

Do not use `--bind BUNDLE:/bundle` for a writable workflow. That layout makes
the required sibling lock `/.bundle.scworkbench-writer-lock`, normally under
the container's immutable root. A timeout showing `owner_status=absent` and a
root-level lock path indicates an invalid mount topology, not lock contention;
do not run stale-lock recovery. Rebind the parent directory and retry.

Direct bundle binding remains appropriate for immutable recipient inspection:

```bash
singularity exec --cleanenv \
  --bind "${HOST_BUNDLE}:/bundle:ro" \
  "${IMAGE}" \
  Rscript --vanilla -e '
    local({
      library(scworkbench)
      b <- wb_open_bundle("/bundle", read_only = TRUE, validate = TRUE)
      on.exit(wb_close_bundle(b), add = TRUE)
    })
  '
```

### 1. Open and inspect

Use the supported client for your environment. For direct core access in R, load `library(scworkbench)` first.

```r
b <- wb_open_bundle("/path/to/bundle", read_only = TRUE, validate = TRUE)

wb_manifest(b)
wb_status(b)
wb_matrices(b)
wb_spaces(b)
wb_cell_sets(b)
wb_feature_sets(b)
wb_art_list(b)
wb_close_bundle(b)
```

Start with immutable inspection for an unfamiliar bundle. For analysis, reopen
a trusted writable working copy using the parent mount described above. Close
handles explicitly in interactive code; `on.exit()` cleanup belongs inside a
function or `local({ ... })`, not at script top level.

In manifest schema 2.3, inspect
`wb_manifest(b)$counts$feature_counts_by_matrix` for matrix feature universes.
`feature_registry_records` counts matrix-scoped registry rows and is not a
biological unique-feature count; `bundle_unique_feature_count` is explicitly
`not_applicable` because cross-matrix namespace equivalence is not declared.

Establish at least:

- available matrices, feature identifiers, and cell coverage;
- available spaces/embeddings and whether they are imported or derived;
- metadata fields, cell sets, feature-set namespaces, and model artifacts;
- existing promoted results and their provenance status;
- missing metadata or source limitations relevant to the question.

### 2. Read provenance before reusing a result

If an existing artifact or map is relevant, inspect its identity and lineage
before treating it as input:

```r
wb_entity_certificate(b, "artifact", artifact_id)
wb_prov_artifact_lineage(b, artifact_id)
```

Ask: what created it, from which matrix/cells/space, with which parameters,
and is it accepted or only exploratory?

### 3. Inspect operation capabilities

Never invent an operation name or assume parameter names from another tool.
Discover capabilities from the engine:

```r
wb_list_ops()
wb_op_interface("metadata_cell_vector", bundle = b)
```

For other methods choose a name from the active catalog,
including its namespace for pack operations. Activate the required trusted
pack explicitly with `wb_operation_pack_load()` before discovery/execution;
an installed pack or an old SIF does not acquire new operations automatically.

The interface is authoritative for required inputs, accepted reference shapes,
parameters, outputs, runtime requirements, and promotion behavior. Semantic
catalog/search clients may assist discovery, but the operation interface is the
final execution contract.

For direct calls to `wb_session_run_op()`, supply operation inputs and parameters through the named
`inputs` list. `wb_session_run_op(..., top_n = 3)` is rejected; use
`inputs = list(..., top_n = 3)` so the complete execution contract is visible
and recorded with the run.

When branching from a persisted run, use
`wb_prov_run_replay_inputs(bundle, run_id, snapshot_id)` for executable typed
inputs. `wb_prov_run_details()` intentionally returns the exact nested stored
representation for inspection; JSON arrays there are not an execution
contract. The typed getter applies the registered operation contract, preserves
`wb_ref_run()`/`wb_ref_artifact()` structures, detects input/parameter
conflicts, and fails closed on historical ambiguity or contract mismatch.

## From Scientific Question to Computation

Decompose a question into explicit, evidence-bearing subquestions. For
example, a request to compare programs along a trajectory may require:

1. Which cells belong to the biological population of interest?
2. Which matrix is appropriate for the requested signal?
3. Does a defensible trajectory/model already exist, or must one be derived?
4. Which feature-set namespace or gene program collection is applicable?
5. Which dynamics result would support the requested conclusion?
6. What alternative explanation or upstream choice must be checked?

Do not assume that a label, trajectory, embedding, or model is biologically
valid merely because it exists in a bundle. Inspect its source, membership,
coverage, and provenance. When biology is ambiguous, state the ambiguity and
propose a bounded analysis or request human judgment.

## Explicit sessions through core

Use `wb_session_new()` only for bounded, cheaply repeatable work. For
model fits, large embeddings, and any chain that is expensive to repeat, use
`wb_session_create()` with machine-persistent storage. Every successful
operation checkpoints before the next one. A detached service is useful
process protection but is not a substitute for a durable session. After a
downstream failure or terminal closure, use `wb_session_resume()` and continue
from the last complete operation. Promotion and terminal reopening follow the
documented durable-session lifecycle.

### 1. Define the analysis universe

Use existing named sets where appropriate. For a new scientific universe,
create a reproducible selector recipe or cell set with a clear role and
description. Record why the selection is scientifically appropriate and report
its cell count.

Avoid unnamed positional subsets and long literal lists of cell IDs except when
they are unavoidable source facts.

### 2. Create an explicit session

For a writable bundle `b` with a numeric cell metadata column named `score`, start a short core session as follows.

```r
s <- wb_session_new()
result <- wb_session_run_op(
  session = s,
  bundle = b,
  op_name = "metadata_cell_vector",
  inputs = list(source_column = "score", vector_name = "review_score",
                value_type = "continuous", min_cells = 1L),
  notes = "Inspect the existing numeric score column"
)
s <- result$session
```

Outputs from this call are not yet portable bundle state. Continue the analysis
through typed session references, and inspect staged matrices or spaces through
the public session view:

```r
staged <- wb_session_view(s)
wb_matrices(staged)
wb_spaces(staged)
```

Discard exploratory work explicitly with `wb_session_discard(s)`. Do not read a
staged output from `b` before promotion.

The exact input names and reference shapes must come from
`wb_op_interface()`. Do not substitute aliases such as `model_ref` for `model`
unless the interface explicitly accepts them.

### 3. Inspect before continuing

After every consequential operation, inspect dimensions, coverage, diagnostics,
and output identity. For an expensive or biologically consequential result,
also inspect the current session DAG and the operation's recorded parameters.

Stop or branch when the evidence contradicts the assumed analysis path. Do not
continue a pipeline merely because it was proposed before inspecting the data.

### 4. Promote durable results

Promotion turns selected session outputs into reusable artifacts and writes a
provenance snapshot:

```r
receipt <- wb_session_promote_current(
  bundle = b,
  session = s,
  outputs = "vector",
  name_prefix = "score_review",
  created_by = "operator",
  fail_fast = TRUE
)
```

Promote the results needed to support a conclusion and the inputs needed to
revisit it. Typical examples include derived matrices, embeddings, fitted
models, trajectory vectors, differential-expression tables, pathway tables,
and fit diagnostics.

### 5. Branch rather than overwrite

When changing normalization, feature selection, cell universe, model,
trajectory endpoint, or other upstream assumption, preserve the original
analysis and construct a named sibling branch. The provenance graph should
make the common ancestor and changed decision visible.

Record **why** you branched with `wb$decide()` after keeping the relevant
results. Name who decided, why, which alternatives were considered and what
remains uncertain. The bundle owns the decision and the evidence bindings.
Before continuing, inspect `wb$decisions()` and `wb$decisions(for_result = ref)`.
Inspect `wb$review_decisions()` before handoff. Compare the original and
candidate evidence. Use `wb$resolve_decision()` to reaffirm, revise or
preserve a separate branch. Refresh after each action. For changes to
methods or inputs, review each decision bound to the old result manually.
Use `wb$revise_decision(current_id, ...)` with complete evidence for each
replacement and verify the returned ID against the new result before handoff.
See [decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes).

## Reporting Standard

Every substantial analysis should produce a report that allows another person
or agent to understand and challenge it. Include:

1. **Question:** the scientific question and decision context.
2. **Input state:** bundle identity, source matrix/space/model/set identifiers,
   and relevant source limitations.
3. **Methods:** operation names, parameters, cell/feature universes, and
   runtime-sensitive settings such as seeds.
4. **Results:** figures/tables linked to artifact and run identifiers.
5. **Interpretation:** what the results support, what they do not establish,
   and plausible alternatives or confounders.
6. **Provenance:** promoted artifact ids, snapshot id, and a bundle-level or
   artifact-level DAG export.
7. **Next decision:** a justified follow-up, branch, validation, or explicit
   stop.

Do not write conclusions that cannot be traced to the bundle's promoted state.

## Imported State Versus Derived State

Imported source objects can contain useful matrices, embeddings, labels, and
models. Preserve them as source state and label them as such. An imported UMAP
is not a scworkbench recomputation, and a source annotation is not automatically
validated biology.

Derived state must identify the exact operation lineage that created it. The
operator should be able to answer, from bundle state alone:

- what was imported;
- what was computed later;
- which upstream choice differs between two derived results; and
- which result is accepted for the present scientific purpose.

## Handling Missing Capability

An analysis gap is valuable evidence. When the requested workflow cannot be
expressed through the supported substrate:

1. capture the question, available bundle state, and the exact attempted
   interface;
2. state the missing primitive, getter, operation, wrangler, or provenance
   contract in domain terms;
3. state whether the gap is a scientific ambiguity, engine-contract gap, or
   runtime/environment gap;
4. avoid implementing analysis logic in a viewer, report script, or agent
   prompt as a hidden substitute;
5. route an unsupported primitive or generic authority to an engine maintainer;
   route a new method using supported capabilities to a pack author.

An unsupported generic capability is a stop-and-report condition, never a
justification for an external unrecorded script.

New scientific methods use the Operation Pack SDK: declare typed inputs,
compute with issued readers, and emit primitives through issued writers.
See the installed `sdk/operation-packs/GUIDE.md` via
`system.file("sdk", "operation-packs", "GUIDE.md", package = "scworkbench")`.
Do not modify core merely because a method is missing from the active catalog.

New generic capability should normally enter the engine as one of:

- a getter for a new supported state-access path;
- a primitive type or extension of an existing primitive contract;
- a registered operation with typed inputs/outputs and promotion coverage;
- a wrangler/plot contract for display transformation;
- a provenance, identity-card, or navigation contract.

## Common Errors

| Error | Correct approach |
| --- | --- |
| Querying SQLite or files directly | Use getters and artifact APIs. |
| Guessing operation names/parameters | Use `wb$search()` and `wb$guide()`, or core’s `wb_op_interface()`. |
| Feeding an artifact id where a primitive reference is required | Follow the interface's accepted reference shape. |
| Reusing a model with unrelated pseudotime or lineage weights | Use fit-family-compatible artifacts only. |
| Replacing a map after changing an upstream setting | Create a named sibling branch. |
| Computing a table externally then attaching it as if engine-derived | Report the gap or request an engine capability. |
| Treating a label or UMAP position as a biological conclusion | Inspect provenance, diagnostics, and alternative explanations. |
| Promoting every temporary output | Promote the evidence needed for a durable conclusion or branch. |

## Completion Checklist

Before declaring an analysis complete, confirm:

- [ ] Source and imported state are identified.
- [ ] Matrix, cell universe, and feature universe are explicit.
- [ ] Every computation used a documented operation.
- [ ] Every interpretation-relevant table or plot uses retained,
  provenance-aware inputs and specifications.
- [ ] Current operation interfaces were consulted before execution.
- [ ] Durable results are promoted and loadable as typed artifacts.
- [ ] Provenance can explain the reported result from its inputs.
- [ ] Alternative choices are branches, not overwritten history.
- [ ] Report claims, limitations, and next decisions are explicit.

## Further Reference

For a new analysis, [choose a starting point](START_HERE.md). For detailed interfaces,
consult the generated package reference and these repository documents:

- [Import data](IMPORT_DATA.md) for supported source containers. In the full image the longer source guide is at `/opt/scworkbench/docs/ingestion.md`.
- `docs/getter_catalog_reference.md` for stable read surfaces;
- `docs/op_catalog_reference.md` for the no-pack core snapshot; use
  `wb_list_ops()` and `wb_op_interface()` for the currently activated catalog;
- `docs/primitive_catalog_reference.md` for typed inputs/outputs;
- `docs/artifact_type_catalog_reference.md` for promoted-result contracts;
- `docs/wrangler_catalog_reference.md` and `docs/plot_catalog_reference.md`
  for renderer-independent display data;
- `docs/semantic_catalog_reference.md` for semantic discovery;
- `docs/extension_engineering.md` when an identified gap needs an engine
  change.
