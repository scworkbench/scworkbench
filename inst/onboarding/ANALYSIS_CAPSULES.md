# Provenance-bound analysis capsules

[Start here](START_HERE.md)

## Retain decision notes

**A decision capsule connects a judgment to the results that informed it.**
Record choices that another analyst would need to understand, such as which
populations to exclude, which branch to carry forward or which uncertainty
still requires review. The bundle holds the authoritative record. There is
no separate decision log to synchronize.

[Run the decision examples](DECISION_EXAMPLES.md) with scwbClient 0.2.7 or later.
Use retained evidence directly, including results reopened with `wb$get(key)`.
A writable client saves decisions, revisions and reports immediately.
Other calculations can stay staged. If the evidence itself is staged,
pass all the outputs you want to retain together to `wb$keep(...)` first.
Use the saved evidence for the decision. Other branches can stay staged.

After resuming, check `wb$decisions()` for revisions that affect your work.
The original calculations still reflect the choices made at the time.
If an older installation blocks registration, update the software or
finish pending work first. Reopening alone can leave a checkpoint unusable
after registration on older builds.

In this example `map`, `groups` and `markers` are retained references from the open client.
The illustration records a pending review without claiming a reviewer
has approved an exclusion.

```r
note <- wb$decide(
  title = "Defer population exclusions until marker review",
  rationale = "The map alone cannot distinguish lineage from sequencing depth.",
  evidence = list(map = map, partition = groups, markers = markers),
  decided_by = "Example analyst",
  alternatives = "Exclude the peripheral cluster immediately.",
  uncertainty = "Check marker expression and depth by sample.")
print(note$capsule_id)
```

Use a unique title. Supply the actual decision maker. If someone else
records the judgment, set `recorded_by` to that person or agent. For a
retrospective note, supply `decided_at` and distinguish original evidence
from later checks. Include only information appropriate for recipients.
The client creates the report and its rendering script temporarily. Core
copies them into the bundle with the accepted input identities. The client
removes its temporary files. The script renders the stated reasoning.
It cannot validate the interpretation or reproduce the upstream analysis.

### Read decisions before continuing

```r
choices <- wb$decisions(for_result = groups)
print(choices)
if (nrow(choices) == 1L) {
  entry <- wb$decision(choices$capsule_id)
  names(entry$evidence)
  names(entry$reports)
}
```

If several choices match, select one by its exact capsule ID. Read its full
rationale with `entry$rationale` and inspect `entry$relationships` for links
to other decisions. Use `entry$reports[[name]]` to read a specific report.

These lookups work read-only. After reopening, use a full retained key or
retrieve a new reference with `wb$get(key)`. The filter matches direct
evidence bindings. A result derived from the same data can have different
decisions. Use the complete list when reviewing earlier branches.

### Review possible changes to decision evidence

After `wb$keep()`, a message can flag decisions that cite earlier results.
Check `wb$handoff()$decision_reviews` before sharing a bundle. Review is
advisory. A new run can be a deliberate alternative.

Use the current decision’s capsule ID for `id` and the retained references
for the two tables below. You can also pass full result keys to the filters.
Omit filters to broaden the search. If several bindings match, use
`evidence` to select the exact label. Inspect the decision with
`wb$decision(id)` and compare the results before acting.

```r
wb$review_decisions()
item <- wb$review_decisions(decision_id = id, original = old_table, candidate = new_table)
print(item)
old_table$preview()
new_table$preview()
```

Choose one action per row after checking the evidence. For example, if
the interpretation still holds with the new result, record that explicitly.

```r
note <- wb$resolve_decision(item, action = "reaffirm",
  reason = "The corrected table supports the same interpretation.",
  decided_by = "Example analyst")
print(wb$review_decisions())
```

- `"reaffirm"` carries the rationale forward with the new evidence.
- `"revise"` requires a new `rationale`. Both actions supersede the
  previous note and retain its other evidence, alternatives and uncertainty.
  Use `wb$revise_decision()` for a more extensive rewrite.
- `"preserve"` keeps the original decision current and records the two
  results as separate branches. Read the record with
  `wb$decision(item$capsule_id)$preserved_branches`.

Refresh the list after each action. Stale rows are rejected. The detector
looks for later commits with the same operation, output, primitive and
nonempty set of named input entities. Parameters may differ. Commit times
are compared to the second, so ties can prompt review. An empty list
does not establish that all judgments are up to date. Check changes of
method, changed upstream inputs and indirect evidence separately.
A missing review service returns `NULL` in the handoff and reports an error
when queried directly.

### Revise a decision when the evidence changes

Recomputing a result leaves every decision bound to its original evidence.
Before handoff, find all affected decisions with `wb$decisions(old_markers)`.
Review each report and its inputs. Leave unrelated decisions alone.
If the revised result replaces the original basis for a decision, give the
current ID to `wb$revise_decision()` and supply the complete evidence, including
unchanged inputs. Here `updated_markers` is the newly retained result.

```r
previous <- wb$decision(note$capsule_id)
revision <- wb$revise_decision(
  current_decision_id = previous$capsule_id,
  title = previous$title,
  rationale = "The marker threshold changed. Review the corrected table before excluding cells.",
  evidence = list(map = map, partition = groups, markers = updated_markers),
  decided_by = "Example analyst")
stopifnot(revision$capsule_id %in% wb$decisions(updated_markers)$capsule_id,
          wb$decision(previous$capsule_id)$superseded_by == revision$capsule_id)
print(wb$decisions(include_history = TRUE))
```

The default list and handoff show current decisions. History includes
direct predecessor and successor IDs. The old report and evidence stay
readable. An identical retry of a creation or revision returns the same
capsule ID while that version is current. If a changed request conflicts
with a current title or names a stale predecessor, inspect the current
record before retrying. Never report a failed write
as a completed revision. A separate comment with a unique title and
`correction_of = note$capsule_id` leaves both entries current.

With core alone, bind each accepted output using `wb_ref_entity()` and
register a report with `purpose = "dataset_specific_reporting"` and
`family_hint = "decision_note"`. The family is a discovery convention.
Use `wb_capsules()` and `wb_capsule()` to inspect the record.

## External analyses and reports

An analysis capsule can also preserve an externally executed, question-specific terminal analysis. scworkbench verifies accepted
input identities and the exact source/output bytes copied at registration. It
did not observe, control, sandbox, or scientifically validate the computation.
A matching script/output hash is not replay-equivalence evidence. Declared
runtime metadata is not engine-observed runtime attestation.

Use `wb$capsule()` on a writable client once the report inputs are retained.
It resolves a named list of retained references or full keys, including
spaces. Use the key even when the artifact ID in a receipt is empty.
For example, after saving `wb$keys(saved)` to `keys.rds`, reopen the same
bundle. Review the available operations first. If only a custom export
remains, declare that choice at registration. The client adds the current
UTC time and installed core version. Use a detailed review list to record
an earlier review or specific candidates.

```r
keys <- readRDS("keys.rds")
wb$search("coordinate")
cap <- wb$capsule(
  name = "Coordinate export", inputs = list(map = keys[["map"]]),
  script = "export.R",
  outputs = c(coords = "coords.tsv"),
  purpose = "dataset_specific_reporting",
  rationale = "Preserve the exact coordinates shared for review.",
  catalog_review = "retain_as_capsule")
print(cap$inputs)
```

Named paths use extension conventions. The client treats Markdown as a
report, CSV and TSV as tables, and PNG, JPEG and SVG as figures. For a PDF
or another role, use a full declaration such as
`outputs = list(chart = list(path = "chart.pdf", role = "figure", media_type = "application/pdf"))`.

For the lower-level core example below, resolve the full retained keys
through `wb$results()` before closing the client. A space uses its own
storage class and ID.

```r
index <- wb$results()
i <- match(unname(keys), index$key)
stopifnot(!anyNA(i), all(index$state[i] == "retained"))
bindings <- setNames(Map(scworkbench::wb_ref_entity,
                         index$storage[i], index$id[i]), names(keys))
wb$close()
```

Pass `bindings` as `inputs` when registering the same evidence with
`wb_capsule_register()`. Choose one registration route. See
`scwb_help("results")` for transfer readiness.

## The op-first decision law

1. Inspect registered operation, wrangler, and plotting contracts first.
2. If a registered op satisfies the scientific transformation, use it. Do not
   replace it with a capsule for convenience.
3. If no op exists and the result would be a reusable or authoritative matrix,
   space, model, set, metadata field, or downstream input, stop and report the
   capability gap. Keep terminal capsule evidence, submit a portable op
   candidate to package maintainers, use a supported extension, or wait for a
   typed adoption boundary. Do not assume an operator can change core.
4. For computation, use a capsule only for a dataset- or question-specific terminal
   figure, report, or summary whose exact execution must remain attributable.
5. Reports identify registered-op evidence separately from externally executed
   capsule evidence.

> A capsule should contain only the irreducibly dataset- or question-specific terminal portion of an analysis.

Do not bury normalization, feature selection, PCA, UMAP, scVI, differential
expression, enrichment, or another catalogued method in a capsule. Run those
as ops and bind accepted outputs to the terminal script. Capsule outputs are
terminal and cannot become op inputs or authoritative registries.

For R source, registration performs a bounded parsed-source review. Literal
registered operation names in ordinary public
`wb_session_run_op(session, bundle, op_name = "...")` calls, in the valid
positional `op_name` form, or in namespace-qualified equivalents are rejected,
as are explicit `wb_op_<registered-name>()` calls. Comments, report prose, and
unrelated string literals do not count as calls. Dynamically constructed
operation names and non-R source are not claimed to be statically understood;
their minimum-custom-surface status remains the operator's structured catalog
review declaration, not an engine proof of semantic novelty.

Appropriate: a paper-specific three-panel representation figure, metrics CSV,
and terminal report. Inappropriate: fitting PCA, UMAP, scVI, or differential
expression in a capsule; use the op. Inappropriate: a custom matrix or space
for downstream ops; it needs a proper op or future typed adoption gateway.
Loose exploratory files remain outside accepted evidence until registered.

## Complete representation-comparison registration

The script was executed externally before registration. Registration does not
rerun or scientifically validate it.

```r
inputs <- list(
  pca = wb_ref_entity("space", "rna.pca"),
  umap = wb_ref_entity("space", "rna.umap"),
  scvi_umap = wb_ref_entity("space", "scvi.umap"),
  sample = wb_ref_entity("artifact", "art_sample_vector"),
  condition = wb_ref_entity("artifact", "art_condition_vector")
)
capsule <- wb_capsule_register(
  bundle, name = "paper representation comparison", inputs = inputs,
  script = "external-work/compare-representations.R",
  outputs = list(
    metrics = list(path = "external-work/metrics.csv", role = "metrics_table", media_type = "text/csv"),
    figure_pdf = list(path = "external-work/comparison.pdf", role = "figure", media_type = "application/pdf"),
    figure_png = list(path = "external-work/comparison.png", role = "figure", media_type = "image/png"),
    report = list(path = "external-work/report.md", role = "report", media_type = "text/markdown")
  ),
  parameters = list(panel_order = c("pca", "umap", "scvi_umap"), subtitle = NULL),
  command = c("Rscript", "compare-representations.R"),
  runtime = list(R = "4.x", container_sha256 = "declared digest"),
  purpose = "custom_visualization",
  rationale = "Paper-specific terminal composition; representations already came from ops.",
  catalog_review = list(
    catalog_identity = "scworkbench.operation_catalog",
    catalog_version = "installed package version",
    reviewed_at = "2026-08-17T11:00:00Z",
    candidate_op_names = character(), decision = "retain_as_capsule"
  ), family_hint = "representation-comparison"
)
```

Inspect with `wb_capsules()`, `wb_capsule()`, `wb_capsule_inputs()`, and
`wb_capsule_outputs()`. Payload resolvers verify full SHA-256. Certificates
accept `capsule` and `capsule_output`; DAG/KG edges connect each typed input
through the capsule to every output.

## Layout, portability, and trust

Schema `scworkbench.analysis_capsule.v1` stores:

```text
analysis/capsules/<capsule_id>/
  manifest.json
  source/<entrypoint>
  outputs/<registered files>
```

Paths are bundle-relative. Registration is append-only; a revision is a new
capsule linked by `variant_of` or `reproduction_of`. Exact copies increase
bundle size. Moving a finalized bundle preserves read-only inspection.

Registration stages under `analysis/capsules/.pending/<capsule_id>` and
publishes the complete final directory before committing its registry row.
Validation reports pending trees and final directories without committed rows.
After explicit stale writer-lock recovery, the next writable open removes only
provably uncommitted, self-identifying capsule residue; committed capsule trees
are preserved and the manifest is refreshed. Recipient finalization and strict
read-only open fail closed while unresolved residue remains.

Assurance is `content_registered`, execution mode is `externally_executed`,
and replay status is `not_verified`. Reproduction export has status
`source_exported`; it never upgrades to `replay_ready` or `replay_verified`.
A future managed executor may use the manifest, but v1 executes no user code.

Versioned SHA-256 signatures use canonical JSON framing. Input shape covers
ordered names/kinds but excludes IDs. Parameter shape covers ordered names,
observed R types, cardinalities, and explicit null markers but excludes values.
Output shape covers ordered names, roles, media types, and structural metadata
but excludes bytes. Exact source identity is separate. The composite combines
these plus the operator-declared family hint. These observations are not
defaults, ranges, invariants, determinism guarantees, method equivalence,
replay success, or permission to merge histories.

Structured catalog review records identity/version, time, candidate names, and
decision. `use_existing_op` is rejected; `split_standard_and_custom` requires
a minimized surface. `propose_new_op` remains terminal lower-assurance evidence
and is never catalogued automatically.

```text
exploratory script -> registered capsule -> reviewed op candidate -> tested op
```

This maturation path is not automatic. A future portable candidate emitter is
a maintainer or extension-development aid. Human review defines semantics,
defaults, ranges, identity and determinism/equivalence behavior, resource
guards, transactional materialization, and generalized tests. A terminal
capsule remains valid evidence even if it never becomes an op.

## Append-only corrections and disputes

Use a new documentary capsule for a correction or dispute about retained evidence.
Do not rewrite the original report, artifact, run or capsule and do not supersede
a scientifically valid sibling merely to attach commentary. This route records
an attributable statement and its exact bytes; it does not decide which statement
is scientifically correct. No general annotation primitive is required.

The existing registration contract supplies the association and content:

- Bind each affected accepted artifact (or matrix/space/model) in `inputs` with
  `wb_ref_entity()`. Registration retains the target's tagged content identity.
- Put the correction text in a small report generated externally before
  registration. Retain its generator source as `script` and the report as an
  ordinary capsule output. Use `purpose="dataset_specific_reporting"`, a real
  catalog review and rationale explaining that this is documentary interpretation,
  not a replacement for a registered scientific transformation.
- Supply `created_by`, a nonempty `reason` parameter and the statement kind. Use
  `family_hint="correction"` as a discovery convention for corrections/disputes.
  These parameter/hint fields are operator declarations, not a new annotation
  schema enforced by core.
- For an affected capsule, use `relationships=list(list(type="correction_of",
  capsule_id=original_capsule_id))`, or `type="dispute_of"`. Both append a typed
  operator-declared relationship. Existing `variant_of` and `reproduction_of`
  retain their meanings. No relationship changes target lifecycle state.
- For an affected producing run, bind its accepted durable output and include
  `affected_run_id` (and the snapshot if needed) from its public producer record.
  `wb_prov_run_details()` lets a reader inspect that run/output association.
  A bare run with no content-bound durable output is outside this small route;
  adding arbitrary run-only annotations would need a separately scoped design.

For example, after generating `correction.R` / `correction.md` in an external
workspace and inspecting the operation catalog:

```r
correction <- wb_capsule_register(
  b, name="Qualification of retained report", created_by="named-author",
  inputs=list(affected=wb_ref_entity("artifact", affected_artifact_id)),
  script="external-work/correction.R",
  outputs=list(report=list(path="external-work/correction.md", role="report",
                           media_type="text/markdown")),
  parameters=list(statement_kind="correction", reason="Explain the disputed claim",
                  affected_run_id=affected_run_id),
  purpose="dataset_specific_reporting", rationale="Documentary interpretation only",
  catalog_review=review, family_hint="correction",
  relationships=list(list(type="correction_of", capsule_id=original_capsule_id))
)
```

A bundle-only reader starts with `wb_capsules(b)`, filters `family_hint`, then
calls `wb_capsule()` for author/reason/parameters/relationships,
`wb_capsule_inputs()` for affected content bindings and `wb_capsule_outputs()`
for report identities. The normalized `parameters` value is a list of records
with `name` and `value`; it is not a named scalar dictionary. Read report bytes
through `wb_capsule_output_path(b, id, "report")`, which checks their registered
SHA-256. The composed DAG includes `CORRECTION_OF` / `DISPUTE_OF` edges. Cumulative
content validation checks relationship rows against the immutable manifest.

This requires opening the recipient writable, appending the new capsule and
finalizing it again for the next transfer. The original bytes and identities
remain unchanged. Corrections of historical/superseded targets may encounter
the existing capsule current-input rule; this route does not weaken it or
silently reactivate old scientific state. Content registration remains
`externally_executed`, `content_registered`, `not_verified`, with declared
runtime and no scientific-truth or author-authentication attestation.

## Make the record usable by a successor

Give each report a descriptive name. Bind the actual retained inputs under names that identify their roles. For a comparison distinguish left and right, the values and the population. Include scripts, settings and the report itself. Identify outputs by registered names. A working directory path alone cannot be reopened on another machine.

Define each flag and denominator where it appears. For example, “passed through both intermediate groups” and “reached the required endpoint” are separate claims. For a fraction, identify the numerator, denominator and unit. State which branch is primary and what changed in each alternative. Link the decision to its evidence and say which earlier choice it replaces and which choices remain current.

As a recipient, use [Inspect a bundle](INSPECT_BUNDLE.md). In a fresh read-only session, check that the report opens and that the named references identify the intended outputs.
