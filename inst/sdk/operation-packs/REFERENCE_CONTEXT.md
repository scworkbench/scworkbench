# Current callback context and source authority

`context$inputs[[name]]` describes a declared input: `kind`, `reference`, ordered `features` and `cells` where applicable, `max_block_cells`, `chunk_axis`, `requested_chunk_size` and `call_discipline`. `context$effective_cells` is the session selection. `run_id` and `input_ids` identify this actual invocation and its native inputs. Declared space reads, optional display groups and graph source axes appear only through their corresponding current roles.

See [coordinate space I/O](SPACE_GUIDE.md) for how a declared space role replaces its ordinary reader.

A selected input follows the effective selected axis; a reference input retains its declared source frame. Matrix callbacks use the supplied ordered axes, never fragment ordinals or storage membership. Ordinary tables are read through their named reader. Metadata-only declarations provide metadata without numerical reads. Additional scientific roles require explicit declarations and their issued named callbacks.

Matrix inputs additionally expose `producer_association`, a read-only fact from
the existing native provenance metadata owner. It contains `kind`, `entity_id`,
`content_identity`, and `status` (`recorded` or `unknown`). A recorded occurrence
contains its actual `run_id` and `output`; a retained metadata-derived occurrence
may also contain `snapshot_id` and a recorded `producer_run_identity`. A promoted
native invocation can retain its issued run/output without a snapshot in this
fact. Retained location alone does not imply those optional fields. An unknown fact may have a
`reason` and must not establish a sibling association. Owned numerical intake
without a native matrix reference can have no association fact.

This field reports existing metadata, not a new independent verification of a
recorded run hash. It does not contain paths, readers, grants, or numerical
values. Existing source-currentness and table-reference checks remain in force.
For a matrix and sibling table, require a recorded matrix occurrence, compare
the actual run (and retained snapshot when present) with the table's separately
authenticated reference, and check both exact output roles. Equal values,
caller-supplied IDs, or an unknown/ambiguous producer do not establish pairing.
The fact is ephemeral callback context and does not change source descriptors,
retained invocation records, or scientific content identities.

For a matrix-derived cell vector, declare the matrix `axis_source` and
`cell_axis: "distinct_input_cells"`; a shared axis is not inferred solely from
the callback's returned value. See [first-operation checks](FIRST_OPERATION.md)
for the complete field fragment and promotion-closure rules.

Pass `wb_ref_run(run_id, output)` to reuse an actual completed staged output and `wb_ref_artifact(artifact_id, output)` for a retained artifact. These references do not manufacture producer authority. Core verifies current invocation/native provenance and source occurrences. Manual/native values without a current producer claim remain unknown; an operation name alone does not establish a current producer.

Readers and writers are invocation-scoped and close after completion or failure. Do not retain them or mutate the context. Missing outputs, foreign axes, repeated forbidden reads, incomplete streams, stale sources and partial mandatory sibling closures reject before successful publication. There is no public request/receipt replay API.
# Completed native producer references (core 0.1.6)

The existing current ABI accepts `completed_producer_bound_v1` on reference
table inputs. It requires an exact completed staged native invocation or the
existing authenticated retained artifact. `current_provenance_bound_v1` remains
explicitly retained-only; `optional_current_provenance_v1` is unchanged.

For a completed staged input, `context$inputs[[name]]$reference$status` is
`verified_staged`. Its producer occurrence contains `source_run_id`,
`source_transition_id` and `source_session_id`; there is no invented snapshot or
artifact id. `source_receipt_identity` authenticates the native invocation
record using the existing payload-manifest identity. `output_role`,
`source_scope_identity` and source-association facts bind sibling outputs to
that same actual producer and current scope. Retained references remain
`verified` with genuine artifact/run/snapshot associations.

Core validates the selected run/output call facts, completed native record,
typed content and current sibling spaces before execution and checks the
reference again before publication. Completion permits downstream computation;
explicit promotion controls durability. A failed/incomplete, foreign, changed or
same-byte unrelated producer does not satisfy this contract.

Use occurrence evidence to validate dependencies, then keep execution-specific
run/session/snapshot/artifact occurrence annotations in core provenance. Do not
copy them into scientific table metadata or values. Preserve scientifically
meaningful identifiers, logical matrix/space linkage, axes, labels, units and
method settings. Newly clean scientific outputs use the existing exact replay
policy; historical mixed-contract receipts are not rewritten or reinterpreted.

Current core 0.1.7 adds `read_completed_producer_collection_item` as an explicit
G4 collection opt-in. The existing `read_retained_artifact_collection_item` remains
retained-only. Both use the existing ordinal/slot reader owner and limits. The
new operational grant identifies staged source occurrences with actual session,
run, transition, output and native receipt facts, without artifact/snapshot or
lifecycle claims; retained items preserve genuine lifecycle/ancestry checks.
No scientific payload is copied into grants. Session run references in declared
slots establish actual parent dependencies and are revalidated against completed
native invocations before execution and publication. Anonymous values, foreign
sessions, incomplete invocations and substituted outputs cannot establish source
authority. Scientific payload identity and replay policies are unchanged.
