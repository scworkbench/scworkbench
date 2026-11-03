# Current callback context and source authority

`context$inputs[[name]]` describes a declared input: `kind`, `reference`, ordered `features` and `cells` where applicable, `max_block_cells`, `chunk_axis`, `requested_chunk_size` and `call_discipline`. `context$effective_cells` is the session selection. `run_id` and `input_ids` identify this actual invocation and its native inputs. Declared space reads, optional display groups and graph source axes appear only through their corresponding current roles.

A selected input follows the effective selected axis; a reference input retains its declared source frame. Matrix callbacks use the supplied ordered axes, never fragment ordinals or storage membership. Ordinary tables are read through their named reader. Metadata-only declarations provide metadata without numerical reads. Additional scientific roles require explicit declarations and their issued named callbacks.

Pass `wb_ref_run(run_id, output)` to reuse an actual completed staged output and `wb_ref_artifact(artifact_id, output)` for a retained artifact. These references do not manufacture producer authority. Core verifies current invocation/native provenance and source occurrences. Manual/native values without a current producer claim remain unknown; an operation name alone does not establish a current producer.

Readers and writers are invocation-scoped and close after completion or failure. Do not retain them or mutate the context. Missing outputs, foreign axes, repeated forbidden reads, incomplete streams, stale sources and partial mandatory sibling closures reject before successful publication. There is no public request/receipt replay API.
