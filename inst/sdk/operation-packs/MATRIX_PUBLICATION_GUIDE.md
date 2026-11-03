# Current matrix publication

Declare `kind="matrix"`, `axis_source`, `matrix_id_parameter` and the output layer in the current manifest. A replacement also requires its explicit overwrite parameter and current publication policy. Core checks the target, axes, resource limits and source state before publishing.

Use owned or streamed writers as described in [MATRIX_SELECTIONS.md](MATRIX_SELECTIONS.md). Core owns logical fragments, registry rows, byte verification, rollback and promotion. An incomplete writer or callback failure cannot publish a completed output. Committed recovery validates native ownership before retiring transient copies; it preserves independently owned primary matrices and model files.

Promotion uses `wb_session_promote_current()`. It preserves declared mandatory sibling closure and creates the native provenance bindings. Recipient validation reads actual retained values and invocation facts without loading the producer package.
