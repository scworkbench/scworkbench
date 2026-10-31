# Non-cell table primitive pack

Generated from the installed ABI 5 native R table template. Edit the scientific
input/output declarations and runner; core generates grants and retention.
Run `wb_operation_pack_check(path, "static")`, then trusted installed and
contract checks. No dependency downloads are performed.

Use `wb_prim_obs_table()` and `wb_prim_feature_table()` for owned table inputs.
Invoke through `wb_session_run_op()` with `inputs`, including `keys` and `value`.
This template declares no cell axis: zero-cell bundles work and incidental
`cell_id` columns are ordinary data. Explicit cell selection is rejected.

`context$inputs[[name]]` contains kind, participation, access, axis counts and
identities, and a `reference` object. Owned inputs have status `unavailable`.
Retained artifacts have status `verified` only after core authenticates current,
provenance-bound, nonsuperseded ancestry. Sibling identity means equal
`producer_occurrence` (snapshot ID and run ID) AND equal `source_scope_identity`
within this invocation. Equal values or run hashes alone do not prove siblings.
Set `reference_policy` to `current_provenance_bound_v1` when proof is required.

The admitted trust policy is `sealed_immutable_inputs_v1`: retained foundations
are immutable during ordinary execution. Explicit inspection, recovery and
recipient checks remain authoritative. This table checkpoint still uses the
existing table canonical identities; it makes no matrix performance claim.
Matrix, space, model and Python inputs are not supported by this template.
