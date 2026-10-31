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

The admitted trust policy is `stable_foundation_inputs_v1`: foundation data is assumed stable during an invocation. Deliberate foundation
replacement may make dependent validation or reproduction stale/unavailable.
No permanent immutability or mandatory historical ground-data copy is promised.
If old ground remains available, historical reproduction is distinct from
validation against new ground. Existing consistency, inspection, recovery and
recipient checks remain authoritative. This table checkpoint still uses the
existing table canonical identities; it makes no matrix performance claim.
Matrix, space, model and Python inputs are not supported by this template.

Verified reference status authenticates the retained artifact and its producer
occurrence. It does not certify a historical result against a newly replaced
foundation. Core retains existing mutation/consistency/atomicity owners; this
contract creates no mandatory archive of every historical foundation.
