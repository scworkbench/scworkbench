# Public primitive reference context

Inside native ABI5 or ABI7 callbacks, read `context$inputs[[input_name]]`.
This is a core-issued projection. Declare the input's `reference_policy` in the
manifest; author code cannot confer reference authority by constructing a list.
ABI7 requires scworkbench >=0.1.3. Use `template="native_space"` for its public
space and staged-table examples and `wb_operation_pack_capabilities(pack_abi_version="7")`
for the finite supported routes.

Every input context has `name`, `kind`, `participation`, `access`,
`feature_count`, `cell_count`, `feature_order_identity`, `cell_order_identity`,
and `reference`. Axis identities are bounded identities, not coordinate payloads.
A logical matrix input additionally supplies its granted `features`, `cells`,
and `max_block_cells` under ABI5. Native ABI7 space readers return the actual
selected `cell_id`, ordered coordinate matrix and registered `space_id`.

| Reference field | `unavailable` | `verified` (retained) | `verified_staged` (ABI7 tables) |
|---|---|---|---|
| `status` | No authenticated artifact producer | Current provenance-bound retained artifact | Actual selected reopened engine transition output |
| `reason` | Why producer proof is absent | Absent | Absent |
| `artifact_id` | Absent | Selected retained artifact | Absent |
| `producer_occurrence` | Absent | `source_snapshot_id`, `source_run_id` | `source_session_id`, `source_run_id`, `transition_id` |
| `output_role` | Absent | Producer's selected output name | Producer's selected output name |
| `content_identity` | Absent | Authenticated retained output identity | Identity of the actual selected producer output, matched to this input |
| `source_run_identity` | Absent | Authenticated retained run identity | Absent |
| `source_receipt_identity` | Absent | Absent | Actual producer transition receipt identity; binds its request, method, parameters, inputs and completion |
| `source_scope_identity` | Absent | Invocation-bound retained source scope | Selected producer session/run/transition scope |
| `source_associations` | Absent | Present when core has retained space output bindings | Absent; no current fitted-basis proof is implied |

`optional_current_provenance_v1` accepts an owned or unretained input with
`status="unavailable"`. This status does not mean coordinates or table values
are unavailable. `current_provenance_bound_v1` requires `verified`: a still-staged
run is rejected. This retained policy and its meaning remain unchanged.

ABI7 table inputs may instead declare `current_staged_or_retained_v1`. They
require `verified` or `verified_staged`. Staged authority requires an actual
session dependency, producer run, reopened transition, selected output role,
matching content and an intact selected table payload. Intake validates that
selected output and its genuine producer headers; unrelated producer payloads
are inspected by the normal full record/recipient owners. Native R producer
contracts3/4/5/7 are supported; other backend/version combinations remain
unqualified. Equal values, caller labels,
manual runs without a sealed transition, and opting out of retained proof do not
qualify. ABI7 registered-space inputs currently support only the optional policy.
A raw run reference requires its available original native-space binding; core rejects
a missing or superseded original binding rather than guessing from an ID/shape.
Choose `wb_prim_space(id)` explicitly when you intend the current registered source.
A space's registered source availability is separate from an authenticated
artifact producer or fitted-source association.

Compare siblings only after checking their statuses. For retained siblings,
require equal `producer_occurrence` and equal `source_scope_identity`, and check
that their `output_role` values are the roles your method needs. The same rule
applies to staged siblings within their distinct session/run/transition scope.
Never compare a staged scope to a retained snapshot scope as if they were equal.
For example, inside an ABI7 table consumer:

```r
ref <- context$inputs$loadings$reference
stopifnot(ref$status %in% c("verified", "verified_staged"))
if (ref$status == "verified_staged") {
  producer_run <- ref$producer_occurrence$source_run_id
  producer_transition <- ref$producer_occurrence$transition_id
  # This is an original producer occurrence, not proof of a current fitted basis.
}
loadings <- readers$loadings()
```

At the public session boundary, a staged dependency is authored as
`inputs=list(loadings=wb_ref_run(producer$run$run_id,"loadings"), ...)`.
After promotion, use `wb_ref_artifact(artifact_id,"loadings")` for a retained
artifact. The installed native-space scaffold has an executable producer,
staged consumer, strict-retained rejection and retained reuse example.

A retained `source_associations` element has `kind="space"`, `source_id`,
`source_content_identity`, `current_content_identity` and `status` (`current`,
`changed`, `not_current`, or `unavailable`). An absent array is not proof that
there were no fitted sources. A method needing original fitted-basis validity
must require its declared association facts explicitly. Historical availability,
reproduction from the original basis and validity against a replacement basis
are separate questions. No universal historical foundation copy is promised.
