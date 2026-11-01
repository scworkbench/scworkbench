# Native spaces and staged tables

Generated from native ABI7. Read the installed SDK REFERENCE_CONTEXT.md for the
exact context field contract. Edit scientific declarations and callbacks only.
Run wb_operation_pack_check(path,"static"), then trusted installed/contract checks.

Register a real foundation with wb_add_space(bundle,"basis",coordinate_matrix).
Declare a space input with whole_getter_primitive_v1 access and independent
cell_filter/reference participation. readers$x() returns ordered cell coordinates.
Use wb_prim_space_values() or wb_prim_space_2d_values() for computed outputs.
Declare axis_source and a required string space_id_parameter. Publication adds a
new registered space: target collisions reject. A space output preserves source
cell and dimension order; space_2d selects the first two dimensions. Native
replacement, arbitrary dimension relabelling and unregistered space intake are
unsupported. Inspect a staged result with wb_space(wb_session_view(session),id).
Promote the result directly; no witness artifact is needed. After promotion,
reuse wb_prim_space(id) or wb_prim_space_2d(id) in a fresh session.

Use `participation: reference` for a fitted/retained space whose intrinsic cells
must not restrict a separate query. Use `participation: cell_filter` for the
query space and set the output's `axis_source` to that query input. The reference
reader returns all intrinsic source cells and dimension labels in source order;
it accepts no selection overrides. The reference and query may have disjoint
cells. A genuine noncell summary can instead declare `cell_axis_policy: none`
and only reference inputs; explicit cell selections are rejected for that policy.
Do not supply placeholder cells or encode a source space as an invented table.
The existing native7 input kinds exclude cell_vector.

A staged `wb_ref_run(run_id,"result")` binds the original completed space
output. After promotion use its actual retained registered handle in a fresh
session. The core associates original produced handles with their content;
redirecting one to a different same-shape space rejects. A fresh
`wb_prim_space(id)` explicitly requests that currently registered source, rather
than claiming historical fit identity. Source availability and this association
do not prove that a fitted basis remains scientifically current. Readers expire
after invocation. Selection-override errors inside a runner use the existing
executor error wrapper; do not depend on the inner reader code being propagated.

The table producer and consumer demonstrate genuine zero-cell staged dependencies.
Declare current_staged_or_retained_v1 only when both distinct reference statuses
are acceptable to your method. strict_table demonstrates the unchanged strict
retained policy. Staged association does not prove a current fitted foundation.

An ABI7 owning manifest requires operation_abis for every operation. Existing
ABI3, ABI4 graph and ABI5 declarations retain their own semantics and schemas.
Choose each existing route explicitly; a common owning package does not grant
unsupported backend, primitive or policy combinations. Native ABI7 itself only
admits feature_table, obs_table, space and space_2d scientific declarations.
