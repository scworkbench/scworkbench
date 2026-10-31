# @PACKAGE@: one R package with ABI3 and ABI5 operations

This ABI6 container requires scworkbench>=0.1.2. `operation_abis` names every
qualified operation exactly once. Existing `matrix_cell_sum` declarations and
runner use ABI3 unchanged; `keyed_contrast` uses native ABI5. Every operation is
validated and executed by its selected existing contract. ABI6 adds no new
primitive IO, executor, retention policy or Python support.

Run `wb_operation_pack_check(path, "static")`, then
`wb_operation_pack_check(path, "contract", trusted=TRUE)`. The contract exercises
legacy reads/writes, native staged/retained reuse, DAG dependencies, both routes'
rollback/retry and a fresh recipient. Namespace loading remains inert.

To extend an owning package, retain each old operation object and scientific
runner, update the container root/schema and compatibility interval to6, set an
explicit core minimum>=0.1.2, add every old and new operation to `operation_abis`,
and add the new callback to the SAME existing registration entry point.
ABI3 declarations cannot be labeled ABI5 to obtain native behavior; unsupported
native kinds remain rejected. See installed `COEXISTENCE_GUIDE.md`.
