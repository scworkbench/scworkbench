# Declared logical matrix subsets

Core0.1.5 adds native R ABI9 matrix-only operations. Frozen ABI5 full-feature
operations retain their existing declarations and behavior. Owning ABI9 packages
select each operation explicitly with operation_abis; existing3/4/5/7/8 routes
keep their own schemas, definition identities and scientific callbacks.

Start with `wb_operation_pack_scaffold(path, package, namespace, author, email,
template="matrix_subset")`. Inspect
`wb_operation_pack_capabilities(pack_abi_version="9")`. The generated method and
contract script show a real ordered feature subset and matrix-only promotion.

A native9 matrix input declares the same logical_cell_blocks_v1 access,
cell_and_feature_ordered alignment, block_size_parameter and participation as
native5, plus feature_selection_parameter naming a required parameter. Its schema
must be type:array, minItems:1, uniqueItems:true with string items. Supply actual
registered feature IDs in desired order. The core resolves that subset once;
foreign, empty, missing and duplicate selections reject. Existing cell selectors
supply the actual ordered effective cells; reference participation remains
independent. Declare the output axis_source as that input. Output features and
cells must exactly equal the bound selection; new arbitrary axes are unsupported.

The runner receives context$inputs$matrix$features and $cells for this invocation.
Call readers$matrix(features=input$features,cells=next_cells) using the whole bound
feature subset and consecutive cell blocks no larger than the declared block
size. Readers reject reordered, foreign, duplicate, missing or extra IO, and must
complete the selected cells exactly once. No physical fragment, path or SQL
knowledge is provided. Source content association is separate from the selected
axis identity; ordinary reads do not create per-block numerical hash proofs.

Compute using each returned primitive. For owned output call
writers$write_matrix("matrix",wb_prim_matrix_values(values)); for streamed output
use writers$open_matrix("matrix"), write_block(values,feature_ids,cell_ids), and
finish(). Both use the same retention/codec/publication owners. Layer, shape and
ordered output axes are core checked. Owned output is not a bounded whole-run
memory guarantee. Matrix-only outputs promote directly through the existing DAG;
no table witness is needed. Pass an actual wb_ref_run to chain a staged result,
then promote and reuse its actual retained matrix identifier in a fresh session.

Native9 adds no replacement policy, arbitrary-axis engine or Python support.
Use existing full retained/recipient validation for recovery and inspection.
Source availability does not make a superseded foundation scientifically current.
