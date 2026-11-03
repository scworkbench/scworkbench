# Current logical matrix selections

The current R declaration names matrix inputs and outputs, parameter constraints, selected or reference participation, an optional ordered feature selection parameter, block size and an explicit output layer. The sole scaffold implements `scale_matrix` with owned or streamed output.

Read `context$inputs[[name]]$features` and `$cells`. Partition the declared axis with `wb_partition_axis()` and call the issued reader with ordered `features` and `cells`. The returned primitive carries `values`, `feature_id` and `cell_id`. Physical fragment placement does not define logical order. Indexed or multipass reads require their explicit current read mode; the default ordered partition reader requires complete exactly-once coverage.

For owned output use `writers$write_matrix(name, wb_prim_matrix_values(values))`. For streaming use `handle <- writers$open_matrix(name)`, `handle$write_block(values, feature_ids, cell_ids)` for every admitted block, then `handle$finish()`. The output inherits its declared source axes. The callback does not allocate IDs or write storage paths. `output_matrix_id` names the template's new target; its layer is declared as `scaled`.

Core retains the actual operation/source identity, effective parameters, dependencies, output references and completion. Source inputs are not compulsorily copied. See `scripts/tutorial.R` for selected noncanonical feature/cell order, both output modes, and a fresh read of the promoted matrix.
