.graph_table_scale <- function(readers,writers,params,context) {
  stopifnot(context$inputs$x$reference$status %in% c('verified','verified_staged'))
  x<-readers$x()
  writers$write_terminal_primitive('result',scworkbench::wb_prim_obs_table(
    data.frame(value=as.numeric(x$table$nodes)*params$delta+x$table$annotation_sum),'native_public','group'))
}
register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(system.file('scworkbench','operation-pack.json',package='scwbNativeMixedOwners'),list(
    `nativemixed::matrix_to_graph`=.matrix_to_graph,
    `nativemixed::graph_to_table`=.graph_to_table,
    `nativemixed::graph_and_cell_metadata`=.graph_and_cell_metadata,
    `nativemixed::scale_matrix`=.scale_matrix,
    `nativemixed::shift_vector`=.shift_vector,
    `nativemixed::graph_table_scale`=.graph_table_scale,
    `nativemixed::strict_graph_table_scale`=.graph_table_scale,
    `nativemixed::staged_graph_to_table`=.staged_graph_to_table,
    `nativemixed::staged_graph_and_cell_metadata`=.staged_graph_and_cell_metadata,
    `nativemixed::transform_graph`=.transform_graph,
    `nativemixed::transform_bound_graph`=.transform_bound_graph,
    `nativemixed::incomplete_graph`=.incomplete_graph,
    `nativemixed::retired_graph`=.retired_graph,
    `nativemixed::matrix_to_topology`=.matrix_to_topology,`nativemixed::subset_matrix`=.scale_matrix))
}
