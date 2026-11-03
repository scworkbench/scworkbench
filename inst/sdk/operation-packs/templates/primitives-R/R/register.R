register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(
    system.file("scworkbench", "operation-pack.json", package = "@PACKAGE@"),
    list(`@NAMESPACE@::keyed_contrast` = .keyed_contrast,
      `@NAMESPACE@::produce_features` = .produce_features,
      `@NAMESPACE@::shift_vector` = .shift_vector,
      `@NAMESPACE@::shift_family` = .shift_family,
      `@NAMESPACE@::shift_space` = .shift_space,
      `@NAMESPACE@::shift_2d` = .shift_2d,
      `@NAMESPACE@::scale_relation` = .scale_relation,
      `@NAMESPACE@::shift_path` = .shift_path,
      `@NAMESPACE@::shift_space_path` = .shift_space_path,
      `@NAMESPACE@::fit_numeric_model` = .fit_numeric_model,
      `@NAMESPACE@::transform_numeric_model` = .transform_numeric_model,
      `@NAMESPACE@::inspect_numeric_model` = .inspect_numeric_model,
      `@NAMESPACE@::matrix_to_topology` = .matrix_to_topology,
      `@NAMESPACE@::matrix_to_graph` = .matrix_to_graph,
      `@NAMESPACE@::transform_graph` = .transform_graph,
      `@NAMESPACE@::transform_bound_graph` = .transform_bound_graph,
      `@NAMESPACE@::staged_graph_to_table` = .staged_graph_to_table,
      `@NAMESPACE@::staged_graph_and_cell_metadata` = .staged_graph_and_cell_metadata,
      `@NAMESPACE@::incomplete_graph` = .incomplete_graph,
      `@NAMESPACE@::retired_graph` = .retired_graph))
}
