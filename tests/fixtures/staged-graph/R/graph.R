.matrix_to_graph <- function(readers, writers, params, context) {
  # This deliberately small reference materializes the admitted matrix.
  # For large matrices declare typed_slice_reads and consume its exact schedule.
  matrix <- readers$matrix()
  writers$write_graph("result", scworkbench::wb_prim_graph(matrix$cell_id, character(), integer(), integer(), "undirected"))
  list(status = "ok")
}

.graph_to_table <- function(readers, writers, params, context) {
  reader <- readers$source()
  reader$read_columns()
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(nodes = reader$header$component_counts$nodes,
      stringsAsFactors = FALSE), table_type = "graph_summary"))
  list(status = "ok")
}

.graph_and_cell_metadata <- function(readers, writers, params, context) {
  graph <- scworkbench::wb_graph_collect(readers$source())
  vector <- readers$metadata()
  cells <- graph$content$nodes
  stopifnot(identical(cells, vector$cell_id))
  binding <- scworkbench::wb_graph_binding_from_source(
    context$graph_source_axes$result[[1L]], "annotations",
    lapply(cells, function(id) list(node_id = id, axis_id = id)))
  writers$write_graph("result", scworkbench::wb_prim_graph(
    graph$content$nodes, graph$content$edges, graph$content$src, graph$content$dst,
    graph_attributes = graph$content$attributes$graph,
    edge_attributes = graph$content$attributes$edge,
    associations = list(binding), node_attributes = c(graph$content$attributes$node,
      list(list(name = "annotation", type = "utf8", nullable = FALSE, values = as.character(vector$value)))),
    direction_mode = graph$content$direction_mode))
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(nodes = as.character(length(cells)), annotation_sum = sum(as.numeric(vector$value)), stringsAsFactors = FALSE),
    table_type = "graph_summary"))
  list(status = "ok")
}
