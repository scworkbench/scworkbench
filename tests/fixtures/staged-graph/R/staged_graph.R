.matrix_to_topology <- function(readers, writers, params, context) {
  # This deliberately small reference materializes the admitted matrix.
  # For large matrices declare typed_slice_reads and consume its exact schedule.
  matrix <- readers$matrix()
  writers$write_graph("result", scworkbench::wb_prim_graph(matrix$cell_id, "edge1", 1L, 2L, "undirected"))
  list(status = "ok")
}

.staged_graph_to_table <- function(readers, writers, params, context) {
  reader <- readers$source()
  reader$read_columns()
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(nodes = reader$header$component_counts$nodes,
      stringsAsFactors = FALSE), table_type = "graph_summary"))
  list(status = "ok")
}

.staged_graph_and_cell_metadata <- .graph_and_cell_metadata

.transform_graph <- function(readers, writers, params, context) {
  graph <- scworkbench::wb_graph_collect(readers$source())
  graph <- scworkbench::wb_graph_with_node_attribute(graph, "rank", "utf8",
    paste0("rank", seq_along(graph$content$nodes)))
  writers$write_graph("result", graph)
  list(status = "ok")
}
.transform_bound_graph <- .transform_graph

.incomplete_graph <- function(readers, writers, params, context) {
 reader <- readers$source()
 writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(data.frame(nodes="bad"),table_type="graph_summary"))
}
.retired_graph <- function(readers, writers, params, context) {
 reader <- readers$source()
 reader$read_columns()
 reader$read_columns()
}
