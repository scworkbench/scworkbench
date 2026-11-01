.matrix_to_topology <- function(readers, writers, params, context) {
  # This deliberately small reference materializes the admitted matrix.
  # For large matrices declare typed_slice_reads and consume its exact schedule.
  matrix <- readers$matrix()
  writer <- writers$open_graph("result", list(
    schema = "scworkbench.graph.content.v1", direction_mode = "undirected"))
  for (ids in scworkbench::wb_partition_axis(matrix$cell_id, 128L))
    writer$write_part("nodes", lapply(ids, function(id) list(node_id = id)))
  writer$write_part("edges", list(list(edge_id = "edge1", kind = "ordinary", direction = "undirected")))
  writer$write_part("incidences", lapply(0:1, function(i) list(incidence_id = paste0("inc", i),
    edge_id = "edge1", node_id = matrix$cell_id[[i + 1L]], role = "member", ordinal = i)))
  writer$finish()
  list(status = "ok")
}

.staged_graph_to_table <- function(readers, writers, params, context) {
  reader <- readers$source()
  # Fully consume every component without collecting topology or attributes.
  repeat {
    part <- reader$next_part()
    if (is.null(part)) break
  }
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(nodes = reader$header$component_counts$nodes,
      stringsAsFactors = FALSE), table_type = "graph_summary"))
  list(status = "ok")
}

.staged_graph_and_cell_metadata <- .graph_and_cell_metadata

.transform_graph <- function(readers, writers, params, context) {
  graph <- scworkbench::wb_graph_collect(readers$source())
  graph <- scworkbench::wb_graph_with_node_attribute(graph, "rank", "utf8",
    as.list(paste0("rank", seq_along(graph$content$nodes))))
  writers$write_graph("result", graph)
  list(status = "ok")
}
.transform_bound_graph <- .transform_graph

.incomplete_graph <- function(readers, writers, params, context) {
 reader <- readers$source(); reader$next_part()
 writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(data.frame(nodes="bad"),table_type="graph_summary"))
}
.retired_graph <- function(readers, writers, params, context) {
 reader <- readers$source()
 repeat {if(is.null(reader$next_part()))break}
 reader$next_part()
}

