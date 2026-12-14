.graph <- function(readers,writers,params,context) {
  matrix <- readers$chunks(cells=context$effective_cells)
  writer <- writers$open_graph("result",list(schema="scworkbench.graph.content.v1",direction_mode="undirected"))
  for(ids in scworkbench::wb_partition_axis(matrix$cell_id,128L))
    writer$write_part("nodes",lapply(ids,function(id)list(node_id=id)))
  writer$finish()
  list(status="ok")
}
register_operation_pack <- function() scworkbench::wb_operation_pack_register(
  system.file("scworkbench","operation-pack.json",package="scwbOrdinaryOpenGraphFixture"),
  list(`ordinaryopenfixture::graph`=.graph,
       `ordinaryopenfixture::graph_and_cell_metadata`=.graph_and_cell_metadata,
       `ordinaryopenfixture::matrix_to_bound_graph`=.matrix_to_bound_graph,
       `ordinaryopenfixture::read_bound_graph`=.read_bound_graph,
       `ordinaryopenfixture::transform`=.transform,
       `ordinaryopenfixture::summary`=.summary,
       `ordinaryopenfixture::retained_summary`=.retained_summary))

.transform <- function(readers, writers, params, context) {
  graph <- scworkbench::wb_graph_collect(readers$source())
  graph <- scworkbench::wb_graph_with_node_attribute(graph, "rank", "utf8",
    as.list(paste0("rank", seq_along(graph$content$nodes))))
  writers$write_graph("result", graph)
  list(status="ok")
}

.summary <- function(readers, writers, params, context) {
  reader <- readers$source()
  while (!is.null(reader$next_part())) {}
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(nodes=reader$header$component_counts$nodes), table_type="graph_summary"))
  list(status="ok")
}

.retained_summary <- .summary

.graph_and_cell_metadata <- function(readers, writers, params, context) {
  graph <- scworkbench::wb_graph_collect(readers$source())
  vector <- readers$metadata()
  cells <- vapply(graph$content$nodes, `[[`, character(1), "node_id")
  stopifnot(identical(cells, vector$cell_id))
  axis <- context$graph_source_axes$result[[1L]]
  mapping <- lapply(cells, function(id) list(node_id = id, axis_id = id))
  binding <- scworkbench::wb_graph_binding_from_source(axis, "metadata", mapping)
  writers$write_graph("result", scworkbench::wb_prim_graph(graph$content$nodes,
    graph$content$edges, graph$content$incidences, associations = list(binding),
    node_attributes = list(list(name = "annotation", type = "utf8", nullable = FALSE,
      values = as.list(vector$value))), direction_mode = graph$content$direction_mode))
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(value = length(vector$value)), table_type = "graph_summary"))
  list(status = "ok")
}

.matrix_to_bound_graph <- function(readers, writers, params, context) {
  matrix <- readers$matrix()
  # Consume the engine projection, while binding to the complete authenticated
  # durable source. A feature subset is a mapping, not a truncated source axis.
  cells <- matrix$cell_id
  features <- utils::head(matrix$feature_id, 1L)
  cell_nodes <- paste0("cell:", cells); feature_nodes <- paste0("feature:", features)
  nodes <- lapply(c(cell_nodes, feature_nodes), function(id) list(node_id = id))
  axes <- context$graph_source_axes$result
  cell_axis <- Filter(function(axis) axis$axis_kind == "cell", axes)[[1L]]
  feature_axis <- Filter(function(axis) axis$axis_kind == "feature", axes)[[1L]]
  cells_binding <- scworkbench::wb_graph_binding_from_source(cell_axis, "cell_source",
    lapply(seq_along(cells), function(i) list(node_id = cell_nodes[[i]], axis_id = cells[[i]])))
  features_binding <- scworkbench::wb_graph_binding_from_source(feature_axis, "feature_source",
    lapply(seq_along(features), function(i) list(node_id = feature_nodes[[i]], axis_id = features[[i]])))
  writers$write_graph("result", scworkbench::wb_prim_graph(nodes, list(), list(),
    associations = list(cells_binding, features_binding), direction_mode = "undirected"))
  list(status = "ok")
}

.read_bound_graph <- function(readers, writers, params, context) {
  graph <- scworkbench::wb_graph_collect(readers$source())
  stopifnot(length(context$graph_source_axes$result) == 2L)
  writers$write_graph("result", graph)
  list(status = "ok")
}
