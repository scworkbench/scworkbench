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
       `ordinaryopenfixture::transform`=.transform,
       `ordinaryopenfixture::summary`=.summary))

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
