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
  list(`ordinaryopenfixture::graph`=.graph))
