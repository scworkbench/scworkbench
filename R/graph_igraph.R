#' Convert a graph to igraph with a typed round-trip carrier
#' @param graph Materialized graph.
#' @param materialization_bytes Admission budget.
#' @export
wb_graph_to_igraph <- function(graph,materialization_bytes=16777216) {
  wb_graph_validate(graph)
  .wb_graph_require(as.numeric(utils::object.size(graph))<=materialization_bytes,
    "GRAPH_RESOURCE_EXCEEDED","Graph exceeds conversion budget.")
  content <- graph$content
  native <- igraph::make_empty_graph(length(content$nodes),directed=content$direction_mode=="directed")
  if (length(content$edges)) native <- igraph::add_edges(native,as.vector(rbind(content$src,content$dst)))
  native <- igraph::set_vertex_attr(native,".scwb_node_id",value=content$nodes)
  native <- igraph::set_edge_attr(native,".scwb_edge_id",value=content$edges)
  for (scope in c("graph","node","edge")) for (field in content$attributes[[scope]]) {
    .wb_graph_require(!startsWith(field$name,".scwb_"),"GRAPH_ADAPTER_COLLISION","Reserved carrier name.")
    value <- field$values
    native <- switch(scope,graph=igraph::set_graph_attr(native,field$name,value[[1]]),
      node=igraph::set_vertex_attr(native,field$name,value=value),
      edge=igraph::set_edge_attr(native,field$name,value=value))
  }
  attr(native,"scwb_graph") <- graph
  attr(native,"scwb_descriptor") <- wb_graph_identity(graph)$descriptor_identity
  native
}

#' Verify and restore an igraph carrier
#' @param x Exported igraph.
#' @param materialization_bytes Admission budget.
#' @export
wb_graph_from_igraph <- function(x,materialization_bytes=16777216) {
  graph <- attr(x,"scwb_graph",exact=TRUE)
  .wb_graph_require(inherits(x,"igraph") && !is.null(graph) &&
    identical(wb_graph_identity(graph)$descriptor_identity,attr(x,"scwb_descriptor",exact=TRUE)),
    "GRAPH_ADAPTER_CARRIER_INVALID","Missing or invalid carrier.")
  expected <- wb_graph_to_igraph(graph, materialization_bytes)
  .wb_graph_require(igraph::vcount(x) == igraph::vcount(expected) &&
    igraph::ecount(x) == igraph::ecount(expected) &&
    identical(igraph::is_directed(x), igraph::is_directed(expected)) &&
    identical(igraph::as_edgelist(x, names = FALSE), igraph::as_edgelist(expected, names = FALSE)),
    "GRAPH_ADAPTER_STALE", "Live topology/order disagrees with carrier.")
  for (scope in c("graph", "node", "edge")) {
    actual <- switch(scope, graph = igraph::graph_attr(x), node = igraph::vertex_attr(x),
      edge = igraph::edge_attr(x))
    reference <- switch(scope, graph = igraph::graph_attr(expected), node = igraph::vertex_attr(expected),
      edge = igraph::edge_attr(expected))
    .wb_graph_require(setequal(names(actual), names(reference)),
      "GRAPH_ADAPTER_STALE", "Live attribute fields differ.")
    for (name in names(reference)) {
      equal <- identical(actual[[name]], reference[[name]], num.eq=FALSE)
      .wb_graph_require(equal, "GRAPH_ADAPTER_STALE", paste0("Live attribute changed: ", name))
    }
  }
  graph
}
