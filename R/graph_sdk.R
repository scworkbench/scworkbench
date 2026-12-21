#' Collect an issued graph reader
#' @param parts Invocation-scoped reader.
#' @param materialization_bytes Maximum materialized size.
#' @export
wb_graph_collect <- function(parts,materialization_bytes=16777216) {
  .wb_graph_require(is.function(parts$read_columns),"GRAPH_READER_REQUIRED","Expected a graph reader.")
  graph <- parts$read_columns()
  .wb_graph_require(as.numeric(utils::object.size(graph))<=materialization_bytes &&
    identical(wb_graph_identity(graph)$descriptor_identity,parts$header$descriptor_identity),
    "GRAPH_SEAL_MISMATCH","Graph exceeds collection budget or differs from grant.")
  graph
}

#' Add a Typed Node Attribute to a Materialized Graph
#' @param graph Graph primitive.
#' @param name Unique node-field name.
#' @param type Graph scalar type.
#' @param values Typed vector aligned exactly to declared graph nodes.
#' @param nullable Whether explicit null is admitted.
#' @return New graph primitive. No retained graph is mutated.
#' @export
wb_graph_with_node_attribute <- function(graph, name, type, values, nullable = FALSE) {
  wb_graph_validate(graph)
  graph$content$attributes$node[[length(graph$content$attributes$node) + 1L]] <-
    list(name = name, type = type, nullable = nullable, values = values)
  wb_graph_validate(graph)
  graph
}

#' Declare a Graph Binding From an Issued Source-Axis Projection
#' @param axis Path-free source projection from context$graph_source_axes.
#' @param binding_id Unique graph-local binding ID.
#' @param mapping Ordered node_id/axis_id pairs, injective within this binding.
#' @return A binding value. It grants no authority; core independently checks it
#'   against the issued source and the actual graph before publication.
#' @export
wb_graph_binding_from_source <- function(axis, binding_id, mapping) {
  .wb_graph_closed(axis, c("input_name", "source_binding_id", "axis_kind", "source_ref",
    "source_snapshot_identity", "axis_content_identity", "axis_order_identity", "axis_count"), "source-axis projection")
  .wb_graph_i64(axis$axis_count)
  binding <- c(list(binding_id = binding_id), axis[c("axis_kind", "source_ref",
    "source_snapshot_identity", "axis_content_identity", "axis_order_identity")])
  .wb_graph_binding_header_validate(binding)
  binding$mapping <- .wb_graph_records(mapping)
  .wb_graph_require(length(binding$mapping) <= .wb_graph_i64(axis$axis_count),
    "GRAPH_BINDINGS_INVALID", "Mapping exceeds the issued source axis.")
  binding
}

.wb_operation_pack_v4_graph_source_context <- function(request) {
  fields <- c("input_name", "source_binding_id", "axis_kind", "source_ref",
    "source_snapshot_identity", "axis_content_identity", "axis_order_identity", "axis_count")
  grants <- request$graph_write_grants %||% list()
  stats::setNames(lapply(grants, function(grant) lapply(grant$authorized_source_axes,
    function(axis) .wb_operation_pack_v2_deep_copy(axis[fields]))),
    vapply(grants, `[[`, character(1), "output_name"))
}
