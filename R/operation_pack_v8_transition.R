.wb_operation_pack_v8_graph_sources <- function(bundle, operation, inputs, params) {
  declarations <- Filter(function(x) identical(x$kind, "graph"), operation$inputs)
  stats::setNames(lapply(declarations, function(input) {
    record <- .wb_operation_pack_v8_graph_input(bundle, input$name, inputs[[input$name]], input,
      .wb_operation_pack_v4_graph_selection(operation, input$name, params))
    attr(record, "graph_source", exact = TRUE)
  }), vapply(declarations, `[[`, character(1), "name"))
}
.wb_operation_pack_v8_request <- function(bundle, registration, operation,
    inputs, params, transition_id, session_id, run_id, generation, preflight,
    stage_root, effective_cells = NULL, source_refs = list()) {
  sources <- .wb_operation_pack_v8_graph_sources(bundle, operation, inputs, params)
  request <- .wb_operation_pack_v4_request(bundle, registration, operation,
    inputs, params, transition_id, session_id, run_id, generation, preflight,
    stage_root, effective_cells, source_refs, .graph_input = .wb_operation_pack_v8_graph_input,
    .axis_authorities = function(...) .wb_operation_pack_v4_graph_axis_authorities(..., .graph_sources = sources))
  request$schema <- "scworkbench.operation_pack.transition_request.v8"
  request$pack_abi_version <- "8"; request$process_protocol_version <- "native-r-graph-v1"
  capability <- request$execution_capability; capability$capability_identity <- NULL
  capability$capability_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.capability.v8", "capability excluding capability_identity", capability)
  request$execution_capability <- capability; request$request_identity <- NULL
  request$request_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.transition_request.v8", "request excluding request_identity", request)
  attr(request, "graph_sources") <- sources
  request
}
.wb_operation_pack_v8_request_audit <- function(request, registration, operation, bundle, inputs, params) {
  .wb_operation_pack_v4_request_audit(request, registration, operation, bundle, inputs, params,
    .schema_assert = .wb_operation_pack_v8_schema_assert, .graph_input = .wb_operation_pack_v8_graph_input,
    .axis_authorities = function(...) .wb_operation_pack_v4_graph_axis_authorities(...,
      .graph_sources = attr(request, "graph_sources")))
}
.wb_operation_pack_v8_receipt <- function(...) {
  receipt <- .wb_operation_pack_v4_receipt(...)
  receipt$schema <- "scworkbench.operation_pack.transition_receipt.v8"
  receipt$pack_abi_version <- "8"; receipt$process_protocol_version <- "native-r-graph-v1"
  receipt$receipt_identity <- NULL
  receipt$receipt_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.transition_receipt.v8", "receipt excluding receipt_identity", receipt)
  receipt
}
.wb_operation_pack_v8_receipt_audit <- function(receipt, request, registration,
    operation, preflight, graph_read_usage = NULL) {
  .wb_operation_pack_v4_receipt_audit(receipt, request, registration, operation, preflight,
    graph_read_usage, .schema_assert = .wb_operation_pack_v8_schema_assert,
    .receipt_scheme = "scworkbench.operation_pack.transition_receipt.v8")
}
.wb_operation_pack_v8_adapter <- function(base, request, bundle, stage_root) {
  sources <- attr(request, "graph_sources")
  .wb_operation_pack_v4_graph_adapter(base, request, bundle, stage_root, .cursor = function(grant) {
    if (!identical(grant$schema, "scworkbench.graph.read_grant.v2"))
      return(.wb_operation_pack_v4_graph_cursor(bundle, grant))
    issued <- sources[[grant$input_name]]
    .wb_operation_pack_v8_source_current(bundle, grant, issued)
    source_bundle <- bundle; source_bundle$con <- issued$stage$con
    .wb_operation_pack_v4_graph_cursor(source_bundle, grant, .source_id = "staged",
      .source_assert = function() .wb_operation_pack_v8_source_current(bundle, grant, issued))
  }, .source_connections = lapply(Filter(Negate(is.null), sources), function(source) source$stage$con))
}
.wb_operation_pack_v8_record_assert <- function(request, receipt, path,
    load_payloads = FALSE, connections = list()) {
  .wb_operation_pack_v4_graph_record_assert(request, receipt, path, load_payloads,
    connections, .staged_sources = TRUE)
  # Explicit recovery validates selected original graph bytes through the
  # existing full decoder. No recursive DAG execution or freshness cache.
  for (grant in request$graph_read_grants %||% list()) {
    if (!identical(grant$schema, "scworkbench.graph.read_grant.v2")) next
    parent <- .wb_operation_pack_v8_source_headers(grant$staged_source, dirname(path))
    for (field in c("content_identity", "binding_identity", "descriptor_identity", "component_counts"))
      .wb_graph_require(identical(.wb_operation_pack_canonical_json(grant[[field]]),
        .wb_operation_pack_canonical_json(parent$seal[[field]])), "GRAPH_SOURCE_AUTHORITY_INVALID",
        "Recorded graph input differs from its original producer seal.")
    if (isTRUE(load_payloads)) {
      staged <- .wb_operation_pack_v4_graph_payload(parent$path, grant$staged_source$output_name,
        parent$seal, parent$grant, connections = connections)
      tryCatch(.wb_operation_pack_v4_graph_output_bindings_assert(staged, parent$grant),
        finally = .wb_graph_stage_discard(staged))
    }
  }
  invisible(TRUE)
}
