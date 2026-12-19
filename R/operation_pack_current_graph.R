# Current graph invocation facts use the existing native graph SDK and storage.
# Grants remain transient; a completed source names its actual run/output.
.wb_pack_graph_source_current <- function(bundle, grant, issued) {
  .wb_graph_require(identical(issued$guard, .wb_operation_pack_v8_stage_guard(issued$stage)),
    "GRAPH_SOURCE_AUTHORITY_INVALID", "The issued completed graph stage changed or closed.")
  path <- .wb_pack_call_path(bundle, grant$staged_source$run_id)
  ledger <- jsonlite::read_json(file.path(path, "invocation.json"), simplifyVector = FALSE)
  outputs <- Filter(function(x) identical(x$name, grant$staged_source$output), ledger$outputs)
  .wb_graph_require(identical(ledger$schema, "scworkbench.operation.invocation") &&
    identical(ledger$completion, "complete") && identical(ledger$operation, issued$operation) &&
    length(outputs) == 1L && identical(outputs[[1L]]$kind, "graph"),
    "GRAPH_SOURCE_AUTHORITY_INVALID", "Graph source differs from its exact completed producer.")
  expected <- outputs[[1L]]$graph
  if (is.null(expected)) {
    owner <- bundle$staging_source_bundle %||% bundle
    native <- .wb_pack_published_primitive(owner, grant$staged_source$run_id, grant$staged_source$output)
    .wb_graph_require(isTRUE(native$published) && identical(native$value$kind, "graph"),
      "GRAPH_SOURCE_AUTHORITY_INVALID", "Retired graph source has no exact independently verified native producer.")
    expected <- wb_art_graph_info(owner, native$artifact_id)
  }
  actual <- issued$stage$seal
  actual$component_counts <- c(list(header = "1"), stats::setNames(lapply(.wb_graph_components(),
    function(component) .wb_graph_count(issued$stage$con, "staged", component)), .wb_graph_components()))
  for (field in c("content_identity", "binding_identity", "descriptor_identity", "component_counts"))
    .wb_graph_require(identical(.wb_operation_pack_canonical_json(grant[[field]]),
      .wb_operation_pack_canonical_json(expected[[field]])) &&
      identical(.wb_operation_pack_canonical_json(grant[[field]]),
        .wb_operation_pack_canonical_json(actual[[field]])),
      "GRAPH_SOURCE_AUTHORITY_INVALID", "Graph source differs from the actual producer output.")
  .wb_graph_sources_assert(bundle, issued$stage$con, "staged", issued$stage$budgets, grant$selected_binding_ids)
  invisible(TRUE)
}

.wb_pack_graph_prepare <- function(bundle, request, operation, inputs, params, stage_root, source_refs) {
  sources <- list(); reads <- list()
  source_refs <- bundle$pybench_session_binding$input_refs %||% source_refs
  for (input in operation$inputs) if (input$kind == "graph") {
    name <- input$name; value <- inputs[[name]]
    selected <- .wb_operation_pack_v4_graph_selection(operation, name, params)
    if (!is.null(value$artifact_id)) {
      record <- .wb_operation_pack_v4_graph_input(bundle, name, value, input, selected)
      grant <- attr(record, "graph_read_grant")
    } else {
      binding <- bundle$pybench_session_binding$source_runs[[name]]
      stage <- attr(value, "graph_stage", exact = TRUE)
      .wb_graph_require(identical(input$source_policy, "completed_staged_or_retained_v1") &&
        identical(binding$source_schema, "scworkbench.operation_pack.current") &&
        is.environment(stage) && identical(stage, binding$graph_stage),
        "GRAPH_SOURCE_AUTHORITY_REQUIRED", "Graph input requires its actual selected completed occurrence.")
      guard <- .wb_operation_pack_v8_stage_readonly(stage)
      counts <- c(list(header = "1"), stats::setNames(lapply(.wb_graph_components(),
        function(component) .wb_graph_count(stage$con, "staged", component)), .wb_graph_components()))
      grant <- c(list(component_counts = counts, input_name = name, staged_source = list(run_id = binding$run_id, output = binding$output)),
        stage$seal[c("content_identity", "binding_identity", "descriptor_identity")],
        list(partition_limits = list(max_rows = as.character(stage$budgets$partition_rows),
          max_decoded_bytes = as.character(stage$budgets$partition_bytes)), selected_binding_ids = selected))
      grant$grant_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.graph.read_grant.current", grant)
      sources[[name]] <- list(stage = stage, guard = guard, operation = binding$operation)
      .wb_pack_graph_source_current(bundle, grant, sources[[name]])
      .wb_graph_require((input$binding_policy != "required" || grant$component_counts$bindings != "0") &&
        (input$binding_policy != "forbidden" || grant$component_counts$bindings == "0"),
        "GRAPH_BINDINGS_REQUIRED", "Graph source binding policy differs.")
    }
    for (field in c("content_identity", "binding_identity", "descriptor_identity"))
      .wb_graph_require(identical(value[[field]], grant[[field]]), "GRAPH_SOURCE_AUTHORITY_INVALID",
        "Graph reference identity differs from its actual source.")
    reads[[length(reads) + 1L]] <- grant
  }
  request$graph_read_grants <- reads
  attr(request, "graph_sources") <- sources
  request$graph_write_grants <- lapply(Filter(function(x) x$kind == "graph", operation$outputs), function(output) {
    authorities <- .wb_operation_pack_v4_graph_axis_authorities(bundle, output, inputs, params, source_refs,
      .wb_operation_pack_v2_identity_plain("scworkbench.invocation.occurrence", request$transition), .graph_sources = sources)
    attr(.wb_operation_pack_v4_graph_output(output, NULL, authorities), "graph_write_grant")
  })
  request
}

.wb_pack_graph_sources_current <- function(bundle, request) {
  for (grant in request$graph_write_grants %||% list()) .wb_operation_pack_v4_graph_authorities_assert(bundle, grant)
  for (grant in request$graph_read_grants %||% list()) {
    issued <- attr(request, "graph_sources")[[grant$input_name]]
    if (!is.null(issued)) .wb_pack_graph_source_current(bundle, grant, issued)
    else .wb_operation_pack_v4_sources_assert_current(bundle, list(graph_read_grants = list(grant)))
  }
  invisible(TRUE)
}

.wb_pack_graph_adapter <- function(base, request, bundle, stage_root) {
  if (!length(request$graph_read_grants) && !length(request$graph_write_grants)) return(base)
  sources <- attr(request, "graph_sources")
  .wb_operation_pack_v4_graph_adapter(base, request, bundle, stage_root, .cursor = function(grant) {
    issued <- sources[[grant$input_name]]
    if (is.null(issued)) return(.wb_operation_pack_v4_graph_cursor(bundle, grant))
    .wb_pack_graph_source_current(bundle, grant, issued)
    source <- bundle; source$con <- issued$stage$con
    .wb_operation_pack_v4_graph_cursor(source, grant, .source_id = "staged",
      .source_assert = function() .wb_pack_graph_source_current(bundle, grant, issued))
  }, .source_connections = lapply(sources, function(x) x$stage$con))
}

.wb_pack_graph_writes <- function(request, writes) {
  for (name in names(writes)) if (!is.null(writes[[name]]$graph_observation)) {
    observation <- writes[[name]]$graph_observation
    value <- structure(c(list(kind = "graph"), observation[c("content_identity", "binding_identity", "descriptor_identity")]),
      class = "wb_primitive")
    # Persist only the reference header. Live custody is reconstructed from the
    # actual contained stream on reopen, never serialized into an RDS.
    path <- file.path(dirname(writes[[name]]$payload), "payload.rds")
    saveRDS(value, path, version = 3L)
    writes[[name]]$value <- value; writes[[name]]$payload <- path
  }
  writes
}

# Keep the original observation outside the stage environment. A later
# mutation of that environment cannot replace the expected evidence.
.wb_pack_graph_return_guard <- function(stage) {
  guard <- .wb_operation_pack_v4_graph_stage_guard(stage)
  .wb_graph_require(!is.null(guard) && isTRUE(stage$finished),
    "GRAPH_PAYLOAD_INVALID", "Reopened graph stage is no longer immutable.")
  list(bytes = guard, budgets = stage$budgets, seal = stage$seal, observations = stage$observations)
}

.wb_pack_graph_record_files <- function(path, outputs) {
  files <- unlist(lapply(outputs, function(output) {
    c(output$path, if (output$kind == "graph")
      file.path("outputs", output$name, c("payload.json", "graph.parts.ndjson")))
  }), use.names = FALSE)
  paths <- file.path(path, files)
  .wb_graph_require(all(file.exists(paths) & !nzchar(Sys.readlink(paths))),
    "GRAPH_PAYLOAD_INVALID", "Reopened graph invocation lost a payload.")
  vapply(paths, .wb_operation_pack_v2_file_sha256, character(1))
}

.wb_pack_graph_record_value <- function(path, output, .compare_stage = NULL,
  .connections = list(), .recovery = NULL) {
  value <- readRDS(file.path(path, output$path))
  .wb_graph_require(identical(value$kind, "graph") && is.null(attr(value, "graph_stage", exact = TRUE)),
    "GRAPH_PAYLOAD_INVALID", "Graph payload must be an identity-only reference header.")
  grant <- output$graph_policy; seal <- output$graph
  .wb_graph_require(identical(grant$output_name, output$name) && identical(seal$output_name, output$name) &&
    identical(grant$grant_identity, seal$grant_identity) && isTRUE(seal$complete),
    "GRAPH_SEAL_MISMATCH", "Graph output facts differ from their issued writer.")
  .wb_operation_pack_v4_scoped_assert(seal, "sealed_output_identity", "scworkbench.graph.sealed_output.v1", "seal excluding sealed_output_identity")
  for (field in c("content_identity", "binding_identity", "descriptor_identity"))
    .wb_graph_require(identical(.wb_operation_pack_canonical_json(value[[field]]),
      .wb_operation_pack_canonical_json(seal[[field]])), "GRAPH_SEAL_MISMATCH", "Graph header differs from actual output.")
  stage <- .wb_operation_pack_v4_graph_payload(path, output$name, seal, grant,
    .compare_stage = .compare_stage, connections = .connections,
    .immutable_seal = is.environment(.recovery), .recovery = .recovery)
  observed <- if (!is.null(.compare_stage)) stage else NULL
  if (!is.null(observed)) stage <- observed$stage
  okay <- FALSE
  on.exit(if (!okay && is.null(observed)) .wb_graph_stage_discard(stage), add = TRUE)
  .wb_operation_pack_v4_graph_output_bindings_assert(stage, grant)
  if (is.null(observed)) attr(value, "graph_stage") <- stage else
    attr(value, "promotion_graph_observation") <- observed
  okay <- TRUE
  value
}
