# Ordinary staged reads bind actual session custody plus a completed producer
# seal. No durable snapshot, graph copy, or numerical per-read proof is minted.
.wb_operation_pack_v8_stage_guard <- function(stage) {
  tryCatch({
    if (!is.environment(stage) || isTRUE(stage$closed) || !isTRUE(stage$finished) ||
        is.null(stage$con) || !DBI::dbIsValid(stage$con) ||
        RSQLite::sqliteIsTransacting(stage$con)) return(NULL)
    target <- .wb_sqlite_aux_read_target(stage$con)
    if (!isTRUE(target$immutable) || !identical(target$path,
        normalizePath(stage$path, winslash = "/", mustWork = TRUE)) ||
        nzchar(Sys.readlink(stage$path)) ||
        any(file.exists(paste0(stage$path, c("-wal", "-shm", "-journal"))))) return(NULL)
    list(connection = stage$con@ref, file_identity = .wb_graph_file_identity(stage$path),
      seal = stage$seal, observations = stage$observations)
  }, error = function(error) NULL)
}
.wb_operation_pack_v8_stage_readonly <- function(stage) {
  .wb_graph_require(is.environment(stage) && !isTRUE(stage$closed) &&
    isTRUE(stage$finished) && !is.null(stage$con) && DBI::dbIsValid(stage$con) &&
    !RSQLite::sqliteIsTransacting(stage$con), "GRAPH_SOURCE_AUTHORITY_REQUIRED",
    "The actual completed source stage is unavailable.")
  if (!isTRUE(.wb_sqlite_aux_read_target(stage$con)$immutable)) {
    policy <- stage$con@ref$wb_graph_policy; cache <- stage$con@ref$wb_graph_cache_kib
    DBI::dbDisconnect(stage$con); stage$con <- NULL
    .wb_graph_require(!any(file.exists(paste0(stage$path, c("-wal", "-shm", "-journal")))),
      "GRAPH_SOURCE_AUTHORITY_INVALID", "Source graph could not be quiesced.")
    stage$con <- .wb_sqlite_connect_immutable(stage$path, bigint = "character", cache_size = -cache)
    attr(stage$con, "wb_graph_owned_stage") <- TRUE
    .wb_graph_configure(stage$con, stage$budgets, cache)
    stage$con@ref$wb_graph_policy <- policy; stage$con@ref$wb_graph_cache_kib <- cache
  }
  guard <- .wb_operation_pack_v8_stage_guard(stage)
  .wb_graph_require(!is.null(guard), "GRAPH_SOURCE_AUTHORITY_INVALID", "Source graph is not a sealed read-only stage.")
  guard
}
.wb_operation_pack_v8_source_headers <- function(source, root) {
  id <- .wb_operation_pack_v2_safe_component(source$transition_id, "transition_id")
  path <- .wb_bundle_path_require(root, id, expected_type = "directory", must_exist = TRUE,
    purpose = "staged graph producer")
  records <- lapply(c("request.json", "receipt.json", "state.json"), function(name) {
    file <- .wb_bundle_path_require(path, name, expected_type = "file", must_exist = TRUE,
      purpose = "staged graph producer header")
    jsonlite::read_json(file, simplifyVector = FALSE)
  })
  request <- records[[1L]]; receipt <- records[[2L]]; state <- records[[3L]]
  check <- switch(as.character(request$pack_abi_version)[1],
    `4` = .wb_operation_pack_v4_schema_assert, `8` = .wb_operation_pack_v8_schema_assert)
  .wb_graph_require(is.function(check), "GRAPH_SOURCE_AUTHORITY_INVALID", "Unsupported graph producer contract.")
  check(request, "request", "GRAPH_SOURCE_AUTHORITY_INVALID")
  check(receipt, "receipt", "GRAPH_SOURCE_AUTHORITY_INVALID")
  for (pair in list(list(request, "request_identity"), list(receipt, "receipt_identity"),
      list(request$execution_capability, "capability_identity")))
    .wb_operation_pack_v3_assert_self_identity(pair[[1L]], pair[[2L]], "GRAPH_SOURCE_AUTHORITY_INVALID", "resolution")
  seal <- Filter(function(x) identical(x$output_name, source$output_name), receipt$graph_write_observations)
  allocation <- Filter(function(x) identical(x$name, source$output_name), request$outputs)
  item <- Filter(function(x) identical(x$name, source$output_name), receipt$outputs)
  .wb_graph_require(identical(state$state, "reopened") &&
    identical(request$transition$session_id, source$session_id) &&
    identical(request$transition$run_id, source$run_id) &&
    identical(request$transition$transition_id, source$transition_id) &&
    identical(receipt$runtime_attestation$backend, "R") &&
    identical(receipt$request_identity, request$request_identity) &&
    identical(receipt$capability_identity, request$execution_capability$capability_identity) &&
    identical(state$receipt_identity, receipt$receipt_identity) &&
    identical(source$receipt_identity, receipt$receipt_identity) &&
    length(seal) == 1L && length(allocation) == 1L && length(item) == 1L &&
    identical(item[[1L]]$descriptor$kind, "graph") && isTRUE(seal[[1L]]$complete) &&
    identical(source$sealed_output_identity, seal[[1L]]$sealed_output_identity),
    "GRAPH_SOURCE_AUTHORITY_INVALID", "Source differs from the actual completed producer occurrence.")
  # The existing graph owner validates allocations, seals and observed descriptors.
  .wb_operation_pack_v4_graph_record_assert(request, receipt, path, FALSE,
    .staged_sources = identical(request$pack_abi_version, "8"))
  list(path = path, request = request, receipt = receipt, seal = seal[[1L]], item = item[[1L]],
    grant = Filter(function(x) identical(x$output_name, source$output_name), request$graph_write_grants)[[1L]])
}
.wb_operation_pack_v8_source_current <- function(bundle, grant, issued) {
  .wb_graph_require(!is.null(issued) && identical(issued$guard,
    .wb_operation_pack_v8_stage_guard(issued$stage)), "GRAPH_SOURCE_AUTHORITY_INVALID",
    "The issued staged graph is closed, changed or unavailable.")
  actual <- .wb_operation_pack_v8_source_headers(grant$staged_source, .wb_operation_pack_v2_store(bundle))
  for (field in c("content_identity", "binding_identity", "descriptor_identity", "component_counts"))
    .wb_graph_require(identical(.wb_operation_pack_canonical_json(grant[[field]]),
      .wb_operation_pack_canonical_json(actual$seal[[field]])), "GRAPH_SOURCE_AUTHORITY_INVALID",
      "Source graph identities differ from the producer seal.")
  .wb_graph_sources_assert(bundle, issued$stage$con, "staged", issued$stage$budgets, grant$selected_binding_ids)
  invisible(TRUE)
}
.wb_operation_pack_v8_graph_input <- function(bundle, name, value, declaration, selected_binding_ids = list()) {
  if (!is.null(value$artifact_id)) return(.wb_operation_pack_v4_graph_input(
    bundle, name, value, declaration, selected_binding_ids))
  .wb_graph_require(identical(declaration$source_policy, "completed_staged_or_retained_v1"),
    "GRAPH_SOURCE_AUTHORITY_REQUIRED", "This declaration requires a retained graph.")
  binding <- bundle$pybench_session_binding$source_runs[[name]]
  stage <- attr(value, "graph_stage", exact = TRUE)
  .wb_graph_require(!is.null(binding$transition) && is.environment(stage) &&
    identical(stage, binding$graph_stage), "GRAPH_SOURCE_AUTHORITY_REQUIRED",
    "Graph input must be the actual selected completed session output.")
  source <- list(session_id = as.character(binding$session_id), run_id = as.character(binding$run_id),
    transition_id = as.character(binding$transition$transition_id), output_name = as.character(binding$output),
    receipt_identity = binding$transition$receipt_identity)
  # Get the selected seal from the genuine parent headers before admitting it.
  path <- file.path(.wb_operation_pack_v2_store(bundle),
    .wb_operation_pack_v2_safe_component(source$transition_id, "transition_id"), "receipt.json")
  receipt <- jsonlite::read_json(path, simplifyVector = FALSE)
  seals <- Filter(function(x) identical(x$output_name, source$output_name), receipt$graph_write_observations)
  .wb_graph_require(length(seals) == 1L, "GRAPH_SOURCE_AUTHORITY_INVALID", "Selected producer graph seal is absent.")
  source$sealed_output_identity <- seals[[1L]]$sealed_output_identity
  actual <- .wb_operation_pack_v8_source_headers(source, .wb_operation_pack_v2_store(bundle))
  guard <- .wb_operation_pack_v8_stage_readonly(stage)
  for (field in c("content_identity", "binding_identity", "descriptor_identity"))
    .wb_graph_require(identical(value[[field]], stage$seal[[field]]) &&
      identical(value[[field]], actual$seal[[field]]), "GRAPH_SOURCE_AUTHORITY_INVALID",
      "Staged primitive differs from its original completed seal.")
  counts <- actual$seal$component_counts
  .wb_graph_require((declaration$binding_policy != "required" || counts$bindings != "0") &&
    (declaration$binding_policy != "forbidden" || counts$bindings == "0"),
    "GRAPH_BINDINGS_REQUIRED", "Source binding policy differs from declaration.")
  budgets <- .wb_graph_effective_budgets(bundle$con)
  grant <- c(list(schema = "scworkbench.graph.read_grant.v2", input_name = name, staged_source = source),
    actual$seal[c("content_identity", "binding_identity", "descriptor_identity", "component_counts")],
    list(partition_limits = list(max_rows = as.character(budgets$partition_rows),
      max_decoded_bytes = as.character(budgets$partition_bytes)), selected_binding_ids = selected_binding_ids))
  grant$grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.graph_read_grant.v2", "grant excluding grant_identity", grant)
  issued <- list(stage = stage, guard = guard)
  .wb_operation_pack_v8_source_current(bundle, grant, issued)
  source_bundle <- bundle; source_bundle$con <- stage$con
  for (id in selected_binding_ids) .wb_operation_pack_v4_graph_binding(source_bundle, "staged", id, stage$budgets)
  descriptor <- c(list(kind = "graph", storage_profile = "graph_sqlite_v1", reader = "read_graph_parts",
    alignment = "none", staged_source = source), actual$seal[c("content_identity", "binding_identity", "component_counts")],
    list(graph_content_descriptor_identity = actual$seal$descriptor_identity, graph_read_grant_identity = grant$grant_identity))
  descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.graph_input_descriptor.v2", "descriptor excluding descriptor_identity", descriptor)
  out <- list(name = name, reference = paste0("staged_graph:", source$run_id, "/", source$output_name), descriptor = descriptor)
  attr(out, "graph_read_grant") <- grant; attr(out, "graph_source") <- issued
  out
}
