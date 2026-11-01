# Staged association has a distinct status and scope. It authenticates the
# selected engine-produced table occurrence, never a fabricated snapshot or a
# claim that the producer's fitted foundations are still current.
.wb_operation_pack_v7_staged_reference <- function(bundle, name, record, integrity = TRUE) {
  binding <- bundle$pybench_session_binding$source_runs[[name]]
  if (is.null(binding) || is.null(binding$transition)) return(NULL)
  occurrence <- list(source_session_id = as.character(binding$session_id),
    source_run_id = as.character(binding$run_id),
    transition_id = as.character(binding$transition$transition_id))
  reference <- list(status = "verified_staged", producer_occurrence = occurrence,
    output_role = as.character(binding$output), content_identity = record$descriptor$content_identity,
    source_receipt_identity = binding$transition$receipt_identity)
  reference$source_scope_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.staged_source_scope.v7", occurrence[c("source_session_id", "source_run_id", "transition_id")])
  .wb_operation_pack_v7_staged_reference_assert(reference, record,
    file.path(.wb_operation_pack_v2_store(bundle), occurrence$transition_id), integrity = integrity)
  reference
}
.wb_operation_pack_v7_staged_reference_assert <- function(reference, input, path, integrity = FALSE) {
  fail <- function(message) .wb_operation_pack_v3_error("PRIMITIVE_REFERENCE_REQUIRED", message, "resolution")
  occurrence <- reference$producer_occurrence
  if (!grepl("^transition_[A-Za-z0-9]+$", occurrence$transition_id)) fail("Invalid staged occurrence identifier.")
  request <- jsonlite::read_json(file.path(path, "request.json"), simplifyVector = FALSE)
  receipt <- jsonlite::read_json(file.path(path, "receipt.json"), simplifyVector = FALSE)
  state <- jsonlite::read_json(file.path(path, "state.json"), simplifyVector = FALSE)
  schema_assert <- switch(as.character(request$pack_abi_version)[1],
    `3` = .wb_operation_pack_v3_schema_assert, `4` = .wb_operation_pack_v4_schema_assert,
    `5` = .wb_operation_pack_v5_schema_assert, `7` = .wb_operation_pack_v7_schema_assert,
    `8` = .wb_operation_pack_v8_schema_assert,
    fail("Staged producer contract is unsupported; use an R ABI3/4/5/7/8 table producer."))
  schema_assert(request, "request", "PRIMITIVE_REFERENCE_REQUIRED")
  schema_assert(receipt, "receipt", "PRIMITIVE_REFERENCE_REQUIRED")
  if (!identical(receipt$runtime_attestation$backend, "R"))
    fail("Staged table proof requires a supported native R producer.")
  for (pair in list(list(request, "request_identity"), list(receipt, "receipt_identity"),
      list(request$execution_capability, "capability_identity")))
    .wb_operation_pack_v3_assert_self_identity(pair[[1]], pair[[2]], "PRIMITIVE_REFERENCE_REQUIRED", "resolution")
  output <- Filter(function(x) identical(x$name, reference$output_role), receipt$outputs)
  valid <- identical(state$state, "reopened") &&
    identical(request$transition$session_id, occurrence$source_session_id) &&
    identical(request$transition$run_id, occurrence$source_run_id) &&
    identical(request$transition$transition_id, occurrence$transition_id) &&
    identical(receipt$request_identity, request$request_identity) &&
    identical(receipt$capability_identity, request$execution_capability$capability_identity) &&
    identical(state$receipt_identity, receipt$receipt_identity) &&
    identical(reference$source_receipt_identity, receipt$receipt_identity) && length(output) == 1L &&
    input$descriptor$kind %in% c("feature_table", "obs_table") &&
    identical(output[[1]]$descriptor$kind, input$descriptor$kind) &&
    identical(output[[1]]$descriptor$content_identity, input$descriptor$content_identity) &&
    identical(reference$content_identity, input$descriptor$content_identity)
  scope <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.staged_source_scope.v7", occurrence)
  if (!isTRUE(valid) || !identical(reference$source_scope_identity, scope))
    fail("Staged input differs from the actual selected producer output.")
  grant <- Filter(function(x) identical(x$name, reference$output_role), request$outputs)
  if (length(grant) != 1L || !identical(grant[[1]]$descriptor$grant_identity,
      output[[1]]$descriptor$grant_identity)) fail("Staged output differs from its issued grant.")
  .wb_operation_pack_v3_assert_self_identity(output[[1]]$descriptor,
    "observed_descriptor_identity", "PRIMITIVE_REFERENCE_REQUIRED", "resolution")
  if (isTRUE(integrity)) {
    relative <- paste0("outputs/", reference$output_role, "/payload.rds")
    payload <- file.path(path, relative)
    if (!file.exists(payload) || !identical(
        .wb_operation_pack_v2_payload_file_identity(payload, relative),
        output[[1]]$descriptor$payload_manifest_identity))
      fail("Selected staged table payload integrity is unavailable.")
  }
  invisible(TRUE)
}
.wb_operation_pack_v7_input_contracts <- function(request, operation, inputs, bundle, integrity = TRUE) {
  declarations <- attr(operation, "primitive_contract")$inputs
  values <- attr(request, "operation_pack_v3_provenance_read_values") %||% list()
  lapply(request$inputs, function(record) {
    name <- record$name; input <- Filter(function(x) identical(x$name, name), declarations)[[1]]
    reference <- .wb_operation_pack_v5_reference(values[[paste0("core_reference_", name)]],
      request$execution_capability$source_state_identity)
    if (reference$status == "verified") {
      associations <- .wb_operation_pack_v5_source_associations(bundle, reference$producer_occurrence)
      if (length(associations)) reference$source_associations <- associations
    }
    if (input$reference_policy == "current_staged_or_retained_v1" && reference$status != "verified")
      reference <- .wb_operation_pack_v7_staged_reference(bundle, name, record, integrity) %||% reference
    allowed <- if (input$reference_policy == "optional_current_provenance_v1")
      c("unavailable", "verified") else if (input$reference_policy == "current_provenance_bound_v1")
      "verified" else c("verified", "verified_staged")
    if (!reference$status %in% allowed) .wb_operation_pack_v3_error("PRIMITIVE_REFERENCE_REQUIRED",
      paste0("Input '", name, "' lacks the declared reference authority."), "resolution")
    features <- .wb_operation_pack_v2_primitive_features(inputs[[name]])
    cells <- .wb_operation_pack_v2_primitive_cells(inputs[[name]])
    list(name = name, kind = input$kind, participation = input$participation, access = input$access,
      feature_count = length(features), cell_count = length(cells),
      feature_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1", features),
      cell_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", cells), reference = reference)
  })
}
.wb_operation_pack_v7_request <- function(bundle, registration, operation,
    inputs, params, transition_id, session_id, run_id, generation, preflight,
    stage_root, effective_cells = NULL, source_refs = list()) {
  request <- .wb_operation_pack_v3_request(bundle, registration, operation,
    inputs, params, transition_id, session_id, run_id, generation, preflight,
    stage_root, effective_cells, source_refs)
  primitive <- attr(operation, "primitive_contract")
  request$input_contracts <- .wb_operation_pack_v7_input_contracts(request, operation, inputs, bundle)
  attr(request, "native_staged_guards") <- stats::setNames(lapply(
    Filter(function(x) x$reference$status == "verified_staged", request$input_contracts), function(x)
      .wb_operation_pack_v7_staged_guard(x$reference, .wb_operation_pack_v2_store(bundle))),
    vapply(Filter(function(x) x$reference$status == "verified_staged", request$input_contracts),
      `[[`, character(1), "name"))
  request$trust_policy <- primitive$trust_policy
  for (i in seq_along(request$outputs)) {
    output <- primitive$outputs[[i]]; descriptor <- request$outputs[[i]]$descriptor
    if (output$kind == "feature_table") descriptor$expected_feature_order_identity <-
      .wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1",
        .wb_operation_pack_v2_primitive_features(inputs[[output$axis_source]]))
    if (output$kind %in% c("space", "space_2d")) {
      source <- inputs[[output$axis_source]]
      descriptor$expected_dimensions <- unname(as.list(as.integer(c(length(source$cell_id),
        if (output$kind == "space_2d") 2L else source$dimensions[[2]]))))
      descriptor$expected_cell_order_identity <- .wb_operation_pack_v2_identity_plain(
        "scworkbench.cell_order.v1", source$cell_id)
      labels <- attr(source, "native_space_plan")$meta$dim_labels
      if (output$kind == "space_2d") labels <- labels[seq_len(2L)]
      descriptor$expected_dimension_order_identity <- .wb_operation_pack_v2_identity_plain(
        "scworkbench.dimension_order.v1", labels)
    }
    descriptor$grant_identity <- NULL
    descriptor$grant_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.output_grant.v7",
      "descriptor excluding grant_identity", descriptor)
    request$outputs[[i]]$descriptor <- descriptor
  }
  capability <- request$execution_capability
  capability$input_contracts_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.input_contracts.v7", request$input_contracts)
  capability$writer_grants <- lapply(request$outputs, function(x) list(output_name = x$name,
    writer = x$descriptor$writer, grant_identity = x$descriptor$grant_identity))
  capability$capability_identity <- NULL
  capability$capability_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.capability.v7",
    "capability excluding capability_identity", capability)
  request$execution_capability <- capability
  request$schema <- "scworkbench.operation_pack.transition_request.v7"
  request$pack_abi_version <- "7"
  request$process_protocol_version <- "native-r-primitive-v2"
  request$engine_contract$reader_api <- "scworkbench.operation_pack.primitive_readers.v2"
  request$engine_contract$writer_api <- "scworkbench.operation_pack.primitive_writers.v2"
  request$request_identity <- NULL
  request$request_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.transition_request.v7",
    "request excluding request_identity", request)
  request
}
.wb_operation_pack_v7_staged_sources_assert <- function(request, bundle = NULL, path = NULL,
    integrity = FALSE) {
  root <- if (!is.null(bundle)) .wb_operation_pack_v2_store(bundle) else dirname(path)
  guards <- attr(request, "native_staged_guards", exact = TRUE) %||% list()
  for (contract in request$input_contracts) if (contract$reference$status == "verified_staged") {
    record <- Filter(function(x) identical(x$name, contract$name), request$inputs)[[1]]
    parent_path <- file.path(root, contract$reference$producer_occurrence$transition_id)
    if (!is.null(guards[[contract$name]]) && !identical(guards[[contract$name]],
        .wb_operation_pack_v7_staged_guard(contract$reference, root)))
      .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_STALE", "Selected staged source changed after admission.", "execution")
    .wb_operation_pack_v7_staged_reference_assert(contract$reference, record, parent_path, integrity)
  }
  invisible(TRUE)
}
.wb_operation_pack_v7_contract_assert <- function(request, receipt = NULL, values = NULL,
    path = NULL, code = "PYBENCH_CAPABILITY_MISMATCH") {
  expected <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.input_contracts.v7", request$input_contracts)
  fail <- function(message) .wb_operation_pack_v3_error(code, message, "primitive_contract")
  if (!identical(expected, request$execution_capability$input_contracts_identity) ||
      (!is.null(receipt) && (!identical(expected, receipt$input_contracts_identity) ||
        !identical(request$trust_policy, receipt$trust_policy)))) fail("Primitive capability/receipt differs from the input contracts.")
  if (!identical(vapply(request$input_contracts, `[[`, character(1), "name"),
      vapply(request$inputs, `[[`, character(1), "name"))) fail("Primitive contracts differ from input closure.")
  for (contract in request$input_contracts) {
    if (contract$reference$status == "verified_staged") next
    name <- paste0("core_reference_", contract$name)
    value <- if (!is.null(values)) values[[name]] else {
      records <- Filter(function(x) identical(x$name, name), request$provenance_reads %||% list())
      if (length(records)) jsonlite::read_json(file.path(path, "provenance_reads", name, "payload.json"),
        simplifyVector = FALSE) else NULL
    }
    actual <- .wb_operation_pack_v5_reference(value, request$execution_capability$source_state_identity)
    bound <- contract$reference; bound$source_associations <- NULL
    if (!identical(.wb_operation_pack_canonical_json(actual), .wb_operation_pack_canonical_json(bound)))
      fail("Primitive retained reference differs from authenticated ancestry.")
  }
  if (!is.null(path)) .wb_operation_pack_v7_staged_sources_assert(request,
    path = path, integrity = TRUE)
  invisible(TRUE)
}
.wb_operation_pack_v7_request_audit <- function(request, registration, operation, bundle, inputs, params) {
  .wb_operation_pack_v3_request_audit(request, registration, operation, bundle, inputs, params)
  expected <- .wb_operation_pack_v7_input_contracts(request, operation, inputs, bundle, integrity = FALSE)
  if (!identical(expected, request$input_contracts)) .wb_operation_pack_v3_error(
    "PYBENCH_CAPABILITY_MISMATCH", "Resolved inputs differ from declared native contracts.", "staging")
  .wb_operation_pack_v7_contract_assert(request,
    values = attr(request, "operation_pack_v3_provenance_read_values") %||% list())
}
.wb_operation_pack_v7_receipt <- function(request, registration, operation, writes, preflight, inputs, ...) {
  primitive <- attr(operation, "primitive_contract")
  for (output in primitive$outputs) if (output$kind == "obs_table" &&
    !identical(writes[[output$name]]$value$entity_kind, output$entity_kind))
      .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID", "Observation entity kind differs.", "audit")
  receipt <- .wb_operation_pack_v3_receipt(request, registration, operation, writes, preflight, inputs, ...)
  receipt$schema <- "scworkbench.operation_pack.transition_receipt.v7"
  receipt$pack_abi_version <- "7"; receipt$process_protocol_version <- "native-r-primitive-v2"
  receipt$trust_policy <- request$trust_policy
  receipt$input_contracts_identity <- request$execution_capability$input_contracts_identity
  receipt$receipt_identity <- NULL
  receipt$receipt_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.transition_receipt.v7",
    "receipt excluding receipt_identity", receipt)
  receipt
}
.wb_operation_pack_v7_receipt_audit <- function(receipt, request, registration, operation, preflight) {
  .wb_operation_pack_v3_receipt_audit(receipt, request, registration, operation, preflight)
  .wb_operation_pack_v7_contract_assert(request, receipt,
    values = attr(request, "operation_pack_v3_provenance_read_values") %||% list(), code = "PYBENCH_RECEIPT_MISMATCH")
}

# Invocation-local availability guard. Explicit input and recipient checks own
# byte integrity; dispatch/publication compare metadata without scanning values.
.wb_operation_pack_v7_staged_guard <- function(reference, root) {
  path <- file.path(root, reference$producer_occurrence$transition_id)
  files <- file.path(path, c("request.json", "receipt.json", "state.json",
    file.path("outputs", reference$output_role, "payload.rds")))
  info <- file.info(files)
  .wb_operation_pack_assert(all(file.exists(files)) && !any(info$isdir) &&
    !anyNA(info$size), "PRIMITIVE_SOURCE_UNAVAILABLE", "Staged source files are unavailable.")
  list(size = unname(info$size), mtime = unname(as.numeric(info$mtime)))
}
