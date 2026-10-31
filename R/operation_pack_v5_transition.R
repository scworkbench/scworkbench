# ABI5 uses the same executor, ancestry owner, writers and retained-record audit.
.wb_operation_pack_v5_reference <- function(value, source_scope_identity) {
  if (is.null(value)) return(list(status = "unavailable", reason = "owned_or_unretained_input"))
  list(status = "verified", artifact_id = value$artifact_id,
    producer_occurrence = list(source_snapshot_id = value$source_snapshot_id,
      source_run_id = value$source_run_id), output_role = value$source_output_name,
    content_identity = value$source_output_content_identity,
    source_run_identity = value$source_run_identity,
    source_scope_identity = source_scope_identity)
}

# Bounded association facts come from the authenticated producer occurrence's
# existing output bindings. These are identities/status, never space coordinates.
.wb_operation_pack_v5_source_associations <- function(bundle,occurrence) {
  rows <- DBI::dbGetQuery(bundle$con,paste0(
    "SELECT DISTINCT entity_id,content_hash,content_identity_scheme ",
    "FROM prov_run_entity_bindings WHERE snapshot_id=? AND run_id=? ",
    "AND direction='output' AND entity_kind='space' ORDER BY entity_id,content_hash;"),
    params=list(occurrence$source_snapshot_id,occurrence$source_run_id))
  lapply(seq_len(nrow(rows)),function(i) {
    id <- as.character(rows$entity_id[[i]])
    original <- if (!is.na(rows$content_hash[[i]]) &&
      grepl("^[0-9a-f]{64}$",rows$content_hash[[i]]) &&
      !is.na(rows$content_identity_scheme[[i]]) && nzchar(rows$content_identity_scheme[[i]]))
      list(scheme=as.character(rows$content_identity_scheme[[i]]),sha256=as.character(rows$content_hash[[i]])) else NULL
    current <- tryCatch({
      payload <- .wb_space_payload_registry_row(bundle,id)
      .wb_bundle_path_require(bundle,as.character(payload$path[[1]]),expected_type="file",purpose="current source association")
      identity <- .wb_prov_payload_identity(bundle,wb_prim_space(id))
      list(scheme=identity$content_identity_scheme,sha256=identity$content_sha256)
    },error=function(error) NULL)
    life <- DBI::dbGetQuery(bundle$con,
      "SELECT lifecycle_state,provenance_bound FROM entity_lifecycle WHERE entity_kind='space' AND entity_id=?;",params=list(id))
    status <- if (is.null(original) || is.null(current)) "unavailable" else
      if (nrow(life)!=1L || life$lifecycle_state[[1]]!='current' ||
          life$provenance_bound[[1]]!=1L) "not_current" else
      if (identical(original,current)) "current" else "changed"
    list(kind="space",source_id=id,source_content_identity=original,
      current_content_identity=current,status=status)
  })
}

.wb_operation_pack_v5_input_contracts <- function(request, operation, inputs, bundle) {
  primitive <- attr(operation, "primitive_contract", exact = TRUE)
  values <- attr(request, "operation_pack_v3_provenance_read_values") %||% list()
  declarations <- primitive$inputs[order(vapply(primitive$inputs, `[[`, character(1), "name"), method = "radix")]
  lapply(declarations, function(input) {
    name <- input$name
    reference <- .wb_operation_pack_v5_reference(values[[paste0("core_reference_", name)]],
      request$execution_capability$source_state_identity)
    if (reference$status=="verified") {
      associations <- .wb_operation_pack_v5_source_associations(bundle,reference$producer_occurrence)
      if (length(associations)) reference$source_associations <- associations
    }
    if (input$reference_policy == "current_provenance_bound_v1" && reference$status != "verified")
      .wb_operation_pack_v3_error("PRIMITIVE_REFERENCE_REQUIRED",
        paste0("Input '", name, "' requires a current provenance-bound retained artifact."), "resolution")
    if (input$kind == "matrix") reference <- list(status="unavailable",reason="not_an_artifact_reference")
    features <- if (input$kind %in% c("feature_table", "matrix")) .wb_operation_pack_v2_primitive_features(inputs[[name]]) else character()
    cells <- if (input$kind == "matrix") inputs[[name]]$cell_id else character()
    result <- list(name = name, kind = input$kind, participation = input$participation,
      access = input$access, feature_count = length(features), cell_count = length(cells),
      feature_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1", features),
      cell_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", cells),
      reference = reference)
    if (input$kind == "matrix") {
      attr(result,"native_features") <- features; attr(result,"native_cells") <- cells
      result$max_block_cells <- as.integer(request$params[[input$block_size_parameter]])
    }
    result
  })
}

.wb_operation_pack_v5_request <- function(bundle, registration, operation,
    inputs, params, transition_id, session_id, run_id, generation, preflight,
    stage_root, effective_cells = NULL, source_refs = list()) {
  request <- .wb_operation_pack_v3_request(bundle, registration, operation,
    inputs, params, transition_id, session_id, run_id, generation, preflight,
    stage_root, effective_cells, source_refs)
  primitive <- attr(operation, "primitive_contract", exact = TRUE)
  request$input_contracts <- .wb_operation_pack_v5_input_contracts(request, operation, inputs, bundle)
  request$trust_policy <- primitive$trust_policy
  # Feature axes are declared scientifically rather than inherited from input 1.
  for (i in seq_along(request$outputs)) {
    output <- primitive$outputs[[i]]
    if (output$kind == "matrix") request$outputs[[i]] <-
      .wb_operation_pack_v5_matrix_output_grant(bundle,request,operation,output,inputs,params,request$outputs[[i]])
    descriptor <- request$outputs[[i]]$descriptor
    if (output$kind == "feature_table") descriptor$expected_feature_order_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.feature_order.v1", .wb_operation_pack_v2_primitive_features(inputs[[output$axis_source]]))
    descriptor$grant_identity <- NULL
    descriptor$grant_identity <- .wb_operation_pack_v2_identity_scoped(
      "scworkbench.operation_pack.output_grant.v5", "descriptor excluding grant_identity", descriptor)
    request$outputs[[i]]$descriptor <- descriptor
  }
  capability <- request$execution_capability
  capability$input_contracts_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.input_contracts.v5", request$input_contracts)
  capability$writer_grants <- lapply(request$outputs, function(x) list(
    output_name = x$name, writer = x$descriptor$writer, grant_identity = x$descriptor$grant_identity))
  capability$capability_identity <- NULL
  capability$capability_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.capability.v5", "capability excluding capability_identity", capability)
  request$execution_capability <- capability
  request$schema <- "scworkbench.operation_pack.transition_request.v5"
  request$pack_abi_version <- "5"
  request$process_protocol_version <- "native-r-primitive-v1"
  request$engine_contract$reader_api <- "scworkbench.operation_pack.primitive_readers.v1"
  request$engine_contract$writer_api <- "scworkbench.operation_pack.primitive_writers.v1"
  request$request_identity <- NULL
  request$request_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.transition_request.v5", "request excluding request_identity", request)
  request
}

.wb_operation_pack_v5_contract_assert <- function(request, receipt = NULL,
    values = NULL, path = NULL, code = "PYBENCH_CAPABILITY_MISMATCH") {
  fail <- function(message) .wb_operation_pack_v3_error(code, message, "primitive_contract")
  expected <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.input_contracts.v5", request$input_contracts)
  if (!identical(expected, request$execution_capability$input_contracts_identity))
    fail("Primitive input contracts differ from the issued capability.")
  if (!is.null(receipt) && (!identical(receipt$input_contracts_identity, expected) ||
      !identical(receipt$trust_policy, request$trust_policy)))
    fail("Primitive receipt differs from the issued input contracts or trust policy.")
  contracts <- request$input_contracts
  if (!identical(vapply(contracts, `[[`, character(1), "name"),
      vapply(request$inputs, `[[`, character(1), "name")))
    fail("Primitive input contracts do not cover the exact ordered input closure.")
  for (contract in contracts) {
    name <- paste0("core_reference_", contract$name)
    value <- if (!is.null(values)) values[[name]] else {
      records <- Filter(function(x) identical(x$name, name), request$provenance_reads %||% list())
      if (length(records)) jsonlite::read_json(file.path(path, "provenance_reads", name, "payload.json"),
        simplifyVector = FALSE) else NULL
    }
    actual <- if (contract$kind == "matrix") list(status="unavailable",reason="not_an_artifact_reference") else
      .wb_operation_pack_v5_reference(value, request$execution_capability$source_state_identity)
    # Association facts are separately core-derived during request admission,
    # bound by the input-contract/capability identities and checked for current
    # consistency at dispatch/publication. The old ancestry envelope is intact.
    bound_reference <- contract$reference
    bound_reference$source_associations <- NULL
    if (!identical(.wb_operation_pack_canonical_json(actual),
        .wb_operation_pack_canonical_json(bound_reference)))
      fail("Bounded primitive reference facts differ from authenticated retained ancestry.")
  }
  if (!is.null(receipt)) .wb_operation_pack_v5_native_record_assert(request,receipt,path)
  invisible(TRUE)
}

.wb_operation_pack_v5_request_audit <- function(request, registration, operation,
    bundle, inputs, params) {
  .wb_operation_pack_v3_request_audit(request, registration, operation, bundle, inputs, params)
  expected <- .wb_operation_pack_v5_input_contracts(request, operation, inputs, bundle)
  if (!identical(expected, request$input_contracts)) .wb_operation_pack_v3_error(
    "PYBENCH_CAPABILITY_MISMATCH", "Primitive declarations differ from resolved inputs.", "staging")
  .wb_operation_pack_v5_contract_assert(request,
    values = attr(request, "operation_pack_v3_provenance_read_values") %||% list())
}

.wb_operation_pack_v5_adapter <- function(adapter, request) {
  # Existing authenticated ancestry readers are consumed by core. The author
  # receives only the bounded projection, never paths, envelopes or callbacks.
  for (record in request$provenance_reads %||% list()) adapter$readers[[record$name]]()
  names <- vapply(request$inputs, `[[`, character(1), "name")
  adapter$readers <- adapter$readers[names]
  adapter
}

.wb_operation_pack_v5_context <- function(request) {
  inputs <- .wb_operation_pack_v2_deep_copy(request$input_contracts)
  inputs <- lapply(inputs,function(input) {
    if (input$kind == "matrix") {
      input$features <- attr(input,"native_features",exact=TRUE)
      input$cells <- attr(input,"native_cells",exact=TRUE)
      attr(input,"native_features") <- NULL;attr(input,"native_cells") <- NULL
    }
    input
  })
  list(inputs=stats::setNames(inputs,vapply(inputs,`[[`,character(1),"name")),
    trust_policy=request$trust_policy)
}

.wb_operation_pack_v5_receipt <- function(request, registration, operation,
    writes, preflight, inputs, ...) {
  primitive <- attr(operation, "primitive_contract", exact = TRUE)
  for (output in primitive$outputs) if (output$kind == "obs_table" &&
      !identical(writes[[output$name]]$value$entity_kind, output$entity_kind))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID", "Observation table entity kind differs from its declaration.", "audit")
  receipt <- .wb_operation_pack_v3_receipt(request, registration, operation,
    writes, preflight, inputs, ...)
  receipt$schema <- "scworkbench.operation_pack.transition_receipt.v5"
  receipt$pack_abi_version <- "5"
  receipt$process_protocol_version <- "native-r-primitive-v1"
  state <- list(...)$derived_fitted_axis_state
  if (length(state$native_readers %||% list())) receipt$native_reads <-
    unname(lapply(state$native_readers, function(x) x$completion()))
  receipt$trust_policy <- request$trust_policy
  receipt$input_contracts_identity <- request$execution_capability$input_contracts_identity
  receipt$receipt_identity <- NULL
  receipt$receipt_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.transition_receipt.v5", "receipt excluding receipt_identity", receipt)
  receipt
}

.wb_operation_pack_v5_receipt_audit <- function(receipt, request, registration,
    operation, preflight) {
  .wb_operation_pack_v3_receipt_audit(receipt, request, registration, operation, preflight)
  .wb_operation_pack_v5_contract_assert(request, receipt,
    values = attr(request, "operation_pack_v3_provenance_read_values") %||% list(),
    code = "PYBENCH_RECEIPT_MISMATCH")
}
