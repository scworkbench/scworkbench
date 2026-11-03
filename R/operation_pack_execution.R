# Shared staging, execution and atomic publication owner.

.wb_operation_pack_execute <- function(bundle, op_name, inputs, params = list(),
                                           session_id = NULL, run_id = NULL,
                                           checkpoint_generation = "ephemeral",
                                           effective_cells = NULL) {
  .wb_assert_bundle_writable(bundle, "operation-pack v2 transition")
  op_name <- as.character(op_name)[1]
  record <- .wb_operation_pack_registry$operations[[op_name]]
  if (is.null(record)) .wb_operation_pack_v2_error("OPERATION_PACK_REQUIRED",
    paste0("Exact operation pack required for '", op_name, "'."), "resolution")
  registration <- .wb_operation_pack_registry$packs[[record$namespace]]$registration
  current <- inherits(registration, "wb_operation_pack_registration_current")
  if (is.null(registration) || (!current && !inherits(registration, "wb_operation_pack_registration_v2"))) {
    .wb_operation_pack_v2_error("OPERATION_PACK_INCOMPATIBLE", "Activated handler is not ABI v2.", "resolution")
  }
  if (!current) registration <- .wb_operation_pack_registration_for_operation(registration, op_name)
  abi_v3 <- inherits(registration, "wb_operation_pack_registration_v3")
  abi_v4 <- inherits(registration, "wb_operation_pack_registration_v4")
  abi_v5 <- inherits(registration, "wb_operation_pack_registration_v5")
  abi_v7 <- inherits(registration, "wb_operation_pack_registration_v7_native")
  abi_v8 <- inherits(registration, "wb_operation_pack_registration_v8_native")
  operation <- if (current) record$definition$current_definition else if (abi_v4) record$definition$v4_definition else if (abi_v3) record$definition$v3_definition else
    record$definition$v2_definition
  declarations <- stats::setNames(operation$inputs, vapply(operation$inputs, `[[`, character(1), "name"))
  required <- vapply(operation$inputs, function(x) isTRUE(x$required), logical(1))
  required_names <- vapply(operation$inputs[required], `[[`, character(1), "name")
  if (!is.list(inputs) || (length(inputs) && is.null(names(inputs))) || !all(required_names %in% names(inputs)) ||
      any(!names(inputs) %in% names(declarations)) || anyDuplicated(names(inputs))) {
    .wb_operation_pack_v2_error("PYBENCH_INPUT_IDENTITY_MISMATCH", "Resolved input closure does not match the manifest.", "resolution")
  }
  for (name in names(inputs)) .wb_assert_kind(inputs[[name]], declarations[[name]]$kind,
    where = paste0(" for ABI v2 input '", name, "'"))
  if (current) operation$inputs <- Filter(function(input) input$name %in% names(inputs), operation$inputs)
  params_result <- .wb_json_schema_validate_2020(params, operation$params_schema)
  if (!isTRUE(params_result$ok)) .wb_operation_pack_v2_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
    paste0("Parameters fail the admitted schema at ", params_result$path, ": ", params_result$message), "resolution")
  for (binding in operation$parameter_bindings %||% list()) {
    if (identical(as.character(binding$policy)[1], "feature_ids_or_all_v1") &&
        is.null(params[[as.character(binding$parameter)[1]]])) {
      params[[as.character(binding$parameter)[1]]] <- unname(as.list(as.character(
        inputs[[as.character(binding$input)[1]]]$feature_id %||% character())))
    }
  }
  if (abi_v3 && length(operation$cell_selector_axes %||% list())) {
    params <- .wb_operation_pack_v3_bind_cell_selectors(bundle, operation,
      params)
    params_result <- .wb_json_schema_validate_2020(params,
      operation$params_schema)
    if (!isTRUE(params_result$ok)) .wb_operation_pack_v2_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Resolved cell selectors fail the admitted schema at ",
        params_result$path, ": ", params_result$message), "resolution")
  }
  transition_id <- .wb_allocate_identifier("transition_", 16L, purpose = "operation-pack v2 transition")
  session_id <- as.character(session_id %||% .wb_allocate_identifier("session_", 12L, purpose = "operation-pack v2 session"))[1]
  run_id <- as.character(run_id %||% .wb_allocate_identifier("run_", 12L, purpose = "operation-pack v2 run"))[1]
  generation <- as.character(checkpoint_generation)[1]
  pending_root <- .wb_operation_pack_v2_pending_root(bundle)
  dir.create(pending_root, recursive = TRUE, showWarnings = FALSE)
  stage <- file.path(pending_root, .wb_operation_pack_v2_safe_component(transition_id, "transition_id"))
  final <- file.path(.wb_operation_pack_v2_store(bundle), basename(stage))
  if (dir.exists(stage) || dir.exists(final)) .wb_operation_pack_v2_error("PYBENCH_STALE_STAGING_IDENTITY",
    "Transition identifier already exists.", "staging")
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  published <- FALSE
  on.exit({
    if (dir.exists(stage)) unlink(stage, recursive = TRUE, force = TRUE)
    if (!published && dir.exists(final)) unlink(final, recursive = TRUE, force = TRUE)
    .wb_operation_pack_v2_cleanup_empty(bundle)
  }, add = TRUE)
  .wb_operation_pack_v2_fault("resolved", transition_id = transition_id)
  python_backend <- identical(as.character(registration$identity$backend)[1], "Python")
  transport_inputs <- if (python_backend) stats::setNames(lapply(names(inputs),
    function(name) if (abi_v4 && identical(inputs[[name]]$kind, "graph")) NULL else
      .wb_operation_pack_v2_transport_value(inputs[[name]],
      declarations[[name]]$kind)), names(inputs)) else NULL
  preflight <- .wb_operation_pack_v2_preflight(operation, inputs, params,
    registration = registration, transport_inputs = transport_inputs)
  if (abi_v3 || current) preflight <- .wb_operation_pack_v3_genomic_provider_preflight(
    bundle, operation, inputs, preflight)
  .wb_operation_pack_v2_fault("preflighted", transition_id = transition_id)
  source_refs <- attr(inputs, "operation_pack_v3_source_refs") %||% list()
  request_builder <- if (abi_v8) .wb_operation_pack_v8_request else if (abi_v7) .wb_operation_pack_v7_request else if (abi_v5) .wb_operation_pack_v5_request else if (abi_v4) .wb_operation_pack_v4_request else .wb_operation_pack_v3_request
  request <- if (current) .wb_pack_prepare(bundle, registration, operation, inputs, params,
    transition_id, session_id, run_id, generation, preflight, stage, effective_cells) else if (abi_v3) request_builder(bundle,
    registration, operation, inputs, params, transition_id, session_id,
    run_id, generation, preflight, stage, effective_cells, source_refs) else
    .wb_operation_pack_v2_request(bundle, registration, operation, inputs,
      params, transition_id, session_id, run_id, generation, preflight, stage)
  if (abi_v3) {
    schema_assert <- if (abi_v8) .wb_operation_pack_v8_schema_assert else if (abi_v7) .wb_operation_pack_v7_schema_assert else if (abi_v5) .wb_operation_pack_v5_schema_assert else if (abi_v4) .wb_operation_pack_v4_schema_assert else .wb_operation_pack_v3_schema_assert
    request_audit <- if (abi_v8) .wb_operation_pack_v8_request_audit else if (abi_v7) .wb_operation_pack_v7_request_audit else if (abi_v5) .wb_operation_pack_v5_request_audit else if (abi_v4) .wb_operation_pack_v4_request_audit else .wb_operation_pack_v3_request_audit
    schema_assert(request, "request",
      "PYBENCH_CAPABILITY_MISMATCH")
    request_audit(request, registration, operation,
      bundle, inputs, params)
  } else if (!current) {
    .wb_operation_pack_v2_schema_assert(request, "request",
      "PYBENCH_CAPABILITY_MISMATCH")
    .wb_operation_pack_v2_request_audit(request, registration, operation)
  }
  graph_connections <- if (abi_v4) c(.wb_graph_bundle_connections(bundle),
    if (abi_v8) lapply(Filter(Negate(is.null), attr(request, "graph_sources")),
      function(source) source$stage$con) else list()) else list()
  if (abi_v4 && length(request$graph_write_grants)) {
    graph_policy <- .wb_operation_pack_v4_lowest_graph_budgets(lapply(
      request$graph_write_grants, `[[`, "resource_budgets"))
    restore_graph <- .wb_graph_aggregate_connection_budget(graph_connections, graph_policy,
      extra = length(request$graph_write_grants))
    on.exit(restore_graph(), add = TRUE)
  }
  if (!current) .wb_operation_pack_v2_atomic_json(request, file.path(stage, "request.json"))
  if (python_backend) {
    staged_inputs <- attr(request, "operation_pack_v2_transport_inputs") %||%
      transport_inputs
    if (abi_v3) {
      typed_input_names <- unique(vapply(request$typed_slice_grants %||% list(),
        `[[`, character(1), "input_name"))
      typed_input_names <- unique(c(typed_input_names, vapply(
        request$typed_space_grants %||% list(), `[[`, character(1),
        "input_name")))
      if (abi_v4) typed_input_names <- unique(c(typed_input_names,
        vapply(request$graph_read_grants %||% list(), `[[`, character(1), "input_name")))
      staged_inputs <- staged_inputs[setdiff(names(staged_inputs),
        typed_input_names)]
    }
    .wb_operation_pack_v2_python_stage_inputs(stage, staged_inputs)
  }
  if (!current) .wb_operation_pack_v2_atomic_json(list(schema = "scworkbench.operation_pack.transition_state.v2",
    state = "staged", transition_id = transition_id), file.path(stage, "state.json"))
  .wb_operation_pack_v2_fault("staged", transition_id = transition_id)
  .wb_operation_pack_v2_dynamic_reread(operation, inputs, preflight)
  if (abi_v3 || current) .wb_operation_pack_v3_genomic_provider_assert_current(bundle,
    operation, inputs, preflight)
  if (abi_v3) .wb_operation_pack_v3_registry_reads_assert_current(bundle,
    operation, inputs, params, request, effective_cells, session_id, run_id,
    generation) else if (!current) .wb_operation_pack_v2_registry_reads_assert_current(
      bundle, operation, inputs, params, request$registry_reads %||% list())
  if (abi_v3) .wb_operation_pack_v3_provenance_reads_assert_current(bundle,
    operation, inputs, source_refs, request, params)
  if (abi_v3) .wb_operation_pack_v3_producer_lineage_assert_current(bundle,
    operation, inputs, source_refs, request)
  native_spaces <- if (abi_v3) .wb_operation_pack_v3_native_space_sources_authenticate(
    bundle,request,.native_middle = !python_backend) else character()
  if (abi_v3) .wb_operation_pack_v3_full_space_sources_assert_current(
    bundle, request, native_spaces)
  if (abi_v3) .wb_operation_pack_v3_typed_slice_sources_assert_current(
    bundle, request, native_spaces, .native_middle = !python_backend)
  if (abi_v3) .wb_operation_pack_v3_phase5_sources_assert_current(bundle,
    operation, request, params, inputs)
  if (abi_v3) .wb_operation_pack_v3_g3_sources_assert_current(bundle,
    request)
  if (abi_v3) .wb_operation_pack_v3_g7_sources_assert_current(operation,
    inputs, params, request)
  if (abi_v3) .wb_operation_pack_v3_sscf_source_assert_current(bundle,
    request, inputs, "audit")
  if (abi_v3) .wb_operation_pack_v3_rf_source_assert_current(bundle,
    request, inputs, "audit")
  if (abi_v4) .wb_operation_pack_v4_sources_assert_current(bundle, request, .staged_sources = abi_v8)
  if (abi_v7) .wb_operation_pack_v7_sources_assert_current(bundle,request,inputs)
  if (abi_v5) .wb_operation_pack_v5_sources_assert_current(bundle,request,inputs)
  if (current) .wb_pack_sources_current(bundle, request)
  .wb_operation_pack_v2_fault("before_dispatch", transition_id = transition_id)
  if (python_backend) {
    process_result <- if (abi_v3) .wb_operation_pack_v3_python_dispatch(
      request, registration, stage, bundle = bundle) else .wb_operation_pack_v2_python_dispatch(
        request, registration, stage)
    receipt <- process_result$receipt
    unlink(file.path(stage, "inputs"), recursive = TRUE, force = TRUE)
  } else {
    adapter_inputs <- if (abi_v4) Filter(function(x) !identical(x$kind, "graph"), inputs) else inputs
    adapter <- if (current) .wb_pack_adapter(request, operation, inputs, stage, bundle) else if (abi_v3) .wb_operation_pack_v3_capability_adapter(request,
      operation, adapter_inputs, stage, bundle = bundle,
      registry_read_values = attr(request,
        "operation_pack_v2_registry_read_values") %||% list(),
      provenance_read_values = attr(request,
        "operation_pack_v3_provenance_read_values") %||% list(),
      producer_lineage_values = attr(request,
        "operation_pack_v3_producer_lineage_values") %||% list()) else
      .wb_operation_pack_v2_capability_adapter(request, operation, inputs,
        stage, bundle = bundle, registry_read_values = attr(request,
          "operation_pack_v2_registry_read_values") %||% list())
    if (abi_v3 || current) on.exit(adapter$close_matrix_readers(), add = TRUE)
    if (abi_v5) {
      adapter <- .wb_operation_pack_v5_adapter(adapter, request)
      adapter <- .wb_operation_pack_v5_native_adapter(adapter,request,operation,inputs,bundle,stage)
    }
    if (abi_v7) adapter <- .wb_operation_pack_v7_adapter(adapter,request,operation,inputs,bundle)
    if (abi_v4) adapter <- if (abi_v8) .wb_operation_pack_v8_adapter(adapter, request, bundle, stage) else
      .wb_operation_pack_v4_graph_adapter(adapter, request, bundle, stage)
    if (abi_v4 || (current && length(c(request$graph_read_grants, request$graph_write_grants))))
      on.exit(adapter$consume(), add = TRUE, after = FALSE)
    runner <- registration$runners[[op_name]]
    result <- tryCatch(runner(readers = adapter$readers, writers = adapter$writers,
      params = .wb_operation_pack_v2_deep_copy(params),
      context = if (current) .wb_pack_context(request, inputs) else if (abi_v7 || abi_v5) .wb_operation_pack_v5_context(request) else list(transition_id = transition_id, session_id = session_id, run_id = run_id,
        checkpoint_generation = generation, network_policy = "deny",
        graph_source_axes = if (abi_v4) .wb_operation_pack_v4_graph_source_context(request) else NULL,
        typed_slice_reads = stats::setNames(lapply(
          request$typed_slice_grants %||% list(), function(x) list(
            name = x$name, input_name = x$input_name,
            chunk_axis = x$chunk_axis,
            requested_chunk_size = x$requested_chunk_size,
            call_discipline = x$call_discipline,
            cells = attr(x, "operation_pack_v3_cells"),
            features = attr(x, "operation_pack_v3_features"))), vapply(
              request$typed_slice_grants %||% list(), `[[`, character(1),
              "name")),
        typed_space_reads = stats::setNames(lapply(
          request$typed_space_grants %||% list(), function(x) list(
            name = x$name, input_name = x$input_name, role = x$role,
            requested_chunk_size = x$requested_chunk_size,
            call_discipline = x$call_discipline,
            cells = attr(x, "operation_pack_v3_cells"),
            dimension_count = x$dimension_count)), vapply(
              request$typed_space_grants %||% list(), `[[`, character(1),
              "name")),
        optional_display_axis_groups = lapply(
          request$optional_display_axis_group_grants %||% list(),
          function(grant) {
            key <- paste(as.character(grant$name)[1L],
              as.character(grant$group_key)[1L], sep = "\034")
            value <- attr(request,
              "operation_pack_v3_optional_display_values")[[key]]
            list(name = as.character(grant$name)[1L],
              group_key = as.character(grant$group_key)[1L],
              scope = as.character(grant$scope)[1L],
              display_cells = unname(as.character(
                value$display$cell_id %||% character())),
              endpoint_roles = unname(vapply(grant$endpoint_axes %||%
                list(), function(axis) as.character(axis$role)[1L],
                character(1))))
          }),
        input_ids = stats::setNames(lapply(inputs, function(value) {
          kind <- as.character(value$kind %||% "")[1]
          if (kind == "matrix") as.character(value$matrix_id %||% "")[1]
          else if (kind %in% c("space", "space_2d"))
            as.character(value$space_id %||% "")[1] else NULL
        }), names(inputs)),
        effective_cells = unname(as.character(effective_cells %||%
          .wb_operation_pack_v2_primitive_cells(inputs[[1]]))),
        derived_cell_output_axis_grants = .wb_operation_pack_v2_deep_copy(
          request$derived_cell_output_axis_grants %||% list()),
        standalone_sparse_cell_family_grants =
          .wb_operation_pack_v2_deep_copy(
            request$standalone_sparse_cell_family_grants %||% list()),
        sealed_relation_family_grants = .wb_operation_pack_v2_deep_copy(
          request$sealed_relation_family_grants %||% list()))),
      error = identity)
    if (inherits(result, "error")) {
      adapter$consume()
      if (inherits(result, "wb_operation_pack_v2_error")) stop(result)
      .wb_operation_pack_v2_error("PYBENCH_PROCESS_FAILED",
        paste0("R operation-pack runner failed: ", conditionMessage(result)), "execution")
    }
    typed_slice_usage <- if (abi_v3)
      .wb_operation_pack_v3_typed_slice_usage(adapter, request) else list()
    typed_space_usage <- if (abi_v3)
      .wb_operation_pack_v3_typed_space_usage(adapter, request) else list()
    reader_observation <- if (abi_v3 || current) NULL else .wb_operation_pack_v2_chunk_observation(operation,
        params, adapter$state$reader_calls, inputs)
    registry_read_observations <- .wb_operation_pack_v2_registry_read_observations(
      request, adapter$state$reader_calls)
    provenance_read_observations <- if (abi_v3)
      .wb_operation_pack_v3_provenance_observations(request,
        adapter$state$reader_calls) else list()
    producer_lineage_observations <- if (abi_v3)
      .wb_operation_pack_v3_producer_lineage_observations(request,
        adapter$state$reader_calls) else list()
    model_read_observations <- if (abi_v3)
      .wb_operation_pack_v3_model_read_observations(request,
        adapter$state) else list()
    self_model_read_observations <- if (abi_v3)
      .wb_operation_pack_v3_self_linked_model_read_observations(request,
        adapter$state) else list()
    phase5_usage <- if (abi_v3)
      .wb_operation_pack_v3_phase5_usage(adapter, request) else list()
    graph_read_usage <- if (abi_v4) unname(lapply(adapter$state$graph_cursors,
      function(cursor) cursor$usage())) else NULL
    if (abi_v4) {
      .wb_graph_require(length(graph_read_usage) == length(request$graph_read_grants %||% list()),
        "GRAPH_READER_INCOMPLETE", "One or more graph readers were never consumed.")
      attr(inputs, "operation_pack_v4_graph_read_usage") <- graph_read_usage
    }
    adapter$consume()
    receipt_builder <- if (abi_v8) .wb_operation_pack_v8_receipt else if (abi_v7) .wb_operation_pack_v7_receipt else if (abi_v5) .wb_operation_pack_v5_receipt else if (abi_v4) .wb_operation_pack_v4_receipt else .wb_operation_pack_v3_receipt
    receipt <- if (current) .wb_pack_completion(request, registration, operation,
      adapter$state$writes, adapter) else if (abi_v3) receipt_builder(request,
      registration, operation, adapter$state$writes, preflight, inputs,
      registry_read_observations, provenance_read_observations,
      producer_lineage_reads = producer_lineage_observations,
      typed_slice_usage = typed_slice_usage,
      typed_space_usage = typed_space_usage,
      model_payload_reads = model_read_observations,
      self_linked_model_payload_reads = self_model_read_observations,
      artifact_collection_usage = phase5_usage$artifact_collection_usage,
      named_cell_axis_collection_usage =
        phase5_usage$named_cell_axis_collection_usage,
      optional_display_axis_group_usage =
        phase5_usage$optional_display_axis_group_usage,
      supported_external_state_adoption_state = adapter$state,
      supported_external_state_adoption_attestations = result,
      derived_cell_output_axis_declarations = result$
        derived_cell_output_axis_declarations %||% list(),
      derived_fitted_axis_state = adapter$state,
      standalone_sparse_cell_family_state = adapter$state,
      sealed_relation_family_state = adapter$state) else .wb_operation_pack_v2_receipt(request,
        registration, operation, adapter$state$writes, preflight,
        registry_read_observations)
  }
  .wb_operation_pack_v2_fault("receipt_received", transition_id = transition_id)
  if (abi_v3) {
    schema_assert(receipt, "receipt",
      "PYBENCH_RECEIPT_MISMATCH")
    if (abi_v8) .wb_operation_pack_v8_receipt_audit(receipt, request, registration,
      operation, preflight, graph_read_usage = graph_read_usage) else if (abi_v7) .wb_operation_pack_v7_receipt_audit(receipt, request, registration,
      operation, preflight) else if (abi_v5) .wb_operation_pack_v5_receipt_audit(receipt, request, registration,
      operation, preflight) else if (abi_v4) .wb_operation_pack_v4_receipt_audit(receipt, request, registration,
      operation, preflight, graph_read_usage = if (python_backend)
        process_result$graph_read_usage else graph_read_usage) else
      .wb_operation_pack_v3_receipt_audit(receipt, request, registration,
        operation, preflight)
  } else if (!current) {
    .wb_operation_pack_v2_schema_assert(receipt, "receipt",
      "PYBENCH_RECEIPT_MISMATCH")
    .wb_operation_pack_v2_receipt_audit(receipt, request, registration,
      operation, preflight)
  }
  if (!current && !python_backend) .wb_operation_pack_v2_atomic_json(receipt,
    file.path(stage, "receipt.json"))
  if (!current) .wb_operation_pack_v2_atomic_json(list(schema = "scworkbench.operation_pack.transition_state.v2",
    state = "audited", transition_id = transition_id, receipt_identity = receipt$receipt_identity), file.path(stage, "state.json"))
  if (current) .wb_pack_write_ledger(receipt$ledger, stage)
  .wb_operation_pack_v2_fault("audited", transition_id = transition_id)
  if (python_backend) {
    if (abi_v3) .wb_operation_pack_v3_python_audit(stage, request, receipt, graph_connections) else
      .wb_operation_pack_v2_python_audit(stage, request, receipt)
  } else if (!current) {
    inventory <- list.files(stage, recursive = TRUE, all.files = TRUE,
      include.dirs = FALSE, no.. = TRUE)
    registry_names <- names(attr(request,
      "operation_pack_v2_registry_read_values") %||% list())
    registry_payloads <- if (length(registry_names)) paste0(
      "registry_reads/", registry_names, "/payload.json") else character()
    provenance_names <- names(attr(request,
      "operation_pack_v3_provenance_read_values") %||% list())
    provenance_payloads <- if (length(provenance_names)) paste0(
      "provenance_reads/", provenance_names, "/payload.json") else character()
    typed_slice_axes <- unlist(lapply(request$typed_slice_grants %||% list(),
      function(x) c(x$cells_axis$relative_path,
        x$features_axis$relative_path)), use.names = FALSE)
    typed_space_axes <- vapply(request$typed_space_grants %||% list(),
      function(x) as.character(x$cells_axis$relative_path)[1], character(1))
    typed_slice_sources <- vapply(Filter(function(x) identical(
      x$source_reference$source_kind, "in_memory_selected_projection"),
      request$typed_slice_grants %||% list()), function(x)
        sub("^private_projection:", "typed_slice_sources/",
          paste0(x$source_reference$input_reference, "/matrix.mtx")),
        character(1))
    model_read_files <- unlist(lapply(request$model_payload_grants %||%
      list(), function(grant) c(vapply(grant$tree_manifest$entries,
        function(entry) file.path(grant$relative_root, entry$path),
        character(1)))), use.names = FALSE)
    self_model_read_files <- unlist(lapply(
      request$self_linked_model_payload_grants %||% list(), function(grant)
        vapply(grant$tree_manifest$entries, function(entry)
          file.path(grant$relative_root, entry$path), character(1))),
      use.names = FALSE)
    artifact_collection_files <- unlist(lapply(
      request$artifact_collection_grants %||% list(), function(grant)
        unlist(lapply(grant$items, function(item) unlist(lapply(
          item$references, function(ref) paste0(
            "artifact_collection_reads/", grant$name, "/",
            item$resolved_ordinal, "/", ref$slot,
            c("/payload.rds", "/ancestry.json"))), use.names = FALSE)),
          use.names = FALSE)), use.names = FALSE)
    named_axis_files <- unlist(lapply(
      request$named_cell_axis_collection_grants %||% list(), function(grant)
        vapply(grant$axes, function(axis) paste0("named_cell_axis_reads/",
          grant$name, "/", axis$ordinal, "/payload.json"), character(1))),
      use.names = FALSE)
    optional_display_files <- unlist(lapply(seq_along(
      request$optional_display_axis_group_grants %||% list()), function(i) {
        grant <- request$optional_display_axis_group_grants[[i]]
        c(paste0("optional_display_axis_groups/", grant$name, "/", i,
          "/display.rds"), vapply(seq_along(grant$endpoint_axes), function(j)
            paste0("optional_display_axis_groups/", grant$name, "/", i,
              "/endpoint_", j, ".json"), character(1)))
      }), use.names = FALSE)
    adoption_files <- unlist(lapply(
      request$supported_external_state_adoption_grants %||% list(),
      function(grant) vapply(grant$candidate_snapshot$tree_manifest$entries,
        function(entry) file.path(grant$candidate_snapshot$relative_root,
          entry$path), character(1))), use.names = FALSE)
    written_payloads <- unlist(lapply(names(adapter$state$writes), function(name) {
      write <- adapter$state$writes[[name]]
      paste0("outputs/", name, if (abi_v4 && !is.null(write$graph_observation))
        c("/payload.json", "/graph.parts.ndjson") else "/payload.rds")
    }), use.names = FALSE)
    expected_inventory <- sort(c("request.json", "receipt.json", "state.json",
      written_payloads,
      registry_payloads, provenance_payloads, typed_slice_axes,
      typed_space_axes,
      typed_slice_sources, model_read_files, self_model_read_files,
      adoption_files,
      artifact_collection_files, named_axis_files, optional_display_files),
      method = "radix")
    fragment_roots <- paste0("outputs/", names(Filter(function(x)
      !is.null(x$value$fragment_manifest), adapter$state$writes)),
      "/fragments/")
    model_roots <- paste0("outputs/", names(Filter(function(x)
      !is.null(x$tree_manifest), adapter$state$writes)), "/model_tree/")
    intake_roots <- if (abi_v5) vapply(Filter(function(x)
      identical(x$descriptor$source_reference$source_kind, "owned_intake"),request$inputs),
      function(x) paste0(x$descriptor$source_reference$reference,"/"),character(1)) else character()
    allowed_dynamic <- if (length(c(fragment_roots, model_roots,intake_roots)))
      vapply(inventory, function(path) any(startsWith(path,
        c(fragment_roots, model_roots,intake_roots))), logical(1)) else
        rep(FALSE, length(inventory))
    observed_fixed <- sort(inventory[!allowed_dynamic], method = "radix")
    if (!identical(observed_fixed, expected_inventory)) .wb_operation_pack_v2_error(
      "PYBENCH_OUT_OF_SCOPE_MUTATION", "Private stage contains undeclared files.", "audit",
      unexpected = setdiff(observed_fixed, expected_inventory))
  }
  if (abi_v3 || current) .wb_operation_pack_v3_genomic_provider_assert_current(bundle,
    operation, inputs, preflight)
  if (abi_v3) .wb_operation_pack_v3_registry_reads_assert_current(bundle,
    operation, inputs, params, request, effective_cells, session_id, run_id,
    generation)
  if (abi_v3) .wb_operation_pack_v3_provenance_reads_assert_current(bundle,
    operation, inputs, source_refs, request, params)
  if (abi_v3) .wb_operation_pack_v3_producer_lineage_assert_current(bundle,
    operation, inputs, source_refs, request)
  native_spaces <- if (abi_v3) .wb_operation_pack_v3_native_space_sources_authenticate(
    bundle,request) else character()
  if (abi_v3) .wb_operation_pack_v3_full_space_sources_assert_current(
    bundle, request, native_spaces)
  if (abi_v3) .wb_operation_pack_v3_typed_slice_sources_assert_current(
    bundle, request, native_spaces)
  if (abi_v3) .wb_operation_pack_v3_phase5_sources_assert_current(bundle,
    operation, request, params, inputs)
  if (abi_v3) .wb_operation_pack_v3_g3_sources_assert_current(bundle,
    request)
  if (abi_v3) .wb_operation_pack_v3_g7_sources_assert_current(operation,
    inputs, params, request)
  if (abi_v3) .wb_operation_pack_v3_sscf_source_assert_current(bundle,
    request, inputs, "publication")
  if (abi_v3) .wb_operation_pack_v3_rf_source_assert_current(bundle,
    request, inputs, "publication")
  if (abi_v4) .wb_operation_pack_v4_sources_assert_current(bundle, request, .staged_sources = abi_v8)
  if (abi_v7) .wb_operation_pack_v7_sources_assert_current(bundle,request,inputs)
  if (abi_v5) .wb_operation_pack_v5_sources_assert_current(bundle,request,inputs)
  if (current) .wb_pack_sources_current(bundle, request)
  .wb_operation_pack_v2_fault("before_publication", transition_id = transition_id)
  moved <- try(file.rename(stage, final), silent = TRUE)
  if (!isTRUE(moved) || !dir.exists(final)) .wb_operation_pack_v2_error("PYBENCH_PUBLICATION_FAILED",
    "Atomic transition-directory publication failed.", "publication")
  if (!current) .wb_operation_pack_v2_atomic_json(list(schema = "scworkbench.operation_pack.transition_state.v2",
    state = "published", transition_id = transition_id, receipt_identity = receipt$receipt_identity), file.path(final, "state.json"))
  if (current) .wb_pack_write_ledger(receipt$ledger, final)
  .wb_operation_pack_v2_fault("published", transition_id = transition_id)
  # The native ordinary writer already validated semantics and sealed its exact
  # RDS bytes. Verify those bytes at the final path, without decoding/hashing the
  # same semantic object again. Special manifests (matrix/model/graph) and
  # registry requests have different byte closures and retain the full path.
  direct_rds_names <- .wb_operation_pack_v2_direct_rds_names(receipt,
    python_backend, abi_v4)
  graph_return_stages <- list()
  on.exit(if (!published) for (owned_stage in graph_return_stages)
    .wb_graph_stage_discard(owned_stage), add = TRUE)
  retain_fresh_graph <- abi_v4 && !python_backend &&
    length(request$graph_write_grants %||% list()) == 1L
  reopen <- if (current) .wb_operation_pack_record_validate(final, load_payloads = TRUE) else .wb_operation_pack_record_validate(final,
    load_payloads = TRUE, fresh_rds_outputs = direct_rds_names,
    graph_connections = graph_connections,
    .retain_graph_payload = retain_fresh_graph,
    .expected_graph_identities = if (retain_fresh_graph)
      list(request = request$request_identity, receipt = receipt$receipt_identity) else NULL)
  if (!isTRUE(reopen$ok)) .wb_operation_pack_v2_error("PYBENCH_REOPEN_VALIDATION_FAILED",
    paste0("Fresh transition reopen failed: ", reopen$code,
      if (!is.null(reopen$output)) paste0(" (", reopen$output, ")") else ""), "reopen")
  if (current) graph_return_stages <- lapply(Filter(function(x) x$kind == "graph",
    reopen$retained_payloads), function(x) attr(x, "graph_stage", exact = TRUE))
  if (!is.null(reopen$graph_handoff))
    graph_return_stages[[1L]] <- reopen$graph_handoff$stage
  .wb_operation_pack_v2_fault("before_reopened", transition_id = transition_id)
  if (!current) .wb_operation_pack_v2_atomic_json(list(schema = "scworkbench.operation_pack.transition_state.v2",
    state = "reopened", transition_id = transition_id, receipt_identity = receipt$receipt_identity), file.path(final, "state.json"))
  if (current) .wb_pack_write_ledger(receipt$ledger, final, "complete")
  .wb_operation_pack_v2_fault("reopened", transition_id = transition_id)
  values <- if (current) reopen$retained_payloads else stats::setNames(lapply(receipt$outputs %||% list(), function(item) {
    if (abi_v4 && identical(item$descriptor$kind, "graph")) {
      value <- .wb_operation_pack_v4_graph_output_value(final, item, receipt, request,
        connections = c(graph_connections, lapply(graph_return_stages, function(stage) stage$con)),
        cache_slots = length(request$graph_write_grants) - length(graph_return_stages),
        .validated_handoff = reopen$graph_handoff %||% NULL)
      if (is.null(reopen$graph_handoff))
        graph_return_stages[[length(graph_return_stages) + 1L]] <<-
          attr(value, "graph_stage", exact = TRUE)
      return(value)
    }
    if (python_backend) {
      raw <- jsonlite::read_json(file.path(final, "outputs", item$name,
        "payload.json"), simplifyVector = FALSE)
      .wb_operation_pack_v2_python_to_primitive(raw, item$descriptor)
    } else readRDS(file.path(final, "outputs", item$name, "payload.rds"))
  }), vapply(receipt$outputs %||% list(), `[[`, character(1), "name"))
  registry_values <- stats::setNames(lapply(receipt$registry_requests %||%
      list(), function(item) {
    if (python_backend) {
      jsonlite::read_json(file.path(final, "registry_requests", item$name,
        "payload.json"), simplifyVector = FALSE)
    } else readRDS(file.path(final, "outputs", item$name, "payload.rds"))
  }), vapply(receipt$registry_requests %||% list(), `[[`, character(1),
    "name"))
  result <- list(transition_id = transition_id, request = request, receipt = receipt,
    outputs = values, registry_requests = receipt$registry_requests %||% list(),
    registry_request_values = registry_values,
    runtime_sidecar = if (python_backend) process_result$sidecar else NULL,
    reader_observation = if (python_backend) {
      process_result$reader_observation
    } else reader_observation,
    state = "reopened", path = final)
  if (abi_v3 || current) result <- .wb_operation_pack_v3_publish_materializations(bundle,
    result, operation)
  if (abi_v7 || current) result <- .wb_operation_pack_v7_materialized_outputs(bundle, result)
  published <- TRUE
  result
}
