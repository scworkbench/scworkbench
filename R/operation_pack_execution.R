# Shared staging, execution and atomic publication owner.

.wb_operation_pack_execute <- function(bundle, op_name, inputs, params = list(), session_id = NULL, run_id = NULL, checkpoint_generation = "ephemeral",
    effective_cells = NULL) {
    .wb_assert_bundle_writable(bundle, "operation-pack v2 transition")
    op_name <- as.character(op_name)[1]
    record <- .wb_operation_pack_registry$operations[[op_name]]
    if (is.null(record))
        .wb_operation_pack_v2_error("OPERATION_PACK_REQUIRED", paste0("Exact operation pack required for '", op_name, "'."),
            "resolution")
    registration <- .wb_operation_pack_registry$packs[[record$namespace]]$registration
    if (!inherits(registration, "wb_operation_pack_registration_current"))
        .wb_operation_pack_v2_error("OPERATION_PACK_INCOMPATIBLE", "Only the current R registration is executable.", "resolution")
    operation <- record$definition$current_definition
    declarations <- stats::setNames(operation$inputs, vapply(operation$inputs, `[[`, character(1), "name"))
    required <- vapply(operation$inputs, function(x) isTRUE(x$required), logical(1))
    required_names <- vapply(operation$inputs[required], `[[`, character(1), "name")
    if (!is.list(inputs) || (length(inputs) && is.null(names(inputs))) || !all(required_names %in% names(inputs)) || any(!names(inputs) %in%
        names(declarations)) || anyDuplicated(names(inputs))) {
        .wb_operation_pack_v2_error("PYBENCH_INPUT_IDENTITY_MISMATCH", "Resolved input closure does not match the manifest.",
            "resolution")
    }
    for (name in names(inputs)) .wb_assert_kind(inputs[[name]], declarations[[name]]$kind, where = paste0(" for ABI v2 input '",
        name, "'"))
    operation$inputs <- Filter(function(input) input$name %in% names(inputs), operation$inputs)
    params_result <- .wb_json_schema_validate_2020(params, operation$params_schema)
    if (!isTRUE(params_result$ok))
        .wb_operation_pack_v2_error("PYBENCH_INPUT_IDENTITY_MISMATCH", paste0("Parameters fail the admitted schema at ",
            params_result$path, ": ", params_result$message), "resolution")
    for (binding in operation$parameter_bindings %||% list()) {
        if (identical(as.character(binding$policy)[1], "feature_ids_or_all_v1") && is.null(params[[as.character(binding$parameter)[1]]])) {
            params[[as.character(binding$parameter)[1]]] <- unname(as.list(as.character(inputs[[as.character(binding$input)[1]]]$feature_id %||%
                character())))
        }
    }
    transition_id <- .wb_allocate_identifier("transition_", 16L, purpose = "operation-pack v2 transition")
    session_id <- as.character(session_id %||% .wb_allocate_identifier("session_", 12L, purpose = "operation-pack v2 session"))[1]
    run_id <- as.character(run_id %||% .wb_allocate_identifier("run_", 12L, purpose = "operation-pack v2 run"))[1]
    generation <- as.character(checkpoint_generation)[1]
    .wb_stage_require_new_transition(bundle, transition_id, run_id)
    pending_root <- .wb_operation_pack_v2_pending_root(bundle)
    dir.create(pending_root, recursive = TRUE, showWarnings = FALSE)
    stage <- file.path(pending_root, .wb_operation_pack_v2_safe_component(transition_id, "transition_id"))
    final <- file.path(.wb_operation_pack_v2_store(bundle), basename(stage))
    if (dir.exists(stage) || dir.exists(final))
        .wb_operation_pack_v2_error("PYBENCH_STALE_STAGING_IDENTITY", "Transition identifier already exists.", "staging")
    dir.create(stage, recursive = TRUE, showWarnings = FALSE)
    moved <- published <- FALSE
    on.exit({
        if (dir.exists(stage)) unlink(stage, recursive = TRUE, force = TRUE)
        if (isTRUE(moved) && !published && dir.exists(final)) unlink(final, recursive = TRUE, force = TRUE)
        .wb_operation_pack_v2_cleanup_empty(bundle)
    }, add = TRUE)
    .wb_operation_pack_v2_fault("resolved", transition_id = transition_id)
    preflight <- .wb_operation_pack_v2_preflight(operation, inputs, params, registration = registration)
    preflight <- .wb_operation_pack_v3_genomic_provider_preflight(bundle, operation, inputs, preflight)
    .wb_operation_pack_v2_fault("preflighted", transition_id = transition_id)
    request <- .wb_pack_prepare(bundle, registration, operation, inputs, params, transition_id, session_id, run_id, generation,
        preflight, stage, effective_cells)
    if (length(operation$supported_external_state_adoptions))
        request <- .wb_external_bind(request, operation, inputs, session_id)
    .wb_operation_pack_v2_fault("staged", transition_id = transition_id)
    .wb_operation_pack_v2_dynamic_reread(operation, inputs, preflight)
    .wb_operation_pack_v3_genomic_provider_assert_current(bundle, operation, inputs, preflight)
    .wb_pack_sources_current(bundle, request)
    .wb_pack_assert_space_reads(bundle, request)
    .wb_operation_pack_v2_fault("before_dispatch", transition_id = transition_id)
    adapter <- .wb_pack_adapter(request, operation, inputs, stage, bundle)
    on.exit(adapter$close_matrix_readers(), add = TRUE)
    if ((length(c(request$graph_read_grants, request$graph_write_grants))))
        on.exit(adapter$consume(), add = TRUE, after = FALSE)
    if (length(request$supported_external_state_adoption_grants)) {
        grant <- request$supported_external_state_adoption_grants[[1L]]
        adapter$readers[[grant$name]] <- grant$reader
        on.exit(grant$close(), add = TRUE)
    }
    runner <- registration$runners[[op_name]]
    result <- tryCatch(runner(readers = adapter$readers, writers = adapter$writers, params = .wb_pack_runner_params(request, operation),
        context = .wb_pack_context(request, inputs)), error = identity,
        finally = .wb_matrix_progress_clear(adapter$state))
    if (inherits(result, "error")) {
        adapter$consume()
        if (inherits(result, "wb_operation_pack_v2_error"))
            stop(result)
        .wb_operation_pack_v2_error("PYBENCH_PROCESS_FAILED", paste0("R operation-pack runner failed: ", conditionMessage(result)),
            "execution")
    }
    adapter$consume()
    receipt <- .wb_pack_completion(request, registration, operation, adapter$state$writes, adapter)
    .wb_operation_pack_v2_fault("receipt_received", transition_id = transition_id)
    .wb_pack_write_ledger(receipt$ledger, stage)
    .wb_operation_pack_v2_fault("audited", transition_id = transition_id)
    .wb_operation_pack_v3_genomic_provider_assert_current(bundle, operation, inputs, preflight)
    .wb_pack_sources_current(bundle, request, final_publication = TRUE)
    .wb_pack_assert_space_reads(bundle, request, final = TRUE)
    .wb_operation_pack_v2_fault("before_publication", transition_id = transition_id)
    .wb_stage_require_new_transition(bundle, transition_id, run_id)
    if (file.exists(final))
        .wb_operation_pack_v2_error("PYBENCH_STALE_STAGING_IDENTITY", "Transition identifier already exists.", "publication")
    moved <- try(file.rename(stage, final), silent = TRUE)
    if (!isTRUE(moved) || !dir.exists(final))
        .wb_operation_pack_v2_error("PYBENCH_PUBLICATION_FAILED", "Atomic transition-directory publication failed.", "publication")
    .wb_pack_write_ledger(receipt$ledger, final)
    .wb_operation_pack_v2_fault("published", transition_id = transition_id)
    graph_return_stages <- list()
    on.exit(if (!published) for (owned_stage in graph_return_stages) .wb_graph_stage_discard(owned_stage), add = TRUE)
    reopen <- .wb_operation_pack_record_validate(final, load_payloads = TRUE,
        .graph_connections = .wb_graph_bundle_connections(bundle))
    if (!isTRUE(reopen$ok))
        .wb_operation_pack_v2_error("PYBENCH_REOPEN_VALIDATION_FAILED", paste0("Fresh transition reopen failed: ", reopen$code,
            if (!is.null(reopen$output))
                paste0(" (", reopen$output, ")")
            else ""), "reopen")
    graph_return_stages <- lapply(Filter(function(x) x$kind == "graph", reopen$retained_payloads), function(x) attr(x, "graph_stage",
        exact = TRUE))
    if (length(graph_return_stages)) {
        for (owned_stage in graph_return_stages) .wb_operation_pack_v8_stage_readonly(owned_stage)
        guards <- lapply(graph_return_stages, .wb_pack_graph_return_guard)
        files <- .wb_pack_graph_record_files(final, reopen$ledger$outputs)
    }
    .wb_operation_pack_v2_fault("before_reopened", transition_id = transition_id)
    .wb_pack_write_ledger(receipt$ledger, final, "complete")
    .wb_operation_pack_v2_fault("reopened", transition_id = transition_id)
    if (length(graph_return_stages)) {
        expected <- reopen$ledger
        expected$completion <- "complete"
        actual <- jsonlite::read_json(file.path(final, "invocation.json"))
        .wb_graph_require(identical(actual, expected) &&
            identical(guards, lapply(graph_return_stages, .wb_pack_graph_return_guard)) &&
            identical(files, .wb_pack_graph_record_files(final, expected$outputs)),
            "GRAPH_PAYLOAD_INVALID", "Graph stage or invocation changed during completion.")
    }
    values <- reopen$retained_payloads
    registry_values <- stats::setNames(lapply(receipt$registry_requests %||% list(), function(item) {
        readRDS(file.path(final, "outputs", item$name, "payload.rds"))
    }), vapply(receipt$registry_requests %||% list(), `[[`, character(1), "name"))
    result <- list(transition_id = transition_id, request = request, receipt = receipt, outputs = values, registry_requests = receipt$registry_requests %||%
        list(), registry_request_values = registry_values, state = "reopened", path = final)
    result <- .wb_operation_pack_v3_publish_materializations(bundle, result, operation)
    result <- .wb_operation_pack_v7_materialized_outputs(bundle, result)
    published <- TRUE
    result
}
