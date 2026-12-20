# A completed staged invocation is a producer occurrence, not a durability
# claim. Only the core-issued selected run/output binding locates this record.
.wb_completed_invocation_source <- function(bundle, name, value = NULL,
                                            table_preflight = NULL) {
  binding <- bundle$pybench_session_binding$source_runs[[name]]
  if (is.null(binding)) return(NULL)
  fail <- function(message) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH", message, "resolution")
  if (!identical(binding$source_schema, "scworkbench.operation_pack.current") ||
      !identical(binding$session_id, bundle$pybench_session_binding$session_id))
    fail("Selected staged producer is outside the current native invocation scope.")
  path <- .wb_pack_call_path(bundle, binding$run_id)
  path <- .wb_bundle_path_require(bundle, substring(path, nchar(bundle$dir) + 2L),
    expected_type = "directory", purpose = "completed selected producer")
  # Only an observation-table preflight may share the completed record across
  # siblings. Execution validates afresh. Each candidate still needs its own
  # ledger binding, kind and exact payload identity checks below.
  share <- is.environment(table_preflight) && identical(value$kind, "obs_table")
  checked <- if (share && identical(path, table_preflight$path)) table_preflight$record
  if (is.null(checked)) {
    committed <- .wb_pack_published_primitive(bundle, binding$run_id)$committed
    checked <- .wb_operation_pack_record_validate(path, load_payloads = TRUE,
      bundle = if (isTRUE(committed)) bundle else NULL)
  }
  # Validation may open graph siblings even when the selected source is a
  # table/model. Keep only requested graph ownership; unused readers must close.
  keep <- if (share) character() else binding$output
  for (sibling in setdiff(names(checked$retained_payloads), keep)) {
    if (identical(checked$retained_payloads[[sibling]]$kind, "graph")) {
      stage <- attr(checked$retained_payloads[[sibling]], "graph_stage", exact = TRUE)
      if (is.environment(stage)) .wb_graph_stage_discard(stage)
      checked$retained_payloads[[sibling]] <- NULL
    }
  }
  ledger <- checked$ledger
  output <- Filter(function(x) identical(x$name, binding$output), ledger$outputs %||% list())
  if (!isTRUE(checked$ok) || !identical(ledger$completion, "complete") ||
      !identical(ledger$run_id, binding$run_id) ||
      !identical(ledger$operation, binding$operation) || length(output) != 1L ||
      !.wb_pack_call_matches(ledger, binding$operation, binding$params,
        binding$source_pack, binding$inputs))
    fail("Selected staged producer is not its exact completed native output.")
  expected <- checked$retained_payloads[[binding$output]]
  if (is.null(expected)) fail("Selected completed producer output is unavailable.")
  if (is.null(value)) value <- expected
  if (!.wb_is_primitive(value) || !identical(output[[1L]]$kind, value$kind))
    fail("Selected staged producer is not its exact completed native output kind.")
  if (value$kind %in% c("space", "space_2d")) {
    if (!identical(value$space_id, expected$space_id))
      fail("Selected staged space differs from its completed producer output.")
    .wb_completed_space_association(bundle, expected)
  } else {
    actual_identity <- .wb_prov_payload_identity(bundle, value, staging_bundle = bundle$staging_source_bundle)
    expected_identity <- .wb_prov_payload_identity(bundle, expected, staging_bundle = bundle$staging_source_bundle)
    if (!identical(actual_identity$content_sha256, expected_identity$content_sha256) ||
        !identical(actual_identity$content_identity_scheme, expected_identity$content_identity_scheme))
      fail("Selected staged primitive differs from its completed producer content.")
    if (value$kind == "model_ref") {
      fields <- c("engine", "model_type", "model_space_id", "in_space_id",
        "model_primary_path", "model_tree_manifest", "model_payload_manifest_identity",
        "model_source_linkage", "model_linkage")
      if (!all(vapply(fields, function(field) identical(value[[field]], expected[[field]]), logical(1))) ||
          !identical(.wb_operation_pack_v3_model_tree_source(bundle, value,
            value$engine, value$model_type)$root,
            .wb_operation_pack_v3_model_tree_source(bundle, expected,
              expected$engine, expected$model_type)$root))
        fail("Selected staged model differs from its exact producer tree or linkage.")
    }
  }
  if (share) {
    table_preflight$path <- path
    table_preflight$record <- checked
  }
  list(binding = binding, path = path, ledger = ledger,
    output = output[[1L]], values = checked$retained_payloads,
    receipt_identity = .wb_operation_pack_v3_phase5_payload_manifest(
      file.path(path, "invocation.json"), "invocation.json"))
}

# The sealed native space output contains the actual emitted coordinates.
# Compare bounded reads from the current registered space to those coordinates;
# registry hashes or equal dimensions alone cannot establish sibling authority.
.wb_completed_space_association <- function(bundle, expected) {
  fail <- function() .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Completed producer space differs from its actual fitted output.", "resolution")
  plan <- .wb_space_payload_reader(bundle, expected$space_id)
  on.exit(plan$close(), add = TRUE)
  values <- expected$values
  # The typed reader has dim1/dim2 display aliases for two-dimensional spaces.
  # Producer component labels are the independently authenticated physical axis.
  labels <- as.character(jsonlite::fromJSON(plan$.authority()$registry$dim_labels_json[[1L]]))
  if (!is.matrix(values) || !identical(plan$cells, expected$cell_id) ||
      !identical(labels, colnames(values)) ||
      !identical(as.integer(dim(values)), plan$dimensions)) fail()
  width <- max(1L, min(128L, floor(1048576 / max(1L, ncol(values)))))
  for (start in seq.int(1L, nrow(values), by = width)) {
    rows <- seq.int(start, min(nrow(values), start + width - 1L))
    observed <- plan$read(plan$cells[rows])
    if (!identical(as.integer(dim(observed)), c(length(rows), ncol(values))) ||
        !identical(as.double(observed), as.double(values[rows, , drop = FALSE]))) fail()
  }
  plan$guard()
  identity <- .wb_prov_payload_identity(bundle, wb_prim_space(expected$space_id))
  content <- list(scheme = identity$content_identity_scheme, sha256 = identity$content_sha256)
  list(kind = "space", source_id = expected$space_id,
    source_content_identity = content, current_content_identity = content, status = "current")
}

.wb_completed_producer_reference <- function(bundle, name, value, source_scope_identity) {
  source <- .wb_completed_invocation_source(bundle, name, value)
  if (is.null(source)) return(NULL)
  spaces <- Filter(function(x) x$kind %in% c("space", "space_2d"), source$values)
  list(status = "verified_staged", artifact_id = NULL,
    producer_occurrence = list(source_run_id = source$ledger$run_id,
      source_transition_id = basename(source$path),
      source_session_id = source$binding$session_id),
    output_role = source$output$name,
    content_identity = .wb_pack_primitive_source(bundle, name, value)$content_identity,
    source_run_identity = NULL, source_receipt_identity = source$receipt_identity,
    source_scope_identity = source_scope_identity,
    source_associations = lapply(spaces, function(x) .wb_completed_space_association(bundle, x)))
}

.wb_selected_completed_source <- function(bundle, name, value, ref, input_record) {
  staged <- .wb_completed_invocation_source(bundle, name, value)
  if (!is.null(staged)) return(staged)
  ancestry <- .wb_operation_pack_v3_artifact_ancestry(bundle,
    list(name = name, input = name), input_record, ref)
  if (is.null(ancestry)) .wb_operation_pack_v3_lineage_fail(
    "Selected producer has neither a completed session binding nor an authenticated retained artifact.")
  run <- DBI::dbGetQuery(bundle$con,
    "SELECT * FROM prov_runs WHERE snapshot_id=? AND run_id=?;",
    params = list(ancestry$source_snapshot_id, ancestry$source_run_id))
  if (nrow(run) != 1L) .wb_operation_pack_v3_lineage_fail("Retained native producer run is absent or ambiguous.")
  hash <- .wb_prov_run_hash(run$op_name[[1L]], run$params_json[[1L]], run$inputs_json[[1L]],
    run$symbolic_inputs_json[[1L]], run$execution_inputs_json[[1L]])
  if (!identical(hash, run$run_hash[[1L]]) || !identical(ancestry$source_run_identity,
      list(scheme = run$run_hash_scheme[[1L]], sha256 = hash)))
    .wb_operation_pack_v3_lineage_fail("Retained producer run differs from its actual recorded inputs.")
  path <- .wb_pack_call_path(bundle, ancestry$source_run_id)
  checked <- .wb_operation_pack_record_validate(path, load_payloads = TRUE, bundle = bundle)
  outputs <- Filter(function(x) identical(x$name, ancestry$source_output_name), checked$ledger$outputs)
  if (!isTRUE(checked$ok) || !identical(checked$ledger$completion, "complete") ||
      length(outputs) != 1L || !identical(outputs[[1L]]$kind, value$kind))
    .wb_operation_pack_v3_lineage_fail("Retained producer differs from its actual completed native output.")
  list(path = path, ledger = checked$ledger, output = outputs[[1L]],
    values = checked$retained_payloads, ancestry = ancestry,
    receipt_identity = .wb_operation_pack_v3_phase5_payload_manifest(
      file.path(path, "invocation.json"), "invocation.json"))
}

.wb_completed_producer_lineage <- function(bundle, declaration, inputs,
    source_refs, input_records, source_state_identity) {
  model_name <- declaration$model_input;summary_name <- declaration$summary_input
  query_name <- declaration$query_space_input;fitted_name <- declaration$fitted_space_input
  model <- inputs[[model_name]];query <- inputs[[query_name]];fitted <- inputs[[fitted_name]]
  model_source <- .wb_selected_completed_source(bundle, model_name, model,
    source_refs[[model_name]], input_records[[model_name]])
  summary_source <- .wb_selected_completed_source(bundle, summary_name, inputs[[summary_name]],
    source_refs[[summary_name]], input_records[[summary_name]])
  query_source <- .wb_completed_invocation_source(bundle, query_name, query)
  if (is.null(query_source)) {
    outputs <- Filter(function(x) identical(x$kind, "space") &&
      identical(x$space_id, query$space_id), summary_source$ledger$outputs)
    producer <- .wb_certificate_producer(bundle$con, "space", query$space_id)
    if (length(outputs) != 1L || !identical(producer$status, "available") ||
        !identical(producer$run_id, summary_source$ledger$run_id) ||
        !identical(producer$output$output_name, outputs[[1L]]$name))
      .wb_operation_pack_v3_lineage_fail("Retained query space differs from its exact summary producer.")
    .wb_operation_pack_v3_full_space_assert_current(bundle, query$space_id,
      expected_provenance_identity = .wb_operation_pack_v3_lineage_identity(producer$output))
    query_source <- summary_source
    query_source$output <- outputs[[1L]]
  }
  if (is.null(query_source) || !identical(query_source$path, summary_source$path) ||
      !identical(query_source$ledger$run_id, summary_source$ledger$run_id) ||
      !identical(query_source$receipt_identity, summary_source$receipt_identity) ||
      !identical(as.character(query$kind), "space") ||
      !identical(as.character(fitted$kind), "space"))
    .wb_operation_pack_v3_lineage_fail("Query space and summary are not siblings of the same completed producer.")
  fitted_id <- as.character(model$model_space_id %||% model$space_id)[1]
  spaces <- Filter(function(x) identical(x$kind, "space") &&
    identical(x$space_id, fitted_id), model_source$values)
  if (!identical(fitted$space_id, fitted_id) || length(spaces) != 1L)
    .wb_operation_pack_v3_lineage_fail("Model and fitted reference are not exact completed producer siblings.")
  if (is.null(model_source$ancestry)) .wb_completed_space_association(bundle, spaces[[1L]]) else
    .wb_operation_pack_v3_matrix_model_fitted_space_recheck(bundle, model$artifact_id,
      model$model_source_linkage %||% model$model_linkage)
  facts <- Filter(function(x) identical(x$kind, "model_ref"), summary_source$ledger$inputs)
  if (length(facts) != 1L) .wb_operation_pack_v3_lineage_fail(
    "Projection producer does not have one actual selected model input.")
  consumed <- facts[[1L]]$source
  occurrence <- consumed$producer_occurrence
  observed <- .wb_prov_payload_identity(bundle, model, staging_bundle = bundle$staging_source_bundle)
  if (!identical(occurrence$run_id, model_source$ledger$run_id) ||
      !identical(occurrence$output, model_source$output$name) ||
      !identical(consumed$content_identity, list(scheme = observed$content_identity_scheme,
        sha256 = observed$content_sha256)))
    .wb_operation_pack_v3_lineage_fail("Projection did not consume this exact completed model occurrence and content.")
  consumed_artifact <- if (is.character(consumed$reference) &&
      startsWith(consumed$reference, "artifact:")) sub("^artifact:", "", consumed$reference) else NULL
  if (!is.null(consumed_artifact)) {
    selected <- model_source$ancestry$artifact_id
    if (is.null(selected) || !identical(consumed_artifact, selected) ||
        !identical(occurrence$snapshot_id, model_source$ancestry$source_snapshot_id))
      .wb_operation_pack_v3_lineage_fail("Projection retained model reference differs from its genuine artifact occurrence.")
  }
  snapshot <- summary_source$ancestry$source_snapshot_id
  model_snapshot <- model_source$ancestry$source_snapshot_id
  model_occurrence <- list(run_id = model_source$ledger$run_id,
    output = model_source$output$name, snapshot_id = model_snapshot)
  value <- list(schema = "scworkbench.operation_pack.producer_lineage_grant.v1",
    name = declaration$name, reader = "read_producer_transition_lineage",
    source_mode = "completed_staged_or_retained_producer_v1",
    source_snapshot_id = snapshot, source_run_id = summary_source$ledger$run_id,
    source_op_name = summary_source$ledger$operation,
    source_run_identity = summary_source$ancestry$source_run_identity,
    source_receipt_identity = summary_source$receipt_identity,
    query_space = list(space_id = query$space_id, source_output_name = query_source$output$name,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(input_records[[query_name]]$descriptor_identity),
      content_identity = input_records[[query_name]]$content_identity),
    projection_summary = list(artifact_id = summary_source$ancestry$artifact_id,
      source_output_name = summary_source$output$name,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(input_records[[summary_name]]$descriptor_identity),
      content_identity = input_records[[summary_name]]$content_identity,
      consumed_model_occurrence = model_occurrence,
      consumed_model_artifact_id = consumed_artifact),
    model = list(artifact_id = model_source$ancestry$artifact_id,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(input_records[[model_name]]$descriptor_identity),
      content_identity = input_records[[model_name]]$content_identity,
      fitted_space_id = fitted_id, producer_occurrence = model_occurrence,
      source_receipt_identity = model_source$receipt_identity),
    fitted_space = list(space_id = fitted_id,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(input_records[[fitted_name]]$descriptor_identity),
      content_identity = input_records[[fitted_name]]$content_identity),
    source_state_identity = source_state_identity)
  value$grant_identity <- .wb_operation_pack_v2_identity_scoped(value$schema,
    "grant excluding grant_identity", value)
  value
}

# Slot names are private binding keys, never execution or durability identifiers.
.wb_completed_collection_key <- function(collection, ordinal, slot) {
  paste("collection", collection, as.integer(ordinal), slot, sep = ":")
}

.wb_completed_collection_source <- function(bundle, key, slot, ref) {
  binding <- bundle$pybench_session_binding$source_runs[[key]]
  .wb_operation_pack_assert(!is.null(binding) && identical(ref$ref_type, "run") &&
    identical(ref$run_id, binding$run_id) && identical(ref$output, binding$output),
    "PYBENCH_INPUT_IDENTITY_MISMATCH", "Collection slot lacks its exact core-issued completed producer binding.")
  source <- .wb_completed_invocation_source(bundle, key)
  value <- source$values[[binding$output]]
  identity <- .wb_prov_payload_identity(bundle, value,
    staging_bundle = bundle$staging_source_bundle)
  reference <- list(slot = slot, source_mode = "completed_staged_producer_v1",
    artifact_id = NULL, output_name = binding$output, kind = value$kind,
    content_identity = list(scheme = identity$content_identity_scheme, sha256 = identity$content_sha256),
    producer_occurrence = list(run_id = binding$run_id, output = binding$output,
      session_id = binding$session_id, transition_id = basename(source$path)),
    source_receipt_identity = source$receipt_identity)
  reference$reference_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.input.binding", reference)
  list(reference = reference, value = value, binding_key = key, source_ref = ref)
}

# One selected artifact producer's declared consumed-space binding. No caller
# supplied ancestry record, arbitrary producer-input map or storage path escapes.
.wb_completed_producer_input_binding <- function(bundle, declaration, inputs,
    source_refs, input_records, source_state_identity) {
  artifact_name <- declaration$artifact_input; space_name <- declaration$space_input
  artifact <- inputs[[artifact_name]]; space <- inputs[[space_name]]
  fail <- .wb_operation_pack_v3_lineage_fail
  source <- .wb_selected_completed_source(bundle, artifact_name, artifact,
    source_refs[[artifact_name]], input_records[[artifact_name]])
  expected <- source$values[[source$output$name]]
  if (is.null(expected) || !identical(expected$kind, artifact$kind))
    fail("Selected artifact differs from its completed native producer output.")
  content <- function(value) {
    identity <- .wb_prov_payload_identity(bundle, value,
      staging_bundle = bundle$staging_source_bundle)
    list(scheme = identity$content_identity_scheme, sha256 = identity$content_sha256)
  }
  artifact_content <- content(artifact)
  if (!identical(artifact_content, content(expected)))
    fail("Selected artifact content differs from its completed native output.")
  facts <- Filter(function(x) identical(x$name, declaration$producer_input),
    source$ledger$inputs %||% list())
  if (length(facts) != 1L || !identical(facts[[1L]]$kind, "space"))
    fail("Producer lacks one declared consumed-space input binding.")
  fact <- facts[[1L]]
  if (!identical(fact$source$reference, paste0("space:", space$space_id)))
    fail("Selected reference space differs from the producer's consumed input.")
  original <- fact$source$content_identity
  if (!is.list(original) || !is.character(original$scheme) || length(original$scheme) != 1L ||
      !nzchar(original$scheme) || !is.character(original$sha256) ||
      length(original$sha256) != 1L || !grepl("^[0-9a-f]{64}$", original$sha256))
    fail("Producer consumed-space binding lacks its original full content identity.")
  plan <- .wb_space_payload_reader(bundle, space$space_id)
  on.exit(plan$close(), add = TRUE)
  plan$guard()
  current <- .wb_space_payload_native_source(bundle, space$space_id)$source$content_identity
  if (!identical(original, current))
    fail("Producer's consumed-space content differs from the selected current space.")
  authority <- plan$.authority()
  labels <- as.character(jsonlite::fromJSON(authority$registry$dim_labels_json[[1L]]))
  if (length(labels) != plan$dimensions[[2L]] || anyNA(labels) || anyDuplicated(labels))
    fail("Consumed-space ordered physical dimension axis is invalid.")
  # Old native ledgers retain the complete input fact, not a separate historical
  # descriptor/axis certificate. Exact full-file content matching establishes
  # the old axis; never manufacture an unavailable historical descriptor.
  input_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.native_consumed_input.v1", fact)
  dimension_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.space_dimension_order.v1", unname(as.list(labels)))
  occurrence <- list(run_id = source$ledger$run_id, output = source$output$name,
    snapshot_id = source$ancestry$source_snapshot_id %||% NULL,
    session_id = source$binding$session_id %||% NULL)
  grant <- list(schema = "scworkbench.operation_pack.producer_input_binding_grant.v1",
    name = declaration$name, reader = declaration$reader,
    source_mode = "completed_staged_or_retained_producer_v1",
    source_run_id = source$ledger$run_id,
    source_snapshot_id = source$ancestry$source_snapshot_id %||% NULL,
    source_op_name = source$ledger$operation,
    source_run_identity = source$ancestry$source_run_identity %||% NULL,
    source_definition_identity = source$ledger$source$definition,
    source_receipt_identity = source$receipt_identity,
    artifact = list(artifact_id = source$ancestry$artifact_id %||% NULL,
      output_name = source$output$name, kind = artifact$kind,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
        input_records[[artifact_name]]$descriptor_identity),
      content_identity = artifact_content, producer_occurrence = occurrence),
    consumed_input = list(name = fact$name, kind = "space", space_id = space$space_id,
      content_identity = original, native_input_record_identity = input_identity,
      producer_occurrence = fact$source$producer_occurrence %||% NULL),
    reference_space = list(space_id = space$space_id,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
        input_records[[space_name]]$descriptor_identity),
      content_identity = current, dimension_labels = labels,
      dimension_order_identity = dimension_identity,
      dimension_count = as.integer(plan$dimensions[[2L]]), status = "current_exact_match"),
    source_state_identity = source_state_identity)
  plan$guard()
  grant$grant_identity <- .wb_operation_pack_v2_identity_scoped(grant$schema,
    "grant excluding grant_identity", grant)
  grant
}
