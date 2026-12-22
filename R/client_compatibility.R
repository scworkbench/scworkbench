# A preflight narrows direct slot candidates; it never runs the method or
# authorizes its invocation. Preserve NULLs and unresolved siblings as unknown.
.wb_compat_text <- function(x) is.character(x) && length(x) == 1L &&
  !is.na(x) && nzchar(trimws(x))

.wb_compat_result <- function(status, reason) list(status = status, reason = reason)

.wb_compat_slot <- function(slot, value) {
  unknown <- function(why) .wb_compat_result("unknown", why)
  reject <- function(why) .wb_compat_result("incompatible", why)
  if (is.null(value) || !.wb_compat_text(value$kind)) return(unknown("Unresolved output"))
  if (!slot$kind %in% c("obs_table","feature_table"))
    return(unknown("Unsupported input kind"))
  if (!identical(value$kind, slot$kind)) return(reject("Different primitive kind"))
  if (!is.null(slot$column_parameters))
    return(unknown(paste("Select a table explicitly. Column parameters:",
      paste(unlist(slot$column_parameters, use.names = FALSE), collapse = ", "))))
  if (is.null(slot$table_contract) && is.null(slot$table_selection))
    return(unknown("No consumer table contract"))
  supported <- c("name", "kind", "participation", "required", "reference_policy", "table_contract", "table_selection")
  if (identical(slot$kind, "feature_table") &&
      identical(slot$feature_associations, list(policy = "supplied")))
    supported <- c(supported, "feature_associations")
  if (length(setdiff(names(slot), supported)) ||
      !identical(slot$participation, "reference") ||
      (!is.null(slot$reference_policy) && !identical(slot$reference_policy, "completed_producer_bound_v1")))
    return(unknown("Unsupported input requirements"))
  if (!.wb_compat_text(value$table_type) || identical(value$table_type, "generic"))
    return(unknown("Missing scientific table role"))
  if (!is.data.frame(value$table) || anyDuplicated(names(value$table)))
    return(unknown("Unavailable or ambiguous column schema"))
  contracts <- slot$table_selection %||% list(slot$table_contract)
  checks <- lapply(contracts, .wb_pack_table_contract_errors, value = value, kind = slot$kind)
  errors <- if (all(lengths(checks) > 0L)) unlist(checks, use.names = FALSE)
  if (length(errors)) return(reject(paste(errors, collapse = " / ")))
  .wb_compat_result("compatible", "Declared table role and columns match")
}

.wb_compat_choice <- function(checks) {
  ok <- checks$status == "compatible"
  status <- if (sum(ok) > 1L) "ambiguous" else if (any(checks$status == "unknown"))
    "unknown" else if (sum(ok) == 1L) "unique" else "incompatible"
  list(status = status, selected = if (status == "unique") checks$candidate[ok] else NULL,
       checks = checks, runtime_validation_required = TRUE)
}

# Resolve the reference once per candidate. For a registered space, storage
# alone cannot distinguish space from space_2d. Check its output binding.
.wb_compat_source <- function(bundle, session, ref) {
  if (inherits(ref, "wb_entity_ref") && ref$entity_kind %in% c("matrix", "space")) {
    ref <- .wb_capsule_normalize_ref(ref, "candidate")
    life <- wb_entity_lifecycle(bundle, ref$entity_kind, ref$entity_id)
    if (any(life$lifecycle_state != "current")) return(NULL)
    info <- if (ref$entity_kind == "space") wb_space_info(bundle, ref$entity_id) else
      wb_matrix_info(bundle, ref$entity_id)
    if (nrow(info) == 1L) return(list(kind = ref$entity_kind, info = info))
    return(NULL)
  }
  if (!is.list(ref) || anyDuplicated(names(ref)) || !.wb_compat_text(ref[["output"]]))
    return(NULL)
  if (.wb_is_ref_run(ref) && .wb_compat_text(ref[["run_id"]])) {
    if (!identical(ref, wb_ref_run(ref$run_id, ref$output)) ||
        !inherits(session, "wb_session") || is.null(session$staging_bundle) ||
        !identical(normalizePath(bundle$dir, mustWork = TRUE), session$staging_source_dir))
      return(NULL)
    run <- .wb_get_run(session, ref$run_id)
    value <- run$outputs[[ref$output]]
    if (!.wb_is_primitive(value)) return(NULL)
    return(list(kind = value$kind, value = value, run = run))
  }
  if (!.wb_is_ref_artifact(ref) || !.wb_compat_text(ref[["artifact_id"]]) ||
      !identical(ref, wb_ref_artifact(ref$artifact_id, ref$output))) return(NULL)
  id <- ref$artifact_id
  if (!id %in% wb_art_list(bundle)$artifact_id) return(NULL)
  # Use only the subject's anchored producer. Do not construct an entire DAG
  # or load a retained scientific payload to recover a column declaration.
  producer <- .wb_certificate_producer(bundle$con, "artifact", id)
  if (!identical(producer$status, "available") ||
      !identical(producer$output$output_name, ref$output)) return(NULL)
  list(kind = producer$output$primitive_kind, producer = producer)
}

# Assemble the ordinary completed-invocation binding for the selected output.
.wb_compat_validate_staged <- function(source, session, ref, input, table_preflight = NULL) {
  run <- source$run
  stage <- session$staging_bundle
  binding <- list(session_id = session$session_id, run_id = run$run_id,
    operation = run$op_name, source_schema = run$operation_pack$schema_version,
    params = run$params, inputs = run$inputs, source_pack = run$operation_pack,
    output = ref$output)
  stage$pybench_session_binding <- list(session_id = session$session_id,
    source_runs = stats::setNames(list(binding), input))
  .wb_completed_invocation_source(stage, input, source$value, table_preflight)
}

.wb_compat_value <- function(bundle, session, ref, input, table_preflight = NULL) {
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(NULL)
  kind <- source$kind
  if (!kind %in% c("obs_table","feature_table")) return(list(kind = kind))
  if (!is.null(source$run)) {
    if (is.null(.wb_compat_validate_staged(source, session, ref, input, table_preflight)))
      return(NULL)
    return(source$value)
  }
  id <- ref$artifact_id
  info <- wb_art_table_info(bundle, id)
  storage <- .wb_art_table_query_storage(bundle, info)
  if (is.null(storage)) return(NULL)
  schema <- .wb_table_typed_rows_to_df(data.frame(row_json = character()), storage)
  list(kind = kind, table_type = info$table_type[[1L]], table = schema)
}

#' Check direct output candidates against a declared input slot
#'
#' Checks a direct pack input against a declared table role and columns,
#' a model reader signature, a verified space role, a declared vector value kind, an ordinary undirected graph,
#' or a matrix policy specifying acceptable measurements and feature types.
#' Selection requires exactly one eligible output and every alternative ruled
#' out. Missing evidence and unsupported policies remain unknown. Execution
#' still validates provenance, values, axes, parameters and related inputs.
#'
#' @param bundle Open bundle owning these references.
#' @param operation Qualified pack operation name.
#' @param input Exact direct input slot name.
#' @param candidates Nonempty uniquely named list of [wb_ref_run()] or
#'   [wb_ref_artifact()] references. Use [wb_ref_entity()] for retained spaces
#'   and matrices, and NULL entries for unresolved alternatives. Include all
#'   outputs in the collection under consideration.
#' @param session Live session for staged references.
#' @param preview Optional result of wb_operation_pack_validate with manifest_only
#'   enabled. Checks the declared input without activating the pack. A preview
#'   cannot establish that its implementation is installed or executable.
#' @return List containing status (unique, ambiguous, unknown or incompatible),
#'   selected candidate name or NULL, per-candidate checks and reasons, and
#'   runtime_validation_required (always TRUE).
#' @export
wb_client_compatibility <- function(bundle, operation, input, candidates, session = NULL, preview = NULL) {
  .wb_assert(inherits(bundle, "scworkbench_bundle") && .wb_compat_text(operation) &&
    .wb_compat_text(input), "Supply an open bundle, qualified operation and direct input name.")
  .wb_assert(is.list(candidates) && !is.data.frame(candidates) && length(candidates) > 0L &&
    !is.null(names(candidates)) && !anyDuplicated(names(candidates)) &&
    all(vapply(names(candidates), .wb_compat_text, logical(1))),
    "Supply a nonempty uniquely named list of candidates.")
  op <- if (is.null(preview)) {
    .wb_operation_pack_registry$operations[[operation]]$definition$current_definition
  } else {
    preview$contracts[[operation]]
  }
  slots <- Filter(function(x) identical(x$name, input), op$inputs)
  .wb_assert(length(slots) == 1L, "Choose an activated or previewed pack operation and an exact direct input.")
  slot <- slots[[1L]]
  # Keep at most one producer for this synchronous call only.
  table_preflight <- new.env(parent = emptyenv())
  checks <- lapply(names(candidates), function(label) {
    decision <- tryCatch({
      ref <- candidates[[label]]
      switch(slot$kind,
        graph = .wb_compat_graph(bundle, session, ref, slot),
        matrix = .wb_compat_matrix(bundle, session, ref, input, op, slot),
        cell_vector = , cell_vector_family = .wb_compat_vector(bundle, session, ref, input, op, slot),
        model_ref = .wb_compat_model(bundle, session, ref, input, op, slot),
        space = , space_2d = .wb_compat_space(bundle, session, ref, input, op, slot),
        feature_table = , obs_table = .wb_compat_slot(slot,
          .wb_compat_value(bundle, session, ref, input, table_preflight)),
        .wb_compat_result("unknown", "Unsupported input kind"))
    }, error = function(e) .wb_compat_result("unknown", conditionMessage(e)))
    data.frame(candidate = label, status = decision$status, reason = decision$reason,
               stringsAsFactors = FALSE)
  })
  .wb_compat_choice(do.call(rbind, checks))
}
