# A computed layer label can be a caller-selected display name. The sealed
# output owns the measurement. Explicit imports declare it at intake.
.wb_matrix_match <- function(contract, info, value = NULL) {
  if (identical(contract$layers, "any"))
    return(.wb_compat_result("compatible", paste("Verified numeric layer", info$layer)))
  actual <- info$layer
  if (!is.null(value)) {
    if (!identical(value$meta$matrix_feature_type, info$feature_type) ||
        !identical(.wb_matrix_layer_checked(value$meta[[.wb_matrix_layer_field()]])$layer, info$layer))
      return(.wb_compat_result("unknown", "Matrix registry differs from its producer"))
    actual <- value$meta[["matrix_measurement"]]
  }
  if (!.wb_compat_text(actual))
    return(.wb_compat_result("unknown", "Matrix producer declares no measurement"))
  if (!identical(contract$measurement, actual))
    return(.wb_compat_result("incompatible", paste("Requires", contract$measurement, "but found", actual)))
  types <- unlist(contract$feature_types, use.names = FALSE)
  if (length(types) && !info$feature_type %in% types)
    return(.wb_compat_result("incompatible", paste("Requires features", paste(types, collapse = " or "),
      "but found", info$feature_type)))
  .wb_compat_result("compatible", paste("Verified", actual, info$feature_type))
}

.wb_require_matrix_measurement <- function(bundle, id, contract) {
  info <- wb_matrix_info(bundle, id)
  .wb_operation_pack_assert(nrow(info) == 1L, "PRIMITIVE_SOURCE_UNAVAILABLE", "Missing matrix registry.")
  # Only an explicitly registered intake may declare its measurement by
  # layer. Staged and retained operation outputs require a completed seal.
  route <- DBI::dbGetQuery(bundle$con, paste(
    "SELECT json_extract(r.params_json, '$.route') AS origin",
    .wb_graph_matrix_producer_query()), params = list(id))
  .wb_operation_pack_assert(nrow(route) <= 1L, "PRIMITIVE_SOURCE_UNAVAILABLE",
    paste("Matrix", id, "has multiple recorded producers. Reimport the source into a fresh bundle with an updated importer."))
  intake <- nrow(route) == 1L && identical(route$origin, "declared_ingestion_transaction")
  value <- if (!intake) .wb_computed_matrix_seal(bundle, info)$value
  verdict <- .wb_matrix_match(contract, info, value)
  .wb_operation_pack_assert(identical(verdict$status, "compatible"),
    "PYBENCH_INPUT_IDENTITY_MISMATCH", paste("Matrix", id, verdict$reason))
}

.wb_compat_matrix <- function(bundle, session, ref, input, op, slot) {
  unknown <- function(reason) .wb_compat_result("unknown", reason)
  if (is.null(slot$matrix_contract) ||
      length(setdiff(names(slot), c("kind","name","required","participation",
        "reader_name","read_mode","block_size_parameter","feature_selection_parameter",
        "access_pattern","matrix_contract","value_policy","cell_selection_parameter"))))
    return(unknown("Matrix layer or axis requires explicit selection"))
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unavailable matrix source"))
  if (!identical(source$kind, "matrix"))
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  staged <- !is.null(source$run)
  owner <- if (staged) session$staging_bundle else bundle
  info <- if (staged) wb_matrix_info(owner, source$value$matrix_id) else source$info
  if (is.null(info) || nrow(info) != 1L) return(unknown("Unknown matrix identity"))
  # Discovery must use the same intake/transition distinction as execution.
  # A retained import has a verified producer but no operation-call directory.
  intake <- FALSE
  if (!staged) {
    identity <- .wb_operation_pack_v5_matrix_source(bundle, info$matrix_id)$authority_identity
    facts <- DBI::dbGetQuery(bundle$con, paste(
      "SELECT o.run_id,o.output_name,o.content_sha256,o.content_identity_scheme,",
      "o.verification_status,b.content_hash,b.content_identity_scheme AS scheme,",
      "json_extract(r.params_json, '$.route') AS origin",
      .wb_graph_matrix_producer_query()), params = list(info$matrix_id))
    if (nrow(facts) != 1L || !identical(facts$verification_status,"content_verified") ||
        !identical(facts$content_hash,identity$sha256) ||
        !identical(facts$content_sha256,identity$sha256) ||
        !identical(facts$scheme,identity$scheme) ||
        !identical(facts$content_identity_scheme,identity$scheme))
      return(unknown("Unverified matrix binding"))
    intake <- identical(facts$origin, "declared_ingestion_transaction")
  }
  value <- NULL
  if (!intake) {
    seal <- .wb_computed_matrix_seal(owner, info)
    value <- seal$value
    layer <- .wb_matrix_layer_checked(value$meta[[.wb_matrix_layer_field()]])$layer
    if (!identical(info$layer, layer) || !identical(info$matrix_id, value$matrix_id) ||
        !identical(value$kind,"matrix") ||
        !identical(value$dimensions, as.integer(c(info$n_features,info$n_cells))))
      return(unknown("Matrix layer or dimensions differ from producer"))
    if (!staged && (!identical(facts$run_id, seal$ledger$run_id) ||
                    !identical(facts$output_name, seal$output)))
      return(unknown("Unverified matrix binding"))
  }
  if (staged) {
    run <- source$run
    if (!identical(run$run_id, seal$ledger$run_id) || !identical(ref$output, seal$output) ||
        !identical(value, source$value) ||
        !.wb_pack_call_matches(seal$ledger, run$op_name, run$params,
          run$operation_pack, run$inputs, value$cell_id))
      return(unknown("Staged matrix differs from producer"))
  }
  verdict <- .wb_matrix_match(slot$matrix_contract, info, value)
  # A layer match cannot assign a matrix to one of two distinct populations.
  if (verdict$status == "compatible" &&
      sum(vapply(op$inputs, function(i) identical(i$kind, "matrix"), logical(1))) > 1L)
    return(unknown("Measurement matches. Select the intended matrix axis explicitly."))
  verdict
}
