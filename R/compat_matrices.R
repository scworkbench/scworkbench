# A generic numeric method opts in explicitly. A verified layer label never
# proves raw counts, a particular assay, or suitability for count-based models.
.wb_compat_matrix <- function(bundle, session, ref, input, op, slot) {
  unknown <- function(reason) .wb_compat_result("unknown", reason)
  if (!identical(slot$matrix_contract, list(layers = "any")) ||
      length(setdiff(names(slot), c("kind","name","required","participation",
        "reader_name","read_mode","block_size_parameter","feature_selection_parameter",
        "access_pattern","matrix_contract"))) ||
      sum(vapply(op$inputs, function(i) identical(i$kind,"matrix"), logical(1))) != 1L)
    return(unknown("Matrix layer or axis requires explicit selection"))
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unavailable matrix source"))
  if (!identical(source$kind, "matrix"))
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  staged <- !is.null(source$run)
  owner <- if (staged) session$staging_bundle else bundle
  info <- if (staged) wb_matrix_info(owner, source$value$matrix_id) else source$info
  if (is.null(info) || nrow(info) != 1L) return(unknown("Unknown matrix identity"))
  seal <- .wb_computed_matrix_seal(owner, info)
  value <- seal$value
  layer <- .wb_matrix_layer_checked(value$meta[[.wb_matrix_layer_field()]])$layer
  if (!identical(info$layer, layer) || !identical(info$matrix_id, value$matrix_id) ||
      !identical(value$kind,"matrix") ||
      !identical(value$dimensions, as.integer(c(info$n_features,info$n_cells))))
    return(unknown("Matrix layer or dimensions differ from producer"))
  if (staged) {
    run <- source$run
    if (!identical(run$run_id, seal$ledger$run_id) || !identical(ref$output, seal$output) ||
        !identical(value, source$value) ||
        !.wb_pack_call_matches(seal$ledger, run$op_name, run$params,
          run$operation_pack, run$inputs, value$cell_id))
      return(unknown("Staged matrix differs from producer"))
  } else {
    identity <- .wb_operation_pack_v5_matrix_source(bundle, info$matrix_id)$authority_identity
    facts <- DBI::dbGetQuery(bundle$con, paste(
      "SELECT o.run_id,o.output_name,o.content_sha256,o.content_identity_scheme,",
      "o.verification_status,b.content_hash,b.content_identity_scheme AS scheme",
      .wb_graph_matrix_producer_query()), params = list(info$matrix_id))
    if (nrow(facts) != 1L || !identical(facts$run_id,seal$ledger$run_id) ||
        !identical(facts$output_name,seal$output) ||
        !identical(facts$verification_status,"content_verified") ||
        !identical(facts$content_hash,identity$sha256) ||
        !identical(facts$content_sha256,identity$sha256) ||
        !identical(facts$scheme,identity$scheme) ||
        !identical(facts$content_identity_scheme,identity$scheme))
      return(unknown("Unverified matrix binding"))
  }
  .wb_compat_result("compatible", paste("Verified computed matrix layer", layer))
}
