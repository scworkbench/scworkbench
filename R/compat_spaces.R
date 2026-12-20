# Display and latent coordinates share one storage kind. Only the exact
# invocation output establishes its role. Never infer that role from width.
.wb_compat_registered_space <- function(bundle, id, plan) {
  facts <- DBI::dbGetQuery(bundle$con, paste(
    "SELECT o.primitive_kind, o.content_sha256, o.content_identity_scheme,",
    "o.verification_status, b.content_hash, b.content_identity_scheme AS scheme",
    "FROM prov_run_entity_bindings b LEFT JOIN prov_run_outputs o",
    "ON b.snapshot_id=o.snapshot_id AND b.run_id=o.run_id AND b.binding_name=o.output_name",
    "WHERE b.entity_kind='space' AND b.entity_id=? AND b.direction='output'",
    "AND b.relationship_type IN ('PRODUCES','MATERIALIZES')"), params = list(id))
  identity <- plan$source$content_identity
  if (nrow(facts) != 1L || !identical(facts$verification_status, "content_verified") ||
      !identical(facts$content_hash, identity$sha256) ||
      !identical(facts$content_sha256, identity$sha256) ||
      !identical(facts$scheme, identity$scheme) ||
      !identical(facts$content_identity_scheme, identity$scheme)) return(NULL)
  facts$primitive_kind
}

.wb_compat_staged_space <- function(stage, source, ref, plan) {
  run <- source$run
  value <- source$value
  if (!identical(run$run_id, ref$run_id) ||
      !identical(attr(value, "native_space_content_identity", exact = TRUE),
                 plan$source$content_identity)) return(NULL)
  path <- .wb_pack_call_path(stage, run$run_id)
  path <- .wb_bundle_path_require(stage, substring(path, nchar(stage$dir) + 2L),
    expected_type = "directory", purpose = "completed space producer")
  ledger <- jsonlite::read_json(file.path(path, "invocation.json"), simplifyVector = FALSE)
  out <- Filter(function(x) identical(x$name, ref$output), ledger$outputs)
  if (!identical(ledger$completion, "complete") || length(out) != 1L ||
      !identical(out[[1L]]$kind, value$kind) ||
      !identical(out[[1L]]$space_id, value$space_id) ||
      !.wb_pack_call_matches(ledger, run$op_name, run$params, run$operation_pack, run$inputs))
    return(NULL)
  value$kind
}

.wb_compat_space <- function(bundle, session, ref, input, op, slot) {
  unknown <- function(why) .wb_compat_result("unknown", why)
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unresolved output"))
  kinds <- c("space", "space_2d")
  if (!source$kind %in% kinds)
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  if (!is.null(source$producer))
    return(unknown("Expected a registered space or completed space output"))
  staged <- !is.null(source$run)
  owner <- if (staged) session$staging_bundle else bundle
  id <- if (staged) source$value$space_id else ref$entity_id
  if (!.wb_compat_text(id)) return(unknown("Missing registered space ID"))
  plan <- .wb_space_payload_native_plan(owner, id)
  actual <- if (staged) .wb_compat_staged_space(owner, source, ref, plan) else
    .wb_compat_registered_space(bundle, id, plan)
  if (!.wb_compat_text(actual) || !actual %in% kinds)
    return(unknown("Unverified space output binding"))
  if (!identical(slot$kind, actual))
    return(.wb_compat_result("incompatible", paste("Expected",slot$kind,"but found",actual)))
  if (!plan$meta$n_cells || !plan$meta$n_dims || (actual == "space_2d" && plan$meta$n_dims != 2L))
    return(unknown("Invalid registered dimensions"))
  if (length(setdiff(names(slot), c("name","kind","required","participation"))) ||
      length(op$producer_lineage_reads) ||
      sum(vapply(op$inputs, function(i) identical(i$kind, actual), logical(1))) > 1L)
    return(unknown("Space frame requires explicit selection"))
  .wb_compat_result("compatible", paste("Verified registered",actual,"with",plan$meta$n_dims,"dimensions"))
}
