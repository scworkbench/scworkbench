# A general vector contract constrains values for all invocations. Role-based
# selection below narrows collections only. Explicit references remain valid.
# A value kind never implies a specialist role such as depth or pseudotime.
.wb_vector_accepts <- function(contract, type) {
  identical(contract$role, "any") && .wb_compat_text(type) &&
    type %in% unlist(contract$value_kinds, use.names = FALSE)
}

.wb_compat_vector <- function(bundle, session, ref, input, op, slot) {
  unknown <- function(reason) .wb_compat_result("unknown", reason)
  contract <- slot$vector_contract
  selection <- slot$vector_selection
  if ((is.null(selection) && (!identical(contract$role, "any") ||
        !isTRUE(slot$participation %in% c("selected", "reference")))) ||
      length(setdiff(names(slot), c("name","kind","required","participation","vector_contract","vector_selection"))))
    return(unknown("Select the scientific vector explicitly"))
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unavailable vector source"))
  if (!identical(source$kind, slot$kind))
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  if (!is.null(source$run)) {
    completed <- .wb_compat_validate_staged(source, session, ref, input)
    if (is.null(completed))
      return(unknown("Missing completed vector output"))
    type <- source$value$value_type
    if (!is.null(selection)) {
      # The current producer may supply semantics only for that exact sealed definition.
      name <- completed$ledger$operation
      rec <- .wb_operation_pack_registry$operations[[name]]
      if (is.null(rec)) return(unknown("Producer definition unavailable"))
      registration <- .wb_operation_pack_registry$packs[[rec$namespace]]$registration
      digest <- registration$identity$operation_definition_identities[[name]]$sha256
      if (!.wb_compat_text(digest) || !identical(digest, completed$ledger$source$definition$sha256))
        return(unknown("Producer definition changed"))
      outputs <- rec$definition$current_definition$outputs
      selected <- Filter(function(x) identical(x$name, ref$output), outputs)
      if (length(selected) != 1L || !identical(selected[[1L]]$kind, slot$kind) ||
          !identical(selected[[1L]]$value_kind, type)) return(unknown("Missing vector definition"))
      spec <- selected[[1L]]
    }
  } else {
    # Compare retained typed payload metadata with its producing contract.
    # The ordinary readers validate the selected cells and keys at execution.
    p <- source$producer
    spec <- p$operation$contract$value$interface$produces[[ref$output]]
    header <- DBI::dbGetQuery(bundle$con, paste(
      "SELECT value_type, content_identity_json FROM artifact_object_payload_meta",
      "WHERE artifact_id=? AND kind=?"), params=list(ref$artifact_id, slot$kind))
    if (nrow(header) != 1L || !identical(spec$kind, slot$kind) ||
        !identical(spec$value_kind, header$value_type))
      return(unknown("Missing or inconsistent vector contract"))
    id <- jsonlite::fromJSON(header$content_identity_json, simplifyVector=FALSE)
    if (!identical(id$sha256, p$output$content_sha256) ||
        !identical(id$scheme, p$output$content_identity_scheme))
      return(unknown("Inconsistent vector binding"))
    type <- header$value_type
  }
  if (!.wb_compat_text(type)) return(unknown("Missing vector value kind"))
  if (!is.null(selection))
    return(.wb_vector_selection_match(selection, type, spec$vector_role))
  if (!.wb_vector_accepts(contract, type))
    return(.wb_compat_result("incompatible", paste("Requires",
      paste(unlist(contract$value_kinds), collapse = " or "), "values, found", type)))
  if (identical(slot$participation, "reference") &&
      sum(vapply(op$inputs, function(i) identical(i$kind, slot$kind) &&
        identical(i$participation, "reference"), logical(1))) > 1L)
    return(unknown("Value kind matches. Select the intended reference axis explicitly."))
  .wb_compat_result("compatible", paste("Accepts", type, slot$kind, "of any role"))
}

.wb_vector_selection_match <- function(selection, type, role) {
  if (!identical(selection$value_kind, type))
    return(.wb_compat_result("incompatible", paste("Requires", selection$value_kind, "values")))
  if (!.wb_compat_text(role))
    return(.wb_compat_result("unknown", "Producer does not certify a vector role. Select the intended output explicitly"))
  roles <- c(selection$role, unlist(selection$additional_roles, use.names = FALSE))
  if (!role %in% roles)
    return(.wb_compat_result("incompatible", paste("Requires", paste(roles, collapse = " or "),
      "but found", role)))
  return(.wb_compat_result("compatible", paste("Verified", type, role)))
}
