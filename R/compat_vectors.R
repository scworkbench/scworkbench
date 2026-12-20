# Only consumers that explicitly accept any scientific role may use this route.
# A value kind never implies a specialist role such as depth or pseudotime.
.wb_vector_accepts <- function(contract, type) {
  identical(contract$role, "any") && .wb_compat_text(type) &&
    type %in% unlist(contract$value_kinds, use.names = FALSE)
}

.wb_compat_vector <- function(bundle, session, ref, input, op, slot) {
  unknown <- function(reason) .wb_compat_result("unknown", reason)
  contract <- slot$vector_contract
  if (!identical(contract$role, "any") || !identical(slot$participation, "selected") ||
      length(setdiff(names(slot), c("name","kind","required","participation","vector_contract"))))
    return(unknown("Select the scientific vector explicitly"))
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unavailable vector source"))
  if (!identical(source$kind, slot$kind))
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  if (!is.null(source$run)) {
    if (is.null(.wb_compat_validate_staged(source, session, ref, input)))
      return(unknown("Missing completed vector output"))
    type <- source$value$value_type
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
  if (!.wb_vector_accepts(contract, type))
    return(.wb_compat_result("incompatible", paste("Requires",
      paste(unlist(contract$value_kinds), collapse = " or "), "values, found", type)))
  .wb_compat_result("compatible", paste("Accepts", type, slot$kind, "of any role"))
}
