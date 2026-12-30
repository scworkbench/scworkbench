# JSON arrays stay lists for validation, canonical identity and replay. Restore
# the SDK string-vector carrier only on the runner's private parameter copy.
.wb_pack_typed_params <- function(value, schema) {
  if (is.null(value) || !is.list(value) || !is.list(schema)) return(value)
  type <- setdiff(unlist(schema$type, use.names = FALSE), "null")
  if (identical(type, "object")) {
    for (name in intersect(names(value), names(schema$properties)))
      value[name] <- list(.wb_pack_typed_params(value[[name]], schema$properties[[name]]))
  } else if (identical(type, "array") && is.list(schema$items) && !length(schema$prefixItems)) {
    if (identical(schema$items$type, "string"))
      return(vapply(value, identity, character(1)))
    for (i in seq_along(value))
      value[i] <- list(.wb_pack_typed_params(value[[i]], schema$items))
  }
  value
}

# Public columns describe a view. Only a separate executable contract can
# assert exact field names, optional fields, keys and extension policy.
.wb_pack_check_output_table <- function(operation, declaration, value) {
  contract <- declaration$table_contract
  if (is.null(contract)) return(invisible(NULL))
  data <- value$table
  cols <- contract$columns
  optional <- contract$optional
  present <- intersect(names(optional), names(data))
  requirement <- list(type = value$table_type, columns = c(cols, optional[present]))
  errors <- .wb_pack_table_contract_errors(requirement, value, declaration$kind)
  if (isTRUE(contract$closed)) {
    extra <- setdiff(names(data), c(names(cols), names(optional)))
    if (length(extra)) errors <- c(errors, paste("Unexpected columns", paste(extra, collapse = ", ")))
  }
  key <- unlist(contract$key, use.names = FALSE)
  if (length(key) && all(key %in% names(data))) {
    keys <- data[key]
    if (anyNA(keys) || any(vapply(keys, function(x)
        is.character(x) && any(!nzchar(trimws(x))), logical(1))))
      errors <- c(errors, "Missing or blank identity")
    if (anyDuplicated(keys)) errors <- c(errors, "Duplicate identity")
  }
  if (length(errors)) {
    describe <- function(types) paste(paste(names(types), unlist(types), sep = "="), collapse = ", ")
    .wb_operation_pack_v2_error("PRIMITIVE_TABLE_CONTRACT_MISMATCH",
      paste0(operation, " output ", declaration$name, " expected ", describe(cols),
        if (length(optional)) paste0(", optional ", describe(optional)),
        if (length(key)) paste0(", unique nonmissing key (", paste(key, collapse = ", "), ")"),
        if (isTRUE(contract$closed)) ", no other columns",
        ". Received: ", describe(vapply(data, typeof, "")), ". ", paste(errors, collapse = ". ")),
      "publication", operation = operation, output = declaration$name)
  }
  invisible(NULL)
}
