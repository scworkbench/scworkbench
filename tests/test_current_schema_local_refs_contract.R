test_current_schema_local_refs_and_fixed_graph_binding_contract <- function() {
  schema <- jsonlite::read_json(system.file("protocol", "operation-contract.schema.json", package = "scworkbench"))
  refs <- character()
  walk <- function(x) {
    if (!is.list(x)) return(invisible(NULL))
    if (!is.null(x[["$ref"]])) refs <<- c(refs, x[["$ref"]])
    invisible(lapply(x, walk))
  }
  walk(schema)
  local <- unique(refs[startsWith(refs, "#/$defs/")])
  stopifnot(all(substring(local, 9L) %in% names(schema[["$defs"]])),
    identical(schema[["$defs"]]$graph_binding_id,
      list(type = "string", minLength = 1L, maxLength = 256L)))
  selector <- list(`$ref` = "#/$defs/graph_axis_source_selector", `$defs` = schema[["$defs"]])
  validate <- getFromNamespace(".wb_json_schema_validate_2020", "scworkbench")
  for (value in list("annotations", "a", paste(rep("x", 256L), collapse = "")))
    stopifnot(validate(list(kind = "fixed_binding_id_v1", binding_id = value), selector)$ok)
  for (value in list(123L, "", paste(rep("x", 257L), collapse = "")))
    stopifnot(!validate(list(kind = "fixed_binding_id_v1", binding_id = value), selector)$ok)
  # Compare scalar and fallback paths with the canonical owner.
  canonical <- getFromNamespace(".wb_operation_pack_canonical_json", "scworkbench")
  values <- list("integer", "numeric", "INTEGER", "integer ", "x\"y", "x\ny",
                 "1", 1L, TRUE, NA_character_, "é", list("integer"))
  for (x in values) for (choice in values) {
    result <- validate(x, list(enum = list(choice)))
    stopifnot(identical(result$ok, identical(canonical(x), canonical(choice))))
  }
  TRUE
}
