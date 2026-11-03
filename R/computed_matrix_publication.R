# Additive native-R data semantics over existing ABI3 fragment/metadata channels.
# No extra publication path, receipt field, or numeric-content identity scheme.
.wb_matrix_layer_field <- function() "matrix_layer_semantics_v1"

.wb_matrix_layer_checked <- function(value, phase = "audit") {
  valid <- is.list(value) && !anyDuplicated(names(value)) &&
    setequal(names(value), c("schema", "layer")) &&
    identical(value$schema, "scworkbench.matrix_layer_semantics.v1") &&
    is.character(value$layer) && length(value$layer) == 1L &&
    !is.na(value$layer) && nzchar(trimws(value$layer)) &&
    !grepl("[\r\n]", value$layer)
  if (!valid) .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
    "Matrix layer semantics require the v1 schema and one nonempty layer string.", phase)
  value
}

#' Declare Scientific Layer Semantics For A Computed Matrix
#'
#' Construct versioned data for the native R SDK fragment-publication recipe.
#' This grants no registry or writer authority. The operation must declare a
#' required output_meta retained parameter selecting matrix_layer_semantics_v1
#' from that fragment output, and a required scworkbench r_package dependency
#' with import_probe='wb_matrix_layer_semantics'. Pass the object under that
#' field in open_matrix_fragments(output)$finish(semantic_metadata=...).
#' The manifest must require scworkbench >=0.1.1 for older-core rejection.
#' See the installed sdk/operation-packs/MATRIX_PUBLICATION_GUIDE.md.
#' @param layer One nonempty scientific layer label, chosen by the pack.
#' @return A plain list with schema and layer, authenticated as output metadata.
#' @export
wb_matrix_layer_semantics <- function(layer) {
  .wb_matrix_layer_checked(list(
    schema = "scworkbench.matrix_layer_semantics.v1", layer = layer))
}

.wb_operation_pack_v3_matrix_layer_bindings <- function(operation) {
  Filter(function(item) identical(item$field, .wb_matrix_layer_field()),
    operation$retained_parameters %||% list())
}

.wb_operation_pack_v3_matrix_layer_admission <- function(manifest, operation) {
  bindings <- .wb_operation_pack_v3_matrix_layer_bindings(operation)
  if (!length(bindings)) return(invisible(TRUE))
  output_names <- vapply(bindings, function(x) as.character(x$output %||% "")[1], "")
  outputs <- stats::setNames(operation$outputs,
    vapply(operation$outputs, `[[`, "", "name"))
  probe <- Filter(function(x) identical(x$kind, "r_package") &&
    identical(x$name, "scworkbench") && identical(x$disposition, "required") &&
    identical(x$import_probe, "wb_matrix_layer_semantics"), operation$dependencies)
  valid <- identical(manifest$backend, "R") && length(probe) > 0L &&
    utils::compareVersion(manifest$compatibility$scworkbench$minimum,
      "0.1.1") >= 0 &&
    !anyDuplicated(output_names)
  for (item in bindings) {
    output <- outputs[[as.character(item$output %||% "")[1]]]
    publication <- .wb_operation_pack_v3_publication_map(operation)[[as.character(item$output %||% "")[1]]]
    valid <- valid && identical(item$source, "output_meta") &&
      isTRUE(item$required %||% TRUE) && !is.null(output) &&
      identical(output$kind, "matrix") && identical(output$storage_profile,
        "matrix_backed_chunked_v1") && !is.null(output$fragment_policy) &&
      identical(publication$policy, "authenticated_add_or_replace_v1")
  }
  if (!isTRUE(valid)) .wb_operation_pack_v3_error(
    "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
    "Computed matrix layer semantics require core >=0.1.1, a native-R fragment publication, one required output_meta binding per output, and the required constructor import probe.",
    "semantic_admission")
  invisible(TRUE)
}

.wb_operation_pack_v3_matrix_layer_metadata <- function(operation, output, meta, params = list()) {
  if (isTRUE(attr(operation, "current_contract"))) {
    declaration <- Filter(function(x) identical(x$name, output), operation$outputs)
    expected <- if (length(declaration) == 1L)
      wb_matrix_layer_semantics(.wb_pack_matrix_layer(declaration[[1L]], params)) else NULL
    value <- meta[[.wb_matrix_layer_field()]]
    .wb_operation_pack_assert(!is.null(expected) && identical(value, expected),
      "PRIMITIVE_OUTPUT_LAYER_INVALID", "Output layer differs from its scientific declaration.")
    return(value)
  }
  bindings <- Filter(function(x) identical(x$output, output),
    .wb_operation_pack_v3_matrix_layer_bindings(operation))
  value <- if (is.list(meta)) meta[[.wb_matrix_layer_field()]] else NULL
  if (!length(bindings) && is.null(value)) return(NULL)
  if (length(bindings) != 1L || is.null(value))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Computed matrix layer metadata must have its declared required output binding.", "audit")
  .wb_matrix_layer_checked(value)
}

.wb_operation_pack_v3_matrix_layers_assert_current <- function(bundle, request,
    path, layers) {
  # Retired occurrences retain their own evidence. Only a current producer or
  # its still-registered physical output owns the present registry layer.
  for (name in names(layers)) {
    value <- layers[[name]]
    row <- DBI::dbGetQuery(bundle$con,
      "SELECT layer,path FROM matrices WHERE matrix_id=?;", params = list(value$matrix_id))
    current <- if (.wb_table_exists(bundle$con, "prov_run_entity_bindings"))
      nrow(DBI::dbGetQuery(bundle$con, paste0("SELECT 1 FROM prov_run_entity_bindings ",
        "WHERE run_id=? AND direction='output' AND entity_kind='matrix' AND entity_id=? LIMIT 1;"),
        params = list(request$transition$run_id, value$matrix_id))) > 0L else FALSE
    expected_path <- file.path(.wb_path_relative_to_root(path, bundle$dir),
      "outputs", name, "fragments", "part_000001")
    current <- current || (nrow(row) == 1L && identical(row$path[[1L]], expected_path))
    if (current && (nrow(row) != 1L || !identical(row$layer[[1L]], value$layer)))
      .wb_operation_pack_v3_error("PYBENCH_REOPEN_VALIDATION_FAILED",
        "Registered matrix layer contradicts its retained computed-matrix semantics.", "recipient")
  }
  invisible(TRUE)
}
