# Generic authenticated core snapshots added by operation-pack ABI v3.


.wb_operation_pack_v3_cell_metadata_snapshot <- function(bundle, declaration,
    inputs, input_records, params, effective_cells) {
  input_name <- as.character(declaration$matrix_input)[1]
  input <- inputs[[input_name]]
  matrix_id <- as.character(input$matrix_id %||% "")[1]
  cells <- as.character(effective_cells %||% input$cell_id %||% character())
  if (!nzchar(matrix_id) || !length(cells) ||
      anyNA(cells) || any(!nzchar(cells)) || anyDuplicated(cells) ||
      !identical(cells, as.character(input$cell_id)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Ordered cell metadata requires the authenticated matrix cell axis.",
      "resolution")
  selections <- declaration$field_parameters
  fields <- list()
  for (selection in selections) {
    parameter <- as.character(selection$parameter)[1]
    role <- as.character(selection$role)[1]
    requested <- as.character(unlist(params[[parameter]] %||% character(),
      use.names = FALSE))
    if (length(requested) && (anyNA(requested) || any(!nzchar(requested)) ||
        anyDuplicated(requested)) ||
        (identical(selection$cardinality, "zero_or_one") &&
          length(requested) > 1L))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Ordered cell-metadata field selection is malformed.", "resolution")
    for (name in requested) {
      resolved <- tryCatch(.wb_metadata_resolve(bundle, name,
        allow_core = TRUE), error = function(error)
          .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
            conditionMessage(error), "resolution"))
      storage <- as.character(resolved$storage_type[[1]])
      if (identical(role, "continuous") && !storage %in%
          c("INTEGER", "REAL"))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Continuous metadata must have numeric durable storage.",
          "resolution")
      fields[[length(fields) + 1L]] <- list(parameter = parameter,
        name = name, field_id = as.character(resolved$field_id[[1]]),
        value_type = role, storage_type = storage)
    }
  }
  names <- vapply(fields, `[[`, character(1), "name")
  ids <- vapply(fields, `[[`, character(1), "field_id")
  if (length(fields) > 16L || anyDuplicated(names) || anyDuplicated(ids))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Ordered cell metadata exceeds its field ceiling or repeats a field.",
      "resolution")
  selected <- c(list(wb_ref_metadata_field("core:cell_id")),
    lapply(ids, wb_ref_metadata_field))
  frame <- wb_meta(bundle, cells = cells, cols = selected)
  if (!identical(as.character(frame[[1]]), cells))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Ordered metadata getter changed the authenticated cell order.",
      "resolution")
  for (i in seq_along(fields)) {
    values <- frame[[i + 1L]]
    if (identical(fields[[i]]$value_type, "continuous")) {
      values <- as.numeric(values)
      if (any(!is.finite(values[!is.na(values)])))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Continuous metadata contains non-finite values.", "resolution")
    } else values <- as.character(values)
    fields[[i]]$values <- unname(lapply(seq_along(values), function(j)
      if (is.na(values[[j]])) NULL else values[[j]]))
  }
  descriptor <- input_records[[input_name]]
  list(schema = "scworkbench.ordered_cell_metadata.snapshot.v1",
    matrix_input = input_name, matrix_id = matrix_id,
    input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
      descriptor$descriptor_identity),
    input_content_identity = descriptor$content_identity,
    cell_count = as.integer(length(cells)), cell_id = unname(as.list(cells)),
    cell_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells))),
    fields = unname(fields))
}


.wb_operation_pack_v3_session_axis_snapshot <- function(declaration,
    effective_cells, session_id, run_id, generation, source_state_identity) {
  cells <- as.character(effective_cells %||% character())
  if (!length(cells) || anyNA(cells) || any(!nzchar(cells)) ||
      anyDuplicated(cells)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "The effective session-cell axis is empty, duplicated, or invalid.",
    "resolution")
  list(
    schema = "scworkbench.session_cell_axis.snapshot.v1",
    selection_policy = as.character(declaration$selection_policy)[1],
    coverage_policy = as.character(declaration$coverage_policy)[1],
    session_id = as.character(session_id)[1], run_id = as.character(run_id)[1],
    checkpoint_generation = as.character(generation)[1],
    transition_source_state_identity = source_state_identity,
    cell_count = as.integer(length(cells)), cell_id = unname(as.list(cells)),
    cell_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells))))
}

.wb_operation_pack_v3_feature_annotation_snapshot <- function(bundle,
    declaration, inputs, input_records) {
  input_name <- as.character(declaration$matrix_input)[1]
  value <- inputs[[input_name]]
  matrix_id <- as.character(value$matrix_id %||% "")[1]
  if (!nzchar(matrix_id)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Matrix feature annotations require a durable matrix identifier.",
    "resolution")
  info <- tryCatch(wb_features(bundle, matrix_id),
    error = function(error) .wb_operation_pack_v3_error(
        "PYBENCH_INPUT_IDENTITY_MISMATCH", conditionMessage(error),
        "resolution"))
  fields <- as.character(unlist(declaration$fields, use.names = FALSE))
  ids <- as.character(info$feature_id)
  if (!length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
      !identical(fields, "feature_type")) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Matrix feature annotations or feature order are invalid.", "resolution")
  rows <- lapply(seq_along(ids), function(i) {
    feature_type <- info$feature_type[[i]]
    list(feature_id = ids[[i]], values = list(feature_type =
      if (length(feature_type) && !is.na(feature_type))
        as.character(feature_type)[1] else NULL))
  })
  input_record <- input_records[[input_name]]
  list(
    schema = "scworkbench.matrix_feature_annotations.snapshot.v1",
    matrix_input = input_name, matrix_id = matrix_id,
    input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
      input_record$descriptor_identity),
    input_content_identity = input_record$content_identity,
    feature_count = as.integer(length(ids)),
    feature_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.feature_order.v1", unname(as.list(ids))),
    fields = unname(as.list(fields)), rows = unname(rows))
}
