# Registered-space intake and scientific output use the existing HDF5 getter,
# ordinary writer, space materializer and snapshot/promotion owners.
.wb_operation_pack_v7_bind_space <- function(bundle, value, cells = NULL) {
  .wb_operation_pack_assert(is.null(value$values), "PRIMITIVE_INPUT_INVALID",
    "Native space input must be registered with wb_add_space().")
  plan <- .wb_space_payload_native_plan(bundle, value$space_id)
  prior <- attr(value, "native_space_content_identity", exact = TRUE)
  if (!is.null(prior) && !identical(prior, plan$source$content_identity))
    .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_STALE", "Original staged space was superseded.", "resolution")
  selected <- as.character(cells %||% plan$meta$cell_ids)
  .wb_operation_pack_assert(length(selected) > 0L && !anyDuplicated(selected) &&
    !length(setdiff(selected, plan$meta$cell_ids)), "PRIMITIVE_SELECTION_INVALID",
    "Space selection must be a unique available cell axis.")
  if (value$kind == "space_2d") .wb_operation_pack_assert(plan$meta$n_dims == 2L,
    "PRIMITIVE_INPUT_INVALID", "space_2d requires exactly two dimensions.")
  out <- structure(list(kind = value$kind, space_id = value$space_id,
    cell_id = selected, dimensions = as.integer(c(length(selected), plan$meta$n_dims)),
    storage_profile = "space_dense_v1", meta = value$meta %||% list()), class = "wb_primitive")
  attr(out, "native_space_plan") <- plan
  out
}
.wb_operation_pack_v7_space_descriptor <- function(name, value, declaration) {
  plan <- attr(value, "native_space_plan", exact = TRUE)
  .wb_operation_pack_assert(!is.null(plan), "PRIMITIVE_INPUT_INVALID", "Missing core space plan.")
  descriptor <- list(kind = value$kind, storage_profile = "space_native_v7", reader = "read_primitive",
    dimensions = unname(as.list(value$dimensions)), alignment = declaration$alignment,
    content_identity = plan$source$content_identity, source_reference = plan$source,
    cell_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", value$cell_id),
    dimension_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.dimension_order.v1", plan$meta$dim_labels))
  descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.input_descriptor.v7", "descriptor excluding descriptor_identity", descriptor)
  list(name = name, reference = plan$source$reference, descriptor = descriptor)
}
.wb_operation_pack_v7_adapter <- function(adapter, request, operation, inputs, bundle) {
  if (!isTRUE(request$current)) adapter <- .wb_operation_pack_v5_adapter(adapter, request)
  for (record in request$inputs) if (record$descriptor$kind %in% c("space", "space_2d")) {
    name <- record$name
    adapter$readers[[name]] <- local({
      name <- name
      value <- inputs[[name]]; plan <- attr(value, "native_space_plan", exact = TRUE)
      function(...) {
        if (isTRUE(adapter$state$used) || length(list(...))) .wb_operation_pack_v3_error(
          "PRIMITIVE_READER_CLOSED", "Native space reader accepts no selection overrides.", "execution")
        if (isTRUE(request$current)) {
          .wb_pack_sources_current(bundle, request)
          adapter$state$reader_calls[[length(adapter$state$reader_calls) + 1L]] <- list(category = "input", input = name)
        } else .wb_operation_pack_v7_sources_assert_current(bundle, request, inputs)
        values <- .wb_space_payload_read(bundle, value$space_id, cells = value$cell_id, .plan = plan)
        attr(values, "scworkbench_payload_read") <- NULL
        structure(list(kind = value$kind, space_id = value$space_id, values = values,
          cell_id = value$cell_id, dimensions = as.integer(dim(values)),
          storage_profile = "space_dense_v1", meta = value$meta), class = "wb_primitive")
      }
    })
  }
  for (read in attr(request, "space_reads") %||% list()) {
    adapter$readers[[read$input_name]] <- NULL
    owner <- local({
      read <- read; value <- inputs[[read$input_name]]; cursor <- 1L; calls <- 0L
      list(read = function(cells) {
        cells <- as.character(cells)
        end <- cursor + length(cells) - 1L
        .wb_operation_pack_assert(!isTRUE(adapter$state$used) && length(cells) > 0L &&
          length(cells) <= read$requested_chunk_size && end <= length(read$cells) &&
          identical(cells, read$cells[seq.int(cursor, end)]), "PRIMITIVE_SELECTION_INVALID",
          "Space reads must partition the declared ordered selection within its block bound.")
        .wb_pack_sources_current(bundle, request)
        values <- .wb_space_payload_read(bundle, value$space_id, cells = cells,
          .plan = attr(value, "native_space_plan"))
        attr(values, "scworkbench_payload_read") <- NULL
        cursor <<- end + 1L; calls <<- calls + 1L
        adapter$state$reader_calls[[length(adapter$state$reader_calls) + 1L]] <-
          list(category = "input", input = read$input_name, name = read$name)
        structure(list(kind = "space", space_id = value$space_id, values = values,
          cell_id = cells, dimensions = as.integer(dim(values)), storage_profile = "space_dense_v1",
          meta = value$meta), class = "wb_primitive")
      }, completion = function() {
        .wb_operation_pack_assert(cursor == length(read$cells) + 1L, "PRIMITIVE_READER_INCOMPLETE",
          "Space reader did not completely consume its declared ordered axis.")
        list(name = read$name, call_count = calls, cell_count = length(read$cells), completion = "complete")
      })
    })
    adapter$readers[[read$name]] <- owner$read
    adapter$state$native_readers[[read$name]] <- owner
  }
  space_outputs <- Filter(function(x) x$descriptor$kind %in% c("space", "space_2d"), request$outputs)
  for (writer in unique(vapply(space_outputs, function(x) x$descriptor$writer, character(1)))) {
    adapter$writers[[writer]] <- local({
      prior <- adapter$writers[[writer]]; grants <- request$outputs
      function(name, value, semantic_metadata = list()) {
        grant <- Filter(function(x) identical(x$name, name), grants)
        if (length(grant) != 1L) .wb_operation_pack_v3_error(
          "PRIMITIVE_WRITER_UNAVAILABLE", "Undeclared space output.", "execution")
        value <- .wb_operation_pack_v7_space_output(value, grant[[1]])
        prior(name, value, semantic_metadata)
      }
    })
  }
  adapter
}
.wb_operation_pack_v7_space_output <- function(value, grant) {
  .wb_operation_pack_assert(.wb_is_primitive(value) &&
    identical(value$kind, grant$descriptor$kind), "PYBENCH_OUTPUT_INVALID", "Space output kind differs.")
  axes <- attr(grant, "current_axes")
  if (!is.null(axes)) {
    if (is.null(axes$components) && isTRUE(attr(grant, "current_computed_axes"))) {
      labels <- colnames(value$values)
      .wb_operation_pack_assert(is.character(labels) && length(labels) == axes$component_count &&
        !anyNA(labels) && all(nzchar(labels)) && !anyDuplicated(labels),
        "PRIMITIVE_OUTPUT_AXIS_INVALID", "Learned output requires a complete unique intrinsic component axis.")
      axes$components <- labels
      grant$descriptor$expected_dimension_order_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.dimension_order.v1", labels)
    }
    .wb_operation_pack_assert(isTRUE(attr(grant, "current_computed_axes")) || !length(value$meta %||% list()), "PRIMITIVE_OUTPUT_INVALID",
      "Current registered spaces carry frame/component semantics through their declared source and labels; primitive metadata must be empty.")
    .wb_operation_pack_assert((is.null(value$cell_id) || identical(value$cell_id, axes$cells)) &&
      (is.null(rownames(value$values)) || identical(rownames(value$values), axes$cells)) &&
      (is.null(colnames(value$values)) || identical(colnames(value$values), axes$components)),
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Space output contradicts inherited cell/component axes.")
    if (is.null(value$cell_id)) value$cell_id <- axes$cells
    if (is.null(colnames(value$values))) colnames(value$values) <- axes$components
  }
  constructor <- if (value$kind == "space") wb_prim_space_values else wb_prim_space_2d_values
  out <- constructor(value$values, value$cell_id, value$meta %||% list())
  .wb_operation_pack_assert(is.null(value$space_id) || identical(value$space_id, grant$allocated_id),
    "PYBENCH_OUTPUT_INVALID", "Computed space may not reuse another registered identity.")
  valid <- identical(as.integer(dim(out$values)), as.integer(unlist(grant$descriptor$expected_dimensions))) &&
    identical(.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", out$cell_id),
      grant$descriptor$expected_cell_order_identity) &&
    identical(.wb_operation_pack_v2_identity_plain("scworkbench.dimension_order.v1", colnames(out$values)),
      grant$descriptor$expected_dimension_order_identity)
  .wb_operation_pack_assert(valid, "PYBENCH_OUTPUT_INVALID", "Computed space axes differ from the declared axis source.")
  out$space_id <- grant$allocated_id
  out
}
.wb_operation_pack_v7_sources_assert_current <- function(bundle, request, inputs) {
  .wb_operation_pack_v5_sources_assert_current(bundle, request, inputs)
  for (record in request$inputs) if (record$descriptor$kind %in% c("space", "space_2d")) {
    actual <- .wb_space_payload_native_source(bundle, inputs[[record$name]]$space_id)$source
    if (!identical(actual, record$descriptor$source_reference))
      .wb_operation_pack_v3_error("PRIMITIVE_SOURCE_STALE", "Space foundation changed after binding.", "execution")
  }
  .wb_operation_pack_v7_staged_sources_assert(request, bundle = bundle)
  invisible(TRUE)
}

.wb_operation_pack_v7_materialized_outputs <- function(bundle, result) {
  for (name in names(result$outputs)) {
    value <- result$outputs[[name]]
    if (!value$kind %in% c("space", "space_2d")) next
    source <- .wb_space_payload_native_source(bundle, value$space_id)$source
    value$values <- NULL
    attr(value, "native_space_content_identity") <- source$content_identity
    result$outputs[[name]] <- value
  }
  result
}
