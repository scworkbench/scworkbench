# Current generic, exactly-once runtime key seal for two complete cell-major
# families.  The key declaration is transient; only its authenticated receipt
# and the complete staged outputs cross the publication boundary.

.wb_operation_pack_v3_rfk_policies <- function(operation) Filter(function(x)
  identical(as.character(x$policy %||% "")[1L],
    "runtime_ordered_cell_family_v1"), operation$dimension_policies %||%
  list())

.wb_operation_pack_v3_rfk_semantic_validate <- function(operation, outputs,
    registry_reads, backend) {
  policies <- .wb_operation_pack_v3_rfk_policies(operation)
  if (!length(policies)) return(invisible(TRUE))
  names <- vapply(policies, function(x) as.character(x$output)[1L],
    character(1))
  groups <- vapply(policies, function(x) as.character(x$group)[1L],
    character(1))
  sources <- vapply(policies, function(x) as.character(x$source_read)[1L],
    character(1))
  limits <- lapply(policies, function(x) x[c("maximum_keys", "maximum_rows")])
  source <- registry_reads[[sources[[1L]]]]
  if (!identical(backend, "R") || length(policies) != 2L ||
      anyDuplicated(names) || length(unique(groups)) != 1L ||
      length(unique(sources)) != 1L ||
      !identical(limits[[1L]], limits[[2L]]) || is.null(source) ||
      !identical(as.character(source$kind)[1L],
        "genomic_matrix_source") ||
      length(outputs) != 3L ||
      sum(vapply(outputs, function(x) identical(as.character(x$kind)[1L],
        "obs_table"), logical(1))) != 1L ||
      !all(vapply(names, function(name) {
        output <- outputs[[name]]
        !is.null(output) && identical(as.character(output$kind)[1L],
          "cell_vector_family") && identical(
            as.character(output$value_kind %||% "continuous")[1L],
            "continuous") && isTRUE(output$required)
      }, logical(1))) ||
      !all(vapply(policies, function(x) identical(as.character(x$row_order)[1L],
        "cell_major_then_declared_key_v1") && identical(
          as.character(x$missing_values)[1L], "allowed"), logical(1))))
    .wb_operation_pack_v3_error("OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
      "Runtime-key authority requires two complete continuous cell-major families and one table in one R closure.",
      "semantic_admission")
  invisible(TRUE)
}


.wb_operation_pack_v3_rfk_seal <- function(grant, cells, ordered_keys) {
  keys <- as.character(ordered_keys)
  if (!is.character(ordered_keys) || !length(keys) || anyNA(keys) ||
      any(!nzchar(keys)) || anyDuplicated(keys) ||
      any(nchar(keys, type = "bytes") > 1024L) ||
      length(keys) > as.integer(grant$maximum_keys) ||
      as.double(length(keys)) * length(cells) > grant$maximum_rows ||
      !identical(length(cells), as.integer(grant$cell_count)) ||
      !identical(.wb_operation_pack_v2_identity_plain(
        "scworkbench.cell_order.v1", unname(as.list(cells))),
        grant$cell_order_identity))
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
      "Runtime family keys are invalid, duplicated, or exceed the authenticated shape.",
      "execution")
  value <- list(schema = "scworkbench.operation_pack.runtime_family_key_seal.v1",
    grant_identity = .wb_operation_pack_v3_unscoped_identity(
      grant$grant_identity), ordered_keys = unname(as.list(keys)),
    key_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.operation_pack.runtime_family_keys.v1",
      unname(as.list(keys))),
    cell_order_identity = grant$cell_order_identity,
    cell_count = as.integer(length(cells)),
    key_count = as.integer(length(keys)),
    row_count = as.integer(length(keys) * length(cells)),
    row_order = grant$row_order)
  value$seal_identity <- .wb_operation_pack_v2_identity_scoped(value$schema,
    "seal excluding seal_identity", value)
  value
}

.wb_operation_pack_v3_rfk_assert_value <- function(value, seal, cells,
    code = "PYBENCH_OUTPUT_INVALID", phase = "execution") {
  keys <- as.character(unlist(seal$ordered_keys, use.names = FALSE))
  if (.wb_family_rectangular(value)) {
    .wb_family_validate(value)
    .wb_operation_pack_assert(identical(value$key, keys) && identical(value$cell_id, cells) &&
      identical(value$rectangular$row_order, "cell_major"), code,
      "Rectangular family differs from its exact ordered runtime-key seal.")
    return(invisible(TRUE))
  }
  expected_cells <- rep(cells, each = length(keys))
  expected_keys <- rep(keys, times = length(cells))
  issues <- c(if (!.wb_is_primitive(value)) "primitive",
    if (!identical(value$kind, "cell_vector_family")) "kind",
    if (!identical(value$value_type, "continuous")) "value_type",
    if (!identical(as.character(value$cell_id), expected_cells))
      "cell_order",
    if (!identical(as.character(value$key), expected_keys)) "key_order",
    if (length(value$value) != length(expected_cells)) "row_count",
    if (any(is.nan(value$value) | is.infinite(value$value)))
      "nonfinite_values")
  if (length(issues))
    .wb_operation_pack_v3_error(code,
      paste0("Complete cell-major family differs from its ordered runtime-key seal: ",
        paste(issues, collapse = ", "), "."),
      phase)
  invisible(TRUE)
}


# Current invocations retain actual ordered output axes in their native payloads.
# Reuse the same bounded key/tuple validators without requests, receipts or seals
# in the retained ledger.
.wb_pack_runtime_family_adapter <- function(base, request, operation) {
  policies <- .wb_operation_pack_v3_rfk_policies(operation)
  if (!length(policies)) return(base)
  state <- base$state
  source <- attr(request, "registry_values")[[policies[[1L]]$source_read]]
  cells <- as.character(unlist(source$cell_id, use.names = FALSE))
  limits <- list(maximum_keys = policies[[1L]]$maximum_keys,
    maximum_rows = policies[[1L]]$maximum_rows, cell_count = length(cells),
    cell_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells))),
    row_order = policies[[1L]]$row_order)
  state$runtime_family_key_attempted <- FALSE
  state$runtime_family_key_seal <- NULL
  base$writers$declare_runtime_cell_family_keys <- function(ordered_keys) {
    .wb_operation_pack_assert(!isTRUE(state$used) &&
      !isTRUE(state$runtime_family_key_attempted) && !length(state$writes),
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Runtime keys must be declared once before all writes.")
    state$runtime_family_key_attempted <- TRUE
    state$runtime_family_key_seal <- .wb_operation_pack_v3_rfk_seal(limits, cells, ordered_keys)
    invisible(NULL)
  }
  original <- base$writers$write_terminal_primitive
  base$writers$write_terminal_primitive <- function(name, value, semantic_metadata = list()) {
    .wb_operation_pack_assert(!is.null(state$runtime_family_key_seal),
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Runtime keys must be declared before all writes.")
    if (name %in% vapply(policies, `[[`, character(1), "output"))
      .wb_operation_pack_v3_rfk_assert_value(value, state$runtime_family_key_seal, cells)
    original(name, value, semantic_metadata)
  }
  base
}

.wb_pack_runtime_family_complete <- function(request, operation, writes, state) {
  policies <- .wb_operation_pack_v3_rfk_policies(operation)
  if (!length(policies)) return(invisible(TRUE))
  .wb_operation_pack_assert(!is.null(state$runtime_family_key_seal),
    "PRIMITIVE_OUTPUT_AXIS_INVALID", "The required runtime family key declaration is absent.")
  source <- attr(request, "registry_values")[[policies[[1L]]$source_read]]
  cells <- as.character(unlist(source$cell_id, use.names = FALSE))
  for (policy in policies) .wb_operation_pack_v3_rfk_assert_value(
    writes[[policy$output]]$value, state$runtime_family_key_seal, cells)
  invisible(TRUE)
}
