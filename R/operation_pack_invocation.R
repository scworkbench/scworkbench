# Core-owned current native capability construction and audit.


.wb_operation_pack_v3_unscoped_identity <- function(identity) {
  list(scheme = as.character(identity$scheme)[1],
    sha256 = as.character(identity$sha256)[1])
}

.wb_operation_pack_v3_distinct_first <- function(x) {
  x <- as.character(x)
  x[!duplicated(x)]
}

.wb_operation_pack_v3_effective_cell_axis <- function(policy, inputs,
                                                        effective_cells = NULL,
                                                        registry_records = list()) {
  source <- as.character(policy$cell_axis$source)[1]
  if (identical(source, "session_cell_axis_read_v1")) {
    read_name <- as.character(policy$cell_axis$registry_read)[1]
    record <- registry_records[[read_name]]
    descriptor <- record$descriptor %||% list()
    cells <- as.character(effective_cells %||% character())
    observed <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells)))
    if (!length(cells) || anyDuplicated(cells) ||
        !identical(as.character(descriptor$kind %||% "")[1],
          "session_cell_axis") ||
        !identical(observed, descriptor$cell_order_identity))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Session-cell output axis differs from its authenticated core snapshot.",
        "resolution")
    return(list(input_name = NULL, registry_read = read_name, cells = cells,
      derivation = source, descriptor = descriptor))
  }
  input_name <- as.character(policy$cell_axis$input)[1]
  value <- inputs[[input_name]]
  if (is.null(value)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    paste0("Authenticated cell-axis input is absent: ", input_name),
    "resolution")
  available <- .wb_operation_pack_v3_distinct_first(
    .wb_operation_pack_v2_primitive_cells(value))
  cells <- if (identical(source, "effective_cells_v1")) {
    selected <- as.character(effective_cells %||% available)
    if (length(setdiff(selected, available)) || anyDuplicated(selected))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Effective cells exceed or duplicate the authenticated input axis.",
        "resolution")
    selected
  } else if (identical(source,
      "distinct_input_cells_first_occurrence_v1")) available else
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
      paste0("Unknown authenticated cell-axis source: ", source),
      "resolution")
  list(input_name = input_name, cells = cells, derivation = source)
}

.wb_operation_pack_v3_string_vector <- function(value, parameter) {
  value <- unlist(value %||% character(), use.names = FALSE)
  if (!is.character(value) || anyNA(value)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    paste0("Parameter '", parameter, "' must resolve to strings."),
    "resolution")
  as.character(value)
}

.wb_operation_pack_v3_group_values <- function(value, prefix) {
  if (is.character(value)) {
    groups <- list(value)
    names(groups) <- "module1"
    return(groups)
  }
  if (!is.list(value)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Feature groups must be a string vector or a list of string vectors.",
    "resolution")
  names_in <- names(value)
  fully_named <- length(value) > 0L && !is.null(names_in) &&
    length(names_in) == length(value) && all(nzchar(names_in))
  names(value) <- if (fully_named) names_in else paste0(
    if (is.null(names_in) || !any(nzchar(names_in))) "module" else prefix,
    seq_along(value))
  value
}

.wb_operation_pack_v3_parameter_key_axis <- function(spec, inputs, params,
                                                       input_records) {
  groups_parameter <- as.character(spec$groups_parameter)[1]
  matrix_input <- as.character(spec$matrix_input)[1]
  prefix_parameter <- as.character(spec$name_prefix_parameter)[1]
  prefix <- as.character(params[[prefix_parameter]] %||% "")[1]
  if (!nzchar(prefix)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    paste0("Feature-group prefix parameter is empty: ", prefix_parameter),
    "resolution")
  groups <- .wb_operation_pack_v3_group_values(params[[groups_parameter]],
    prefix)
  if (anyNA(names(groups)) || any(!nzchar(names(groups))) ||
      anyDuplicated(names(groups))) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Resolved feature-group keys must be unique and nonempty.", "resolution")
  features <- as.character(inputs[[matrix_input]]$feature_id %||% character())
  missing_spec <- spec$missing_feature_policy
  missing_policy <- if (identical(as.character(missing_spec$source)[1],
      "fixed_drop_v1")) "drop" else as.character(params[[as.character(
        missing_spec$parameter)[1]]])[1]
  if (!missing_policy %in% c("drop", "error"))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Resolved missing-feature policy is invalid.", "resolution")
  resolved <- lapply(seq_along(groups), function(i) {
    input <- .wb_operation_pack_v3_string_vector(groups[[i]],
      groups_parameter)
    input <- input[!duplicated(input)]
    matched <- input[input %in% features]
    missing <- input[!input %in% features]
    if (length(missing) && identical(missing_policy, "error"))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        paste0("Feature group '", names(groups)[[i]],
          "' contains missing features."), "resolution")
    list(key = names(groups)[[i]], features_input = unname(as.list(input)),
      features_matched = unname(as.list(matched)),
      features_missing = unname(as.list(missing)))
  })
  empty <- !lengths(lapply(resolved, `[[`, "features_matched"))
  if (any(empty) && identical(as.character(spec$empty_group_policy)[1],
      "error")) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "A resolved feature group is empty after exact matching.", "resolution")
  resolved <- resolved[!empty]
  if (!length(resolved) && identical(as.character(spec$zero_key_policy)[1],
      "error")) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "The authenticated key axis may not be empty.", "resolution")
  input_record <- input_records[[matrix_input]]
  resolution <- list(source = "resolved_parameter_feature_groups_v1",
    groups_parameter = groups_parameter, matrix_input = matrix_input,
    matrix_input_descriptor_identity =
      .wb_operation_pack_v3_unscoped_identity(
        input_record$descriptor_identity),
    matrix_feature_axis_identity = input_record$feature_order_identity,
    name_prefix_parameter = prefix_parameter, name_prefix_value = prefix,
    matching = "exact_feature_id_v1",
    normalization = "ordered_unique_features_v1",
    generated_names = "legacy_module_group_names_v1",
    missing_feature_policy = missing_policy,
    empty_group_policy = as.character(spec$empty_group_policy)[1],
    zero_key_policy = as.character(spec$zero_key_policy)[1], groups = resolved)
  list(keys = vapply(resolved, `[[`, character(1), "key"),
    resolution = resolution)
}

.wb_operation_pack_v3_input_key_axis <- function(spec, inputs, params,
                                                   input_records) {
  input_name <- as.character(spec$input)[1]
  value <- inputs[[input_name]]
  available <- .wb_operation_pack_v3_distinct_first(value$key %||% character())
  selector_parameter <- as.character(spec$selector_parameter %||% "")[1]
  selector <- if (nzchar(selector_parameter) && !is.null(params[[selector_parameter]]))
    .wb_operation_pack_v3_string_vector(params[[selector_parameter]],
      selector_parameter) else NULL
  if (!is.null(selector) && (anyDuplicated(selector) ||
      length(setdiff(selector, available)))) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Key selector contains duplicates or unknown input-family keys.",
    "resolution")
  keys <- selector %||% available
  if (!length(keys) && identical(as.character(spec$zero_key_policy)[1],
      "error")) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "The authenticated key axis may not be empty.", "resolution")
  resolution <- list(source = "input_keys_with_optional_selector_v1",
    input = input_name,
    input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
      input_records[[input_name]]$descriptor_identity),
    selector_parameter = if (nzchar(selector_parameter)) selector_parameter else NULL,
    selector_value = if (is.null(selector)) NULL else unname(as.list(selector)),
    no_selector_order = "first_occurrence_v1",
    selector_order = "normalized_parameter_order_v1",
    unknown_key_policy = "error",
    zero_key_policy = as.character(spec$zero_key_policy)[1],
    keys = unname(as.list(keys)))
  list(keys = keys, resolution = resolution)
}

.wb_operation_pack_v3_declared_prefix_key_axis <- function(spec, params) {
  base_keys <- as.character(unlist(spec$keys, use.names = FALSE))
  parameter <- as.character(spec$prefix_parameter)[1]
  prefix <- as.character(params[[parameter]] %||% "")[1]
  keys <- paste0(prefix, base_keys)
  resolution <- list(source = "declared_keys_with_optional_prefix_v1",
    base_keys = unname(as.list(base_keys)), prefix_parameter = parameter,
    prefix_value = prefix, keys = unname(as.list(keys)))
  list(keys = keys, resolution = resolution)
}

.wb_operation_pack_v3_cartesian_order_identity <- function(keys, cells) {
  # Same canonical list-of-pairs preimage as the historical long owner, emitted
  # in bounded cell partitions instead of constructing K*N strings/lists.
  sha <- .wb_graph_token_hash(function(emit) {
    emit("["); first <- TRUE
    for (key in keys) {
      key_token <- .wb_operation_pack_canonical_json(key)
      if (length(cells)) for (start in seq.int(1L, length(cells), by = 1024L)) {
        selected <- cells[seq.int(start, min(length(cells), start + 1023L))]
        tokens <- .wb_operation_pack_canonical_string_tokens(selected)
        if (!first) emit(",")
        emit(paste0('{"cell_id":', tokens, ',"key":', key_token, '}', collapse = ","))
        first <- FALSE
      }
    }
    emit("]")
  }, .wb_graph_budgets())
  list(scheme = "scworkbench.row_order.v1", sha256 = sha)
}

.wb_operation_pack_v3_cardinality_grant <- function(policy, output,
                                                      inputs, params,
                                                      input_records,
                                                      effective_cells = NULL,
                                                      registry_records = list()) {
  cell_axis <- .wb_operation_pack_v3_effective_cell_axis(policy, inputs,
    effective_cells, registry_records)
  shape <- as.character(policy$shape)[1]
  input_record <- if (is.null(cell_axis$input_name)) NULL else
    input_records[[cell_axis$input_name]]
  value <- list(
    schema = "scworkbench.operation_pack.output_cardinality_grant.v1",
    output = as.character(output$name)[1], kind = as.character(output$kind)[1],
    policy = "authenticated_output_axes_v1", shape = shape,
    row_order = as.character(policy$row_order)[1],
    missing_values = as.character(policy$missing_values)[1],
    cell_axis_source = if (!is.null(cell_axis$registry_read)) list(
      source = cell_axis$derivation,
      registry_read = cell_axis$registry_read,
      descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
        cell_axis$descriptor$descriptor_identity),
      selection_identity = cell_axis$descriptor$selection_identity) else list(
        input_name = cell_axis$input_name,
        input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
          input_record$descriptor_identity), derivation = cell_axis$derivation),
    cell_axis_count = as.integer(length(cell_axis$cells)),
    cell_axis_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cell_axis$cells))))
  keys <- character()
  if (shape %in% c("cell_key_cartesian",
      "bounded_grouped_cell_key_cartesian")) {
    spec <- policy$key_axis
    bounded <- identical(as.character(spec$source)[1],
      "declared_bounded_key_groups_v1")
    key_state <- if (bounded) list(keys = character(), resolution = list(
      source = "declared_bounded_key_groups_v1",
      required_keys = spec$required_keys,
      optional_groups = spec$optional_groups,
      selection_owner = spec$selection_owner,
      group_order = spec$group_order)) else if (identical(as.character(spec$source)[1],
        "resolved_parameter_feature_groups_v1"))
      .wb_operation_pack_v3_parameter_key_axis(spec, inputs, params,
        input_records) else if (identical(as.character(spec$source)[1],
          "declared_keys_with_optional_prefix_v1"))
        .wb_operation_pack_v3_declared_prefix_key_axis(spec, params) else
        .wb_operation_pack_v3_input_key_axis(spec, inputs, params,
          input_records)
    keys <- key_state$keys
    if (length(keys) && length(cell_axis$cells) >
        floor(.Machine$integer.max / length(keys)))
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "Authenticated output cardinality overflows the integer boundary.",
        "resolution")
    if (bounded) {
      required <- as.character(unlist(spec$required_keys, use.names = FALSE))
      optional <- unlist(lapply(spec$optional_groups, function(x)
        as.character(unlist(x$keys, use.names = FALSE))), use.names = FALSE)
      value$minimum_key_count <- as.integer(length(required))
      value$maximum_key_count <- as.integer(length(c(required, optional)))
      value$minimum_row_count <- as.integer(length(required) * length(cell_axis$cells))
      value$maximum_row_count <- as.integer(length(c(required, optional)) * length(cell_axis$cells))
    } else {
      value$key_axis_count <- as.integer(length(keys))
      value$key_axis <- unname(as.list(keys))
    }
    value$key_axis_resolution <- key_state$resolution
    if (!bounded) {
      value$key_axis_order_identity <- .wb_operation_pack_v2_identity_plain(
        "scworkbench.row_order.v1", unname(as.list(keys)))
      value$expected_row_count <- as.integer(length(keys) * length(cell_axis$cells))
      value$row_order_identity <- .wb_operation_pack_v3_cartesian_order_identity(keys, cell_axis$cells)
    }
  } else {
    value$expected_row_count <- as.integer(length(cell_axis$cells))
    value$row_order_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.row_order.v1", unname(as.list(cell_axis$cells)))
  }
  value$cardinality_grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.output_cardinality_grant.v1",
    "grant excluding cardinality_grant_identity", value)
  attr(value, "operation_pack_v3_cells") <- cell_axis$cells
  value
}

.wb_operation_pack_v3_missing_count <- function(x) {
  if (is.list(x)) return(sum(vapply(x, is.null, logical(1))))
  sum(is.na(x))
}

.wb_operation_pack_v3_observe_cardinality <- function(value, grant) {
  shape <- as.character(grant$shape)[1]
  if (.wb_family_rectangular(value) && identical(shape, "cell_key_cartesian")) {
    .wb_family_validate(value, scan = TRUE)
    cells <- attr(grant, "operation_pack_v3_cells")
    keys <- as.character(unlist(grant$key_axis, use.names = FALSE))
    dimensions <- if (.wb_family_owned(value)) as.integer(dim(value$value)) else
      value$rectangular$payload$dimensions
    if (!.wb_family_owned(value)) .wb_family_payload_file(NULL, value, verify = TRUE)
    missing <- 0
    for (ks in wb_partition_axis(value$key, 128L))
      for (cs in wb_partition_axis(value$cell_id, 128L))
        missing <- missing + sum(is.na(.wb_family_read_block(NULL, value, ks, cs)))
    if (is.null(cells) || !identical(value$key, keys) ||
        !identical(value$cell_id, cells) ||
        !identical(value$rectangular$row_order, "key_major") ||
        !identical(dimensions, c(length(keys), length(cells))) ||
        (identical(grant$missing_values, "forbidden") && missing > 0L))
      .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
        "Compact family differs from the exact granted Cartesian axes, coverage, order, or missing-value policy.", "audit")
    out <- list(schema = "scworkbench.operation_pack.observed_output_cardinality.v1",
      cardinality_grant_identity = grant$cardinality_grant_identity,
      shape = shape, observed_row_count = as.integer(length(keys) * length(cells)),
      observed_cell_axis_count = as.integer(length(cells)),
      observed_cell_axis_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.cell_order.v1", unname(as.list(cells))),
      observed_key_axis_count = as.integer(length(keys)),
      observed_key_axis_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.row_order.v1", unname(as.list(keys))),
      observed_row_order_identity = .wb_operation_pack_v3_cartesian_order_identity(keys, cells),
      missing_count = as.integer(missing), semantic_validation = "passed")
    out$observed_cardinality_identity <- .wb_operation_pack_v2_identity_scoped(
      "scworkbench.operation_pack.observed_output_cardinality.v1",
      "observation excluding observed_cardinality_identity", out)
    return(out)
  }
  cell_id <- as.character(value$cell_id %||% character())
  missing <- .wb_operation_pack_v3_missing_count(value$value %||% list())
  if (identical(grant$missing_values, "forbidden") && missing > 0L)
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Authenticated output contains forbidden missing values.", "audit")
  if (anyNA(cell_id) || any(!nzchar(cell_id))) .wb_operation_pack_v3_error(
    "PYBENCH_OUTPUT_INVALID", "Authenticated output has invalid cell IDs.",
    "audit")
  if (shape %in% c("cell_key_cartesian",
      "bounded_grouped_cell_key_cartesian")) {
    key <- as.character(value$key %||% character())
    expected_cells <- attr(grant, "operation_pack_v3_cells") %||%
      rep(NA_character_, as.integer(grant$cell_axis_count))
    bounded <- identical(shape, "bounded_grouped_cell_key_cartesian")
    observed_keys <- .wb_operation_pack_v3_distinct_first(key)
    selected_groups <- character()
    expected_keys <- if (bounded) {
      resolution <- grant$key_axis_resolution
      required <- as.character(unlist(resolution$required_keys,
        use.names = FALSE))
      groups <- resolution$optional_groups %||% list()
      cursor <- length(required) + 1L
      for (group in groups) {
        group_keys <- as.character(unlist(group$keys, use.names = FALSE))
        if (length(observed_keys) >= cursor &&
            identical(observed_keys[cursor:min(length(observed_keys),
              cursor + length(group_keys) - 1L)], group_keys)) {
          selected_groups <- c(selected_groups, as.character(group$name)[1])
          cursor <- cursor + length(group_keys)
        }
      }
      expected <- c(required, unlist(lapply(groups[vapply(groups,
        function(x) as.character(x$name)[1] %in% selected_groups,
        logical(1))], function(x) as.character(unlist(x$keys,
          use.names = FALSE))), use.names = FALSE))
      if (!identical(observed_keys, expected))
        .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
          "Cell-vector-family keys are not complete declared bounded groups in manifest order.",
          "audit")
      expected
    } else as.character(unlist(grant$key_axis, use.names = FALSE))
    expected_pairs <- unlist(lapply(expected_keys, function(k) lapply(expected_cells,
        function(cell) list(key = k, cell_id = cell))), recursive = FALSE)
    observed_pairs <- unname(Map(function(k, cell) list(key = k,
      cell_id = cell), key, cell_id))
    expected_row_count <- length(expected_keys) * length(expected_cells)
    if (length(key) != expected_row_count ||
        anyDuplicated(paste(key, cell_id, sep = "\034")) ||
        !identical(observed_pairs, expected_pairs))
      .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
        "Cell-vector-family rows are not the exact granted Cartesian product in key-major order.",
        "audit")
    observed_cells <- .wb_operation_pack_v3_distinct_first(cell_id)
    out <- list(
      schema = "scworkbench.operation_pack.observed_output_cardinality.v1",
      cardinality_grant_identity = grant$cardinality_grant_identity,
      shape = shape, observed_row_count = as.integer(length(key)),
      observed_cell_axis_count = as.integer(length(observed_cells)),
      observed_cell_axis_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.cell_order.v1", unname(as.list(observed_cells))),
      observed_key_axis_count = as.integer(length(observed_keys)),
      observed_key_axis_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.row_order.v1", unname(as.list(observed_keys))),
      observed_row_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.row_order.v1", observed_pairs),
      missing_count = as.integer(missing), semantic_validation = "passed")
    if (bounded) {
      out$observed_key_axis <- unname(as.list(observed_keys))
      out$selected_optional_groups <- unname(as.list(selected_groups))
      out$selected_optional_groups_identity <-
        .wb_operation_pack_v2_identity_plain(
          "scworkbench.operation_pack.selected_optional_groups.v1",
          out$selected_optional_groups)
    }
  } else {
    expected_cells <- attr(grant, "operation_pack_v3_cells") %||%
      rep(NA_character_, as.integer(grant$cell_axis_count))
    if (length(cell_id) != as.integer(grant$expected_row_count) ||
        anyDuplicated(cell_id) || !identical(cell_id, expected_cells))
      .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
        "Cell vector is not one row per granted distinct cell in order.",
        "audit")
    out <- list(
      schema = "scworkbench.operation_pack.observed_output_cardinality.v1",
      cardinality_grant_identity = grant$cardinality_grant_identity,
      shape = shape, observed_row_count = as.integer(length(cell_id)),
      observed_cell_axis_count = as.integer(length(cell_id)),
      observed_cell_axis_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.cell_order.v1", unname(as.list(cell_id))),
      observed_row_order_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.row_order.v1", unname(as.list(cell_id))),
      missing_count = as.integer(missing), semantic_validation = "passed")
  }
  out$observed_cardinality_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.observed_output_cardinality.v1",
    "observation excluding observed_cardinality_identity", out)
  out
}


.wb_operation_pack_v3_atomic_canonical_json <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", .wb_allocate_identifier("", 12L,
    purpose = "operation-pack v3 canonical JSON publication"))
  on.exit(if (file.exists(temporary)) unlink(temporary, force = TRUE),
    add = TRUE)
  writeBin(charToRaw(.wb_operation_pack_canonical_json(value)), temporary)
  if (!file.rename(temporary, path))
    .wb_operation_pack_v3_error("PYBENCH_PUBLICATION_FAILED",
      paste0("Could not publish canonical ", basename(path), "."),
      "staging")
  invisible(path)
}


.wb_operation_pack_v3_matrix_slice_content <- function(values, features,
                                                         cells) {
  # Bound conversion/coordinate work as well as the returned column block.
  # The canonical concatenation and global column ordinals are unchanged.
  allowance <- min(33554432, as.numeric(getOption(
    "scworkbench.max_dense_materialize_mb", 256)) * 1024^2 / 8)
  width <- max(1L, min(128L, floor(allowance / max(1, 64 * length(features)))))
  .wb_operation_pack_matrix_stream_identity(features, cells,
    function(columns) values[, columns, drop = FALSE], width,
    .owned_csc = values)
}


.wb_operation_pack_v3_matrix_identity_bundle <- function(bundle, matrix_id) {
  # A directly attached matrix has an exact-source legacy leaf overlay.
  # Its original tree is the durable identity. Invocation results always
  # use the stage snapshot so their sealed owner is checked on each read.
  if (!is.null(.wb_stage_index(bundle))) {
    fragments <- wb_matrix_fragments(bundle, matrix_id)
    if (!nrow(fragments) || !all(startsWith(fragments$path, "mat/"))) return(bundle)
  }
  source <- bundle$staging_source_bundle %||% NULL
  if (inherits(source, "scworkbench_bundle") &&
      nrow(DBI::dbGetQuery(source$con,
        "SELECT 1 FROM matrices WHERE matrix_id=? LIMIT 1;",
        params = list(as.character(matrix_id)[1]))) == 1L) source else bundle
}

.wb_operation_pack_v3_matrix_stage_tree_sha256 <- function(bundle, relative) {
  root <- .wb_read_path(bundle, relative, "directory", "typed-slice matrix fragment")
  entries <- sort(as.character(fs::dir_ls(root, recurse = TRUE,
    type = "any", all = TRUE, follow = FALSE)), method = "radix")
  source <- bundle$staging_source_bundle %||% NULL
  rows <- lapply(entries, function(entry) {
    suffix <- substring(entry, nchar(root) + 2L)
    link <- Sys.readlink(entry)
    if (nzchar(link)) {
      .wb_assert(!dir.exists(entry) &&
        inherits(source, "scworkbench_bundle"),
        "Typed-slice matrix fragment contains an unauthorized link.")
      expected_relative <- file.path(relative, suffix)
      expected <- .wb_path_status(source$dir, expected_relative,
        expected_type = "file", must_exist = TRUE,
        purpose = "committed typed-slice matrix leaf")
      .wb_assert(isTRUE(expected$ok) &&
        identical(normalizePath(entry, winslash = "/", mustWork = TRUE),
          expected$absolute),
        "Typed-slice matrix fragment link differs from its committed leaf.")
    } else {
      .wb_assert(.wb_path_inside(normalizePath(entry, winslash = "/",
        mustWork = TRUE), root),
        "Typed-slice matrix fragment contains an escaped entry.")
    }
    if (dir.exists(entry)) return(NULL)
    list(path = suffix, sha256 = .wb_prov_sha256_file(entry))
  })
  .wb_prov_sha256_object(Filter(Negate(is.null), rows))
}

.wb_operation_pack_v3_matrix_consumed_identity <- function(bundle, matrix_id,
    phase = "audit") {
  tryCatch({
    frags <- wb_matrix_fragments(bundle, matrix_id)
    .wb_assert(nrow(frags) > 0L && "path" %in% names(frags),
      "Typed-slice matrix has no registered backing fragments.")
    rows <- lapply(seq_len(nrow(frags)), function(i) {
      columns <- intersect(c("matrix_id", "storage", "n_features",
        "n_cells", "feature_ids_json", "cell_ids_json", "source",
        "description"), names(frags))
      list(fragment = as.list(frags[i, columns, drop = FALSE]),
        payload_sha256 = .wb_operation_pack_v3_matrix_stage_tree_sha256(
          bundle, as.character(frags$path[[i]])))
    })
    list(content_identity_scheme = unname(
      .wb_content_identity_schemes()[["matrix"]]),
      content_sha256 = .wb_prov_sha256_object(list(kind = "matrix",
        matrix_id = matrix_id, fragments = rows)),
      verification_status = "content_verified")
  }, error = function(error) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    paste0("Typed-slice matrix source cannot be authenticated: ",
      conditionMessage(error)), phase))
}


.wb_operation_pack_v3_artifact_ref <- function(ref) {
  if (is.list(ref) && nzchar(as.character(ref$artifact_id %||% "")[1]))
    return(list(artifact_id = as.character(ref$artifact_id)[1],
      output = as.character(ref$output %||% "")[1]))
  if (is.list(ref) && identical(as.character(ref$ref_type %||% "")[1],
      "artifact")) return(list(artifact_id = as.character(ref$artifact_id)[1],
    output = as.character(ref$output %||% "")[1]))
  if (is.list(ref) && identical(as.character(ref$type %||% "")[1],
      "artifact")) return(list(artifact_id = as.character(ref$value)[1],
    output = as.character(ref$output %||% "")[1]))
  if (is.character(ref) && length(ref) == 1L && nzchar(ref))
    return(list(artifact_id = as.character(ref)[1], output = ""))
  NULL
}

.wb_operation_pack_v3_artifact_producer_output <- function(bundle, artifact_id) {
  artifact <- DBI::dbGetQuery(bundle$con,
    "SELECT provenance_snapshot_id FROM artifacts WHERE artifact_id=?;",
    params = list(artifact_id))
  if (nrow(artifact) != 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact-backed input is absent or ambiguous.", "resolution")
  snapshot_id <- .wb_operation_pack_v3_scalar_db(
    artifact$provenance_snapshot_id)
  output <- DBI::dbGetQuery(bundle$con, paste0(
    "SELECT content_identity_scheme,content_sha256,verification_status,primitive_kind ",
    "FROM prov_run_outputs WHERE snapshot_id=? AND artifact_id=?;"),
    params = list(snapshot_id, artifact_id))
  if (nrow(output) != 1L || !identical(as.character(
      output$verification_status[[1]]), "content_verified"))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Artifact-backed input lacks one content-verified producer output.",
      "resolution")
  output
}

.wb_operation_pack_v3_assert_artifact_source_identity <- function(stored,
    observed) {
  if (inherits(observed, "error") ||
      !identical(as.character(observed$verification_status)[1],
        "content_verified") ||
      !identical(stored, list(
        scheme = as.character(observed$content_identity_scheme)[1],
        sha256 = as.character(observed$content_sha256)[1])))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Artifact-backed input does not match its durable producer identity.",
      "resolution")
  invisible(TRUE)
}


.wb_operation_pack_v3_scalar_db <- function(x, nullable = FALSE) {
  value <- if (length(x)) as.character(x[[1]]) else NA_character_
  if (is.na(value) || !nzchar(value)) {
    if (nullable) return(NULL)
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Required provenance field is empty.", "resolution")
  }
  value
}

.wb_operation_pack_v3_head_snapshot <- function(row) {
  heads <- tryCatch(jsonlite::fromJSON(as.character(
    row$head_run_ids_json[[1]]), simplifyVector = FALSE), error = identity)
  if (inherits(heads, "error") || !is.list(heads) ||
      any(!vapply(heads, is.character, logical(1))))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Producer provenance head has invalid ordered run IDs.", "resolution")
  value <- list(snapshot_id = .wb_operation_pack_v3_scalar_db(row$snapshot_id),
    schema_version = .wb_operation_pack_v3_scalar_db(row$schema_version),
    head_run_ids = unname(heads), n_runs = as.integer(row$n_runs[[1]]),
    n_artifacts = as.integer(row$n_artifacts[[1]]),
    commit_id = .wb_operation_pack_v3_scalar_db(row$commit_id, TRUE),
    replay_status = .wb_operation_pack_v3_scalar_db(row$replay_status, TRUE))
  if (is.na(value$n_runs) || value$n_runs < 0L || is.na(value$n_artifacts) ||
      value$n_artifacts < 0L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Producer provenance head counts are invalid.", "resolution")
  value$source_snapshot_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.provenance.snapshot_head.v1",
    "snapshot head excluding source_snapshot_identity", value)
  value
}

.wb_operation_pack_v3_lifecycle_snapshot <- function(con, artifact_id) {
  life <- DBI::dbGetQuery(con,
    "SELECT * FROM entity_lifecycle WHERE entity_kind='artifact' AND entity_id=?;",
    params = list(artifact_id))
  if (nrow(life) != 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact ancestry requires one durable lifecycle row.", "resolution")
  edges <- DBI::dbGetQuery(con, paste0(
    "SELECT successor_kind,successor_id,predecessor_kind,predecessor_id,relationship_type ",
    "FROM entity_supersessions WHERE (successor_kind='artifact' AND successor_id=?) ",
    "OR (predecessor_kind='artifact' AND predecessor_id=?);"),
    params = list(artifact_id, artifact_id))
  edge_values <- lapply(seq_len(nrow(edges)), function(i) list(
    successor_kind = as.character(edges$successor_kind[[i]]),
    successor_id = as.character(edges$successor_id[[i]]),
    predecessor_kind = as.character(edges$predecessor_kind[[i]]),
    predecessor_id = as.character(edges$predecessor_id[[i]]),
    relationship_type = as.character(edges$relationship_type[[i]])))
  edge_key <- function(x) paste(unlist(x, use.names = FALSE), collapse = "\034")
  incoming <- Filter(function(x) identical(x$successor_kind, "artifact") &&
    identical(x$successor_id, artifact_id), edge_values)
  outgoing <- Filter(function(x) identical(x$predecessor_kind, "artifact") &&
    identical(x$predecessor_id, artifact_id), edge_values)
  incoming <- incoming[order(vapply(incoming, edge_key, character(1)),
    method = "radix")]
  outgoing <- outgoing[order(vapply(outgoing, edge_key, character(1)),
    method = "radix")]
  tombstone <- DBI::dbGetQuery(con, paste0(
    "SELECT tombstone_state FROM entity_tombstones ",
    "WHERE entity_kind='artifact' AND entity_id=?;"), params = list(artifact_id))
  if (nrow(tombstone) > 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact has ambiguous tombstone evidence.", "resolution")
  result <- list(state = as.character(life$lifecycle_state[[1]]),
    identity = list(scheme = .wb_operation_pack_v3_scalar_db(
      life$identity_scheme), sha256 = .wb_operation_pack_v3_scalar_db(
        life$identity_hash)),
    provenance_bound = as.integer(life$provenance_bound[[1]]),
    incoming_supersedes = unname(incoming),
    outgoing_superseded_by = unname(outgoing),
    tombstone_state = if (nrow(tombstone)) as.character(
      tombstone$tombstone_state[[1]]) else NULL)
  if (!identical(result$state, "current") ||
      !identical(result$provenance_bound, 1L) || length(outgoing) ||
      !is.null(result$tombstone_state) ||
      !grepl("^[0-9a-f]{64}$", result$identity$sha256))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Artifact ancestry requires a current provenance-bound nonsuperseded source.",
      "resolution")
  result
}

.wb_operation_pack_v3_artifact_ancestry <- function(bundle, declaration,
                                                     input_record, ref,
                                                     params = list()) {
  ref <- .wb_operation_pack_v3_artifact_ref(ref)
  if (is.null(ref)) return(NULL)
  artifact_id <- ref$artifact_id
  con <- bundle$con
  artifact <- DBI::dbGetQuery(con,
    "SELECT * FROM artifacts WHERE artifact_id=?;", params = list(artifact_id))
  if (nrow(artifact) != 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact ancestry source is absent or ambiguous.", "resolution")
  snapshot_id <- .wb_operation_pack_v3_scalar_db(
    artifact$provenance_snapshot_id)
  output <- DBI::dbGetQuery(con, paste0(
    "SELECT * FROM prov_run_outputs WHERE snapshot_id=? AND artifact_id=?;"),
    params = list(snapshot_id, artifact_id))
  if (nrow(output) != 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact producer output is absent or ambiguous in its recorded snapshot.",
    "resolution")
  if (!identical(as.character(output$verification_status[[1]]),
      "content_verified")) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact producer output is not content-verified.", "resolution")
  provenance_output_identity <- list(scheme = .wb_operation_pack_v3_scalar_db(
    output$content_identity_scheme), sha256 = .wb_operation_pack_v3_scalar_db(
      output$content_sha256))
  if (!nzchar(provenance_output_identity$scheme) ||
      !grepl("^[0-9a-f]{64}$", provenance_output_identity$sha256))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Artifact producer output has an invalid durable identity.",
      "resolution")
  # The provenance output identity authenticates the durable artifact record,
  # whereas the reader grant authenticates the rehydrated typed primitive.
  # The ancestry snapshot's content fields bind the latter so independently
  # authored runtimes compare like-for-like scientific content identities.
  stored_content <- input_record$content_identity
  run_id <- .wb_operation_pack_v3_scalar_db(output$run_id)
  run <- DBI::dbGetQuery(con,
    "SELECT * FROM prov_runs WHERE snapshot_id=? AND run_id=?;",
    params = list(snapshot_id, run_id))
  if (nrow(run) != 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact producer run is absent or ambiguous.", "resolution")
  head <- DBI::dbGetQuery(con,
    "SELECT * FROM prov_heads WHERE snapshot_id=?;", params = list(snapshot_id))
  if (nrow(head) != 1L) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Artifact producer head is absent or ambiguous.", "resolution")
  source_snapshot <- .wb_operation_pack_v3_head_snapshot(head)
  if (!run_id %in% as.character(unlist(source_snapshot$head_run_ids,
      use.names = FALSE)) && !nrow(DBI::dbGetQuery(con,
      "SELECT 1 FROM prov_runs WHERE snapshot_id=? AND run_id=?;",
      params = list(snapshot_id, run_id))))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Artifact producer run is not present in the producer snapshot.",
      "resolution")
  lifecycle <- .wb_operation_pack_v3_lifecycle_snapshot(con, artifact_id)
  value <- list(schema = "scworkbench.artifact_ancestry.snapshot.v1",
    attestation_name = as.character(declaration$name)[1],
    input_name = as.character(declaration$input)[1],
    input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
      input_record$descriptor_identity),
    reference_kind = "promoted_artifact", artifact_id = artifact_id,
    artifact_type = as.character(artifact$type[[1]]),
    artifact_lineage_status = .wb_operation_pack_v3_scalar_db(
      artifact$lineage_status, TRUE), artifact_content_identity = stored_content,
    source_run_id = run_id,
    source_run_identity = list(scheme = .wb_operation_pack_v3_scalar_db(
      run$run_hash_scheme), sha256 = .wb_operation_pack_v3_scalar_db(run$run_hash)),
    source_snapshot_id = snapshot_id, source_snapshot = source_snapshot,
    source_output_name = .wb_operation_pack_v3_scalar_db(output$output_name),
    source_output_content_identity = stored_content, lifecycle = lifecycle)
  assertions <- declaration$parameter_assertions %||% list()
  expected <- list(artifact_id = artifact_id, run_id = run_id,
    snapshot_id = snapshot_id)
  for (field in names(assertions)) {
    parameter <- as.character(assertions[[field]])[1]
    supplied <- as.character(params[[parameter]] %||% "")[1]
    if (nzchar(supplied) && !identical(supplied, expected[[field]]))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        paste0("Artifact ancestry parameter assertion differs: ", field),
        "resolution")
  }
  value$snapshot_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.artifact_ancestry.snapshot.v1",
    "snapshot excluding snapshot_identity", value)
  value
}


# Only fresh typed-reader blocks use this handoff. Ordinary R atomic values
# and lists already have copy-on-modify isolation; serializing their numerical
# arrays adds two block-sized copies without strengthening that isolation.
# Keep the existing fallback for mutable references or nonordinary objects.


# Bind the same effective ordered axis used by grants and registry snapshots.
# Backed payload authentication still covers the original source; only its
# descriptor/reader projection changes. In-memory values are sliced once.

# Shared bounded native input reader validation.


# NULL means no aggregate reader admission policy. Dense-conversion guards and
# graph working-unit budgets have separate scopes and never supply a default.
.wb_operation_pack_v3_broker_projection_budget <- function(bundle, policy = NULL) {
  budget <- new.env(parent = emptyenv())
  configured <- getOption("scworkbench.memory_budget_mb", NULL)
  if (!is.null(configured)) {
    .wb_assert(is.numeric(configured) && !is.object(configured) &&
      length(configured) == 1L && !is.na(configured) &&
      is.finite(configured) && configured > 0 && configured <= (2^53-1)/1024^2,
      "Option scworkbench.memory_budget_mb must be NULL or a positive finite MiB value within exact byte arithmetic.")
    configured <- floor(as.double(configured)*1024^2)
    .wb_assert(configured >= 1, "Option scworkbench.memory_budget_mb must admit at least one byte.")
  }
  if (is.null(policy) && !is.null(bundle$con)) policy <- bundle$con@ref$wb_graph_policy
  if (!is.null(policy) && !is.null(bundle$con))
    policy <- .wb_graph_effective_budgets(bundle$con, policy)
  budget$limit <- configured
  budget$source <- "option scworkbench.memory_budget_mb"
  budget$policy <- policy
  budget$disk <- 0
  budget$used <- 0
  budget
}

# Check estimated live reservations before acquisition; callers own release.
# Accounting is not an RSS limit. Arithmetic stays exact without a policy.
.wb_operation_pack_memory_check <- function(budget, bytes, purpose, phase = "execution") {
  valid <- is.numeric(bytes) && !is.object(bytes) && length(bytes) == 1L &&
    !is.na(bytes) && is.finite(bytes) && bytes >= 0
  total <- if (valid) budget$used + bytes else NA_real_
  valid <- valid && is.finite(total) && total <= 2^53-1
  if (!valid) .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
    paste0(purpose, ": invalid or overflowing memory reservation."), phase)
  if (!is.null(budget$limit) && total > budget$limit)
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH", paste0(
      purpose, ": ", budget$source %||% "explicit reader budget",
      " budget=", format(budget$limit, scientific=FALSE), " bytes; live=",
      format(budget$used, scientific=FALSE), " bytes; requested=",
      format(bytes, scientific=FALSE), " bytes."), phase,
      memory_budget_source=budget$source %||% "explicit reader budget")
  invisible(TRUE)
}

# Finite work units remain bounded independently of total axis cardinality.
.wb_operation_pack_memory_block <- function(budget, target = 32*1024^2) {
  if (is.null(budget$limit)) target else max(0, min(target, budget$limit-budget$used))
}

.wb_operation_pack_v3_broker_free_bytes <- function(path) {
  output <- tryCatch(suppressWarnings(system2("df", c("-Pk", shQuote(path)),
    stdout = TRUE, stderr = TRUE)), error = function(error) character())
  status <- attr(output, "status")
  if (!length(output) || (!is.null(status) && status != 0L))
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
      "Private projection spill capacity is unavailable (requires POSIX df -Pk).", "execution")
  fields <- regmatches(utils::tail(output, 1L), regexec(paste0(
    "[[:space:]]([0-9]+)[[:space:]]+([0-9]+)[[:space:]]+",
    "([0-9]+)[[:space:]]+[0-9]+%[[:space:]]"), utils::tail(output, 1L), perl = TRUE))[[1L]]
  available <- if (length(fields) == 4L) suppressWarnings(as.double(fields[[4L]]) * 1024) else NA_real_
  if (length(available) != 1L || !is.finite(available) || available < 0)
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
      "Private projection spill capacity could not be measured.", "execution")
  available
}


.wb_operation_pack_v3_broker_graph_reservation <- function(bundle, budget, policy) {
  reserved <- policy
  for (field in "token_bytes") {
    available <- as.numeric(policy[[field]]) - budget$disk
    if (!is.finite(available) || available <= 0)
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "Private reader spill reservations exhaust the graph token allowance.", "execution")
    reserved[[field]] <- format(floor(available), scientific = FALSE, trim = TRUE)
  }
  reserved <- .wb_graph_budgets(reserved)
  .wb_graph_fd_metadata_reservation(reserved)
  .wb_operation_pack_v4_scoped_graph_budgets(bundle, reserved)
}
