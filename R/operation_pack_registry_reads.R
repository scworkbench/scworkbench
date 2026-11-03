# Current authenticated read-only registry snapshots.

.wb_operation_pack_v2_registry_read_error <- function(code, message, phase = "resolution", ...) {
  .wb_operation_pack_v2_error(code, message, phase, ...)
}

.wb_operation_pack_v2_registry_selector <- function(params, declaration) {
  read_value <- function(field) {
    parameter <- as.character(declaration[[field]] %||% "")[1]
    if (!nzchar(parameter)) return(character())
    value <- as.character(unlist(params[[parameter]] %||% character(), use.names = FALSE))
    value <- value[!is.na(value) & nzchar(value)]
    if (anyDuplicated(value)) .wb_operation_pack_v2_registry_read_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Feature-set registry selector '", parameter, "' contains duplicates."))
    sort(value, method = "radix")
  }
  namespaces <- sort(unique(c(read_value("namespace_parameter"),
    read_value("namespaces_parameter"))), method = "radix")
  feature_sets <- read_value("feature_sets_parameter")
  list(
    namespaces = unname(as.list(namespaces)),
    feature_sets = unname(as.list(feature_sets)),
    no_selector_policy = as.character(declaration$no_selector_policy)[1],
    empty_match_policy = as.character(declaration$empty_match_policy)[1]
  )
}

.wb_operation_pack_v2_registry_scalar <- function(value, integer = FALSE) {
  if (!length(value) || is.na(value[[1]])) return(NULL)
  if (isTRUE(integer)) return(as.integer(value[[1]]))
  as.character(value[[1]])
}

.wb_operation_pack_v2_feature_set_registry_snapshot_validate <- function(snapshot) {
  exact_names <- function(value, expected, label) {
    if (!is.list(value) || is.null(names(value)) || !setequal(names(value), expected) ||
        anyDuplicated(names(value))) .wb_operation_pack_v2_registry_read_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Malformed feature-set registry ", label, "."))
  }
  exact_names(snapshot, c("schema", "matrix_id", "feature_universe", "selection", "sets"), "snapshot")
  if (!identical(as.character(snapshot$schema)[1],
      "scworkbench.feature_set_registry.snapshot.v1")) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Feature-set registry snapshot schema is invalid.")
  }
  matrix_id <- as.character(snapshot$matrix_id)[1]
  universe <- as.character(unlist(snapshot$feature_universe, use.names = FALSE))
  if (!nzchar(matrix_id) || anyNA(universe) || any(!nzchar(universe)) || anyDuplicated(universe)) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Feature-set registry matrix binding or feature universe is invalid.")
  }
  exact_names(snapshot$selection,
    c("namespaces", "feature_sets", "no_selector_policy", "empty_match_policy"),
    "selection")
  namespaces <- as.character(unlist(snapshot$selection$namespaces, use.names = FALSE))
  selected_sets <- as.character(unlist(snapshot$selection$feature_sets, use.names = FALSE))
  if (anyNA(c(namespaces, selected_sets)) || any(!nzchar(c(namespaces, selected_sets))) ||
      anyDuplicated(namespaces) || anyDuplicated(selected_sets) ||
      !identical(namespaces, sort(namespaces, method = "radix")) ||
      !identical(selected_sets, sort(selected_sets, method = "radix")) ||
      !identical(as.character(snapshot$selection$no_selector_policy)[1], "all_namespaces") ||
      !as.character(snapshot$selection$empty_match_policy)[1] %in% c("allow", "error")) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Feature-set registry selector normalization is invalid.")
  }
  sets <- snapshot$sets %||% list()
  if (!is.list(sets) || !is.null(names(sets))) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Feature-set registry sets must be an array.")
  }
  set_fields <- c("feature_set", "matrix_id", "n_features", "set_id", "namespace",
    "organism", "source_id", "source_version", "origin", "recipe_json",
    "is_readonly", "created_at", "updated_at", "created_by", "description",
    "memberships")
  keys <- character(length(sets))
  set_names <- character(length(sets))
  for (i in seq_along(sets)) {
    item <- sets[[i]]
    exact_names(item, set_fields, paste0("set at index ", i))
    feature_set <- as.character(item$feature_set)[1]
    set_names[[i]] <- feature_set
    item_matrix <- as.character(item$matrix_id)[1]
    namespace <- as.character(item$namespace %||% "")[1]
    scalar_string <- function(value, nullable = TRUE) {
      (is.null(value) && isTRUE(nullable)) ||
        (is.character(value) && length(value) == 1L && !is.na(value))
    }
    scalar_integer <- function(value) {
      is.numeric(value) && length(value) == 1L && !is.na(value) &&
        is.finite(value) && identical(as.numeric(value), as.numeric(as.integer(value)))
    }
    if (!is.character(item$feature_set) || length(item$feature_set) != 1L ||
        !is.character(item$matrix_id) || length(item$matrix_id) != 1L ||
        !nzchar(feature_set) || !identical(item_matrix, matrix_id) ||
        !scalar_integer(item$n_features) ||
        !scalar_integer(item$is_readonly) ||
        !as.integer(item$is_readonly) %in% c(0L, 1L) ||
        !all(vapply(item[c("set_id", "namespace", "organism", "source_id",
          "source_version", "origin", "recipe_json", "created_at",
          "updated_at", "created_by", "description")], scalar_string,
          logical(1)))) {
      .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Feature-set registry set metadata or matrix binding is invalid.")
    }
    keys[[i]] <- paste(namespace, feature_set, sep = "\r")
    memberships <- item$memberships %||% list()
    if (!is.list(memberships) || !is.null(names(memberships))) {
      .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        paste0("Feature-set registry membership is invalid for '", feature_set, "'."))
    }
    ids <- character(length(memberships)); ranks <- integer(length(memberships))
    for (j in seq_along(memberships)) {
      member <- memberships[[j]]
      exact_names(member, c("feature_id", "rank"), "membership")
      if (!is.character(member$feature_id) || length(member$feature_id) != 1L ||
          !is.numeric(member$rank) || length(member$rank) != 1L ||
          is.na(member$rank) || !is.finite(member$rank) ||
          !identical(as.numeric(member$rank), as.numeric(as.integer(member$rank)))) {
        .wb_operation_pack_v2_registry_read_error(
          "PYBENCH_INPUT_IDENTITY_MISMATCH",
          paste0("Feature-set registry membership is invalid for '",
            feature_set, "'."))
      }
      ids[[j]] <- as.character(member$feature_id)[1]
      ranks[[j]] <- as.integer(member$rank)[1]
    }
    if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
        length(setdiff(ids, universe)) || !identical(ranks, seq_along(ranks)) ||
        !identical(as.integer(item$n_features)[1], length(ids))) {
      .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        paste0("Feature-set registry membership is invalid for '", feature_set, "'."))
    }
  }
  if (anyDuplicated(set_names) || anyDuplicated(keys) ||
      !identical(keys, sort(keys, method = "radix"))) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Feature-set registry rows are duplicated or noncanonical.")
  }
  if (!length(sets) && identical(snapshot$selection$empty_match_policy, "error")) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "No feature sets match the authenticated registry selectors.")
  }
  snapshot
}

.wb_operation_pack_v2_feature_set_registry_snapshot <- function(bundle, declaration,
                                                                  inputs, params) {
  matrix_input <- as.character(declaration$matrix_input)[1]
  matrix_value <- inputs[[matrix_input]]
  matrix_id <- as.character(matrix_value$matrix_id %||% "")[1]
  if (!nzchar(matrix_id)) .wb_operation_pack_v2_registry_read_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Feature-set registry read requires a resolved matrix identifier.")
  # A predecessor materialization in the current session may not yet have a
  # committed payload path. Its already-authenticated input primitive carries
  # the complete ordered feature axis, so registry binding must not reopen the
  # transient matrix through the durable getter merely to recover that axis.
  # Committed symbolic inputs without a bound axis retain the getter path.
  bound_universe <- as.character(matrix_value$feature_id %||% character())
  universe <- if (length(bound_universe)) bound_universe else tryCatch(
    as.character(wb_feature_ids(bundle, matrix_id)),
    error = function(error) .wb_operation_pack_v2_registry_read_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Feature-set registry matrix binding is invalid: ",
        conditionMessage(error))))
  if (!length(universe) || anyNA(universe) || any(!nzchar(universe)) || anyDuplicated(universe)) {
    .wb_operation_pack_v2_registry_read_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Feature-set registry read requires one canonical ordered feature universe.")
  }
  selection <- .wb_operation_pack_v2_registry_selector(params, declaration)
  namespaces <- as.character(unlist(selection$namespaces, use.names = FALSE))
  selected_sets <- as.character(unlist(selection$feature_sets, use.names = FALSE))
  info <- wb_feature_sets(bundle, matrix_id = matrix_id)
  if (length(namespaces)) info <- info[as.character(info$namespace) %in% namespaces, , drop = FALSE]
  if (length(selected_sets)) info <- info[as.character(info$feature_set) %in% selected_sets, , drop = FALSE]
  if (nrow(info)) {
    namespace_order <- as.character(info$namespace)
    namespace_order[is.na(namespace_order)] <- ""
    info <- info[order(namespace_order,
      as.character(info$feature_set), method = "radix"), , drop = FALSE]
  }
  set_rows <- vector("list", nrow(info))
  for (i in seq_len(nrow(info))) {
    feature_set <- as.character(info$feature_set[[i]])
    memberships <- DBI::dbGetQuery(bundle$con, paste(
      "SELECT feature_id, rank FROM feature_set_membership",
      "WHERE matrix_id = ? AND feature_set = ? ORDER BY rank ASC;"),
      params = list(matrix_id, feature_set))
    memberships$feature_id <- as.character(memberships$feature_id)
    memberships$rank <- as.integer(memberships$rank)
    member_rows <- lapply(seq_len(nrow(memberships)), function(j) list(
      feature_id = memberships$feature_id[[j]], rank = memberships$rank[[j]]))
    row <- info[i, , drop = FALSE]
    set_rows[[i]] <- list(
      feature_set = feature_set,
      matrix_id = matrix_id,
      n_features = as.integer(row$n_features[[1]]),
      set_id = .wb_operation_pack_v2_registry_scalar(row$set_id),
      namespace = .wb_operation_pack_v2_registry_scalar(row$namespace),
      organism = .wb_operation_pack_v2_registry_scalar(row$organism),
      source_id = .wb_operation_pack_v2_registry_scalar(row$source_id),
      source_version = .wb_operation_pack_v2_registry_scalar(row$source_version),
      origin = .wb_operation_pack_v2_registry_scalar(row$origin),
      recipe_json = .wb_operation_pack_v2_registry_scalar(row$recipe_json),
      is_readonly = .wb_operation_pack_v2_registry_scalar(row$is_readonly, integer = TRUE),
      created_at = .wb_operation_pack_v2_registry_scalar(row$created_at),
      updated_at = .wb_operation_pack_v2_registry_scalar(row$updated_at),
      created_by = .wb_operation_pack_v2_registry_scalar(row$created_by),
      description = .wb_operation_pack_v2_registry_scalar(row$description),
      memberships = unname(member_rows)
    )
  }
  snapshot <- list(
    schema = "scworkbench.feature_set_registry.snapshot.v1",
    matrix_id = matrix_id,
    feature_universe = unname(as.list(universe)),
    selection = selection,
    sets = unname(set_rows)
  )
  .wb_operation_pack_v2_feature_set_registry_snapshot_validate(snapshot)
}
