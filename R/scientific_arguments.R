# A declaration augments a parameter's wire schema. Public discovery and the
# session writer use this same validated projection, irrespective of client.
.wb_scientific_contracts <- function(op) {
  result <- list()
  schema <- op$params_schema
  fields <- schema$properties
  parameters <- op$public_interface$parameters %||% list()
  named <- function(x) stats::setNames(x, vapply(x, `[[`, character(1), "name"))
  ports <- named(op$inputs)
  outputs <- named(op$outputs)
  readers <- named(op$registry_reads %||% list())
  fail <- function(msg) .wb_operation_pack_assert(FALSE,
    "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", paste(op$qualified_name, msg))
  put <- function(key, spec, forms, origin = "manual") {
    if (!key %in% names(fields) || !is.null(result[[key]]))
      fail(paste("Unknown or duplicate scientific parameter", key))
    spec$forms <- forms
    spec$origin <- origin
    spec$required <- key %in% schema$required || identical(spec$role, "reference_collection")
    spec$help <- named(parameters)[[key]]$help %||% fields[[key]]$description %||% key
    spec$schema <- fields[[key]]
    result[[key]] <<- spec
  }
  for (p in parameters) {
    d <- p$scientific
    if (is.null(d)) next
    port <- ports[[d$scope]]
    if (d$role %in% c("feature_selection", "feature_pairs", "feature_groups")) {
      kind <- if (is.null(d$column_parameter)) "matrix" else "obs_table"
      if (!identical(port$kind, kind) || (!is.null(d$column_parameter) &&
          !d$column_parameter %in% names(fields)))
        fail(paste("Invalid feature universe for", p$name))
      if (!is.null(d$weights_input) && !identical(ports[[d$weights_input]]$kind, "obs_table"))
        fail("Weights must refer to an observation table input.")
    }
    if (d$role == "label_mapping" && !identical(readers[[d$scope]]$kind, "session_cell_axis"))
      fail("A label mapping requires the declared session cell reader.")
    if (d$role == "rank_windows") {
      if (!identical(port$kind, "cell_vector")) fail("Rank windows need an ordered cell vector.")
      d$interval <- "zero-based [rank_start, rank_end)"
      d$directions <- c("up", "down")
      d$omitted <- "whole axis in both directions"
    }
    if (d$role %in% c("rank_windows", "label_mapping") &&
        (is.null(d$result) || !identical(outputs[[d$result]]$kind, "obs_table")))
      fail("Resolution requires a declared observation table output.")
    forms <- switch(d$role, feature_groups = c("character vector", "named list of feature ID vectors"),
      feature_selection = "ordered feature IDs", label_mapping = "named suffix-to-label list",
      feature_pairs = "list of key, feature_a and feature_b records",
      rank_windows = "list of region_id, direction, rank_start and rank_end records")
    put(p$name, d, forms)
  }
  for (port in ports) {
    key <- port$feature_selection_parameter
    if (!is.null(key) && is.null(result[[key]]))
      put(key, list(role = "feature_selection", scope = port$name), "ordered feature IDs")
  }
  for (read in op$artifact_collection_reads) {
    put(read$parameter, list(role = "reference_collection", scope = read$name,
      collection = read), "ordered list of retained references", "retained")
  }
  for (group in op$optional_display_axis_groups) {
    if (group$scope == "collection_item") {
      for (key in names(result)) if (identical(result[[key]]$scope, group$collection_read))
        result[[key]]$display <- group
    } else for (activation in group$activation) {
      put(activation$endpoint_parameter, list(role = "endpoint",
        scope = group$display_space_selector$operation_parameter,
        alternative = activation$top_level_cell_set_parameter,
        exclusive = TRUE, dimensions = group$dimension_count),
        c("finite x and y", "cells or cell_ids", "named cell set"), "manual or registered")
    }
  }
  result
}

.wb_scientific_ids <- function(x, label) {
  if (is.list(x) && is.null(names(x)) &&
      all(vapply(x, function(y) is.character(y) && length(y) == 1L, logical(1))))
    x <- unlist(x, use.names = FALSE)
  .wb_assert(is.character(x) && is.null(dim(x)) && length(x) > 0L &&
    !anyNA(x) && all(nzchar(trimws(x))) && !anyDuplicated(x),
    paste0(label, " must contain unique, nonempty string IDs."))
  unname(x)
}

.wb_scientific_groups <- function(value, label) {
  if (is.character(value)) return(.wb_scientific_ids(value, label))
  .wb_assert(is.list(value) && !is.data.frame(value),
    paste0(label, " requires IDs or a named list of signatures."))
  .wb_scientific_ids(names(value), paste(label, "group names"))
  lapply(value, .wb_scientific_ids, label = label)
}

.wb_scientific_mapping <- function(value, label) {
  .wb_assert(is.list(value) && !is.data.frame(value),
    paste0(label, " requires a named codebook."))
  .wb_scientific_ids(names(value), paste(label, "keys"))
  .wb_assert(all(vapply(value, function(x) is.character(x) && length(x) == 1L &&
    !is.na(x) && nzchar(trimws(x)) && is.null(names(x)), logical(1))),
    paste0(label, " labels must be nonempty strings."))
  value
}

.wb_check_endpoint <- function(endpoint, top, label) {
  if (is.null(endpoint)) return(invisible(NULL))
  fail <- function() .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
    paste0(label, ": choose exactly one endpoint form (finite x/y, cells, cell_ids or cell_set)."),
    "resolution")
  if (!is.null(top)) fail()
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  if (scalar(endpoint)) return(invisible(NULL))
  if (!is.list(endpoint) || is.data.frame(endpoint) || anyDuplicated(names(endpoint))) fail()
  xy <- !is.null(endpoint[["x"]]) || !is.null(endpoint[["y"]])
  alternatives <- c("cells", "cell_ids", "cell_set")
  used <- alternatives[!vapply(alternatives, function(k) is.null(endpoint[[k]]), logical(1))]
  if (xy + length(used) != 1L) fail()
  if (xy) {
    if (!all(vapply(c("x", "y"), function(k) {
      x <- endpoint[[k]]
      is.numeric(x) && length(x) == 1L && is.finite(x)
    }, logical(1)))) fail()
  } else if (used == "cell_set") {
    if (!scalar(endpoint[["cell_set"]])) fail()
  } else .wb_scientific_ids(endpoint[[used]], label)
  invisible(NULL)
}

.wb_scientific_callback_inputs <- function(specs, inputs) {
  for (key in names(specs)) {
    d <- specs[[key]]
    value <- inputs[[key]]
    if (d$role == "feature_groups" && !is.null(value)) {
      if (is.character(value))
        value <- stats::setNames(list(value), inputs$name %||% "selection")
      inputs[[key]] <- lapply(value, function(ids) unname(as.list(ids)))
    }
  }
  inputs
}

# Store the exact ordered group IDs, but identify a large existing axis by
# its source and digest. Singletons stay arrays through JSON round trips.
.wb_scientific_axis <- function(ids) {
  list(count = length(ids), ordered_ids_sha256 = digest::digest(
    as.character(.wb_execution_settings_json(unname(as.list(ids)))),
    algo = "sha256", serialize = FALSE))
}

.wb_scientific_feature_match <- function(ids, universe) {
  ids <- as.character(unlist(ids, use.names = FALSE))
  present <- ids %in% universe
  list(requested = as.list(ids), matched = as.list(ids[present]),
    missing = as.list(ids[!present]))
}

.wb_scientific_records <- function(specs, bundle, inputs, callback, resolved, cells, res) {
  records <- list()
  for (key in names(specs)) {
    d <- specs[[key]]
    x <- inputs[[key]]
    if (d$role == "endpoint" && is.null(x)) x <- inputs[[d$alternative]]
    if (is.null(x) && !d$role %in% c("label_mapping", "rank_windows")) next
    origin <- if (is.null(x)) "default" else d$origin
    r <- list(role = d$role, scope = d$scope, origin = origin)
    if (d$role %in% c("feature_selection", "feature_groups", "feature_pairs")) {
      source <- resolved[[d$scope]]
      if (!is.null(d$column_parameter)) {
        field <- inputs[[d$column_parameter]]
        axis <- unique(as.character(source$table[[field]]))
        r$column <- field
      } else {
        r$matrix_id <- source$matrix_id
        axis <- wb_feature_ids(bundle, r$matrix_id)
      }
      r$universe <- .wb_scientific_axis(axis)
      if (d$role == "feature_pairs") {
        r$definitions <- x
        r$selected <- as.list(inputs$features)
      } else if (d$role == "feature_groups") {
        groups <- callback[[key]]
        if (is.character(x)) r$role <- "feature_selection"
        r$groups <- lapply(groups, .wb_scientific_feature_match, universe = axis)
        if (!is.null(d$weights_input) && !is.null(resolved[[d$weights_input]])) {
          r$weights_input <- d$weights_input
          r$weight_columns <- inputs[c("set_col", "weight_feature_col", "weight_col")]
        }
      } else {
        effective <- axis
        if (!is.null(inputs$feature_set))
          effective <- intersect(wb_feature_set_get(bundle, inputs$feature_set,
            matrix_id = r$matrix_id), axis)
        r$selection <- .wb_scientific_feature_match(x, effective)
        if (!is.null(inputs$feature_set)) {
          r$feature_set <- inputs$feature_set
          r$selection$matched <- as.list(intersect(effective, x))
        }
      }
    } else if (d$role == "label_mapping") {
      r$codebook <- x
      r$universe <- .wb_scientific_axis(cells)
      r$observed <- as.list(unique(as.character(res$outputs[[d$result]]$table$suffix)))
      r$unmapped <- if (is.null(x)) list() else as.list(setdiff(unlist(r$observed), names(x)))
    } else if (d$role == "rank_windows") {
      tab <- res$outputs[[d$result]]$table
      keys <- c("region_id", "direction", "rank_start", "rank_end")
      r$interval <- d$interval
      r$direction <- inputs$pseudotime_direction %||% "ascending"
      r$axis_count <- res$outputs[[d$result]]$meta$n_cells
      r$windows <- lapply(seq_len(nrow(tab)), function(i) as.list(tab[i, keys, drop = FALSE]))
    } else if (d$role == "reference_collection") {
      # References and conditional dependencies live in the recorded inputs
      # and ordinary producer edges. Keep the order without copying payloads.
      r$count <- length(x)
      r$items <- lapply(x, function(item)
        item[c(d$collection$item_key_field, d$collection$order_field)])
      r$reference_slots <- lapply(d$collection$reference_slots,
        function(slot) slot[c("field", "required", "allowed_kinds")])
    } else if (d$role == "endpoint") {
      r$display_space_id <- inputs[[d$scope]]
      r$definition <- x
      r$origin <- if (is.character(x) || !is.null(x[["cell_set"]])) "registered" else "manual"
    } else if (d$role == "external_file") {
      r$source <- res$params$source_identity
      tab <- res$outputs$import_manifest$table
      r$entities <- lapply(seq_len(nrow(tab)), function(i)
        as.list(tab[i, c("matrix_id", "namespace", "feature_set", "status"), drop = FALSE]))
    }
    if (r$origin == "manual") {
      r$author <- inputs$created_by %||% unname(Sys.info()[["user"]])
      r$author_source <- if (is.null(inputs$created_by)) "local_account" else "created_by"
    }
    records[[key]] <- r
  }
  records
}
