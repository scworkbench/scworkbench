# R/op_interface.R

.wb_op_interface_registry <- function() {
  cat <- .wb_operation_catalog()
  execution_ops <- .wb_ops()
  .wb_interfaces_from_catalog(cat, execution_ops, function(id) .wb_operation_pack_registry$operations[[id]]$definition)
}

.wb_interfaces_from_catalog <- function(cat, execution_ops, definition) {
  lapply(cat, function(x) {
    inputs <- x$inputs %||% list()
    declared_inputs <- c(x$requires %||% list(), x$optional_requires %||% list())
    coverage_modes <- x$coverage %||% list()
    for (nm in names(declared_inputs)) {
      item <- inputs[[nm]] %||% list()
      kind <- as.character(item$kind %||% declared_inputs[[nm]])[1]
      mode <- as.character(coverage_modes[[nm]] %||% "cell_indexed")[1]
      item$effective_cell_coverage <- if (identical(mode, "reference_only")) {
        "reference_only"
      } else if (identical(mode, "model_associated_unless_query_space")) {
        "model_associated_unless_query_space"
      } else if (kind %in% c("path_2d_family")) {
        "none"
      } else if (kind %in% c("feature_table", "obs_table")) {
        "cell_id_column_when_present"
      } else if (kind == "space_path_family") {
        "associated_space"
      } else {
        "cell_indexed"
      }
      inputs[[nm]] <- item
    }
    produces <- x$interface_produces %||% list()
    declared <- x$produces %||% list()
    terminals <- as.character(x$promotable %||% character(0))
    replay_equivalence <- execution_ops[[as.character(x$op_name)]]$replay_equivalence %||% list()
    for (nm in names(declared)) {
      item <- produces[[nm]] %||% list()
      item$output_name <- nm
      item$primitive_kind <- as.character(item$kind %||% declared[[nm]])[1]
      if (is.null(item[["columns"]])) {
        columns <- .wb_primitive_view_columns(item$primitive_kind)
        if (length(columns)) item$columns <- columns
      }
      item$durability_role <- if (nm %in% terminals &&
        .wb_operation_pack_direct_materialization(definition(as.character(x$op_name)),
          nm, item$primitive_kind)) "direct_materialization" else
        if (nm %in% terminals) "terminal_artifact" else "materialization"
      item$promotable_directly <- nm %in% terminals
      item$materialized_by_terminals <- if (nm %in% terminals) nm else terminals
      item$replay_equivalence <- as.character(replay_equivalence[[nm]] %||% "not_comparable")[1]
      produces[[nm]] <- item
    }
    params <- lapply(x$params %||% list(), function(p) {
      p$required <- isTRUE(p$required)
      p$has_default <- "default" %in% names(p)
      p$nullable <- if (!is.null(p$schema)) "null" %in% unlist(p$schema$type) else
        isTRUE(p$nullable) || (p$has_default && is.null(p$default) && !p$required)
      p$allow_non_finite <- isTRUE(p$allow_non_finite)
      p$strict_integer <- as.character(p$type %||% "")[1] %in% c("int", "int_range", "int_vec")
      p$non_empty <- !isTRUE(p$allow_empty) && as.character(p$type %||% "")[1] %in% c(
        "string", "path", "cell_set", "choice", "string_vec", "string_array",
        "cell_ids", "string_vec_or_list", "cell_ids_or_set", "list_or_cell_set", "list"
      )
      p
    })
    rec <- list(
      op_name = as.character(x$op_name),
      title = as.character(x$title %||% ""),
      description = as.character(x$description %||% ""),
      intent = as.character(x$intent %||% character(0)),
      inputs = inputs,
      controls = .wb_op_engine_input_specs(),
      params = params,
      produces = produces,
      replay_equivalence = replay_equivalence,
      chunking = x$chunking %||% NULL
    )
    if (!is.null(x$method)) rec$method <- x$method
    if (!is.null(x$source_pack)) rec$source_pack <- x$source_pack
    if (!is.null(x$definition_sha256)) rec$operation_definition_sha256 <- x$definition_sha256
    if (length(x$scientific_arguments)) rec$scientific_arguments <- x$scientific_arguments
    rec
  })
}


#' List available ops (UI/agent interface)
#'
#' @return Character vector of registered operation names. Use
#'   [wb_op_interface()] for typed inputs, parameters, and outputs.
#' @export
wb_list_ops <- function() {
  names(.wb_op_interface_registry())
}

#' High-level op interface spec (for UIs and agents)
#'
#' JSON-serializable description of inputs/params/outputs.
#' Dynamically injects cell_set choices based on bundle contents.
#'
#' @param op_name Operation name
#' @param bundle Optional scworkbench_bundle (needed for set:* choices)
#'
#' @return A JSON-serializable interface list containing title, intent, typed
#'   inputs, parameters, declared primitive outputs, and chunking metadata.
#'   For table outputs, inspect `produces[[output_name]]$columns` for the
#'   ordered fields of the public view. Each entry describes its name, type,
#'   meaning and optional condition (when). Names containing braces expand
#'   from settings or inputs. Type source inherits the input type and numeric
#'   allows integer or double storage. These descriptions do not validate inputs.
#'   Each `params` entry distinguishes `required` from `has_default`. A declared
#'   `default` may be NULL. For pack parameters, `type` describes the R argument
#'   and `schema` contains the complete declared property, including wire types,
#'   typed `enum` values, bounds and nested item constraints. Use `schema$enum`
#'   for mixed choices and `help` for interpretation. The same records are
#'   available before activation via `wb_operation_pack_validate()` with
#'   `manifest_only = TRUE`.
#'   When present, `scientific_arguments` is keyed by parameter name and
#'   describes accepted forms, scope, origin and nested dependencies. Inspect
#'   the retained run with [wb_prov_run_details()] under
#'   `run$inputs$scientific_arguments` for what actually matched.
#'   A pack may provide a `method` list of scientific notes, named capabilities
#'   and an installed example filename. Omitted metadata means unknown support.
#' @export
wb_op_interface <- function(op_name, bundle = NULL) {
  op_name <- .wb_operation_name_resolve(op_name)
  reg <- .wb_op_interface_registry()

  if (!op_name %in% names(reg)) {
    stop("Unknown op: ", op_name, call. = FALSE)
  }

  .wb_complete_interface(reg[[op_name]], bundle)
}

.wb_complete_interface <- function(spec, bundle = NULL) {
  if (is.null(spec$inputs)) spec$inputs <- list()

  # ---- inject / normalize cell_set ----
  if (is.null(spec$inputs$cell_set)) {
    spec$inputs$cell_set <- list()
  }

  # dynamic choices
  sets <- c("core", "all")
  if (!is.null(bundle)) {
    sets <- unique(c(sets, wb_cell_sets(bundle)))
  }

  spec$inputs$cell_set$type     <- "select"
  spec$inputs$cell_set$label    <- "Cell set"
  spec$inputs$cell_set$choices  <- sets

  # The executor default is part of the public contract.
  if (is.null(spec$inputs$cell_set$default)) {
    spec$inputs$cell_set$default <- .wb_op_engine_input_specs()$cell_set$default
  }
  spec$inputs$cell_set$value_type <- "cell_set"
  spec$inputs$cell_set$required <- FALSE
  spec$inputs$cell_set$non_empty <- TRUE

  if (!is.null(bundle)) {
    op <- .wb_operation_pack_registry$operations[[spec$op_name]]$definition$current_definition
    readers <- c(op$contained_model_reads, op$self_linked_contained_model_reads)
    for (slot in op$inputs) {
      if (!identical(slot$kind, "model_ref") ||
          !any(vapply(readers, function(x) identical(x$input, slot$name), logical(1)))) next
      spec$inputs[[slot$name]]$choices <- .wb_interface_model_choices(bundle, spec$op_name, slot$name)
    }
  }

  spec
}



# Offer executable artifact references keyed by ID. Leave selection explicit
# even for a single match. Compatibility is preflight, not runtime validation.
.wb_interface_model_choices <- function(bundle, operation, input) {
  ids <- sort(wb_art_list(bundle, type = "model_ref")$artifact_id)
  candidates <- list()
  for (id in ids) {
    producer <- .wb_certificate_producer(bundle$con, "artifact", id)
    if (identical(producer$status, "available") &&
        .wb_compat_text(producer$output$output_name)) {
      candidates[[id]] <- wb_ref_artifact(id, producer$output$output_name)
    }
  }
  if (!length(candidates)) return(candidates)
  checks <- wb_client_compatibility(bundle, operation, input, candidates)$checks
  candidates[checks$candidate[checks$status == "compatible"]]
}

.wb_validate_op_interface <- function(spec) {
  .wb_assert(!is.null(spec$op_name) && nzchar(spec$op_name), "spec missing op_name")
  .wb_assert(is.list(spec$inputs), "spec$inputs must be a list")
  .wb_assert(is.list(spec$controls), "spec$controls must be a list")
  .wb_assert(is.list(spec$params), "spec$params must be a list")
  .wb_assert(is.list(spec$produces), "spec$produces must be a list")
  if (length(spec$params)) {
    param_names <- vapply(spec$params, function(p) as.character(p$name %||% "")[1], character(1))
    .wb_assert(all(nzchar(param_names)) && !anyDuplicated(param_names), "spec$params must have unique non-empty names")
    for (p in spec$params) {
      .wb_assert(nzchar(as.character(p$type %||% "")[1]), paste0("parameter '", p$name, "' missing type"))
      if (!is.null(p$choices)) .wb_assert(length(p$choices) > 0L && !anyNA(p$choices), paste0("parameter '", p$name, "' choices invalid"))
      if (!is.null(p$min) && !is.null(p$max)) .wb_assert(p$min <= p$max, paste0("parameter '", p$name, "' has min > max"))
    }
  }
  if (!is.null(spec$chunking)) {
    .wb_assert(is.list(spec$chunking), "spec$chunking must be NULL or a list")
    axis <- spec$chunking$axis %||% NULL
    if (!is.null(axis)) {
      .wb_assert(
        is.character(axis) && length(axis) == 1 && axis %in% c("cells", "features", "groups", "lineages"),
        "spec$chunking$axis must be one of: cells, features, groups, lineages"
      )
    }
  }
  invisible(TRUE)
}

#' @keywords internal
.wb_validate_op_interface_registry <- function() {
  reg <- .wb_op_interface_registry()
  .wb_assert(is.list(reg) && length(reg) > 0, "op interface registry is empty")
  for (nm in names(reg)) {
    spec <- reg[[nm]]
    .wb_validate_op_interface(spec)
    .wb_assert(identical(as.character(spec$op_name), as.character(nm)),
               paste0("op interface key/op_name mismatch: key='", nm, "', op_name='", spec$op_name, "'"))
    out <- spec$produces %||% list()
    if (length(out)) {
      .wb_assert(!is.null(names(out)) && all(nzchar(names(out))),
                 paste0("op interface '", nm, "' produces must be a named list"))
      for (onm in names(out)) {
        k <- out[[onm]]$kind %||% NA_character_
        .wb_assert(is.character(k) && length(k) == 1 && nzchar(k),
                   paste0("op interface '", nm, "' output '", onm, "' missing kind"))
      }
    }
  }
  invisible(TRUE)
}
