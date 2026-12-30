# Current invocation staging, publication, integrity, recovery and shared native capabilities.

.wb_operation_pack_v2_fault <- function(event, ...) {
  hook <- getOption("scworkbench.operation_pack_v2_test_hook", NULL)
  if (is.function(hook)) {
    error <- tryCatch({ hook(event = event, ...); NULL }, error = identity)
    if (!is.null(error)) {
      if (startsWith(event, "catalog_")) stop(error)
      code <- if (event %in% c("before_publication", "published")) {
        "PYBENCH_PUBLICATION_FAILED"
      } else if (event %in% c("before_reopened", "reopened")) {
        "PYBENCH_REOPEN_VALIDATION_FAILED"
      } else if (event %in% c("receipt_received")) {
        "PYBENCH_RECEIPT_MISMATCH"
      } else if (event %in% c("audited")) {
        "PYBENCH_OUTPUT_INVALID"
      } else if (event %in% c("resolved", "preflighted")) {
        "OPERATION_PACK_PREFLIGHT_FAILED"
      } else "PYBENCH_PROCESS_FAILED"
      phase <- if (startsWith(code, "OPERATION_PACK_PREFLIGHT")) "preflight" else if (code == "PYBENCH_PUBLICATION_FAILED") "publication" else if (code == "PYBENCH_REOPEN_VALIDATION_FAILED") "reopen" else if (code == "PYBENCH_RECEIPT_MISMATCH") "receipt" else if (code == "PYBENCH_OUTPUT_INVALID") "audit" else "execution"
      .wb_operation_pack_v2_error(code,
        paste0("Injected ABI v2 failure at ", event, ": ", conditionMessage(error)), phase)
    }
  }
  invisible(TRUE)
}

.wb_operation_pack_v2_store <- function(bundle) {
  file.path(normalizePath(bundle$dir, winslash = "/", mustWork = TRUE),
    "operation_calls")
}

.wb_operation_pack_v2_pending_root <- function(bundle) {
  file.path(.wb_operation_pack_v2_store(bundle), ".pending")
}

.wb_operation_pack_v2_cleanup_empty <- function(bundle) {
  pending <- .wb_operation_pack_v2_pending_root(bundle)
  root <- .wb_operation_pack_v2_store(bundle)
  if (dir.exists(pending) && !length(list.files(pending, all.files = TRUE, no.. = TRUE))) {
    unlink(pending, recursive = TRUE, force = TRUE)
  }
  if (dir.exists(root) && !length(list.files(root, all.files = TRUE, no.. = TRUE))) {
    unlink(root, recursive = TRUE, force = TRUE)
  }
  invisible(TRUE)
}

.wb_operation_pack_v2_safe_component <- function(value, label) {
  value <- as.character(value)[1]
  .wb_operation_pack_assert(nzchar(value) && identical(value, basename(value)) &&
    !value %in% c(".", "..") && !grepl("[/\\\\]", value),
    "PYBENCH_STALE_STAGING_IDENTITY", paste0(label, " is not one safe path component."),
    class = "wb_operation_pack_v2_error")
  value
}

.wb_operation_pack_v2_deep_copy <- function(value) {
  unserialize(serialize(value, NULL, version = 3L))
}


.wb_operation_pack_v2_primitive_cells <- function(value) {
  if (!.wb_is_primitive(value)) return(character())
  as.character(value$cell_id %||% names(value$value %||% character()) %||% character())
}

.wb_operation_pack_v2_primitive_features <- function(value) {
  if (!.wb_is_primitive(value)) return(character())
  if (is.data.frame(value$table) && "feature_id" %in% names(value$table)) {
    return(as.character(value$table$feature_id))
  }
  as.character(value$feature_id %||% character())
}

.wb_operation_pack_v2_bind_inputs <- function(bundle, inputs, effective_cells) {
  cells <- unique(as.character(effective_cells))
  stats::setNames(lapply(names(inputs), function(name) {
    value <- .wb_operation_pack_v2_deep_copy(inputs[[name]])
    kind <- as.character(value$kind %||% "")[1]
    if (identical(kind, "matrix")) {
      matrix_cells <- if (is.null(value$values)) {
        wb_cells_with_matrix(bundle, value$matrix_id)
      } else {
        as.character(value$cell_id %||% colnames(value$values))
      }
      value$cell_id <- cells[cells %in% matrix_cells]
      value$feature_id <- if (is.null(value$values)) {
        wb_feature_ids(bundle, value$matrix_id)
      } else {
        as.character(value$feature_id %||% rownames(value$values))
      }
      if (is.null(value$values)) {
        # The Python ABI transport is a self-contained authenticated JSON
        # projection. Resolve a file-backed core matrix through the public
        # logical getter before hashing/staging it; a null physical-storage
        # placeholder cannot be consumed or authenticated by the recipient
        # process.
        # `wb_slice()` may preserve a sparse backend class. The ABI payload and
        # canonical identity are language-neutral JSON, so materialize the
        # projected slice as an ordinary dense R matrix before either step.
        value$values <- as.matrix(wb_slice(bundle,
          matrix_id = value$matrix_id, features = value$feature_id,
          cells = value$cell_id))
      } else {
        value$values <- value$values[match(value$feature_id,
          as.character(value$feature_id %||% rownames(value$values))),
          match(value$cell_id, matrix_cells), drop = FALSE]
        dimnames(value$values) <- list(value$feature_id, value$cell_id)
      }
      value$dimensions <- as.integer(c(length(value$feature_id), length(value$cell_id)))
      fragments <- if (is.null(value$values)) tryCatch(
        wb_matrix_fragments(bundle, value$matrix_id),
        error = function(error) data.frame()) else data.frame()
      value$storage_profile <- if (nrow(fragments) >= 1L) {
        "matrix_backed_chunked_v1"
      } else value$storage_profile %||% "matrix_ordinary_v1"
    } else if (identical(kind, "cell_vector")) {
      index <- which(as.character(value$cell_id) %in% cells)
      value$cell_id <- as.character(value$cell_id[index])
      value$value <- value$value[index]
      if (!is.null(names(value$value))) names(value$value) <- value$cell_id
    } else if (kind %in% c("space", "space_2d")) {
      coordinates <- value$values
      if (is.null(coordinates)) {
        space_id <- as.character(value$space_id %||% "")[1]
        .wb_operation_pack_assert(nzchar(space_id),
          "PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Space input is missing its symbolic space_id.", phase = "resolution")
        coordinates <- wb_space(bundle, space_id)
      }
      if (is.data.frame(coordinates) && "cell_id" %in% names(coordinates)) {
        cell_ids <- as.character(coordinates$cell_id)
        coordinates <- as.matrix(coordinates[setdiff(names(coordinates),
          "cell_id")])
        rownames(coordinates) <- cell_ids
      }
      .wb_operation_pack_assert(is.matrix(coordinates) &&
          !is.null(rownames(coordinates)), "PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Space input must resolve to a row-named coordinate matrix.",
        phase = "resolution")
      index <- match(cells, rownames(coordinates))
      .wb_operation_pack_assert(!anyNA(index),
        "PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Space input does not cover every effective cell.",
        phase = "resolution")
      value$values <- coordinates[index, , drop = FALSE]
      rownames(value$values) <- cells
      value$cell_id <- cells
      value$dimensions <- as.integer(dim(value$values))
      value$storage_profile <- value$storage_profile %||% "space_dense_v1"
    } else if (kind %in% c("cell_vector_family", "relation_family")) {
      index <- match(cells, unique(as.character(value$cell_id)))
      retained <- cells[!is.na(index)]
      keep <- as.character(value$cell_id) %in% retained
      order_index <- order(match(as.character(value$cell_id[keep]), retained),
        seq_along(value$cell_id)[keep], method = "radix")
      slots <- c("cell_id", "key", "value", "weight", "distance")
      for (slot in intersect(slots, names(value))) value[[slot]] <- value[[slot]][keep][order_index]
    }
    value
  }), names(inputs))
}

.wb_operation_pack_v2_dimensions <- function(value, kind = as.character(value$kind %||% "")[1]) {
  if (identical(kind, "cell_set_admission")) return(as.integer(length(value$cells %||% character())))
  if (identical(kind, "cell_set_family_admission")) return(as.integer(c(
    length(value$sets %||% list()),
    sum(vapply(value$sets %||% list(), function(x) length(x$cells %||% character()), integer(1)))
  )))
  if (.wb_is_primitive(value)) {
    if (.wb_family_rectangular(value)) return(as.integer(c(as.double(length(value$key)) * length(value$cell_id), 3L)))
    if (!is.null(value$values) && length(dim(value$values)) == 2L) return(as.integer(dim(value$values)))
    if (kind %in% c("cell_vector")) return(as.integer(length(value$cell_id %||% value$value)))
    if (kind %in% c("cell_vector_family", "relation_family", "path_2d_family", "space_path_family")) {
      return(as.integer(c(length(value$cell_id %||% value$key %||% value$path_id),
        if (kind == "path_2d_family") 4L else if (kind == "space_path_family") 5L else 3L)))
    }
    if (kind %in% c("feature_table", "obs_table") && is.data.frame(value$table)) return(as.integer(dim(value$table)))
    if (kind == "model_ref") return(1L)
    if (kind %in% c("matrix", "space", "space_2d") && !is.null(value$dimensions)) return(as.integer(value$dimensions))
  }
  1L
}

.wb_operation_pack_v2_input_profile <- function(kind, value) {
  if (kind == "matrix") return(as.character(value$storage_profile %||% "matrix_ordinary_v1")[1])
  if (kind == "space") return(as.character(value$storage_profile %||% "space_dense_v1")[1])
  if (kind == "space_2d") return("space_2d_dense_v1")
  if (kind == "model_ref") return("model_ref_contained_tree_v1")
  if (kind == "path_2d_family") return("path_2d_family_v1")
  if (kind == "space_path_family") return("space_path_family_v1")
  "terminal_primitive_v1"
}

.wb_operation_pack_v2_reader_name <- function(kind) {
  switch(kind, matrix = "read_matrix", space = "read_space", space_2d = "read_space_2d",
    model_ref = "read_model_ref", path_2d_family = "read_path_2d_family",
    space_path_family = "read_space_path_family", "read_terminal_primitive")
}


.wb_operation_pack_v2_identity_plain <- function(scheme, value) {
  list(scheme = scheme, sha256 = .wb_operation_pack_sha256(value))
}

.wb_operation_pack_v2_identity_scoped <- function(scheme, scope, value) {
  list(scheme = scheme, scope = scope, sha256 = .wb_operation_pack_sha256(value))
}

.wb_operation_pack_v2_input_descriptor <- function(name, value, declaration,
                                                     transport_value = NULL,
                                                     g1_model_read = FALSE,
                                                     space_plan = NULL) {
  kind <- as.character(declaration$kind)[1]
  identity_value <- transport_value %||% unclass(value)
  # Only an explicitly declared G1 read replaces this provisional identity
  # with a verified linkage/tree grant and removes the ordinary model reader
  # before execution.  A tree manifest alone does not confer that authority:
  # without G1, model_obj remains identity-bearing if the ordinary reader can
  # deliver it (and a non-JSON value fails closed before dispatch).
  if (identical(kind, "model_ref") && isTRUE(g1_model_read))
    identity_value$model_obj <- NULL
  cells <- if (is.null(transport_value)) .wb_operation_pack_v2_primitive_cells(value) else
    unname(unlist(identity_value$cell_id %||% list(), use.names = FALSE))
  features <- if (is.null(transport_value)) .wb_operation_pack_v2_primitive_features(value) else
    unname(unlist(identity_value$feature_id %||% list(), use.names = FALSE))
  # These three established identities have only two distinct preimages.
  # Canonicalize the actual value once; the fixed wrapper has sorted keys and
  # uses the same canonical encoder for its input name. Scheme labels remain
  # outside the digest, exactly as in identity_plain(). No seal/cache authority
  # is inferred from sharing these invocation-local immutable bytes.
  if (!is.null(space_plan)) {
    stopifnot(identical(kind, "space"), is.null(transport_value), is.null(value$values))
    identities <- .wb_operation_pack_space_envelope_identities(name, value, space_plan)
    value_sha <- identities$value_sha; wrapped_sha <- identities$wrapped_sha
  } else {
    value_json <- .wb_operation_pack_canonical_json(identity_value)
    value_sha <- digest::digest(value_json, algo = "sha256", serialize = FALSE)
    wrapped_json <- enc2utf8(paste0('{"input":',
      .wb_operation_pack_canonical_json(name), ',"value":', value_json, '}'))
    wrapped_sha <- digest::digest(wrapped_json, algo = "sha256", serialize = FALSE)
  }
  descriptor <- list(
    kind = kind, storage_profile = .wb_operation_pack_v2_input_profile(kind, value),
    reader = .wb_operation_pack_v2_reader_name(kind),
    dimensions = unname(as.list(.wb_operation_pack_v2_dimensions(value, kind))),
    alignment = as.character(declaration$alignment)[1],
    content_identity = list(scheme = paste0("scworkbench.", kind, ".content.v1"), sha256 = value_sha),
    ancestry_identity = list(scheme = "scworkbench.provenance.ancestry.v1", sha256 = wrapped_sha),
    payload_manifest_identity = list(scheme = "scworkbench.payload.manifest.v2", sha256 = wrapped_sha)
  )
  if (kind %in% c("matrix", "space", "space_2d", "cell_vector", "cell_vector_family", "relation_family")) {
    descriptor$cell_order_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", if (is.null(transport_value)) cells else
        identity_value$cell_id)
  }
  if (kind %in% c("matrix", "feature_table")) {
    descriptor$feature_order_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.feature_order.v1", if (is.null(transport_value)) features else
        identity_value$feature_id)
  }
  if (kind %in% c("cell_vector", "cell_vector_family", "relation_family", "feature_table", "obs_table", "path_2d_family", "space_path_family")) {
    descriptor$semantic_metadata_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.operation_pack.semantic_metadata.v2", identity_value$meta %||%
        structure(list(), names = character()))
  }
  if (kind %in% c("path_2d_family", "space_path_family")) {
    order_value <- if (kind == "path_2d_family") list(identity_value$key,
      identity_value$point) else list(identity_value$space_id,
      identity_value$path_id, identity_value$point, identity_value$dim)
    descriptor$row_order_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.row_order.v1", order_value)
  }
  if (kind == "space_path_family") descriptor$linked_space_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.space.content.v1", if (is.null(transport_value)) {
      sort(unique(as.character(value$space_id)), method = "radix")
    } else unname(as.list(sort(unique(as.character(unlist(identity_value$space_id,
      use.names = FALSE))), method = "radix"))))
  if (kind == "model_ref") {
    descriptor$model_linkage_identity <- list(scheme = "scworkbench.model_linkage.v1", sha256 = value_sha)
    descriptor$contained_payload_identity <- list(scheme = "scworkbench.operation_pack.contained_payload.v2", sha256 = value_sha)
  }
  descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.input_descriptor.v2", "descriptor excluding descriptor_identity", descriptor)
  list(name = name, reference = paste0(kind, ":", name), descriptor = descriptor)
}


.wb_operation_pack_v2_selector_selected <- function(selector, params) {
  if (is.null(selector)) return(TRUE)
  name <- as.character(selector$parameter)[1]
  identical(.wb_operation_pack_canonical_json(params[[name]] %||% NULL),
    .wb_operation_pack_canonical_json(selector$equals %||% NULL))
}

.wb_operation_pack_v2_version_ok <- function(version, specifier) {
  .wb_operation_pack_version_satisfies(version, specifier)
}

.wb_operation_pack_v2_dynamic_value <- function(value, field) {
  meta <- value$meta %||% list()
  parts <- strsplit(as.character(field)[1], ".", fixed = TRUE)[[1]]
  out <- meta
  for (part in parts) out <- if (is.list(out)) out[[part]] else NULL
  as.character(out %||% "")[1]
}

.wb_operation_pack_v2_preflight <- function(operation, inputs, params, registration = NULL) {
    declared <- operation$dependencies %||% list()
    selected <- list()
    dynamic <- list()
    dispositions <- structure(list(), names = character())
    for (dependency in declared) {
        id <- as.character(dependency$requirement_id)[1]
        kind <- as.character(dependency$kind)[1]
        selected_now <- identical(as.character(dependency$disposition)[1], "required") || .wb_operation_pack_v2_selector_selected(dependency$selected_when %||%
            NULL, params)
        if (!selected_now) {
            dispositions[[id]] <- list(status = "not_selected", requirement_id = id)
            next
        }
        selected[[length(selected) + 1L]] <- dependency
        if (kind == "r_package") {
            package_name <- as.character(dependency$name)[1]
            available <- requireNamespace(package_name, quietly = TRUE)
            if (!available)
                .wb_operation_pack_v2_error("OPERATION_PACK_DEPENDENCY_MISSING", paste0("Required R package '", dependency$name,
                  "' is unavailable."), "preflight", requirement_id = id)
            version <- as.character(utils::packageVersion(as.character(dependency$name)[1]))
            if (!.wb_operation_pack_v2_version_ok(version, dependency$version$specifier))
                .wb_operation_pack_v2_error("OPERATION_PACK_DEPENDENCY_INCOMPATIBLE", paste0("R package '", dependency$name,
                  "' version is incompatible."), "preflight", requirement_id = id, observed_version = version)
            dispositions[[id]] <- list(status = "available", requirement_id = id, name = dependency$name, version = version)
        }
        else if (kind == "python_distribution") {
            .wb_operation_pack_v2_error("OPERATION_PACK_PREFLIGHT_FAILED", "Python dependency cannot be selected for an R adapter.",
                "preflight", requirement_id = id)
        }
        else if (kind == "device_runtime") {
            available <- identical(as.character(dependency$name)[1], "cpu") || isTRUE(getOption(paste0("scworkbench.device.",
                dependency$name), FALSE))
            if (!available)
                .wb_operation_pack_v2_error("OPERATION_PACK_PREFLIGHT_FAILED", paste0("Required device '", dependency$name,
                  "' is unavailable."), "preflight", requirement_id = id)
            dispositions[[id]] <- list(status = "available", requirement_id = id, name = dependency$name)
        }
        else if (kind == "system_library") {
            probes <- getOption("scworkbench.operation_pack_v2.system_probes", list())
            evidence <- probes[[as.character(dependency$name)[1]]]
            if (is.null(evidence))
                .wb_operation_pack_v2_error("OPERATION_PACK_PREFLIGHT_FAILED", paste0("System dependency '", dependency$name,
                  "' has no core-owned probe."), "preflight", requirement_id = id)
            dispositions[[id]] <- list(status = "available", requirement_id = id, evidence = evidence)
        }
        else if (kind == "dynamic_input_metadata_package") {
            input_name <- as.character(dependency$input_name)[1]
            value <- .wb_operation_pack_v2_dynamic_value(inputs[[input_name]], dependency$metadata_field)
            pattern <- if (identical(dependency$ecosystem, "R"))
                "^[A-Za-z][A-Za-z0-9.]*$"
            else "^[A-Za-z0-9][A-Za-z0-9._-]*$"
            if (!nzchar(value) || !grepl(pattern, value, perl = TRUE))
                .wb_operation_pack_v2_error("OPERATION_PACK_DYNAMIC_PROVIDER_INVALID", "Dynamic provider metadata is absent or malformed.",
                  "preflight", requirement_id = id, input_name = input_name)
            if (identical(dependency$ecosystem, "Python")) {
                .wb_operation_pack_v2_error("OPERATION_PACK_DEPENDENCY_MISSING", paste0("Dynamic provider '", value, "' requires the Python adapter."),
                  "preflight", requirement_id = id)
            }
            else {
                if (!identical(dependency$ecosystem, "R") || !requireNamespace(value, quietly = TRUE))
                  .wb_operation_pack_v2_error("OPERATION_PACK_DEPENDENCY_MISSING", paste0("Dynamic provider '", value, "' is unavailable."),
                    "preflight", requirement_id = id)
                version <- as.character(utils::packageVersion(value))
                resolved <- list(name = value, version = version, artifact_identity = .wb_operation_pack_v2_identity_plain("scworkbench.r_package.artifact.v1",
                  list(name = value, version = version)), probe_evidence_identity = .wb_operation_pack_v2_identity_plain("scworkbench.r_namespace_exports.v1",
                  getNamespaceExports(value)))
            }
            identity_value <- unclass(inputs[[input_name]])
            input_identity <- .wb_operation_pack_v2_identity_plain(paste0("scworkbench.", inputs[[input_name]]$kind, ".content.v1"),
                identity_value)
            space_plan <- (attr(inputs, "operation_pack_v3_space_plans") %||% list())[[input_name]]
            if (!is.null(space_plan))
                input_identity$sha256 <- .wb_operation_pack_space_envelope_identities(input_name, inputs[[input_name]], space_plan)$value_sha
            resolution <- list(requirement_id = id, selector_identity = .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.dynamic_dependency_selector.v2",
                dependency), input_name = input_name, input_identity = input_identity, metadata_field = dependency$metadata_field,
                ecosystem = dependency$ecosystem, provider_name = value, package_name_scheme = dependency$package_name_scheme,
                probe = dependency$probe, disposition = dependency$disposition, resolved_package = resolved, status = "available")
            resolution$resolution_identity <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.dynamic_dependency_resolution.v2",
                "resolution excluding resolution_identity", resolution)
            dynamic[[length(dynamic) + 1L]] <- resolution
            dispositions[[id]] <- resolution
        }
    }
    declared_id <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.dependencies.v2", declared)
    selected_id <- .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.dependencies.v2", selected)
    preflight_value <- list(declared = declared, selected = selected, dispositions = dispositions, dynamic = dynamic, network_policy = "deny")
    list(declared = declared, selected = selected, dispositions = dispositions, dynamic = dynamic, declared_identity = declared_id,
        selected_identity = selected_id, preflight_identity = .wb_operation_pack_v2_identity_plain("scworkbench.operation_pack.preflight.v2",
            preflight_value))
}

.wb_operation_pack_v2_dynamic_reread <- function(operation, inputs, preflight) {
  for (resolution in preflight$dynamic) {
    dependency <- Filter(function(x) identical(as.character(x$requirement_id)[1], resolution$requirement_id), operation$dependencies)[[1]]
    if (identical(as.character(dependency$kind %||% "")[1L],
        "dynamic_matrix_registry_package")) next
    observed <- .wb_operation_pack_v2_dynamic_value(inputs[[dependency$input_name]], dependency$metadata_field)
    if (!identical(observed, resolution$provider_name)) .wb_operation_pack_v2_error(
      "OPERATION_PACK_DYNAMIC_PROVIDER_CHANGED", "Dynamic provider metadata changed after preflight.",
      "dispatch", requirement_id = resolution$requirement_id,
      expected = resolution$provider_name, observed = observed)
  }
  invisible(TRUE)
}


.wb_operation_pack_v2_writer_value <- function(output, value, bundle = NULL) {
  kind <- as.character(output$kind)[1]
  if (identical(kind, "cell_set_admission")) {
    .wb_operation_pack_assert(is.list(value) && is.character(value$cells) && length(value$cells) &&
      !anyNA(value$cells) && all(nzchar(value$cells)) && !anyDuplicated(value$cells),
      "PYBENCH_OUTPUT_INVALID", "Cell-set admission requires unique non-empty cells.",
      class = "wb_operation_pack_v2_error")
    return(list(kind = kind, name = as.character(value$name %||% output$name)[1], cells = as.character(value$cells)))
  }
  if (identical(kind, "cell_set_family_admission")) {
    return(.wb_operation_pack_cell_set_family_normalize(bundle, value))
  }
  .wb_operation_pack_assert(.wb_is_primitive(value) && identical(as.character(value$kind)[1], kind),
    "PYBENCH_OUTPUT_INVALID", paste0("Writer for '", output$name, "' requires a ", kind, " primitive."),
    class = "wb_operation_pack_v2_error")
  if (kind == "path_2d_family") .wb_path_2d_family_validate(value)
  if (kind == "model_ref") {
    paths <- c(as.character(value$model_path %||% ""), as.character(value$payload_paths %||% character()))
    paths <- paths[nzchar(paths)]
    if (length(paths) && any(vapply(paths, .wb_path_is_absolute, logical(1)))) .wb_operation_pack_v2_error(
      "PYBENCH_OUTPUT_INVALID", "Model references may not carry absolute pack-supplied paths.", "audit")
  }
  value
}

.wb_operation_pack_v2_capability_adapter <- function(request, operation, inputs, stage_root, bundle = NULL, registry_read_values = list()) {
    state <- new.env(parent = emptyenv())
    state$used <- FALSE
    state$writes <- list()
    state$reader_calls <- list()
    declarations <- stats::setNames(operation$outputs, vapply(operation$outputs, `[[`, character(1), "name"))
    grants <- stats::setNames(request$outputs, vapply(request$outputs, `[[`, character(1), "name"))
    readers <- stats::setNames(lapply(names(inputs), function(name) {
        force(name)
        if (identical(as.character(inputs[[name]]$kind %||% "")[1], "matrix")) {
            function(features = NULL, cells = NULL) {
                value <- inputs[[name]]
                allowed_features <- as.character(value$feature_id %||% character())
                allowed_cells <- as.character(value$cell_id %||% character())
                features <- if (is.null(features))
                  allowed_features
                else as.character(features)
                cells <- if (is.null(cells))
                  allowed_cells
                else as.character(cells)
                if (length(setdiff(features, allowed_features)) || length(setdiff(cells, allowed_cells))) {
                  .wb_operation_pack_v2_error("PYBENCH_INPUT_IDENTITY_MISMATCH", "Matrix reader selection exceeds the authenticated input descriptor.",
                    "execution")
                }
                values <- if (!is.null(value$values)) {
                  value$values[match(features, allowed_features), match(cells, allowed_cells), drop = FALSE]
                }
                else {
                  if (is.null(bundle))
                    .wb_operation_pack_v2_error("PYBENCH_INPUT_IDENTITY_MISMATCH", "Symbolic matrix reader has no core bundle binding.",
                      "execution")
                  wb_slice(bundle, matrix_id = value$matrix_id, features = features, cells = cells)
                }
                dimnames(values) <- list(features, cells)
                state$reader_calls[[length(state$reader_calls) + 1L]] <- list(category = "input", input = name, features = as.character(features),
                  cells = as.character(cells))
                structure(list(kind = "matrix", matrix_id = value$matrix_id, values = values, dimensions = as.integer(dim(values)),
                  feature_id = features, cell_id = cells, storage_profile = value$storage_profile, meta = value$meta %||%
                    list()), class = "wb_primitive")
            }
        }
        else if (identical(inputs[[name]]$kind, "cell_vector_family")) {
            function(keys = NULL, cells = NULL) {
                if (isTRUE(state$used)) .wb_operation_pack_v2_error("PRIMITIVE_READER_CLOSED", "Family reader is closed.", "execution")
                value <- inputs[[name]]
                state$reader_calls[[length(state$reader_calls) + 1L]] <- list(category = "input", input = name,
                  key_count = if (is.null(keys)) length(unique(value$key)) else length(keys),
                  cell_count = if (is.null(cells)) length(unique(value$cell_id)) else length(cells))
                if (.wb_family_rectangular(value)) {
                    if (is.null(keys) && is.null(cells)) return(.wb_family_materialize(bundle, value))
                    return(.wb_family_subset(bundle, value, keys %||% value$key, cells %||% value$cell_id))
                }
                if (is.null(keys) && is.null(cells)) return(.wb_operation_pack_v2_deep_copy(value))
                keys <- keys %||% unique(value$key); cells <- cells %||% unique(value$cell_id)
                .wb_family_validate_axes(keys, cells)
                .wb_assert(all(keys %in% value$key) && all(cells %in% value$cell_id), "Typed family selection exceeds its source.")
                index <- unlist(lapply(keys, function(key) {
                  at <- which(value$key == key); at[match(cells[cells %in% value$cell_id[at]], value$cell_id[at])]
                }), use.names = FALSE)
                for (field in c("key", "cell_id", "value")) value[[field]] <- value[[field]][index]
                value
            }
        }
        else {
            function(...) {
                if (isTRUE(state$used))
                  .wb_operation_pack_v2_error("PRIMITIVE_READER_CLOSED", "Primitive reader is closed.", "execution")
                if (length(list(...)))
                  .wb_operation_pack_v2_error("PYBENCH_CAPABILITY_MISMATCH",
                    sprintf("The %s reader '%s' accepts no arguments. Call readers[[%s]]().",
                      inputs[[name]]$kind, name, encodeString(name, quote = '"')), "execution")
                state$reader_calls[[length(state$reader_calls) + 1L]] <- list(category = "input", input = name)
                .wb_operation_pack_v2_deep_copy(inputs[[name]])
            }
        }
    }), names(inputs))
    registry_readers <- stats::setNames(lapply(names(registry_read_values), function(name) {
        force(name)
        function(...) {
            if (isTRUE(state$used) || length(list(...))) {
                .wb_operation_pack_v2_error("PYBENCH_CAPABILITY_MISMATCH", "Registry readers are private, no-argument and single-use.",
                  "execution")
            }
            prior <- Filter(function(x) identical(x$category %||% "", "registry_read") && identical(as.character(x$name)[1],
                name), state$reader_calls)
            if (length(prior))
                .wb_operation_pack_v2_error("PYBENCH_CAPABILITY_MISMATCH", paste0("Registry reader '", name, "' was consumed more than once."),
                  "execution", registry_read = name)
            state$reader_calls[[length(state$reader_calls) + 1L]] <- list(category = "registry_read", name = name)
            value <- .wb_operation_pack_v2_deep_copy(registry_read_values[[name]])
            kind <- Filter(function(x) identical(x$name, name), operation$registry_reads)[[1L]]$kind
            structure(value, class = c(switch(kind, session_cell_axis = "wb_operation_pack_session_cell_axis", matrix_feature_annotations = "wb_operation_pack_matrix_feature_annotations",
                artifact_ancestry = "wb_operation_pack_artifact_ancestry", genomic_matrix_source = "wb_operation_pack_genomic_matrix_source",
                motif_library = "wb_operation_pack_motif_library", motif_match_set = "wb_operation_pack_motif_match_set",
                "wb_operation_pack_feature_set_registry"), "list"))
        }
    }), names(registry_read_values))
    readers <- c(readers, registry_readers)
    write_one <- function(writer, name, value, semantic_metadata = list()) {
        if (isTRUE(state$used))
            .wb_operation_pack_v2_error("PYBENCH_CAPABILITY_MISMATCH", "Capability has already been consumed.", "execution")
        name <- as.character(name)[1]
        declaration <- declarations[[name]]
        grant <- grants[[name]]
        if (is.null(declaration) || is.null(grant) || !identical(grant$descriptor$writer, writer)) {
            .wb_operation_pack_v2_error("PYBENCH_CAPABILITY_MISMATCH", paste0("Writer '", writer, "' is not granted for output '",
                name, "'."), "execution", output = name)
        }
        if (!is.null(state$writes[[name]]))
            .wb_operation_pack_v2_error("PYBENCH_RECEIPT_MISMATCH", paste0("Output '", name, "' was written more than once."),
                "receipt", output = name)
        computed <- name %in% attr(request, "current_computed_outputs")
        if (!computed && identical(declaration$kind, "path_2d_family")) {
            source <- inputs[[declaration$axis_source]]
            for (field in c("key", "point")) if (is.null(value[[field]]))
                value <- structure(append(unclass(value), stats::setNames(list(source[[field]]), field), after = match(if (field ==
                  "key")
                  "kind"
                else "key", names(value))), class = class(value))
            .wb_operation_pack_assert(identical(value$key, source$key) && identical(value$point, source$point), "PRIMITIVE_OUTPUT_AXIS_INVALID",
                "Path output differs from its inherited ordered key/point tuples.")
        }
        if (!computed && identical(declaration$kind, "space_path_family")) {
            source <- inputs[[declaration$axis_source]]
            fields <- c("space_id", "path_id", "point", "dim")
            for (i in seq_along(fields)) {
                field <- fields[[i]]
                if (is.null(value[[field]]))
                  value <- structure(append(unclass(value), stats::setNames(list(source[[field]]), field), after = match(if (i ==
                    1L)
                    "kind"
                  else fields[[i - 1L]], names(value))), class = class(value))
            }
            .wb_operation_pack_assert(all(vapply(fields, function(field) identical(value[[field]], source[[field]]), logical(1))),
                "PRIMITIVE_OUTPUT_AXIS_INVALID", "Analytical path output differs from its inherited frame and ordered tuples.")
            .wb_pack_space_path_validate(value)
        }
        value <- .wb_operation_pack_v2_writer_value(declaration, value, bundle = bundle)
        if (.wb_family_rectangular(value)) {
            .wb_family_output_axes_assert(value, name, declaration, request, operation, inputs)
            value <- .wb_family_write(bundle, value, stage_root, name)
        }
        if (computed && declaration$kind == "space_path_family")
            .wb_pack_space_path_validate(value, bundle)
        if (identical(declaration$kind, "feature_table") && !is.null(declaration$feature_associations))
            .wb_pack_feature_associations(value, declaration, inputs, bundle)
        if (identical(declaration$kind, "feature_table") && is.null(declaration$feature_associations)) {
            source <- inputs[[declaration$axis_source]]
            axis <- source$table$feature_id
            if (!"feature_id" %in% names(value$table)) {
                .wb_operation_pack_assert(nrow(value$table) == length(axis), "PRIMITIVE_OUTPUT_AXIS_INVALID", "Feature output cannot inherit an axis with different row count.")
                value$table <- data.frame(feature_id = axis, value$table, check.names = FALSE)
                value$table_storage <- .wb_sql_table_declaration(value$table,value$meta)
            }
            .wb_operation_pack_assert(identical(value$table$feature_id, axis), "PRIMITIVE_OUTPUT_AXIS_INVALID", "Feature output differs from its declared inherited ordered axis.")
            if (!is.null(source$meta$matrix_id)) {
                .wb_operation_pack_assert(is.null(value$meta$matrix_id) || identical(value$meta$matrix_id, source$meta$matrix_id),
                  "PRIMITIVE_OUTPUT_AXIS_INVALID", "Feature output contradicts its inherited registry link.")
                value$meta$matrix_id <- source$meta$matrix_id
            }
        }
        sparse <- attr(request, "sparse_axes")[[name]]
        if (!is.null(sparse))
            .wb_sparse_membership_columns(value, sparse)
        if (!.wb_family_rectangular(value) && !computed && is.null(sparse) && !name %in% vapply(.wb_operation_pack_v3_rfk_policies(operation), `[[`, character(1),
            "output") && declaration$kind %in% c("cell_vector", "cell_vector_family", "relation_family")) {
            source <- inputs[[declaration$axis_source]] %||% attr(request, "registry_values")[[declaration$axis_source]]
            axis <- source$cell_id
            grouped_keys <- NULL
            runtime <- attr(request, "runtime_axes")[[name]]
            if (!is.null(runtime)) {
                axis <- runtime$cells
                if (declaration$kind == "cell_vector_family") {
                  grouped_keys <- rep(runtime$keys, each = length(axis))
                  axis <- rep(axis, length(runtime$keys))
                }
            }
            if (!is.null(declaration$key_groups)) {
                groups <- declaration$key_groups
                selected <- unique(value$key)
                required <- unlist(groups$required_keys, use.names = FALSE)
                optional <- unlist(lapply(groups$optional_groups, `[[`, "keys"), use.names = FALSE)
                .wb_operation_pack_assert(is.character(value$key) && !anyNA(value$key) && all(required %in% selected) &&
                  all(selected %in% c(required, optional)) && all(vapply(groups$optional_groups, function(group) {
                  keys <- unlist(group$keys, use.names = FALSE)
                  !any(keys %in% selected) || all(keys %in% selected)
                }, logical(1))) && identical(selected, c(required, optional[optional %in% selected])), "PRIMITIVE_OUTPUT_AXIS_INVALID",
                  "Family keys differ from their declared complete ordered groups.")
                grouped_keys <- rep(selected, each = length(axis))
                axis <- rep(axis, length(selected))
            }
            if (is.null(value$cell_id))
                value <- structure(append(unclass(value), list(cell_id = axis), after = if (declaration$kind %in% c("cell_vector_family",
                  "relation_family") && !is.null(value$key))
                  match("key", names(value))
                else match("kind", names(value))), class = class(value))
            if (declaration$kind %in% c("cell_vector_family", "relation_family")) {
                keys <- grouped_keys %||% source$key
                if (is.null(value$key))
                  value <- structure(append(unclass(value), list(key = keys), after = match("kind", names(value))), class = class(value))
                .wb_operation_pack_assert(identical(value$key, keys), "PRIMITIVE_OUTPUT_AXIS_INVALID", "Family output differs from its inherited runtime keys and sparse membership.")
            }
            if (declaration$kind == "relation_family")
                for (field in c("weight", "value", "distance")) {
                  source <- inputs[[declaration$axis_source]]
                  .wb_operation_pack_assert(identical(is.null(value[[field]]), is.null(source[[field]])) && (is.null(value[[field]]) ||
                    (is.double(value[[field]]) && length(value[[field]]) == length(axis))), "PRIMITIVE_OUTPUT_INVALID", "Relation optional numeric-field presence, type or row count changed.")
                }
            .wb_operation_pack_assert(identical(value$cell_id, axis) && (declaration$kind == "relation_family" || length(value$value) ==
                length(axis)), "PRIMITIVE_OUTPUT_AXIS_INVALID", "Vector output differs from its inherited ordered selected-cell axis.")
        }
        output_dir <- file.path(stage_root, "outputs", name)
        dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
        payload <- file.path(output_dir, "payload.rds")
        saveRDS(if (.wb_family_rectangular(value)) .wb_family_stored_value(value) else value,
          payload, version = 3L, compress = FALSE)
        state$writes[[name]] <- list(value = value, payload = payload, semantic_metadata = semantic_metadata %||% list(),
            writer = writer)
        invisible(list(name = name, allocated_id = grant$allocated_id, grant_identity = grant$descriptor$grant_identity))
    }
    writers <- list(write_matrix = function(name, value, semantic_metadata = list()) write_one("write_matrix", name, value,
        semantic_metadata), write_space = function(name, value, semantic_metadata = list()) write_one("write_space", name,
        value, semantic_metadata), write_space_2d = function(name, value, semantic_metadata = list()) write_one("write_space_2d",
        name, value, semantic_metadata), write_model_ref = function(name, value, semantic_metadata = list()) write_one("write_model_ref",
        name, value, semantic_metadata), write_terminal_primitive = function(name, value, semantic_metadata = list()) write_one("write_terminal_primitive",
        name, value, semantic_metadata), write_path_2d_family = function(name, value, semantic_metadata = list()) write_one("write_path_2d_family",
        name, value, semantic_metadata), write_space_path_family = function(name, value, semantic_metadata = list()) write_one("write_space_path_family",
        name, value, semantic_metadata), request_cell_set_admission = function(name, value, semantic_metadata = list()) write_one("request_cell_set_admission",
        name, value, semantic_metadata), request_cell_set_family_admission = function(name, value, semantic_metadata = list()) write_one("request_cell_set_family_admission",
        name, value, semantic_metadata))
    list(readers = readers, writers = writers, state = state, consume = function() {
        state$used <- TRUE
        invisible(TRUE)
    })
}


# One ordinary-file seal owner, shared by writers, full record validation and
# selected staged-table intake. The original v2 preimage and scheme are intact.


.wb_operation_pack_v2_atomic_json <- function(value, path) {
  tmp <- paste0(path, ".tmp-", .wb_allocate_identifier("", 12L, purpose = "operation-pack v2 JSON publication"))
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  # Preserve IEEE-754 values across the authenticated JSON transport. The
  # jsonlite default rounds to four decimal places, which can make a staged
  # file-backed matrix differ from the descriptor identity computed before
  # serialization.
  jsonlite::write_json(value, tmp, auto_unbox = TRUE, pretty = TRUE,
    null = "null", na = "null", digits = 17, always_decimal = TRUE)
  .wb_operation_pack_assert(file.rename(tmp, path), "PYBENCH_PUBLICATION_FAILED",
    paste0("Could not publish ", basename(path), "."), class = "wb_operation_pack_v2_error")
  invisible(TRUE)
}


# Current native scientific invocation record owner.

.wb_operation_pack_record_validate <- function(path, load_payloads = FALSE, bundle = NULL,
  .graph_sources = list(), .read_connection = NULL, .graph_connections = list(),
  .recovery = NULL) {
    fail <- function(code) list(ok = FALSE, code = code)
    ledger <- tryCatch(jsonlite::read_json(file.path(path, "invocation.json"), simplifyVector = FALSE), error = identity)
    if (inherits(ledger, "error") || !identical(ledger$schema, "scworkbench.operation.invocation") || !ledger$completion %in%
        c("published", "complete") || !length(ledger$outputs))
        return(fail("invalid_invocation"))
    if (!is.null(bundle)) {
        calls <- DBI::dbGetQuery(bundle$con, "SELECT op_name,params_json,inputs_json,contract_json FROM prov_runs WHERE run_id=?;",
            params = list(ledger$run_id))
        if (!nrow(calls))
            return(fail("invocation_not_retained"))
        for (i in seq_len(nrow(calls))) {
            params <- jsonlite::fromJSON(calls$params_json[[i]], simplifyVector = FALSE)
            inputs <- jsonlite::fromJSON(calls$inputs_json[[i]], simplifyVector = FALSE)
            contract <- jsonlite::fromJSON(calls$contract_json[[i]], simplifyVector = FALSE)
            if (!.wb_pack_call_matches(ledger, calls$op_name[[i]], params, contract$interface$source_pack, inputs))
                return(fail("invocation_call_facts_mismatch"))
        }
    }
    values <- list()
    published_outputs <- character()
    unavailable_outputs <- character()
    complete <- FALSE
    on.exit(if (!complete) for (value in values) {
        stage <- attr(value, "graph_stage", exact = TRUE)
        if (is.environment(stage)) .wb_graph_stage_discard(stage)
    }, add = TRUE)
    for (output in ledger$outputs) {
        if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", output$name))
            return(fail("invalid_output_reference"))
        if (!is.null(bundle) && output$kind == "cell_set_family_admission") {
            events <- DBI::dbGetQuery(bundle$con, paste0("SELECT m.payload_json FROM prov_registry_mutations m JOIN prov_commits c ON c.commit_id=m.commit_id ",
                "WHERE m.run_id=? AND m.registry_type='operation_pack_cell_set_family' AND c.state='complete';"), params = list(ledger$run_id))
            families <- lapply(events$payload_json, function(x) jsonlite::fromJSON(x, simplifyVector = FALSE))
            families <- Filter(function(x) identical(x$output_name, output$name), families)
            if (length(families) != 1L || !identical(families[[1L]]$family_identity$sha256, output$family_identity$sha256))
                return(fail("invocation_registry_output_mismatch"))
            value <- tryCatch(.wb_operation_pack_cell_set_family_normalize(bundle, families[[1L]]$family), error = identity)
            if (inherits(value, "error") || !identical(attr(value, "family_identity")$sha256, output$family_identity$sha256))
                return(fail("invalid_cell_set_family"))
            if (load_payloads)
                values[[output$name]] <- value
            published_outputs <- c(published_outputs, output$name)
            next
        }
        if (!is.null(bundle) && output$kind %in% c("space", "space_2d", "cell_vector", "cell_vector_family", "feature_table",
            "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph")) {
            published <- tryCatch(.wb_pack_published_primitive(bundle, ledger$run_id, output$name, space_id = output$space_id,
                .read_connection = .read_connection), error = identity)
            if (inherits(published, "error"))
                return(fail("committed_table_invalid"))
            if (isTRUE(published$unavailable)) {
                if (!identical(published$kind, output$kind))
                  return(fail("invalid_output_kind"))
                unavailable_outputs <- c(unavailable_outputs, output$name)
                next
            }
            if (isTRUE(published$published)) {
                if (!identical(published$value$kind, output$kind))
                  return(fail("invalid_output_kind"))
                if (output$kind %in% c("space", "space_2d", "cell_vector", "cell_vector_family", "relation_family"))
                  for (i in seq_len(nrow(calls))) {
                    if (!.wb_pack_call_matches(ledger, calls$op_name[[i]], jsonlite::fromJSON(calls$params_json[[i]], simplifyVector = FALSE),
                      jsonlite::fromJSON(calls$contract_json[[i]], simplifyVector = FALSE)$interface$source_pack, jsonlite::fromJSON(calls$inputs_json[[i]],
                        simplifyVector = FALSE), published$value$cell_id, if (output$kind %in% c("cell_vector_family", "relation_family"))
                        published$value$key
                      else NULL, rectangular_family = .wb_family_rectangular(published$value), output = output$name))
                      return(fail("invocation_selection_mismatch"))
                  }
                published_outputs <- c(published_outputs, output$name)
                if (load_payloads)
                  values[[output$name]] <- published$value
                next
            }
        }
        expected <- file.path("outputs", output$name, "payload.rds")
        if (!identical(output$path, expected) || !grepl("^[A-Za-z][A-Za-z0-9_]*$", output$name))
            return(fail("invalid_output_reference"))
        payload <- file.path(path, expected)
        if (!file.exists(payload) || !identical(.wb_operation_pack_v2_file_sha256(payload), output$payload_sha256))
            return(fail("output_payload_mismatch"))
        if (output$kind == "graph") {
            value <- tryCatch(.wb_pack_graph_record_value(path, output, .compare_stage = .graph_sources[[output$name]],
                .connections = .graph_connections,
                .recovery = if (identical(output$name, .recovery$name)) .recovery), error = identity)
            if (inherits(value, "error"))
                return(fail("invalid_graph_output"))
            if (load_payloads)
                values[[output$name]] <- value
            else if (is.null(.graph_sources[[output$name]])) .wb_graph_stage_discard(attr(value, "graph_stage", exact = TRUE))
            next
        }
        value <- tryCatch(readRDS(payload), error = identity)
        if (!inherits(value, "error") && .wb_family_rectangular(value))
            value <- .wb_family_bind_file(value, file.path(dirname(payload), "values.h5"))
        if (inherits(value, "error") || !identical(value$kind, output$kind))
            return(fail("invalid_output_kind"))
        if (output$kind == "cell_set_family_admission") {
            if (!is.null(bundle)) {
                valid <- tryCatch({
                  .wb_operation_pack_cell_set_family_normalize(bundle, value)
                  TRUE
                }, error = function(e) FALSE)
                if (!valid)
                  return(fail("invalid_cell_set_family"))
            }
            if (load_payloads)
                values[[output$name]] <- value
            next
        }
        if (output$kind %in% c("space", "space_2d")) {
            valid <- tryCatch({
                constructor <- if (output$kind == "space_2d")
                  wb_prim_space_2d_values
                else wb_prim_space_values
                constructor(value$values, value$cell_id)
                identical(value$space_id, output$space_id)
            }, error = function(e) FALSE)
            if (!isTRUE(valid))
                return(fail("invalid_space_output"))
            if (load_payloads)
                values[[output$name]] <- value
            next
        }
        if (output$kind == "model_ref") {
            valid <- tryCatch({
                tree <- .wb_operation_pack_v3_model_tree_manifest(file.path(dirname(payload), "model_tree"), value$engine,
                  value$model_type, value$model_primary_path)
                value <- .wb_model_descriptors(value, file.path(dirname(payload), "model_tree"),
                  tree, check = TRUE)
                identical(tree, value$model_tree_manifest) && identical(.wb_operation_pack_v3_model_payload_identity(tree),
                  value$model_payload_manifest_identity)
            }, error = function(e) FALSE)
            if (!isTRUE(valid))
                return(fail("invalid_model_tree_output"))
            if (load_payloads)
                values[[output$name]] <- value
            next
        }
        if (output$kind %in% c("cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family",
            "space_path_family", "model_ref", "graph")) {
            valid <- tryCatch({
                .wb_assert_kind(value, output$kind)
                if (output$kind == "path_2d_family")
                  .wb_path_2d_family_validate(value)
                else if (output$kind == "space_path_family")
                  .wb_pack_space_path_validate(value)
                else if (.wb_family_rectangular(value)) {
                  .wb_family_validate(value)
                  .wb_family_payload_file(bundle, value, TRUE)
                }
                else if (output$kind %in% c("cell_vector", "cell_vector_family", "relation_family")) {
                  stopifnot(is.character(value$cell_id), !anyNA(value$cell_id), all(nzchar(value$cell_id)), output$kind ==
                    "relation_family" || length(value$cell_id) == length(value$value))
                  if (output$kind %in% c("cell_vector_family", "relation_family"))
                    stopifnot(is.character(value$key), !anyNA(value$key), all(nzchar(value$key)), length(value$key) == length(value$cell_id),
                      !anyDuplicated(data.frame(key = value$key, cell_id = value$cell_id)))
                  else stopifnot(!anyDuplicated(value$cell_id))
                  if (output$kind == "relation_family")
                    for (field in c("weight", "value", "distance")) stopifnot(is.null(value[[field]]) || (is.double(value[[field]]) &&
                      length(value[[field]]) == length(value$cell_id)))
                }
                else .wb_table_storage(value)
                TRUE
            }, error = function(e) FALSE)
            if (!valid)
                return(fail("invalid_table_output"))
            if (!is.null(bundle)) {
                recorded <- DBI::dbGetQuery(bundle$con, "SELECT content_sha256,content_identity_scheme FROM prov_run_outputs WHERE run_id=? AND output_name=?;",
                  params = list(ledger$run_id, output$name))
                actual <- .wb_prov_payload_identity(bundle, value)
                if (!nrow(recorded) || !all(recorded$content_sha256 == actual$content_sha256) || !all(recorded$content_identity_scheme ==
                  actual$content_identity_scheme))
                  return(fail("invocation_output_content_mismatch"))
            }
            if (load_payloads)
                values[[output$name]] <- value
            next
        }
        if (!identical(value$kind, "matrix") || !is.null(value$values) || !identical(value$matrix_id, output$matrix_id))
            return(fail("invalid_matrix_output"))
        if (!is.null(bundle))
            for (i in seq_len(nrow(calls))) {
                inputs <- jsonlite::fromJSON(calls$inputs_json[[i]], simplifyVector = FALSE)
                params <- jsonlite::fromJSON(calls$params_json[[i]], simplifyVector = FALSE)
                contract <- jsonlite::fromJSON(calls$contract_json[[i]], simplifyVector = FALSE)
                if (!.wb_pack_call_matches(ledger, calls$op_name[[i]], params, contract$interface$source_pack, inputs, value$cell_id))
                  return(fail("invocation_selection_mismatch"))
            }
        layer <- tryCatch(.wb_matrix_layer_checked(value$meta[[.wb_matrix_layer_field()]]), error = identity)
        if (inherits(layer, "error")) return(fail("invalid_matrix_layer"))
        if (!is.null(bundle)) {
            # A replaced output no longer owns the current registry row.
            row <- DBI::dbGetQuery(bundle$con, "SELECT layer, path FROM matrices WHERE matrix_id=?;",
                params = list(value$matrix_id))
            relative <- .wb_path_relative_to_root(path, bundle$dir)
            if (!is.null(.wb_stage_records(bundle)[[basename(path)]])) {
                relative <- file.path("operation_calls", basename(path))
                if (!identical(path, .wb_read_path(bundle, relative, "directory")))
                  return(fail("matrix_source_owner_mismatch"))
            }
            owner <- file.path(relative, "outputs", output$name, "fragments", "")
            if (nrow(row) && startsWith(row$path[[1L]], owner) && !identical(row$layer[[1L]], layer$layer))
                return(fail("matrix_layer_mismatch"))
        }
        manifest <- value$fragment_manifest
        cursor <- 1L
        for (part in manifest$fragments) {
            cells <- value$cell_id[seq.int(cursor, length.out = part$cell_count)]
            relative <- file.path("outputs", output$name, "fragments", sprintf("part_%06d", part$ordinal))
            fragment <- file.path(path, relative)
            if (!dir.exists(fragment))
                return(fail("missing_matrix_fragment"))
            actual <- .wb_operation_pack_v2_identity_scoped("scworkbench.operation_pack.payload_manifest.v2", "matrix fragment payload tree",
                list(path = relative, sha256 = .wb_prov_file_tree_sha256(fragment)))
            if (!identical(actual, part$payload_manifest_identity))
                return(fail("matrix_fragment_bytes_mismatch"))
            matrix <- tryCatch(.wb_bp_open_matrix_dir(fragment), error = identity)
            if (inherits(matrix, "error") || !identical(rownames(matrix), value$feature_id) || !identical(colnames(matrix),
                cells) || !identical(as.integer(dim(matrix)), c(length(value$feature_id), length(cells))))
                return(fail("matrix_fragment_axis_mismatch"))
            cursor <- cursor + length(cells)
        }
        if (cursor != length(value$cell_id) + 1L)
            return(fail("matrix_fragment_coverage_gap"))
        if (load_payloads)
            values[[output$name]] <- value
    }
    complete <- TRUE
    list(ok = TRUE, state = list(state = if (ledger$completion == "complete") "reopened" else "published"), ledger = ledger,
        retained_payloads = values, published_outputs = published_outputs, unavailable_outputs = unavailable_outputs)
}

# Invocation metadata describes publication/recovery state, not current payload
# authenticity. Full validation remains explicit and in consuming getters.
.wb_operation_pack_open_inventory <- function(bundle, capture = NULL) {
  root <- .wb_operation_pack_v2_store(bundle)
  assert_record <- function(ok, message) .wb_operation_pack_assert(isTRUE(ok),
    "PRIMITIVE_OUTPUT_INVALID", paste0("Invocation readiness refused; state preserved: ",message))
  status <- .wb_path_status(bundle$dir,"operation_calls",expected_type="directory",must_exist=FALSE,purpose="invocation readiness")
  assert_record(isTRUE(status$ok) && (!file.exists(root) || !nzchar(Sys.readlink(root))),"unsafe invocation root")
  entries <- if (dir.exists(root)) list.files(root,full.names=TRUE,all.files=TRUE,no..=TRUE) else character()
  pending_root <- file.path(root,".pending")
  records <- setdiff(entries,pending_root)
  if (length(entries)) {
    info <- fs::file_info(entries,follow=FALSE,fail=FALSE)
    assert_record(all(!is.na(info$type) & as.character(info$type)=="directory"),"unknown or unsafe invocation entry")
  }
  inherited <- .wb_stage_records(bundle)
  records <- c(records, .wb_inherited_paths(bundle, records))
  pending <- if (dir.exists(pending_root)) list.files(pending_root,full.names=TRUE,all.files=TRUE,no..=TRUE) else character()
  if (length(pending)) {
    assert_record(!length(intersect(names(inherited), basename(pending))),
                  "pending invocation shadows inherited record")
    info <- fs::file_info(pending,follow=FALSE,fail=FALSE)
    assert_record(all(!is.na(info$type) & as.character(info$type)=="directory") &&
      all(grepl("^transition_[A-Za-z0-9]+$",basename(pending))),"unrecognized pending generation")
  }
  private_root <- file.path(bundle$dir,"provenance",".pending")
  private_link <- Sys.readlink(private_root)
  if (file.exists(private_root) || dir.exists(private_root) || (!is.na(private_link) && nzchar(private_link))) {
    private_type <- fs::file_info(private_root,follow=FALSE,fail=FALSE)$type[[1L]]
    assert_record(!is.na(private_type) && as.character(private_type)=="directory" &&
      (is.na(private_link) || !nzchar(private_link)),"unsafe private promotion root")
  }
  # An empty pending root is no recovery work. Every actual workspace below
  # still requires contained ownership before it can enter mutation.
  private <- if (dir.exists(private_root)) list.files(private_root,full.names=TRUE,all.files=TRUE,no..=TRUE) else character()
  if (length(private) && !is.null(bundle$stage_index))
    assert_record(!nzchar(Sys.readlink(file.path(bundle$dir, "provenance"))), "cannot recover source promotion through a stage")
  if (!length(c(records,pending,private))) return(list(records=records,recover=character(),pending=pending,private=private))
  journals <- Filter(Negate(is.null), lapply(stats::setNames(private,private),
    function(entry) .wb_save_move_check(bundle,entry)))
  for (plan in journals) if (!plan$committed)
    records <- setdiff(records, vapply(plan$moved, `[[`, character(1), "final"))
  # One batch of existing durable facts; no payload columns or hashes are read.
  committed <- DBI::dbGetQuery(bundle$con,paste0(
    "SELECT r.run_id FROM prov_runs r JOIN prov_heads h ON h.snapshot_id=r.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id WHERE c.state='complete' UNION ",
    "SELECT o.run_id FROM prov_run_outputs o JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id WHERE c.state='complete' UNION ",
    "SELECT b.run_id FROM prov_run_entity_bindings b JOIN prov_commits c ON c.commit_id=b.commit_id ",
    "WHERE c.state='complete';"))$run_id
  outputs <- DBI::dbGetQuery(bundle$con,paste0(
    "SELECT DISTINCT o.run_id,o.output_name,o.primitive_kind,o.artifact_id,",
    "a.type AS native_kind,a.provenance_snapshot_id,o.snapshot_id ",
    "FROM prov_run_outputs o JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id LEFT JOIN artifacts a ON a.artifact_id=o.artifact_id ",
    "WHERE c.state='complete';"))
  groups <- split(seq_len(nrow(outputs)),paste(outputs$run_id,outputs$output_name,sep="\034"))
  spaces <- DBI::dbGetQuery(bundle$con,paste0(
    "SELECT DISTINCT b.run_id,b.binding_name,b.entity_id FROM prov_run_entity_bindings b ",
    "JOIN prov_commits c ON c.commit_id=b.commit_id WHERE c.state='complete' ",
    "AND b.direction='output' AND b.entity_kind='space';"))
  space_groups <- split(seq_len(nrow(spaces)),paste(spaces$run_id,spaces$binding_name,sep="\034"))
  registry_rows <- DBI::dbGetQuery(bundle$con,paste0(
    "SELECT DISTINCT m.run_id,m.registry_key_json FROM prov_registry_mutations m ",
    "JOIN prov_commits c ON c.commit_id=m.commit_id WHERE c.state='complete' ",
    "AND m.registry_type='operation_pack_cell_set_family';"))
  registry_slots <- vapply(seq_len(nrow(registry_rows)),function(i) {
    key <- tryCatch(jsonlite::fromJSON(registry_rows$registry_key_json[[i]],simplifyVector=FALSE),error=identity)
    assert_record(is.list(key) && !inherits(key,"error") && is.character(key$output_name) &&
      length(key$output_name)==1L && !is.na(key$output_name) && nzchar(key$output_name),
      "registry output key is malformed")
    paste(registry_rows$run_id[[i]],key$output_name,sep="\034")
  },character(1))
  # A published current ledger identifies abandoned pre-rename work. Unknown
  # nonempty generations are preserved; no new recovery marker is invented.
  for (entry in pending) {
    files <- list.files(entry,all.files=TRUE,no..=TRUE)
    if (!length(files)) next
    metadata <- file.path(entry,"invocation.json")
    info <- fs::file_info(metadata,follow=FALSE,fail=FALSE)
    ledger <- if (!is.na(info$type[[1L]]) && as.character(info$type[[1L]])=="file")
      tryCatch(jsonlite::read_json(metadata,simplifyVector=FALSE),error=identity) else NULL
    scalar <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(x)
    assert_record(is.list(ledger) && !inherits(ledger,"error") &&
      identical(ledger$schema,"scworkbench.operation.invocation") && identical(ledger$completion,"published") &&
      scalar(ledger$run_id) && scalar(ledger$operation) && !ledger$run_id %in% committed &&
      is.list(ledger$outputs) && length(ledger$outputs)>0L &&
      all(vapply(ledger$outputs,is.list,logical(1))),"pending generation is unknown, incomplete or already committed")
    names_out <- vapply(ledger$outputs,function(x) if(scalar(x$name))x$name else "",character(1))
    assert_record(all(grepl("^[A-Za-z][A-Za-z0-9_]*$",names_out)) && !anyDuplicated(names_out),
      "pending generation has invalid output names")
    expected_files <- c("invocation.json",file.path("outputs",names_out,"payload.rds"))
    assert_record(all(vapply(seq_along(ledger$outputs),function(i) {
      output <- ledger$outputs[[i]]
      scalar(output$path) && identical(output$path,expected_files[[i+1L]]) && scalar(output$payload_sha256)
    },logical(1))),"pending generation has incomplete output ownership")
    contained <- .wb_path_status(bundle$dir,file.path("operation_calls",".pending",basename(entry)),
      expected_type="directory",must_exist=TRUE,purpose="abandoned invocation generation")
    assert_record(isTRUE(contained$ok),"unsafe pending generation")
    contents <- as.character(fs::dir_ls(entry,recurse=TRUE,all=TRUE,follow=FALSE))
    types <- fs::file_info(contents,follow=FALSE,fail=FALSE)$type
    assert_record(all(!is.na(types) & as.character(types) %in% c("file","directory")),
      "pending generation contains unsafe entries")
    relative <- substring(contents,nchar(entry)+2L)
    expected_dirs <- c("outputs",file.path("outputs",names_out))
    # A payload seal alone does not authorize deleting arbitrary sibling files.
    # Extra sidecar/read trees without this exact ownership closure stay intact.
    assert_record(setequal(relative[as.character(types)=="file"],expected_files) &&
      setequal(relative[as.character(types)=="directory"],expected_dirs),
      "pending generation contains unrecognized files or directories")
    checked <- tryCatch(.wb_operation_pack_record_validate(entry),error=identity)
    assert_record(is.list(checked) && !inherits(checked,"error") && isTRUE(checked$ok),
      paste0("pending generation failed existing invocation validation: ",
        if(inherits(checked,"error"))conditionMessage(checked) else checked$code %||% "invalid_invocation"))
  }
  recover <- character()
  retained <- character(); parents <- character()
  if (length(records)) {
    info <- fs::file_info(file.path(records,"invocation.json"),follow=FALSE,fail=FALSE)
    assert_record(all(!is.na(info$type) & as.character(info$type)=="file"),"missing or unsafe current invocation ledger")
  }
  run_ids <- character(length(records))
  native_kinds <- c("cell_vector","cell_vector_family","feature_table","obs_table","relation_family",
    "path_2d_family","space_path_family","model_ref","graph")
  for (i in seq_along(records)) {
    record <- records[[i]]; file <- file.path(record,"invocation.json")
    assert_record(file.exists(file) && !nzchar(Sys.readlink(file)),paste0(basename(record)," has no safe current ledger"))
    ledger <- tryCatch(jsonlite::read_json(file,simplifyVector=FALSE),error=identity)
    scalar <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(x)
    assert_record(is.list(ledger) && !inherits(ledger,"error") && identical(ledger$schema,"scworkbench.operation.invocation") &&
      scalar(ledger$run_id) && scalar(ledger$operation) && scalar(ledger$completion) && ledger$completion %in% c("complete","published") &&
      is.list(ledger$outputs) && length(ledger$outputs)>0L && all(vapply(ledger$outputs,is.list,logical(1))),paste0(basename(record)," has malformed/unsupported invocation metadata"))
    names_out <- vapply(ledger$outputs,function(x) if(scalar(x$name))x$name else "",character(1))
    assert_record(all(grepl("^[A-Za-z][A-Za-z0-9_]*$",names_out)) && !anyDuplicated(names_out),"invalid output names")
    published <- character()
    is_committed <- ledger$run_id %in% committed
    for (output in ledger$outputs) {
      assert_record(scalar(output$kind) && output$kind %in% c(native_kinds,"space","space_2d","matrix","cell_set_family_admission"),"unknown output kind")
      key <- paste(ledger$run_id,output$name,sep="\034")
      rows <- outputs[groups[[key]] %||% integer(),,drop=FALSE]
      assert_record(!is_committed || nrow(rows)>0L ||
        (output$kind=="cell_set_family_admission" && key %in% registry_slots),
        "completed invocation output occurrence is missing")
      if (is_committed && nrow(rows)) {
        assert_record(length(unique(rows$primitive_kind))==1L && identical(rows$primitive_kind[[1L]],output$kind),"ambiguous output kind")
        if (output$kind %in% native_kinds) {
          ids <- unique(rows$artifact_id[!is.na(rows$artifact_id) & nzchar(rows$artifact_id)])
          assert_record(length(ids)<=1L,"ambiguous native output slot")
          if (length(ids)) {
            anchored <- rows[!is.na(rows$native_kind) & rows$native_kind==output$kind &
              !is.na(rows$provenance_snapshot_id) & rows$provenance_snapshot_id==rows$snapshot_id,,drop=FALSE]
            assert_record(nrow(anchored)>0L,"native output anchor is missing or inconsistent")
            published <- c(published,output$name)
          }
        } else if (output$kind %in% c("space","space_2d")) {
          bindings <- spaces[space_groups[[key]] %||% integer(),,drop=FALSE]
          assert_record(length(unique(bindings$entity_id))<=1L,"ambiguous space output slot")
          if (nrow(bindings)) {
            assert_record(identical(bindings$entity_id[[1L]],output$space_id),"space output ID differs from its binding")
            published <- c(published,output$name)
          }
        }
      }
      if (output$kind=="cell_set_family_admission" && key %in% registry_slots)
        published <- c(published,output$name)
      if (is.null(output$path)) {
        assert_record(is_committed && output$kind!="matrix" &&
          (nrow(rows)>0L || (output$kind=="cell_set_family_admission" && key %in% registry_slots)) &&
          (!output$kind %in% native_kinds || output$name %in% published),"reference has no completed output occurrence")
      } else {
        assert_record(identical(output$path,file.path("outputs",output$name,"payload.rds")),"unsafe retained output declaration")
        if (!output$name %in% published) retained <- c(retained,file.path(record,output$path))
      }
      parents <- c(parents,file.path(record,"outputs"),file.path(record,"outputs",output$name))
    }
    pending_retirement <- is_committed && .wb_promotion_retirement_pending(record,list(ledger=ledger,published_outputs=published))
    run_ids[[i]] <- ledger$run_id
    if (!is.null(capture)) capture(record, ledger, published, is_committed)
    if (!is.null(inherited[[basename(record)]])) {
      .wb_transition_owner(bundle, file.path("operation_calls", basename(record)))
      assert_record(is_committed && !pending_retirement, "inherited invocation cannot enter recovery")
    }
    if (!identical(ledger$completion,"complete") || pending_retirement) recover <- c(recover,record)
  }
  assert_record(!anyDuplicated(run_ids), "ambiguous invocation run IDs")
  if (length(parents)) {
    info <- fs::file_info(unique(parents),follow=FALSE,fail=FALSE)
    assert_record(all(is.na(info$type) | as.character(info$type)=="directory"),"unsafe output directory")
  }
  if (length(retained)) {
    info <- fs::file_info(retained,follow=FALSE,fail=FALSE)
    assert_record(all(!is.na(info$type) & as.character(info$type)=="file"),"missing or unsafe retained primary payload")
  }
  interrupted <- rollback <- character()
  if (length(private)) for (entry in private) {
    state <- DBI::dbGetQuery(bundle$con,"SELECT state FROM prov_commits WHERE commit_id=?;",params=list(basename(entry)))
    contained <- .wb_path_status(bundle$dir,file.path("provenance",".pending",basename(entry)),expected_type="directory",must_exist=TRUE,purpose="private promotion workspace")
    assert_record(isTRUE(contained$ok) && !nzchar(Sys.readlink(entry)), "unsafe private promotion workspace")
    journal <- journals[[entry]]
    if (!is.null(journal) && !journal$committed) {
      contents <- fs::dir_ls(entry,recurse=TRUE,all=TRUE,follow=FALSE)
      assert_record(all(fs::file_info(contents,follow=FALSE)$type %in% c("directory","file")),
        "unsafe entry during interrupted save")
      interrupted <- c(interrupted, entry)
      next
    }
    if (!nrow(state) && .wb_promotion_preparing(bundle, entry)) {
      interrupted <- c(interrupted, entry)
      next
    }
    if (!nrow(state) && .wb_promotion_private_rollback(bundle, entry)) {
      rollback <- c(rollback, entry)
      next
    }
    assert_record(nrow(state)==1L && identical(state$state[[1L]],"complete"),"unknown/incomplete private promotion workspace")
    contents <- as.character(fs::dir_ls(entry,recurse=TRUE,all=TRUE,follow=FALSE))
    if (!is.null(journal)) contents <- setdiff(contents,journal$marker)
    assert_record(all(dir.exists(contents)) && !any(nzchar(Sys.readlink(contents))),"private promotion workspace contains unresolved payloads")
  }
  list(records=records,recover=unique(recover),pending=pending,private=private,rollback=rollback,interrupted=interrupted,journals=journals)
}

.wb_operation_pack_v2_assert_openable <- function(bundle) {
  inventory <- .wb_operation_pack_open_inventory(bundle)
  .wb_operation_pack_assert(!length(c(inventory$recover,inventory$pending,inventory$private)),
    "PYBENCH_REOPEN_VALIDATION_FAILED","Bundle contains unfinished invocation/promotion recovery; open writable to recover known state.",
    class="wb_operation_pack_v2_error")
  invisible(TRUE)
}

.wb_operation_pack_v2_recover <- function(bundle) {
  lock <- .wb_bundle_writer_lock_acquire(bundle,operation="invocation recovery readiness")
  on.exit(.wb_bundle_writer_lock_release(lock),add=TRUE)
  inventory <- .wb_operation_pack_open_inventory(bundle)
  if (!length(c(inventory$recover,inventory$pending,inventory$private))) return(invisible(TRUE))
  root <- .wb_operation_pack_v2_store(bundle)
  pending <- file.path(root,".pending")
  for (plan in inventory$journals) .wb_save_move_preserve(plan)
  for (entry in inventory$pending) unlink(entry,recursive=TRUE,force=TRUE)
  records <- inventory$recover
  audited <- FALSE
  for (record in records) {
    .wb_transition_owner(bundle, file.path("operation_calls", basename(record)), "write", "directory")
    .wb_operation_pack_assert(file.exists(file.path(record, "invocation.json")),
      "PRIMITIVE_OUTPUT_INVALID", "Only current invocation records are supported; unrecognized record preserved.")
    ledger <- tryCatch(jsonlite::read_json(file.path(record, "invocation.json")), error = identity)
    if (!inherits(ledger, "error")) {
      committed <- .wb_pack_published_primitive(bundle, ledger$run_id)$committed
      reference_only <- any(vapply(ledger$outputs, function(x) x$kind %in% c("space", "space_2d", "cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph") && is.null(x$path), logical(1)))
      if (committed || reference_only) {
        # Whole-history provenance consistency belongs to this recovery boundary,
        # not to every output producer lookup (which needs only its exact anchor).
        if (!audited) {
          reader <- bundle; reader$read_only <- TRUE
          audit <- tryCatch(wb_prov_bundle_dag(reader, include_snapshots = TRUE,
            include_registry_mutations = TRUE, include_superseded = TRUE), error = identity)
          .wb_operation_pack_assert(!inherits(audit, "error"), "PRIMITIVE_OUTPUT_INVALID",
            if (inherits(audit, "error")) paste0("Committed provenance is invalid and preserved: ",
              conditionMessage(audit)) else "Committed provenance validation failed.")
          audit <- NULL
          audited <- TRUE
        }
        result <- .wb_operation_pack_record_validate(record, bundle = bundle)
        .wb_operation_pack_assert(isTRUE(result$ok), "PRIMITIVE_OUTPUT_INVALID",
          paste0("Committed invocation is invalid and preserved: ", basename(record), " (", result$code, ")."))
        paths <- vapply(result$published_outputs, function(name) file.path(record, "outputs", name, "payload.rds"), character(1))
        if (.wb_promotion_retirement_pending(record, result))
          .wb_promotion_workspace_retire(list(bundle = bundle, retire_after_commit = paths,
            validated_record = list(path = record, result = result)))
        next
      }
    }
    result <- .wb_operation_pack_record_validate(record)
    state <- as.character(result$state$state %||% "")[1L]
    if (isTRUE(result$ok) && identical(state, "published")) {
      complete <- .wb_operation_pack_record_validate(record, load_payloads = TRUE)
      if (isTRUE(complete$ok)) .wb_pack_write_ledger(complete$ledger, record, "complete") else
        .wb_operation_pack_assert(FALSE,"PRIMITIVE_OUTPUT_INVALID","Unfinished invocation validation failed; state preserved.")
    } else .wb_operation_pack_assert(isTRUE(result$ok) && identical(state,"reopened"),
      "PRIMITIVE_OUTPUT_INVALID","Unfinished invocation cannot be recovered; state preserved.")
  }
  # No inventory seal yet. Move the entire tree intact under the writer
  # lock, without touching any checkpoint or published artifact.
  for (entry in inventory$interrupted) {
    dest <- file.path(bundle$dir, "provenance", paste0(".interrupted-", basename(entry)))
    .wb_assert(!file.exists(dest) && is.na(Sys.readlink(dest)) && file.rename(entry, dest),
      "Could not preserve interrupted preparation. Private files left in place.")
    message("Interrupted save preserved at ", dest,
      ". Resume the staged session and retry retention before recomputing.")
  }
  # Only the sealed, fully private generation can be discarded. Inventory
  # validation and cleanup run under the same exclusive writer lock.
  for (entry in inventory$rollback)
    .wb_assert(unlink(entry, recursive = TRUE, expand = FALSE) == 0L,
      "Could not remove interrupted private promotion.")
  # A crash after COMMIT can leave only directory scaffolding from the generic
  # promotion workspace. Keep unknown/incomplete commits and every remaining
  # file or link; primary payload recovery is not inferred from an empty seal.
  private <- file.path(bundle$dir, "provenance", ".pending")
  if (dir.exists(private) && .wb_table_exists(bundle$con, "prov_commits"))
    for (entry in list.dirs(private, recursive = FALSE, full.names = TRUE)) {
      commit <- DBI::dbGetQuery(bundle$con, "SELECT state FROM prov_commits WHERE commit_id=?;", params = list(basename(entry)))
      if (nrow(commit) != 1L || !identical(commit$state[[1L]], "complete") || nzchar(Sys.readlink(entry))) next
      contained <- .wb_path_status(bundle$dir, file.path("provenance", ".pending", basename(entry)), expected_type = "directory", purpose = "completed private promotion workspace")
      if (!isTRUE(contained$ok)) next
      contents <- as.character(fs::dir_ls(entry, recurse = TRUE, all = TRUE, follow = FALSE))
      if (all(dir.exists(contents)) && !any(nzchar(Sys.readlink(contents))))
        system2("rmdir", shQuote(c(contents[order(nchar(contents), decreasing = TRUE)], entry)),
          stdout = FALSE, stderr = FALSE)
    }
  .wb_manifest_publish_current_locked(bundle,result=TRUE,force=TRUE)
  invisible(TRUE)
}

.wb_operation_pack_v2_assert_recipient <- function(bundle) {
  pending <- .wb_operation_pack_v2_pending_root(bundle)
  residue <- if (dir.exists(pending)) list.dirs(pending, recursive = FALSE, full.names = TRUE) else character()
  .wb_operation_pack_assert(!length(residue), "PYBENCH_REOPEN_VALIDATION_FAILED",
    "Recipient bundle contains an interrupted current invocation generation.", class = "wb_operation_pack_v2_error")
  root <- .wb_operation_pack_v2_store(bundle)
  records <- setdiff(list.dirs(root, recursive = FALSE, full.names = TRUE), pending)
  records <- c(records, .wb_inherited_paths(bundle, records))
  if (length(records)) {
    # Preserve recipient-wide consistency at its explicit validation boundary,
    # without rebuilding the same graph for each individual output producer.
    audit <- tryCatch(wb_prov_bundle_dag(bundle, include_snapshots = TRUE,
      include_registry_mutations = TRUE, include_superseded = TRUE), error = identity)
    .wb_operation_pack_assert(!inherits(audit, "error"), "PYBENCH_REOPEN_VALIDATION_FAILED",
      if (inherits(audit, "error")) paste0("Recipient provenance is invalid: ", conditionMessage(audit))
      else "Recipient provenance validation failed.", class = "wb_operation_pack_v2_error")
    audit <- NULL
  }
  for (record in records) {
    result <- .wb_operation_pack_record_validate(record, bundle = bundle)
    .wb_operation_pack_assert(isTRUE(result$ok) && identical(result$state$state, "reopened"),
      "PYBENCH_REOPEN_VALIDATION_FAILED",
      paste0("Recipient invocation record is invalid: ", basename(record), " (", result$code %||% "not_reopened", ")."),
      class = "wb_operation_pack_v2_error")
  }
  .wb_operation_pack_v2_assert_registry_receipts(bundle)
  invisible(TRUE)
}

.wb_operation_pack_v2_bind_parameters <- function(bundle, operation, params,
                                                   bound, effective_cells) {
  for (binding in operation$parameter_bindings %||% list()) {
    parameter <- as.character(binding$parameter)[1]
    policy <- as.character(binding$policy)[1]
    input <- bound[[as.character(binding$input)[1]]]
    if (identical(policy, "cell_ids_or_set_v1")) {
      params[[parameter]] <- unname(as.list(.wb_resolve_group_cells(
        bundle, params[[parameter]], effective_cells)))
    } else if (identical(policy, "feature_ids_or_all_v1")) {
      value <- params[[parameter]]
      resolved <- if (is.null(value)) as.character(input$feature_id) else
        as.character(unlist(value, use.names = FALSE))
      # These binding policies are JSON arrays even when the resolved
      # selection contains one identifier. Preserve that shape explicitly;
      # the generic scalar transport cannot infer it from length alone.
      params[[parameter]] <- unname(as.list(resolved))
    } else if (identical(policy, "input_id_with_numeric_suffix_v1")) {
      current <- as.character(params[[parameter]] %||% "")[1]
      if (!nzchar(current)) {
        kind <- as.character(input$kind %||% "")[1]
        input_id <- if (kind == "matrix") input$matrix_id else input$space_id
        number <- suppressWarnings(as.numeric(params[[as.character(
          binding$numeric_parameter)[1]]])[1])
        .wb_operation_pack_assert(nzchar(as.character(input_id)[1]) &&
            is.finite(number), "PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Derived target identifier input or numeric suffix is invalid.",
          phase = "resolution", class = "wb_operation_pack_v3_error")
        params[[parameter]] <- paste0(as.character(input_id)[1],
          as.character(binding$affix)[1],
          format(number, scientific = FALSE, trim = TRUE))
      }
    } else if (identical(policy,
        "feature_ids_from_table_or_matrix_v1")) {
      value <- params[[parameter]]
      if (is.null(value)) {
        table_input <- bound[[as.character(binding$table_input)[1]]]
        table <- table_input$table %||% NULL
        if (is.data.frame(table)) {
          field <- as.character(binding$field)[1]
          selected_field <- as.character(binding$selected_field %||% "")[1]
          keep <- if (nzchar(selected_field) && selected_field %in%
              names(table)) as.logical(table[[selected_field]]) else
            rep(TRUE, nrow(table))
          value <- as.character(table[[field]][keep])
        } else value <- as.character(input$feature_id)
      }
      value <- as.character(unlist(value, use.names = FALSE))
      available <- as.character(input$feature_id)
      if (anyNA(value) || any(!nzchar(value)) || anyDuplicated(value) ||
          length(setdiff(value, available)))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Resolved PCA feature axis is invalid or outside its matrix.",
          "resolution")
      params[[parameter]] <- unname(as.list(value))
    } else if (policy %in% c("input_id_with_literal_affix_v1", "model_space_id_v1")) {
      current <- as.character(params[[parameter]] %||% "")[1]
      if (!nzchar(current)) {
        id <- as.character(input$model_space_id %||% input$space_id %||% "")[1]
        .wb_operation_pack_assert(nzchar(id),
          "PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Derived target has no source space identifier.",
          phase = "resolution", class = "wb_operation_pack_v3_error")
        params[[parameter]] <- paste0(binding$affix %||% "", id)
      }
    }
  }
  # Binding policies must see the caller's symbolic scalar (for example a
  # named cell-set token) before parameters are normalized to their declared
  # JSON container shape.
  properties <- operation$params_schema$properties %||% list()
  for (parameter in intersect(names(params), names(properties))) {
    types <- as.character(unlist(properties[[parameter]]$type %||%
      character(), use.names = FALSE))
    value <- params[[parameter]]
    if ("object" %in% types && is.atomic(value) && length(value) &&
        !is.null(names(value))) params[[parameter]] <- as.list(value)
    if ("array" %in% types &&
        !any(types %in% c("string", "number", "integer", "boolean")) &&
        is.atomic(value) && length(value))
      params[[parameter]] <- unname(as.list(value))
  }
  .wb_operation_pack_params_transport(params)
}

.wb_operation_pack_v2_retained_parameters <- function(operation, original,
                                                        effective, bound, outputs) {
  out <- list()
  for (item in operation$retained_parameters %||% list()) {
    source <- as.character(item$source)[1]
    output <- outputs[[as.character(item$output %||% "")[1]]]
    value <- switch(source,
      output_meta = output$meta[[as.character(item$field)[1]]],
      output_first_row = {
        table <- output$table
        if (is.data.frame(table) && nrow(table)) table[[as.character(item$field)[1]]][[1]] else NULL
      },
      output_row_count = if (is.data.frame(output$table)) nrow(output$table) else NULL,
      input_feature_count = length(bound[[as.character(item$input)[1]]]$feature_id %||% character()),
      parameter_supplied = !is.null(original[[as.character(item$parameter)[1]]]),
      parameter_count = length(unlist(effective[[as.character(item$parameter)[1]]], use.names = FALSE)),
      parameter_value = original[[as.character(item$parameter)[1]]],
      effective_parameter_value = effective[[as.character(item$parameter)[1]]],
      NULL)
    if (is.null(value) && isTRUE(item$required %||% TRUE)) .wb_operation_pack_v2_error(
      "PYBENCH_RECEIPT_MISMATCH", paste0("Required retained parameter '", item$name,
        "' is absent from the declared source."), "receipt")
    name <- as.character(item$name)[1]
    if (is.null(value) && !isTRUE(item$required %||% TRUE)) {
      out[name] <- list(NULL)
    } else if (!is.null(value)) out[[name]] <- value
  }
  out
}
