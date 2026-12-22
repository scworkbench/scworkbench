# The contained tree owns descriptors alongside the model bytes. Typed scalars
# only: no arbitrary R object deserialization or decimal rounding of doubles.
.wb_model_meta_path <- ".scworkbench/model-metadata-v1.json"

.wb_model_meta_validate <- function(meta) {
  if (is.null(meta)) return(invisible(NULL))
  keys <- names(meta)
  reserved <- c("engine", "model_type", "model_space_id", "in_space_id",
    "artifact_id", "kind", "model_obj", "model_path", "model_tree_root",
    "model_primary_path", "model_tree_manifest", "model_payload_manifest_identity",
    "model_source_linkage", "model_linkage", "model_source_ref", "source_id",
    "source_sha256", "source_ref", "source_space_id", "cells", "cell_ids",
    "cell_id", "fitted_cell_ids", "fitted_cell_order_identity", "n_cells",
    "selected_axis_evidence", "upstream_execution", "refit_performed",
    "capture_sha256", "source_derived", "model_source_linkage_identity",
    "fit_space_id", "selected_dimension_ids", "selected_dimension_order_identity",
    "selected_dimension_count", "fitted_axis_seal_identity", "fitted_cell_count",
    "source_matrix_id", "source_matrix_snapshot_id", "source_space_content_identity",
    "session_identity", "parent_snapshot_identity", "linkage_identity",
    "deserialization_trust", "payload_paths", "model_payload_entry")
  .wb_assert(typeof(meta) == "list" && !is.object(meta) &&
    !length(setdiff(names(attributes(meta)), "names")) && length(meta) <= 64L &&
    (!length(meta) || (!is.null(keys) && !anyNA(keys) && !anyDuplicated(keys) &&
      all(grepl("^[A-Za-z][A-Za-z0-9._]{0,63}$", keys)) &&
      !any(tolower(keys) %in% reserved))) &&
    all(vapply(meta, function(x) is.null(attributes(x)) && length(x) == 1L &&
      typeof(x) %in% c("character", "integer", "double", "logical") &&
      !is.na(x) && (if (is.character(x)) validUTF8(enc2utf8(x)) &&
        nchar(enc2utf8(x), type = "bytes") <= 1024L else is.finite(x)), logical(1))),
    "Invalid model metadata. Use unique, unreserved names and plain finite scalars.")
  invisible(meta)
}

.wb_model_meta_bytes <- function(meta, source) {
  .wb_model_meta_validate(meta)
  if (!is.null(source)) .wb_assert(is.list(source) &&
    identical(names(source), c("sha256", "source_id")) &&
    is.character(source$source_id) && length(source$source_id) == 1L &&
    !is.na(source$source_id) && nzchar(source$source_id) &&
    is.character(source$sha256) && length(source$sha256) == 1L &&
    grepl("^[0-9a-f]{64}$", source$sha256), "Invalid model capture reference.")
  fields <- lapply(names(meta), function(key) {
    x <- meta[[key]]
    list(key = key, type = typeof(x), value = if (is.double(x))
      jsonlite::base64_enc(writeBin(x, raw(), endian = "big")) else x)
  })
  charToRaw(.wb_operation_pack_canonical_json(list(
    schema = "scworkbench.model_metadata.v1", fields = fields, source = source)))
}

.wb_model_meta_write <- function(root, value, source) {
  file <- file.path(root, .wb_model_meta_path)
  .wb_assert(!file.exists(file), "Model metadata path is reserved by core.")
  meta <- value[["meta"]]
  .wb_model_meta_validate(meta)
  if (!length(meta) && is.null(source)) return(FALSE)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeBin(.wb_model_meta_bytes(meta, source), file)
  TRUE
}

.wb_model_descriptors <- function(value, root, manifest, check = FALSE) {
  entries <- Filter(function(x) identical(x$path, .wb_model_meta_path), manifest$entries)
  source <- meta <- NULL
  if (length(entries)) {
    entry <- entries[[1L]]
    .wb_assert(entry$size <= 524288L, "Oversized model metadata.")
    path <- file.path(root, entry$path)
    .wb_assert(file.exists(path), "Missing model metadata.")
    bytes <- readBin(path, "raw", n = entry$size)
    .wb_assert(identical(digest::digest(bytes, "sha256", serialize = FALSE),
      entry$sha256), "Model metadata changed.")
    record <- jsonlite::parse_json(rawToChar(bytes), simplifyVector = FALSE)
    source <- record$source
    if (length(record$fields)) {
      keys <- vapply(record$fields, function(x) x$key, character(1))
      meta <- stats::setNames(lapply(record$fields, function(x) {
        if (identical(x$type, "double"))
          readBin(jsonlite::base64_dec(x$value), "double", n = 1L, endian = "big")
        else if (identical(x$type, "integer")) as.integer(x$value) else x$value
      }), keys)
    }
    .wb_assert(identical(bytes, .wb_model_meta_bytes(meta, source)),
      "Invalid typed model metadata.")
  }
  if (check) .wb_assert(identical(value[["meta"]], meta, num.eq = FALSE) &&
    identical(value[["model_source_ref"]], source), "Model descriptors changed.")
  value$meta <- meta
  value$model_source_ref <- source
  linkage <- value$model_source_linkage
  if (identical(linkage$schema, "scworkbench.operation_pack.model_source_linkage.v3")) {
    axis <- .wb_model_axis_evidence(linkage, root)
    value$fitted_cell_ids <- as.character(unlist(axis$fitted_cell_ids, use.names = FALSE))
  }
  value
}
