# Current generic, path-free supported external-state adoption.

.wb_operation_pack_v3_external_candidates <- new.env(parent = emptyenv())


#' Create an authenticated external-state adoption candidate
#'
#' This constructor admits caller-owned bytes into a private, core-owned
#' candidate tree before an operation pack runs. The returned primitive is an
#' opaque, single-transition handle: operation-pack code receives only bounded
#' entry readers and never receives a host path or mutable authority handle.
#'
#' @param engine External model engine.
#' @param model_type External model type.
#' @param cells Exact fitted cell identifiers in order.
#' @param entries Named list of nonempty raw vectors. Names are archive-relative
#'   model-tree entry paths.
#' @param primary_path One entry name identifying the primary model payload.
#' @return An ephemeral `external_state_candidate` primitive.
#' @export
wb_supported_external_state_candidate <- function(engine, model_type, cells,
    entries, primary_path) {
  engine <- as.character(engine)[1]
  model_type <- as.character(model_type)[1]
  cells <- as.character(cells)
  primary_path <- as.character(primary_path)[1]
  .wb_assert(nzchar(engine) && nzchar(model_type),
    "External-state engine and model_type must be nonempty.")
  .wb_assert(length(cells) > 0L && !anyNA(cells) && all(nzchar(cells)) &&
      !anyDuplicated(cells),
    "External-state candidate cells must be unique, nonempty, and ordered.")
  .wb_assert(is.list(entries) && length(entries) > 0L &&
      !is.null(names(entries)) && all(nzchar(names(entries))) &&
      !anyDuplicated(names(entries)) &&
      all(vapply(names(entries), .wb_operation_pack_v3_safe_model_entry,
        logical(1))) && primary_path %in% names(entries),
    "External-state entries must be uniquely named safe relative paths and include primary_path.")
  .wb_assert(all(vapply(entries, function(x) is.raw(x) && length(x) > 0L,
    logical(1))), "External-state entries must be nonempty raw vectors.")
  root <- tempfile("scwb-external-state-candidate-")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  ok <- FALSE
  on.exit(if (!ok && dir.exists(root)) unlink(root, recursive = TRUE,
    force = TRUE), add = TRUE)
  for (path in names(entries)) {
    target <- file.path(root, path)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    con <- file(target, open = "wb")
    tryCatch(writeBin(entries[[path]], con), finally = close(con))
    Sys.chmod(target, mode = "0444")
  }
  manifest <- .wb_operation_pack_v3_model_tree_manifest(root, engine,
    model_type, primary_path)
  token <- .wb_allocate_identifier("candidate_", 24L,
    purpose = "external-state candidate")
  record <- list(root = root, engine = engine, model_type = model_type,
    cells = cells, tree_manifest = manifest,
    payload_manifest_identity =
      .wb_operation_pack_v3_model_payload_identity(manifest))
  assign(token, record, envir = .wb_operation_pack_v3_external_candidates)
  ok <- TRUE
  structure(list(kind = "external_state_candidate",
    candidate_token = token, engine = engine, model_type = model_type,
    cell_id = cells), class = "wb_primitive")
}
