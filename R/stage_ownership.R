# The first migration phase deliberately resolves inherited records in the
# existing private copy. Logical ownership, not directory existence, decides
# whether a session can write. No reads fall back to a live source bundle.
.wb_stage_index_capture <- function(bundle, source = NULL) {
  .wb_assert(.wb_writer_lock_held(bundle$dir), "Snapshot capture requires the source lock.")
  if (is.null(source)) source <- .wb_session_source_identity(bundle)
  records <- list()
  capture <- function(path, ledger, published, committed) {
    id <- basename(path)
    .wb_assert(committed && identical(ledger$completion, "complete"),
               "STAGE_SOURCE_UNCOMMITTED: cannot inherit an unfinished invocation.")
    records[[id]] <<- list(run_id = ledger$run_id,
      seal = .wb_prov_sha256_file(file.path(path, "invocation.json")),
      outputs = lapply(ledger$outputs, function(out)
        out[intersect(names(out), c("name","kind","path","payload_sha256","matrix_id","space_id"))]),
      materialized = published)
  }
  inventory <- .wb_operation_pack_open_inventory(bundle, capture)
  .wb_assert(!length(c(inventory$recover, inventory$pending, inventory$private)),
             "STAGE_SOURCE_UNRECOVERED: recover the source before opening a session.")
  .wb_assert(!anyDuplicated(vapply(records, `[[`, "", "run_id")), "Ambiguous inherited run ID.")
  list(schema = "scwb.stage.index.v1", source = normalizePath(bundle$dir, mustWork = TRUE),
       fingerprint = source$scientific_state_fingerprint, records = records)
}

.wb_stage_index_save <- function(index, workspace) {
  path <- file.path(workspace, "source-index.rds")
  tmp <- tempfile("capture-", tmpdir = workspace)
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(index, tmp, version = 3)
  seal <- .wb_prov_sha256_file(tmp)
  .wb_assert(!file.exists(path) && file.rename(tmp, path), "Cannot publish session source index.")
  list(schema = index$schema, sha256 = seal)
}

.wb_stage_index_load <- function(session) {
  d <- session$durable
  if (is.null(d)) {
    .wb_assert(!is.null(session$source_index), "Missing transient source index.")
    return(session$source_index)
  }
  path <- .wb_transition_exact_path(d$workspace, "source-index.rds", "file")
  .wb_assert(!nzchar(Sys.readlink(path)) && identical(d$source_index$schema, "scwb.stage.index.v1") &&
               identical(d$source_index$sha256, .wb_prov_sha256_file(path)),
             "DURABLE_SESSION_CORRUPT: source index seal mismatch.")
  index <- readRDS(path)
  .wb_assert(identical(index$schema, d$source_index$schema) &&
             identical(index$source, d$source_identity$bundle_dir) &&
             identical(index$fingerprint, d$source_identity$scientific_state_fingerprint),
             "DURABLE_SESSION_CORRUPT: source index binding mismatch.")
  index
}

.wb_stage_records <- function(bundle) {
  index <- bundle$stage_index
  if (is.null(index) && !is.null(bundle$con)) index <- bundle$con@ref$wb_stage_index
  index$records
}

# A symlink to a different invocation *inside* the same bundle is also
# unacceptable here. Containment in the bundle alone is not sufficient.
.wb_transition_exact_path <- function(root, rel, expected_type) {
  path <- .wb_bundle_path_require(root, rel, expected_type)
  .wb_assert(identical(path, file.path(normalizePath(root, mustWork = TRUE), rel)),
             "Transition path must identify its exact physical owner.")
  path
}

.wb_stage_require_new_transition <- function(bundle, id, run_id) {
  inherited <- .wb_stage_records(bundle)
  .wb_assert(is.null(inherited[[id]]) && !(run_id %in% vapply(inherited, `[[`, "", "run_id")),
             "A private transition cannot shadow an inherited invocation.")
}

.wb_transition_owner <- function(bundle, rel, access = c("read", "write"), expected_type = "either") {
  access <- match.arg(access)
  .wb_assert(is.character(rel) && length(rel)==1L && !is.na(rel) &&
               grepl("^operation_calls/transition_[A-Za-z0-9]+(/|$)", rel),
             "Invalid transition path.")
  id <- strsplit(rel, "/", fixed = TRUE)[[1L]][2L]
  entry <- .wb_stage_records(bundle)[[id]]
  if (!is.null(entry)) {
    .wb_assert(access == "read", "Inherited transition is read-only.")
    ledger <- .wb_transition_exact_path(bundle$dir, file.path("operation_calls",id,"invocation.json"), "file")
    .wb_assert(identical(.wb_prov_sha256_file(ledger), entry$seal),
               "STAGE_SOURCE_CHANGED: inherited invocation differs from its snapshot.")
  }
  absolute <- .wb_transition_exact_path(bundle$dir, rel, expected_type)
  list(scope = if (is.null(entry)) "private" else "committed",
       root = bundle$dir, relative = rel, absolute = absolute, transition_id = id, seal = entry$seal)
}

.wb_read_owner <- function(bundle, rel, expected_type = "either", purpose = "scientific result") {
  if (startsWith(rel, "operation_calls/"))
    return(.wb_transition_owner(bundle, rel, expected_type = expected_type))
  list(scope = "local", root = bundle$dir, relative = rel,
       absolute = .wb_bundle_path_require(bundle, rel, expected_type, purpose = purpose),
       transition_id = NULL, seal = NULL)
}

.wb_transition_records <- function(bundle, scope = c("visible", "owned")) {
  scope <- match.arg(scope)
  root <- .wb_operation_pack_v2_store(bundle)
  ids <- list.dirs(root, full.names = FALSE, recursive = FALSE)
  inherited <- .wb_stage_records(bundle)
  .wb_assert(all(names(inherited) %in% ids), "Inherited invocation missing from stage.")
  records <- list()
  for (id in ids) {
    if (id == ".pending") next
    entry <- .wb_transition_owner(bundle, file.path("operation_calls", id), expected_type = "directory")
    ledger <- .wb_transition_exact_path(bundle$dir, file.path(entry$relative, "invocation.json"), "file")
    info <- jsonlite::read_json(ledger, simplifyVector = FALSE)
    .wb_assert(is.character(info$run_id) && length(info$run_id)==1L &&
               !is.na(info$run_id) && nzchar(info$run_id) && is.null(records[[info$run_id]]),
               "Invalid or ambiguous invocation.")
    records[[info$run_id]] <- entry
  }
  if (scope == "owned") Filter(function(x) x$scope == "private", records) else records
}

.wb_pack_call_location <- function(bundle, run_id, scope = "visible") {
  record <- .wb_transition_records(bundle, scope)[[run_id]]
  .wb_operation_pack_assert(!is.null(record), "PRIMITIVE_SOURCE_UNAVAILABLE",
                             "The exact invocation is unavailable or ambiguous.")
  record
}
