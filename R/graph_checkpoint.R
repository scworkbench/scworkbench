# A private acceleration file for a durable session. The stage in session.rds
# binds its bytes, the original transport and its grant to the checkpoint.
# A portable invocation remains complete without the SQLite copy.
.wb_graph_snapshot_path <- function(workspace, snapshot) {
  sha <- snapshot$database
  .wb_graph_require(is.character(sha) && length(sha) == 1L &&
    grepl("^[0-9a-f]{64}$", sha), "GRAPH_PAYLOAD_INVALID", "Invalid graph snapshot identity.")
  file.path(workspace, paste0("graph-", sha, ".sqlite"))
}

.wb_graph_snapshot_save <- function(session) {
  for (run in session$runs) for (value in run$outputs) {
    stage <- attr(value, "graph_stage", exact = TRUE)
    if (!is.environment(stage) || is.null(stage$snapshot) || isTRUE(stage$closed)) next
    target <- .wb_graph_snapshot_path(session$durable$workspace, stage$snapshot)
    if (file.exists(target) || isTRUE(nzchar(Sys.readlink(target), keepNA = TRUE))) next
    .wb_graph_snapshot_publish(stage, target)
  }
}

.wb_graph_snapshot_publish <- function(stage, target) {
  guard <- .wb_operation_pack_v4_graph_stage_guard(stage)
  if (is.null(guard) || !identical(guard$sha256, stage$snapshot$database)) return(invisible(FALSE))
  # No mutable stage path is shared with the durable owner. Publishing is
  # optional, under the workspace writer lock, before the checkpoint pointer.
  tmp <- tempfile(".graph-", tmpdir = dirname(target))
  on.exit(unlink(tmp), add = TRUE)
  if (!file.copy(stage$path, tmp) ||
      !identical(.wb_prov_sha256_file(tmp), guard$sha256)) return(invisible(FALSE))
  file.rename(tmp, target)
}

.wb_graph_snapshot_restore <- function(recovery, budgets, cache_kib, binding) {
  snapshot <- recovery$snapshot
  if (is.null(snapshot) || !identical(snapshot$schema, "graph_sqlite_v1")) return(NULL)
  path <- .wb_graph_snapshot_path(recovery$workspace, snapshot)
  .wb_graph_require(!isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE)), "GRAPH_PAYLOAD_INVALID", "Linked graph snapshot.")
  if (!file.exists(path)) return(NULL)
  .wb_graph_require(identical(snapshot$binding, binding),
    "GRAPH_SEAL_MISMATCH", "Checkpoint graph transport or policy changed.")
  size <- file.info(path)$size
  .wb_graph_require(!dir.exists(path) && identical(size, snapshot$size) &&
    size <= as.numeric(budgets$storage_bytes) && size <= binding$available,
    "GRAPH_RESOURCE_EXCEEDED", "Graph snapshot size disagrees with checkpoint or grant.")

  usage <- .wb_graph_transient_usage(budgets = budgets)
  .wb_graph_require(usage$owned_spill_bytes + .wb_graph_session_copy_reservation(budgets) +
      size <= as.numeric(budgets$token_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Graph snapshot exceeds remaining spill budget.")

  # Ownership is per resume. Ordinary stage finalizers can only unlink the
  # private copy, never the checkpoint or another process's working file.
  stage <- new.env(parent = emptyenv())
  stage$path <- tempfile("scwb_graph_stage_", fileext = ".sqlite")
  stage$budgets <- budgets
  stage$closed <- stage$finished <- FALSE
  success <- FALSE
  on.exit(if (!success) .wb_graph_stage_discard(stage), add = TRUE)
  .wb_graph_require(file.copy(path, stage$path) &&
    identical(.wb_prov_sha256_file(stage$path), snapshot$database),
    "GRAPH_SEAL_MISMATCH", "Checkpoint graph SQLite bytes changed.")
  stage$con <- .wb_sqlite_connect_immutable(stage$path, bigint = "character", cache_size = -cache_kib)
  attr(stage$con, "wb_graph_owned_stage") <- TRUE
  reg.finalizer(stage, function(x) .wb_graph_stage_discard(x), onexit = TRUE)
  .wb_graph_configure(stage$con, budgets, cache_kib)
  stage$con@ref$wb_graph_policy <- budgets
  stage$con@ref$wb_graph_cache_kib <- cache_kib
  .wb_graph_disk_admit(stage$con, budgets)
  stage$counts <- stats::setNames(vapply(.wb_graph_components(), function(component)
    .wb_graph_count(stage$con, "staged", component), character(1)), .wb_graph_components())
  stage$component <- max(c(1L, which(stage$counts != "0")))
  .wb_graph_storage_fault("snapshot_restored", stage)
  success <- TRUE
  stage
}
