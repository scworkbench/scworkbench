# Run in a new R process with an installed library and a standalone, checkpointed
# database copy. This isolates registry and publication costs from payloads,
# staging and the first operation. Only the temporary fixture is written.
profile_manifest_registry <- function(library_path, database) {
  .libPaths(c(library_path, .libPaths()))
  ns <- asNamespace("scworkbench")
  print(find.package("scworkbench"))
  root <- tempfile("manifest_profile_")
  dir.create(file.path(root, "db"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE))
  path <- file.path(root, "db", "app.sqlite")
  stopifnot(!any(file.exists(paste0(database, c("-wal", "-journal")))),
    file.copy(database, path))
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  b <- structure(list(dir = root, con = con, manifest = list(bundle_id = "profile")),
    class = "scworkbench_bundle")
  env <- new.env(parent = ns)
  env$.wb_manifest_table_identity <- function(con, table, ...) {
    start <- proc.time()[["elapsed"]]
    result <- ns$.wb_manifest_table_identity(con, table, ...)
    cat(table, result$row_count, proc.time()[["elapsed"]] - start, result$content_sha256, "\n")
    result
  }
  snapshot <- ns$.wb_manifest_registry_snapshot
  environment(snapshot) <- env
  env$.wb_manifest_registry_snapshot <- snapshot
  observe <- ns$.wb_session_source_identity
  environment(observe) <- env
  cat("Cold session source observation\n")
  print(system.time(source <- observe(b)))
  print(source$scientific_state_fingerprint)
  lock <- ns$.wb_bundle_writer_lock_acquire(b)
  on.exit(ns$.wb_bundle_writer_lock_release(lock), add = TRUE, after = FALSE)
  for (reuse in c(TRUE, FALSE)) {
    cat("Publication with reuse_publication =", reuse, "\n")
    print(system.time(published <- ns$.wb_refresh_manifest_committed(b, reuse_publication = reuse)))
    stopifnot(identical(source$scientific_state, published$current_state))
  }
}
args <- commandArgs(TRUE)
profile_manifest_registry(args[[1L]], args[[2L]])
