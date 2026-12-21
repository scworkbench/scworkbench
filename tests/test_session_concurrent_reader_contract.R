test_session_concurrent_reader_contract <- function() {
  if (!identical(Sys.info()[["sysname"]], "Linux")) return(TRUE)
  root <- tempfile("reader_")
  dir.create(root)
  target <- file.path(root, "bundle")
  b <- wb_init_bundle(target)
  child <- NULL
  on.exit({
    if (!is.null(child) && child$is_alive()) child$kill()
    try(wb_close_bundle(b), silent = TRUE)
    unlink(root, recursive = TRUE)
  }, add = TRUE)
  cells <- c("a", "b")
  wb_define_cells(b, cells)
  wb_attach_metadata(b, data.frame(cell_id = cells, group = c("x", "y")))
  wb_attach_matrix(b, "fixture", Matrix::Matrix(matrix(1:2, 1, dimnames = list("gene", cells)), sparse = TRUE))
  wb_close_bundle(b)
  b <- wb_open_bundle(target)
  old <- options(scworkbench.writer_lock_timeout_seconds = 0)
  on.exit(options(old), add = TRUE)

  # Open a second R process during the actual SQLite backup. Keep its
  # reader alive through private execution and an attempted publication.
  log <- file.path(root, "log")
  ready <- file.path(root, "ready")
  release <- file.path(root, "release")
  previous <- options(scworkbench.session_backup_test_hook = function(...) {
    stopifnot(inherits(try(scworkbench:::.wb_bundle_writer_lock_acquire(b), silent = TRUE), "try-error"))
    child <<- processx::process$new(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "tests/fixtures/session_working_reader.R", find.package("scworkbench"),
        target, ready, release), stdout = log, stderr = "2>&1")
    deadline <- Sys.time() + 40
    while (!file.exists(ready) && child$is_alive() && Sys.time() < deadline) Sys.sleep(.03)
    if (!file.exists(ready)) stop(paste(readLines(log), collapse = "\n"))
  })
  on.exit(options(previous), add = TRUE)
  s <- wb_session_create(b, file.path(root, "sessions"))
  options(previous)
  run <- wb_session_run_op(s, b, "metadata_cell_vector", inputs = list(
    source_column = "group", vector_name = "observed", value_type = "categorical",
    missing_policy = "error", overwrite = TRUE, cell_set = "all", min_cells = 1L))
  promote <- function() wb_session_promote_current(b, run$session, outputs = "vector")
  failed <- try(promote(), silent = TRUE)
  stopifnot(inherits(failed, "try-error"), grepl("inspection is active", failed),
    !wb_bundle_writer_lock_info(target)$locked, file.create(release))
  child$wait(40000)
  if (!identical(child$get_exit_status(), 0L)) stop(paste(readLines(log), collapse = "\n"))
  # A live operation in a sibling workspace uses the same snapshot. A
  # caller can stop at either warning before invalidating that session.
  sessions <- file.path(root, "sessions")
  peer <- wb_session_create(b, sessions)
  expect_overlap <- function(expr) {
    w <- tryCatch(force(expr), scwb_concurrent_publication = identity)
    stopifnot(inherits(w, "scwb_concurrent_publication"),
      identical(w$operation, "metadata_cell_vector"), identical(w$session_id, peer$session_id))
  }
  scworkbench:::.wb_session_operation_marker(peer, "metadata_cell_vector", "example")
  check_live <- function() {
    lock <- scworkbench:::.wb_bundle_writer_lock_acquire(peer$durable$workspace,
      operation = "durable session operation")
    on.exit(scworkbench:::.wb_bundle_writer_lock_release(lock))
    expect_overlap(wb_session_create(b, sessions))
    expect_overlap(promote())
    different <- peer$durable$source_identity
    different$bundle_dir <- paste0(target, "-other")
    withCallingHandlers(scworkbench:::.wb_session_warn_overlap(sessions, different),
      scwb_concurrent_publication = function(w) stop("unrelated bundle"))
  }
  check_live()
  # Interrupted markers must not report a live operation.
  withCallingHandlers(stopifnot(promote()$promoted$status[[1]] == "ok"),
    scwb_concurrent_publication = function(w) stop("interrupted operation"))
  stale <- try(wb_session_resume(b, peer$durable$workspace), silent = TRUE)
  stopifnot(inherits(stale, "try-error"), grepl("DURABLE_SESSION_SOURCE_CHANGED", stale))

  # An operation label cannot grant reader access. A nested source
  # observation under an actual writer must leave the outer mode exclusive.
  scworkbench:::.wb_with_bundle_writer_lock(b, operation = "session staging snapshot", code = {
    scworkbench:::.wb_session_source_identity(b)
    stopifnot(inherits(try(wb_open_bundle(target, read_only = TRUE, immutable = FALSE),
      silent = TRUE), "try-error"))
  })
  # A crashed observation leaves metadata without a live kernel guard.
  path <- scworkbench:::.wb_writer_lock_path(target)
  owner <- scworkbench:::.wb_writer_lock_metadata(target, "orphan", "session staging snapshot")
  owner$access <- "source_observation"
  owner$operation_guard <- TRUE
  stopifnot(dir.create(path))
  scworkbench:::.wb_writer_lock_write_metadata(path, owner)
  info <- wb_bundle_writer_lock_info(target)
  stopifnot(info$owner_status == "dead", info$stale_candidate,
    inherits(try(wb_open_bundle(target, read_only = TRUE, immutable = FALSE),
      silent = TRUE), "try-error"), dir.exists(path))
  wb_recover_bundle_writer_lock(target, info$recovery_requires_confirmation)
  stopifnot(!dir.exists(path))
  TRUE
}
