# The child holds the writer lock until it receives a line or its parent exits.
.with_contended_writer <- function(root, operation, code) {
  work <- tempfile("writer-contention-")
  dir.create(work)
  ready <- file.path(work, "ready")
  script <- file.path(work, "hold.R")
  log <- file.path(work, "worker.log")
  package <- find.package("scworkbench")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    "if (file.exists(file.path(args[1], 'Meta', 'package.rds'))) {",
    "  library(scworkbench, lib.loc = dirname(args[1]))",
    "} else pkgload::load_all(args[1], quiet = TRUE)",
    "lock <- scworkbench:::.wb_bundle_writer_lock_acquire(args[2], operation = args[3], timeout_seconds = 5)",
    "stopifnot(file.create(args[4]))",
    "invisible(readLines(file('stdin'), n = 1L, warn = FALSE))",
    "scworkbench:::.wb_bundle_writer_lock_release(lock)"
  ), script)
  worker <- processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, package, root, operation, ready),
    stdin = "|", stdout = log, stderr = "2>&1", cleanup_tree = TRUE)
  on.exit(if (worker$is_alive()) worker$kill_tree(), add = TRUE)
  deadline <- Sys.time() + 30
  while (worker$is_alive() && !file.exists(ready) && Sys.time() < deadline)
    Sys.sleep(0.05)
  check_worker <- function(ok) {
    if (!ok) stop("Writer contention worker failed. ", paste(readLines(log, warn = FALSE), collapse = "\n"))
  }
  check_worker(file.exists(ready) && worker$is_alive())
  old <- options(scworkbench.writer_lock_timeout_seconds = 0.2)
  on.exit(options(old), add = TRUE)
  result <- force(code)
  worker$write_input("release\n")
  worker$wait(30000)
  check_worker(identical(worker$get_exit_status(), 0L))
  result
}
