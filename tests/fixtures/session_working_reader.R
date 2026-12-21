args <- commandArgs(TRUE)
if (file.exists(file.path(args[[1]], "R", "writer_lock.R"))) {
  devtools::load_all(args[[1]], quiet = TRUE)
} else {
  library(scworkbench, lib.loc = dirname(args[[1]]))
}
target <- args[[2]]
info <- wb_bundle_writer_lock_info(target)
stopifnot(info$owner_status == "live", info$owner$access == "source_observation",
  inherits(try(wb_open_bundle(target, read_only = TRUE), silent = TRUE), "try-error"),
  inherits(try(scworkbench:::.wb_bundle_writer_lock_acquire(target, timeout_seconds = 0),
    silent = TRUE), "try-error"),
  inherits(try(wb_recover_bundle_writer_lock(target, info$recovery_requires_confirmation,
    stale_after_seconds = 0, allow_unknown_owner = TRUE), silent = TRUE), "try-error"))
b <- wb_open_bundle(target, read_only = TRUE, immutable = FALSE)
check <- function() {
  stopifnot(identical(wb_cells(b, "all"), c("a", "b")), !nrow(wb_art_list(b)),
    identical(as.numeric(as.matrix(wb_matrix(b, "fixture"))), c(1, 2)))
}
check()
stopifnot(file.create(args[[3]]))
deadline <- Sys.time() + 90
while (!file.exists(args[[4]]) && Sys.time() < deadline) Sys.sleep(.03)
stopifnot(file.exists(args[[4]]))
check()
wb_close_bundle(b)
