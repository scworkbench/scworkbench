# A long-lived reservation is distinct from the short committed mutation
# lock. It uses byte 1 of the bundle directory (byte 0 is for readers).
# The bundle lock serializes probe + claim. The kernel closes the reservation
# on process exit. Never persist this capability in a durable checkpoint.
.wb_reservation_available <- function(path) {
  busy <- .Call(C_scwb_session_guard, path, FALSE)
  if (is.null(busy))
    stop("Cannot verify session ownership. A filesystem with directory OFD locking is required.", call. = FALSE)
  if (busy) stop(errorCondition(paste0("SESSION_WRITER_RESERVED: another active session owns ", path,
    ". Finish, discard or pause it by closing its session view before writing. ",
    "Use a local read-only handle for inspection."), class = "scwb_session_reserved"))
}

.wb_reservation_release <- function(owner) {
  if (!is.null(owner$guard)) {
    .Call(C_scwb_session_guard, owner$guard, FALSE)
    owner$guard <- NULL
  }
  invisible(NULL)
}

.wb_reservation_valid <- function(owner, path) {
  !is.null(owner$guard) && identical(owner$pid, Sys.getpid()) && identical(owner$path, path)
}

.wb_reservation_claim <- function(bundle) {
  lock <- .wb_bundle_writer_lock_acquire(bundle, "session writer reservation", observe_source = TRUE)
  on.exit(.wb_bundle_writer_lock_release(lock))
  owner <- new.env(parent = emptyenv())
  owner$path <- lock$key
  owner$pid <- Sys.getpid()
  .wb_reservation_available(owner$path)
  owner$guard <- .Call(C_scwb_session_guard, owner$path, TRUE)
  if (is.null(owner$guard))
    stop("Cannot reserve the session writer. Check filesystem locking.", call. = FALSE)
  bundle$con@ref$wb_source_reservation <- owner
  owner
}

.wb_reservation_stage <- function(stage, bundle) {
  .wb_assert(DBI::dbIsValid(stage$con) && DBI::dbIsValid(bundle$con), "Closed session. Resume before writing.")
  .wb_assert(identical(stage$staging_source_dir, .wb_writer_lock_target(bundle)),
             "A session cannot change its source bundle.")
  owner <- stage$con@ref$wb_stage_reservation
  if (is.null(owner$guard)) {
    # A checkpoint opened for inspection has no reservation until execution.
    owner <- .wb_reservation_claim(bundle)
    stage$con@ref$wb_stage_reservation <- owner
  }
  .wb_assert(.wb_reservation_valid(owner, .wb_writer_lock_target(bundle)) &&
             identical(owner, bundle$con@ref$wb_source_reservation),
             "Session writer no longer owns this source. Resume the saved workspace before continuing.")
  owner
}

.wb_reservation_check_writer <- function(bundle, path) {
  owner <- attr(bundle, "session_writer")
  if (.wb_reservation_valid(owner, path) && identical(owner, bundle$con@ref$wb_source_reservation))
    return(invisible(NULL))
  .wb_reservation_available(path)
}
