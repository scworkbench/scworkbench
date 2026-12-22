#' Open an scworkbench bundle
#'
#' Opens a bundle directory and returns a handle containing:
#' - manifest
#' - SQLite connection
#' - bundle path
#'
#' @param bundle_dir Path to bundle directory
#' @param validate If TRUE, run wb_validate_bundle().
#' @param read_only If TRUE, open SQLite explicitly read-only and disable all
#'   schema migration or bundle mutation.
#' @param immutable Defaults to read_only for recipient inspection. For a short
#'   local read on Linux use read_only=TRUE, immutable=FALSE. This allows SQLite
#'   to use WAL and SHM and holds a shared guard against committed publication.
#'   Local readers can overlap session source checks, snapshots and private
#'   execution. Publication can time out while readers remain open. Close
#'   promptly and use the same core version in all local processes.
#'   Use immutable=TRUE only for finalized, unchanging recipient copies.
#' @details
#' Default opening checks metadata readiness and recovers recognized unfinished
#' work when writable. It does not authenticate every completed payload/history.
#' Request `validate=TRUE` or use [wb_bundle_validation_report()] for an explicit
#' integrity audit; consuming getters retain their payload/producer checks.
#' @return A bundle handle
# pybench-parity: yes
# pybench-counterpart: pybench.bundle.open_bundle
# contract-note: manifest.json + manifest$storage$sqlite$path resolution must stay aligned
#' @export
wb_open_bundle <- function(bundle_dir, validate = FALSE, read_only = FALSE, immutable = read_only) {
  .wb_assert(is.logical(immutable) && length(immutable) == 1L && !is.na(immutable) &&
    (!immutable || isTRUE(read_only)), "Immutable access requires read_only=TRUE.")
  .wb_open_bundle(bundle_dir,validate,read_only,immutable=immutable)
}

.wb_open_bundle <- function(bundle_dir,validate=FALSE,read_only=FALSE,
    graph_budgets=NULL,graph_cache_kib=NULL,staging_source_bundle=NULL,staging_source_dir=NULL,
    immutable=read_only,stage_index=NULL) {
  if (!dir.exists(bundle_dir)) stop("Bundle directory does not exist: ", bundle_dir)

  if (is.null(stage_index) && file.exists(file.path(bundle_dir, ".scwb-session-stage")))
    stop("Use wb_session_open() or wb_session_resume() to authenticate the session snapshot.", call. = FALSE)

  # Acquire the reader guard *before* checking for a writer. Writers do the
  # converse. This covers external payloads and the manifest as well as SQL.
  local_reader <- isTRUE(read_only) && !immutable
  guard <- NULL
  opened <- FALSE
  if (local_reader) {
    if (isTRUE(validate))
      stop("Use a finalized copy for a full recipient validation.", call. = FALSE)
    target <- .wb_writer_lock_target(bundle_dir)
    guard <- .Call(C_scwb_operation_owner, target, TRUE)
    if (is.null(guard))
      stop("Local reads require Linux directory OFD locks. Use a finalized copy with immutable=TRUE.", call. = FALSE)
    on.exit(if (!opened) .Call(C_scwb_operation_owner, guard, FALSE), add = TRUE)
    .wb_assert(isTRUE(.Call(C_scwb_operation_owner, target, FALSE)),
      "Cannot verify the local reader guard. Use an immutable finalized copy.")
  }
  if (isTRUE(read_only)) {
    lock_info <- wb_bundle_writer_lock_info(bundle_dir)
    observing <- local_reader && identical(lock_info$owner$access, "source_observation") &&
      identical(lock_info$owner_status, "live")
    if (isTRUE(lock_info$locked) && !observing) {
      stop(
        if (!local_reader) "Recipient read-only open refused while an exclusive bundle writer is active. " else
        if (!identical(lock_info$owner_status, "live"))
          "Cannot verify an active owner. Inspect the bundle lock before retrying. " else
          "Exclusive bundle access in progress. Retry this read after the writer releases its lock. ",
        .wb_writer_lock_diagnostic(lock_info),
        call. = FALSE
      )
    }
  }

  man_path <- .wb_bundle_path_require(bundle_dir,"manifest.json",expected_type="file",
                                      purpose="bundle manifest")
  manifest <- jsonlite::read_json(man_path, simplifyVector = TRUE)

  db_rel <- manifest$storage$sqlite$path
  if (is.null(db_rel)) stop("manifest.json missing storage$sqlite$path")

  db_path <- .wb_bundle_path_require(bundle_dir, db_rel, expected_type = "file",
                                     must_exist = TRUE, purpose = "manifest SQLite database")

  cache_kib <- graph_cache_kib %||% 2000L
  con <- if (local_reader) {
    for (suffix in c("-wal", "-shm", "-journal")) {
      sidecar <- paste0(db_path, suffix)
      .wb_assert(!isTRUE(nzchar(Sys.readlink(sidecar), keepNA = TRUE)) && !dir.exists(sidecar),
        "Unsafe SQLite sidecar. Inspect the working copy before retrying.")
    }
    DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO, cache_size = -cache_kib)
  } else if (isTRUE(read_only)) {
    # SQLite WAL readers may create -shm/-wal even with SQLITE_RO.  An
    # immutable URI is the only direct :ro-mount mode that forbids that I/O.
    # It is safe only after finalization has proved no uncheckpointed WAL
    # state exists; otherwise immutable could silently omit WAL frames.
    if (file.exists(paste0(db_path, "-journal")))
      stop("Bundle has an unresolved rollback journal. Recover on a writable copy before transfer.", call. = FALSE)
    if (file.exists(paste0(db_path, "-wal")) || file.exists(paste0(db_path, "-shm"))) {
      stop("Bundle is not recipient-finalized: unresolved SQLite WAL sidecars are present. For a local working read use wb_open_bundle(path, read_only=TRUE, immutable=FALSE). For transfer, wait for active work to finish and close other connections. On a writable copy run wb_finalize_recipient_bundle() before read-only transfer. Do not delete sidecars.", call.=FALSE)
    }
    .wb_sqlite_connect_immutable(db_path, cache_size = -cache_kib)
  } else DBI::dbConnect(RSQLite::SQLite(), db_path,cache_size=-cache_kib)
  on.exit(if (!opened && DBI::dbIsValid(con)) try(DBI::dbDisconnect(con), silent = TRUE),
          add = TRUE, after = FALSE)
  if (local_reader) {
    DBI::dbExecute(con, "PRAGMA query_only=ON")
    con@ref$wb_local_reader_guard <- guard
  }
  if(!is.null(graph_budgets)) {
    restore_graph <- .wb_graph_scoped_connection_budget(con,graph_budgets,cache_kib=cache_kib)
    on.exit(restore_graph(),add=TRUE)
  }
  # Foreign-key enforcement is connection-local and is verified immediately.
  # Durable journal-mode coordination remains inside the writer-locked
  # migration scope below.
  .wb_sqlite_configure_connection(
    con, writable = !isTRUE(read_only), configure_journal = FALSE
  )

  schema_status <- .wb_schema_status(con)
  if (isTRUE(read_only) && !identical(schema_status$status, "current")) {
    try(DBI::dbDisconnect(con), silent = TRUE)
    stop(
      "BUNDLE_SCHEMA_UPGRADE_REQUIRED: ", schema_status$message,
      " Open the bundle writable with the current scworkbench and run wb_migrate_bundle().",
      call. = FALSE
    )
  }

  bundle <- list(
    dir = bundle_dir,
    manifest = manifest,
    con = con, read_only = isTRUE(read_only)
  )
  class(bundle) <- "scworkbench_bundle"
  if (!is.null(staging_source_bundle)) {
    .wb_assert(inherits(staging_source_bundle, "scworkbench_bundle"), "Staging source must be an existing bundle.")
    bundle$staging_source_bundle <- staging_source_bundle
    bundle$staging_source_dir <- normalizePath(staging_source_bundle$dir, winslash = "/", mustWork = TRUE)
  } else if (!is.null(staging_source_dir)) {
    # Inspection reopens an authenticated checkpoint overlay without inventing
    # a live source handle. Install its recorded path before payload recovery.
    bundle$staging_source_dir <- normalizePath(staging_source_dir, winslash = "/", mustWork = TRUE)
  }
  if (!is.null(stage_index)) {
    .wb_assert(identical(stage_index$source, bundle$staging_source_dir), "Session index source mismatch.")
    bundle$stage_index <- stage_index
    con@ref$wb_stage_index <- stage_index
  }
  if (!is.null(bundle$staging_source_dir)) con@ref$wb_staging_source_dir <- bundle$staging_source_dir


  if (!isTRUE(read_only)) {
    # Opening a verified-current bundle is observation, not a forced migration
    # publication. Actual upgrades and real residue recovery retain their owners.
    if (!identical(schema_status$status, "current")) wb_migrate_bundle(bundle)
    if (identical(Sys.info()[["sysname"]], "Linux") &&
        isTRUE(.Call(C_scwb_session_guard, .wb_writer_lock_target(bundle), FALSE))) {
      # A clean handle may open while reserved, but must never perform repairs.
      .wb_capsule_assert_no_residue(bundle, "reserved bundle open")
      .wb_operation_pack_v2_assert_openable(bundle)
    } else {
      .wb_capsule_recover_residue(bundle)
      .wb_operation_pack_v2_recover(bundle)
    }
  } else {
    .wb_capsule_assert_no_residue(bundle, "recipient read-only open")
    .wb_operation_pack_v2_assert_openable(bundle)
  }
  if (isTRUE(validate)) {
    wb_validate_bundle(bundle_dir, read_only = read_only)
  }

  opened <- TRUE
  bundle
}

.wb_assert_bundle_writable <- function(bundle, action = "mutation") {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_assert(!isTRUE(bundle$read_only), paste0(action, " is unavailable: bundle was opened read_only=TRUE."))
  invisible(TRUE)
}

#' Close an scworkbench bundle
#'
#' @param bundle Bundle handle from [wb_open_bundle()].
#'
#' @return `TRUE` invisibly after closing the SQLite connection.
# pybench-parity: yes
# pybench-counterpart: pybench.bundle.close_bundle
#' @export
wb_close_bundle <- function(bundle) {
  if (inherits(bundle, "scworkbench_bundle") && !is.null(bundle$con)) {
    con <- bundle$con
    .wb_reservation_release(con@ref$wb_stage_reservation)
    .wb_reservation_release(con@ref$wb_source_reservation)
    on.exit(.wb_unregister_assembly_connection(con), add = TRUE)
    publication <- if (.wb_is_assembly_connection(con) && DBI::dbIsValid(con)) {
      try(.wb_refresh_manifest_committed(bundle, reuse_publication = TRUE), silent = TRUE)
    } else TRUE
    .wb_session_source_forget(con)
    con@ref$wb_manifest_publication_witness <- NULL
    guard <- con@ref$wb_local_reader_guard
    # Discard may revisit the closed view of a paused session.
    if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    if (!is.null(guard)) .Call(C_scwb_operation_owner, guard, FALSE)
    if (inherits(publication, "try-error")) stop(as.character(publication), call. = FALSE)
  }
  invisible(TRUE)
}

#' Check whether a bundle is ready for direct recipient read-only inspection
#'
#' A finalized recipient bundle has no unresolved SQLite WAL sidecars. A
#' persistent `journal_mode=WAL` setting is acceptable only when the WAL is
#' absent (all frames checkpointed); use `wb_finalize_recipient_bundle()` to
#' switch a writable bundle to rollback-journal mode before transfer.
#' @param bundle_dir Bundle directory.
#' @return Named readiness record.
#' @export
wb_recipient_readiness <- function(bundle_dir) {
  lock_info <- wb_bundle_writer_lock_info(bundle_dir)
  if (isTRUE(lock_info$locked) && !isTRUE(lock_info$held_by_current_process)) {
    return(list(
      ready = FALSE, journal_mode = NA_character_,
      wal_path = NA_character_, shm_path = NA_character_,
      writer_lock = lock_info,
      reason = "exclusive bundle writer is active; recipient state is not stable"
    ))
  }
  man_path <- .wb_bundle_path_require(bundle_dir,"manifest.json",expected_type="file",purpose="bundle manifest")
  man <- jsonlite::read_json(man_path, simplifyVector=TRUE)
  db <- .wb_bundle_path_require(bundle_dir, as.character(man$storage$sqlite$path)[1],
                                expected_type="file", purpose="manifest SQLite database")
  wal <- paste0(db, "-wal"); shm <- paste0(db, "-shm")
  unresolved <- file.exists(wal) || file.exists(shm) || file.exists(paste0(db,"-journal"))
  jm <- if (unresolved) NA_character_ else {
    con <- .wb_sqlite_connect_immutable(db)
    on.exit(DBI::dbDisconnect(con), add=TRUE)
    .wb_sqlite_configure_connection(con, writable = FALSE)
    as.character(DBI::dbGetQuery(con, "PRAGMA journal_mode;")[[1]][1])
  }
  list(ready=!unresolved, journal_mode=jm,
       wal_path=wal, shm_path=shm,
       reason=if (unresolved) "unresolved SQLite journal state; finalize before transfer" else "no journal sidecars")
}

#' Finalize a writable bundle for recipient read-only transfer
#'
#' @param bundle Open writable bundle.
#' @return Recipient readiness record.
#' @export
wb_finalize_recipient_bundle <- function(bundle) {
  .wb_assert_bundle_writable(bundle, "recipient finalization")
  .wb_with_bundle_writer_lock(bundle, operation = "recipient finalization", code = {
    .wb_capsule_assert_no_residue(bundle, "recipient finalization")
    DBI::dbExecute(bundle$con, "PRAGMA wal_checkpoint(TRUNCATE);")
    DBI::dbGetQuery(bundle$con, "PRAGMA journal_mode=DELETE;")
    DBI::dbExecute(bundle$con, "PRAGMA wal_checkpoint(TRUNCATE);")
    transient_manifests <- list.files(
      bundle$dir,
      pattern = "^\\.manifest[.]json[.](staging|backup)-",
      full.names = TRUE,
      all.files = TRUE
    )
    if (length(transient_manifests)) unlink(transient_manifests, force = TRUE)
    out <- wb_recipient_readiness(bundle$dir)
    .wb_assert(isTRUE(out$ready), out$reason)
    out
  })
}
