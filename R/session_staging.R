# Session-local bundle overlays for promotion-gated execution.

.wb_session_stage_root <- function() {
  root <- file.path(tempdir(), "scworkbench_sessions")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  root
}

.wb_session_sqlite_backup <- function(source_con, destination_path) {
  # Only carry the ORIGINAL actual source observation through this read-only
  # helper. All other observations must still be forgotten, including on error.
  observation <- tryCatch(if (inherits(source_con, "SQLiteConnection") &&
    DBI::dbIsValid(source_con)) source_con@ref$wb_session_source_observation else NULL,
    error = function(error) NULL)
  source_ref <- if (inherits(source_con, "SQLiteConnection")) source_con@ref else NULL
  continuity <- function() tryCatch({
    if (is.null(observation) || !DBI::dbIsValid(source_con) ||
        !identical(source_con@ref, source_ref) || RSQLite::sqliteIsTransacting(source_con) ||
        !is.null(getOption("scworkbench.session_backup_test_hook"))) return(NULL)
    directory <- observation$directory
    if (!is.character(directory) || length(directory) != 1L || is.na(directory) ||
        !identical(directory, normalizePath(directory, winslash = "/", mustWork = TRUE)) ||
        !.wb_writer_lock_held(directory)) return(NULL)
    key <- .wb_writer_lock_key(directory)
    entry <- get(key, envir = .wb_writer_lock_state$held, inherits = FALSE)
    owner <- .wb_writer_lock_read_metadata(entry$lock_path)
    if (is.null(owner) || !identical(as.character(owner$owner_token), as.character(entry$token))) return(NULL)
    epoch <- list(changes = DBI::dbGetQuery(source_con, "SELECT total_changes();")[[1L]],
      data = DBI::dbGetQuery(source_con, "PRAGMA main.data_version;")[[1L]],
      schema = DBI::dbGetQuery(source_con, "PRAGMA main.schema_version;")[[1L]])
    if (!all(vapply(epoch, function(value) is.numeric(value) && !is.object(value) &&
        length(value) == 1L && !is.na(value) && is.finite(value) && value >= 0 &&
        value <= 2^53 - 1 && value == floor(value), logical(1))) ||
        !identical(epoch, observation$epoch)) return(NULL)
    list(directory = directory, epoch = epoch, owner = as.character(entry$token))
  }, error = function(error) NULL)
  before <- continuity()
  .wb_session_source_forget(source_con)
  .wb_assert(inherits(source_con, "SQLiteConnection"),
             "Session SQLite backup requires an RSQLite source connection.")
  .wb_assert(!file.exists(destination_path),
             paste0("Session SQLite backup destination already exists: ", destination_path))
  dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
  policy <- source_con@ref$wb_graph_policy
  destination_con <- NULL; restore_source <- NULL
  on.exit({
    if (!is.null(destination_con) && DBI::dbIsValid(destination_con))
      try(DBI::dbDisconnect(destination_con), silent = TRUE)
    if (!is.null(restore_source)) restore_source()
  }, add = TRUE)
  cache_kib <- if(is.null(policy)) 2000L else floor((policy$sqlite_cache_kib-128L)/2L)
  if(!is.null(policy)) {
    restore_source <- .wb_graph_aggregate_connection_budget(list(source_con),policy,extra=1L)
  }
  destination_con <- DBI::dbConnect(RSQLite::SQLite(), destination_path,cache_size=-cache_kib)
  # This is a new, private file. Copy directly into its main database
  # before enabling WAL, avoiding a full WAL copy and checkpoint.
  .wb_sqlite_configure_connection(destination_con, writable = TRUE, configure_journal = FALSE)
  if(!is.null(policy)) .wb_graph_scoped_connection_budget(destination_con,policy,cache_kib=cache_kib)

  RSQLite::sqliteCopyDatabase(source_con, destination_con)
  .wb_sqlite_configure_connection(destination_con, writable = TRUE)

  test_hook <- getOption("scworkbench.session_backup_test_hook")
  if (is.function(test_hook)) test_hook(source_con, destination_con, destination_path)

  quick_check <- DBI::dbGetQuery(destination_con, "PRAGMA quick_check;")[[1]]
  .wb_assert(length(quick_check) == 1L && identical(tolower(as.character(quick_check)), "ok"),
             "Session SQLite online backup failed PRAGMA quick_check verification.")
  source_tables <- DBI::dbGetQuery(
    source_con,
    "SELECT name, type, sql FROM sqlite_master WHERE name NOT LIKE 'sqlite_%' ORDER BY type, name;"
  )
  destination_tables <- DBI::dbGetQuery(
    destination_con,
    "SELECT name, type, sql FROM sqlite_master WHERE name NOT LIKE 'sqlite_%' ORDER BY type, name;"
  )
  .wb_assert(
    identical(source_tables, destination_tables),
    "Session SQLite online backup does not match the committed source schema."
  )
  # Do not restore before destination close/resource cleanup can still fail.
  closed <- tryCatch({DBI::dbDisconnect(destination_con); !DBI::dbIsValid(destination_con)},
    error = function(error) FALSE)
  if (isTRUE(closed)) destination_con <- NULL
  if (!is.null(restore_source)) {
    cleanup <- restore_source; restore_source <- NULL; cleanup()
  }
  if (isTRUE(closed) && !is.null(before) && is.null(test_hook) &&
      is.null(source_con@ref$wb_session_source_observation) && identical(before, continuity()))
    source_con@ref$wb_session_source_observation <- observation
  invisible(TRUE)
}

.wb_session_graph_copy_bytes <- function(bundle,policy,index = .wb_stage_index(bundle),initial = FALSE) {
  db_file_bytes <- file.info(file.path(bundle$dir,bundle$manifest$storage$sqlite$path))$size
  .wb_graph_require(length(db_file_bytes)==1L && is.finite(db_file_bytes),
    "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE","Cannot measure session database copy.")
  bytes <- max(db_file_bytes,.wb_graph_disk_usage(bundle$con)$database_bytes) +
    4096*ceiling(file.info(file.path(bundle$dir,"manifest.json"))$size/4096)
  tree <- file.path(bundle$dir,"operation_calls")
  if (!is.null(index)) bytes <- bytes + 4096 * ceiling(length(serialize(index, NULL)) / 4096)
  if(!initial && dir.exists(tree)) {
    status <- .wb_path_tree_status(bundle$dir,"operation_calls",purpose="owned session transition copy")
    .wb_graph_require(isTRUE(status$ok),"GRAPH_SOURCE_PAYLOAD_INVALID","Unsafe owned transition copy.")
    entries <- c(tree,unlist(.wb_graph_native_tree_entries(tree,policy),use.names=FALSE))
    for(entry in entries) {
      size <- file.info(entry)$size
      .wb_graph_require(length(size)==1L && is.finite(size) && size>=0,
        "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE","Cannot measure owned transition copy.")
      bytes <- bytes + max(4096,4096*ceiling(size/4096))
    }
  }
  .wb_graph_require(is.finite(bytes) && bytes<=as.numeric(policy$token_bytes),
    "GRAPH_RESOURCE_EXCEEDED","Session database/manifest/owned transition copy exceeds combined scratch admission.")
  .wb_graph_storage_fault("session_copy_admitted",list(bytes=bytes,budgets=policy))
  bytes
}

.wb_session_stage_open <- function(bundle,stage_dir,copy_bytes=NULL,source_dir=NULL,stage_index) {
  if(is.null(bundle$con)) return(.wb_open_bundle(stage_dir,validate=FALSE,staging_source_bundle=bundle,
    staging_source_dir=source_dir,stage_index=stage_index))
  policy <- bundle$con@ref$wb_graph_policy
  if(is.null(policy)) return(.wb_open_bundle(stage_dir,validate=FALSE,staging_source_bundle=bundle,stage_index=stage_index))
  if(is.null(copy_bytes)) {
    observed <- bundle
    observed$dir <- stage_dir
    copy_bytes <- .wb_session_graph_copy_bytes(observed,policy,stage_index)
  }
  attr(policy,"wb_graph_session_copy_bytes") <- copy_bytes
  restore <- .wb_graph_aggregate_connection_budget(list(bundle$con),policy,extra=1L)
  on.exit(restore(),add=TRUE)
  opened <- .wb_open_bundle(stage_dir,validate=FALSE,graph_budgets=policy,
    graph_cache_kib=bundle$con@ref$wb_graph_cache_kib,staging_source_bundle=bundle,stage_index=stage_index)
  opened$con@ref$wb_graph_session_copy_bytes <- copy_bytes
  opened
}

.wb_stage_copy_unchanged <- function(stage) {
  copy <- stage$con@ref$wb_stage_copy_observation
  if (is.null(copy)) return(FALSE)
  valid <- tryCatch(
    .wb_writer_lock_held(stage) &&
      identical(copy$epoch, .wb_session_source_epoch(stage$con)) &&
      identical(copy$sha256, .wb_manifest_publication_sha256(stage)) &&
      identical(copy$epoch, .wb_session_source_epoch(stage$con)),
    error = function(e) FALSE)
  if (!valid) stage$con@ref$wb_stage_copy_observation <- NULL
  valid
}

.wb_session_stage_bundle <- function(bundle, session, owner = NULL) {
  .wb_assert(wb_is_session(session), "session must be wb_session")

  if (!is.null(session$staging_bundle) && inherits(session$staging_bundle, "scworkbench_bundle")) {
    if(!is.null(bundle$con) && !is.null(bundle$con@ref$wb_graph_policy)) session$staging_bundle$con@ref$wb_graph_session_copy_bytes <-
      .wb_session_graph_copy_bytes(session$staging_bundle,bundle$con@ref$wb_graph_policy)
    return(list(session = session, bundle = session$staging_bundle))
  }
  bound <- FALSE
  if (!is.null(bundle) && is.null(owner)) {
    owner <- .wb_reservation_claim(bundle)
    on.exit(if (!bound) .wb_reservation_release(owner), add = TRUE)
  }
  persisted_stage <- as.character(session$staging_dir %||% "")[1]
  if (nzchar(persisted_stage) && file.exists(file.path(persisted_stage, "manifest.json"))) {
    index <- .wb_stage_index_load(session)
    .wb_stage_payload_check(persisted_stage,index)
    stage_bundle <- .wb_session_stage_open(bundle,persisted_stage,source_dir=session$staging_source_dir,
      stage_index=index)
    if(!is.null(bundle$con) && !is.null(bundle$con@ref$wb_graph_policy)) stage_bundle$con@ref$wb_graph_session_copy_bytes <-
      .wb_session_graph_copy_bytes(stage_bundle,bundle$con@ref$wb_graph_policy)
    stage_bundle$staging_source_dir <- as.character(session$staging_source_dir %||% "")[1]
    stage_bundle$staging_source_bundle <- bundle
    stage_bundle$con@ref$wb_stage_reservation <- owner
    bound <- TRUE
    session$staging_bundle <- stage_bundle
    return(list(session = session, bundle = stage_bundle))
  }
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")

  # Session IDs label execution state, but callers may set the R RNG for
  # deterministic analyses. A filesystem staging path must remain unique even
  # if that produces the same generated session ID in a later session.
  stage_dir <- if (nzchar(persisted_stage)) persisted_stage else tempfile(
    pattern = paste0(as.character(session$session_id), "_"), tmpdir = .wb_session_stage_root()
  )
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  stage_ready <- FALSE
  on.exit({
    if (!isTRUE(stage_ready) && dir.exists(stage_dir)) {
      unlink(stage_dir, recursive = TRUE, force = TRUE)
    }
  }, add = TRUE)

  # Capture a coherent source snapshot under the committed bundle's lock. The
  # lock is released before the operation runs; later computation touches only
  # this private overlay while the separate reservation excludes writers.
  # Snapshotting is not a committed mutation. Own the same exclusive lock,
  # but do not use the mutation publisher: otherwise even a failed private
  # invocation durably rewrites the source manifest's publication timestamp.
  snapshot_lock <- .wb_bundle_writer_lock_acquire(bundle,
    operation = "session staging snapshot", observe_source = TRUE)
  tryCatch({
    if (!is.null(session$durable)) .wb_session_validate_source(session, bundle)
    index <- .wb_stage_index_capture(bundle, session$durable$source_identity)
    copy_policy <- bundle$con@ref$wb_graph_policy
    copy_bytes <- if(is.null(copy_policy)) NULL else .wb_session_graph_copy_bytes(bundle,copy_policy,index,initial=TRUE)
    db_rel <- as.character(bundle$manifest$storage$sqlite$path)[1]
    .wb_session_sqlite_backup(bundle$con, file.path(stage_dir, db_rel))
    ok_manifest <- file.copy(file.path(bundle$dir, "manifest.json"), file.path(stage_dir, "manifest.json"), overwrite = FALSE)
    .wb_assert(isTRUE(ok_manifest), "Failed to copy bundle manifest into session staging.")

    .wb_assert(file.create(file.path(stage_dir, ".scwb-session-stage")),
               "Unable to identify private session stage.")
    # No inherited files or aliases. All writable roots are private.
    mutable <- c("mat", "models", "artifact_models", "artifact_payloads", "space_payloads", "provenance")
    # The operation root is private and created lazily by the first producer.
    for (nm in mutable) {
      dir.create(file.path(stage_dir, nm), recursive = TRUE,
        showWarnings = FALSE)
    }
    if (!is.null(session$durable)) .wb_session_validate_source(session, bundle)
  }, finally = .wb_bundle_writer_lock_release(snapshot_lock))

  if (is.null(session$durable)) session$source_index <- index else
    session$durable$source_index <- .wb_stage_index_save(index, session$durable$workspace)
  stage_bundle <- .wb_session_stage_open(bundle,stage_dir,copy_bytes,stage_index=index)
  # Only an engine-created fresh SQLite copy can use this shortcut. Resume,
  # backup injection, migration and any later SQL write take the full path.
  epoch <- .wb_session_source_epoch(stage_bundle$con)
  if (is.null(getOption("scworkbench.session_backup_test_hook")) &&
      !is.null(epoch) && epoch$changes == 0 &&
      identical(stage_bundle$manifest$current_state$fingerprint, index$fingerprint)) {
    stage_bundle$con@ref$wb_stage_copy_observation <- list(epoch = epoch,
      sha256 = .wb_manifest_publication_sha256(stage_bundle))
  }
  if(!is.null(copy_bytes)) stage_bundle$con@ref$wb_graph_session_copy_bytes <- copy_bytes
  # Runners receive this overlay bundle directly. Retain the known source
  # bundle location solely to resolve already-promoted artifact references
  # created after the overlay snapshot; no filesystem search is performed.
  stage_bundle$staging_source_dir <- normalizePath(bundle$dir, winslash = "/", mustWork = TRUE)
  stage_bundle$staging_source_bundle <- bundle
  session$staging_dir <- stage_dir
  session$staging_bundle <- stage_bundle
  session$staging_source_dir <- stage_bundle$staging_source_dir
  stage_bundle$con@ref$wb_stage_reservation <- owner
  stage_bundle$con@ref$wb_stage_ephemeral <- is.null(session$durable)
  bound <- TRUE
  stage_ready <- TRUE
  list(session = session, bundle = stage_bundle)
}

#' Discard a session staging workspace
#'
#' Removes unpromoted staged payloads and closes the private staging bundle.
#' This never removes committed bundle state. Durable discard removes the owned
#' workspace and requires its current handle. After durable promotion use the
#' promotion receipt's `session`; for in-memory promotion keep the successful
#' operation's session because that promotion has no returned `session` field.
#'
#' @param session The current `wb_session` handle.
#' @return The session with staging fields cleared. Retire this handle and its
#'   staged references; the returned object is not a fresh analysis session.
#'   Continue committed results in a new session using retained IDs.
#' @export
wb_session_discard <- function(session) {
  .wb_assert(wb_is_session(session), "session must be wb_session")
  stage_dir <- as.character(session$staging_dir %||% "")[1]
  if (!is.null(session$durable)) {
    workspace <- as.character(session$durable$workspace %||% "")[1]
    root <- as.character(session$durable$workspace_root %||% dirname(workspace))[1]
    .wb_session_contained_path(root, workspace, "discard workspace")
    .wb_session_workspace_lock(session, "discard", {
      .wb_session_assert_mutation_owner(session)
      .wb_release_session_graphs(session)
      if (!is.null(session$staging_bundle) && inherits(session$staging_bundle, "scworkbench_bundle")) {
        try(wb_close_bundle(session$staging_bundle), silent = TRUE)
      }
      # `workspace` is a validated owned directory, never a link followed from
      # stage into the source bundle.
      unlink(workspace, recursive = TRUE, force = TRUE)
    })
  } else {
    .wb_release_session_graphs(session)
    if (!is.null(session$staging_bundle) && inherits(session$staging_bundle, "scworkbench_bundle")) {
      try(wb_close_bundle(session$staging_bundle), silent = TRUE)
    }
    if (nzchar(stage_dir) && dir.exists(stage_dir)) unlink(stage_dir, recursive = TRUE, force = TRUE)
  }
  session$staging_bundle <- NULL
  session$staging_dir <- NULL
  session$staging_source_dir <- NULL
  session$durable <- NULL
  session
}

#' Get the Ephemeral Bundle View for a Session
#'
#' Returns the session-local bundle overlay that contains staged outputs from
#' [wb_session_run_op()]. The private view ends on discard or full durable publication.
#' Use it to inspect staged matrices or spaces before promotion.
#' Use the original bundle after promotion and reopen it for portable state.
#'
#' @param session A `wb_session` returned by [wb_session_run_op()].
#' @return An open `scworkbench_bundle` session view.
#' @export
wb_session_view <- function(session) {
  .wb_assert(wb_is_session(session), "session must be wb_session")
  .wb_assert(
    !is.null(session$staging_bundle) && inherits(session$staging_bundle, "scworkbench_bundle"),
    "This session has no active staged bundle view. Run an operation first, or the session was discarded."
  )
  session$staging_bundle
}

.wb_release_session_graphs <- function(session) {
  # Only the owning client or an explicit discard retires live graph
  # scratch. A caller may still need graphs after closing a borrowed view.
  for (run in session$runs) for (value in run$outputs) {
    if (!is.list(value) || !identical(value$kind, "graph")) next
    stage <- attr(value, "graph_stage", exact = TRUE)
    if (is.environment(stage)) .wb_graph_stage_discard(stage)
  }
  invisible(NULL)
}

#' @rdname wb_client_save_plan
#' @export
wb_client_release <- function(session) {
  view <- wb_session_view(session)
  on.exit(wb_close_bundle(view))
  .wb_release_session_graphs(session)
}

# Called under the promotion lock after the terminal pointer is durable.
.wb_retire_promoted_stage <- function(session) {
  workspace <- session$durable$workspace
  stage <- file.path(workspace, "stage")
  .wb_session_assert_mutation_owner(session)
  .wb_assert(identical(session$durable$state, "promoted") &&
    identical(session$durable$promotion_receipt$view, "receipt_only") &&
    identical(.wb_session_contained_path(workspace, stage), stage) &&
    identical(session$staging_dir, stage) &&
    identical(session$staging_bundle$dir, stage), "Unexpected private stage path.")
  wb_close_bundle(session$staging_bundle)
  .wb_assert(unlink(stage, recursive = TRUE, expand = FALSE) == 0L,
    "Private stage could not be removed.")
  invisible(TRUE)
}
