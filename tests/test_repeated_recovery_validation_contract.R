# Bounded owner regressions. Scientific arithmetic stays in the accepted pack;
# these tests exercise recovery/retirement and getter authority, with no fits.
.rr_source <- function() list(inputs = list(wb_source_input(source_id = "owned_recovery_test",
  role = "ground_table", format = "wb_primitive", scope = "in_memory")))
.rr_fixture <- function(n = 1L, fault = NULL) {
  wb_operation_pack_load("scwbStatistics")
  b <- wb_init_bundle(tempfile("recovery-owner-"))
  ref <- wb_import_table(b, wb_prim_obs_table(data.frame(id = c("a", "b"), value = c(.2, .4))),
    "ground", .rr_source(), "id")
  error <- NULL; original <- NULL
  for (i in seq_len(n)) {
    x <- wb_session_run_op(wb_session_new(), b, "scwbstatistics::keyed_numeric_compare",
      inputs = list(a = ref, b = ref, a_keys = "id", b_keys = "id",
        a_values = "value", b_values = "value", compare_space = "raw"))
    original <- jsonlite::read_json(file.path(.wb_pack_call_path(x$session$staging_bundle,
      x$run$run_id), "invocation.json"))
    old <- options(scworkbench.promotion_transaction_test_hook = if (is.null(fault)) NULL else
      function(event, ...) if (identical(event, fault)) stop(paste0("OWNED_FAULT_", fault)))
    error <- tryCatch({wb_session_promote_current(b, x$session,
      outputs = names(x$run$outputs)); NULL}, error = identity)
    options(old); wb_session_discard(x$session)
    if (!is.null(fault)) break
    if (inherits(error, "error")) stop(error)
  }
  list(bundle = b, root = b$dir, error = error, original = original,
    run_id = x$run$run_id)
}
.rr_error <- function(expr) {
  error <- tryCatch({force(expr); NULL}, error = identity)
  stopifnot(inherits(error, "error")); error
}
.rr_files <- function(root) {
  files <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = TRUE, no.. = TRUE)
  files <- files[!file.info(files)$isdir]
  setNames(vapply(files, function(f) digest::digest(file = f, algo = "sha256"), character(1)),
    substring(files, nchar(root) + 2L))
}

.rr_corrupt_rows <- function(con, id) {
  t <- .wb_sql_table_name(id)
  affected <- if (DBI::dbExistsTable(con,t)) {
    # Break the native contiguous ordinal contract without removing the table.
    DBI::dbExecute(con,paste0("UPDATE ",t," SET ord=0 WHERE ord=1"))
  } else DBI::dbExecute(con, "UPDATE artifact_table_rows SET row_json='{' WHERE artifact_id=? AND row_idx=1", params=list(id))
  stopifnot(affected==1L)
}

test_completed_retirement_repeated_recovery_contract <- function() {
  f <- .rr_fixture(3L); b <- f$bundle
  on.exit({try(wb_close_bundle(b), silent = TRUE); unlink(f$root, recursive = TRUE)}, add = TRUE)
  wb_close_bundle(b); b <- NULL
  ns <- asNamespace("scworkbench"); counts <- new.env(); counts$record <- 0L; counts$dag <- 0L
  trace(".wb_operation_pack_record_validate", where = ns, print = FALSE,
    tracer = function() counts$record <- counts$record + 1L)
  trace("wb_prov_bundle_dag", where = ns, print = FALSE,
    tracer = function() counts$dag <- counts$dag + 1L)
  on.exit({untrace(".wb_operation_pack_record_validate", where = ns);
    untrace("wb_prov_bundle_dag", where = ns)}, add = TRUE)
  old <- options(scworkbench.promotion_transaction_test_hook = function(event, ...) {
    if (event %in% c("before_retire_payload", "after_retire_payload")) stop("completed retirement repeated")
  }); on.exit(options(old), add = TRUE)
  for (i in 1:2) {
    counts$record <- 0L; counts$dag <- 0L
    b <- wb_open_bundle(f$root)
    stopifnot(counts$record == 0L, counts$dag == 0L)
    wb_close_bundle(b); b <- NULL
  }
  b <- wb_open_bundle(f$root); stopifnot(wb_finalize_recipient_bundle(b)$ready)
  wb_close_bundle(b); b <- NULL
  counts$record <- 0L; counts$dag <- 0L
  b <- wb_open_bundle(f$root, read_only = TRUE)
  stopifnot(counts$record == 0L, counts$dag == 0L)
  wb_close_bundle(b); b <- NULL
  counts$record <- 0L; counts$dag <- 0L
  stopifnot(wb_bundle_validation_report(f$root,level="recipient")$ok,
    counts$record==3L,counts$dag==1L)
  TRUE
}

test_pending_retirement_fault_retry_and_corruption_contract <- function() {
  roots <- character(); on.exit(unlink(roots, recursive = TRUE), add = TRUE)
  events <- c("after_payload_move_before_database_commit", "after_database_commit_before_retirement",
    "before_retire_payload", "after_retire_payload")
  for (event in events) {
    f <- .rr_fixture(fault = event); roots <- c(roots, f$root)
    stopifnot(inherits(f$error, "error"), grepl(event, conditionMessage(f$error), fixed = TRUE))
    b <- f$bundle
    artifacts <- wb_art_list(b)
    if (event == events[[1L]]) stopifnot(nrow(artifacts) == 1L) else stopifnot(nrow(artifacts) == 3L)
    wb_close_bundle(b)
    b <- wb_open_bundle(f$root)
    if (event != events[[1L]]) {
      call <- .wb_pack_call_path(b, f$run_id)
      checked <- .wb_operation_pack_record_validate(call, bundle = b)
      stopifnot(checked$ok, !.wb_promotion_retirement_pending(call, checked),
        all(vapply(checked$ledger$outputs, function(x) is.null(x$path), logical(1))))
      for (id in setdiff(wb_art_list(b)$artifact_id, "ground")) wb_art_load(b, id)
    }
    wb_close_bundle(b)
  }
  # Crash-shaped residue: payload already absent but the full ledger still needs
  # compaction. Its absence must not bypass the remaining retirement work.
  f <- .rr_fixture(fault = "after_database_commit_before_retirement"); roots <- c(roots, f$root)
  call <- .wb_pack_call_path(f$bundle, f$run_id); wb_close_bundle(f$bundle)
  for (output in f$original$outputs) unlink(file.path(call, output$path))
  b <- wb_open_bundle(f$root); checked <- .wb_operation_pack_record_validate(call, bundle = b)
  stopifnot(checked$ok, !.wb_promotion_retirement_pending(call, checked)); wb_close_bundle(b)
  # A late mutation in a retirement hook must invalidate the earlier observation.
  f <- .rr_fixture(fault = "after_database_commit_before_retirement"); roots <- c(roots, f$root)
  b <- f$bundle; call <- .wb_pack_call_path(b, f$run_id)
  paths <- vapply(f$original$outputs, function(x) file.path(call, x$path), character(1))
  old <- options(scworkbench.promotion_transaction_test_hook = function(event, ...) {
    if (event == "after_retire_payload") DBI::dbExecute(b$con,
      "UPDATE prov_run_outputs SET content_sha256=? WHERE run_id=?;",
      params = list(strrep("0", 64L), f$run_id))
  })
  error <- tryCatch(.rr_error(.wb_promotion_workspace_retire(list(bundle = b,
    retire_after_commit = paths))), finally = options(old))
  stopifnot(identical(error$code, "PRIMITIVE_OUTPUT_INVALID")); wb_close_bundle(b)
  # Opening a completed record is readiness, while consumption and explicit
  # recipient audit still reject corrupted payloads without mutating them.
  f <- .rr_fixture(); roots <- c(roots, f$root); b <- f$bundle
  id <- setdiff(wb_art_list(b)$artifact_id, "ground")[[1L]]
  .rr_corrupt_rows(b$con,id)
  wb_close_bundle(b); before <- .rr_files(f$root)
  reopened <- wb_open_bundle(f$root)
  .rr_error(wb_art_load(reopened,id));wb_close_bundle(reopened)
  report <- wb_bundle_validation_report(f$root,level="recipient")
  stopifnot(!report$ok,"OPERATION_PACK_RECIPIENT_INVALID" %in% report$diagnostics$code,
    identical(before,.rr_files(f$root)))
  TRUE
}

test_staged_missing_artifact_fallback_authority_contract <- function() {
  b <- wb_init_bundle(tempfile("staged-fallback-owner-")); s <- NULL
  on.exit({if (!is.null(s)) try(wb_session_discard(s), silent = TRUE);
    try(wb_close_bundle(b), silent = TRUE); unlink(b$dir, recursive = TRUE)}, add = TRUE)
  wb_import_table(b, wb_prim_obs_table(data.frame(id = "early", value = 1)),
    "early", .rr_source(), "id")
  # A paused checkpoint remains inspectable after the committed source advances.
  checkpoint <- wb_session_create(b, tempfile("fallback-workspace-"))
  wb_close_bundle(wb_session_view(checkpoint))
  ref <- wb_import_table(b, wb_prim_obs_table(data.frame(id = "late", value = pi)),
    "late", .rr_source(), "id")
  s <- wb_session_open(checkpoint$durable$workspace)
  staged <- list(bundle = wb_session_view(s))
  staged$bundle$staging_source_bundle <- b
  stopifnot(identical(wb_art_load(staged$bundle, "late")$table$value, pi))
  # No serialized source handle: observe committed WAL without opening a writer.
  no_handle <- staged$bundle; no_handle$staging_source_bundle <- NULL
  stopifnot(file.exists(paste0(.wb_sqlite_aux_read_target(b$con)$path, "-wal")),
    identical(wb_art_load(no_handle, "late")$table$value, pi))
  # A valid original source must not rescue corruption or wrong kind in the
  # selected overlay. Preserve the exact getter condition, not a try-error string.
  direct <- .rr_error(wb_art_load(staged$bundle, "early", expected_kind = "model_ref"))
  resolved <- .rr_error(.wb_resolve_input(staged$bundle, s, "a", "model_ref",
    list(a = wb_ref_artifact("early", "source_table"))))
  stopifnot(identical(class(direct), class(resolved)),
    identical(conditionMessage(direct), conditionMessage(resolved)))
  .rr_corrupt_rows(staged$bundle$con,"early")
  direct <- .rr_error(wb_art_load(staged$bundle, "early"))
  resolved <- .rr_error(.wb_resolve_input(staged$bundle, s, "a", "obs_table",
    list(a = wb_ref_artifact("early", "source_table"))))
  stopifnot(identical(class(direct), class(resolved)),
    identical(conditionMessage(direct), conditionMessage(resolved)),
    identical(wb_art_load(b, "early")$table$value, 1))
  missing <- .rr_error(wb_art_load(no_handle, "genuinely_absent"))
  stopifnot(grepl("artifact not found: genuinely_absent", conditionMessage(missing), fixed = TRUE))
  TRUE
}
