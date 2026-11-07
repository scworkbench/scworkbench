# Native fixed matrix copy: direct materialization + artifact terminal together.
test_direct_replay_receipt_contract <- function() {
  wb_operation_pack_load("scwbCompletedProducerFixture")
  root <- tempfile("direct-replay-receipts-"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  b <- wb_init_bundle(file.path(root, "source.bundle"))
  wb_define_cells(b, c("a", "b"))
  wb_attach_matrix(b, "counts", matrix(as.integer(1:4), 2L,
    dimnames = list(c("g1", "g2"), c("a", "b"))), feature_type = "gene")
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  wb_close_bundle(b)
  blank <- file.path(root, "blank.bundle"); fs::dir_copy(b$dir, blank)
  b <- wb_open_bundle(b$dir)
  x <- wb_session_run_op(wb_session_new(), b, "completedfixture::matrix_copy",
    inputs = list(matrix = "counts", cell_set = "all", min_cells = 1L))
  p <- wb_session_promote_current(b, x$session, outputs = names(x$run$outputs))
  wb_session_discard(x$session)
  plan <- wb_target_reproduction_plan(b, paste0("artifact:",
    p$promoted$artifact_id[p$promoted$output == "summary"]))
  wb_close_bundle(b)
  ns <- asNamespace("scworkbench")
  options_before <- options()[c("scworkbench.target_reproduction_atomicity_test_hook",
    "scworkbench.completed_receipt_fault")]
  on.exit(options(options_before), add = TRUE)
  assert_clean <- function(path) {
    bundle <- wb_open_bundle(path)
    on.exit(wb_close_bundle(bundle), add = TRUE)
    stopifnot(!"fixture_matrix" %in% wb_matrices(bundle)$matrix_id,
      nrow(wb_art_list(bundle)) == 0L,
      DBI::dbGetQuery(bundle$con, "SELECT count(*) n FROM prov_replay_equivalence_results")$n[[1L]] == 0L,
      DBI::dbGetQuery(bundle$con, "SELECT count(*) n FROM prov_heads WHERE name_prefix <> 'ingestion'")$n[[1L]] == 0L,
      DBI::dbGetQuery(bundle$con, "SELECT count(*) n FROM prov_commits WHERE state <> 'complete'")$n[[1L]] == 0L,
      DBI::dbGetQuery(bundle$con, "SELECT count(*) n FROM prov_materializations")$n[[1L]] == 0L)
    calls <- list.files(file.path(path, "operation_calls"), recursive = TRUE, all.files = TRUE)
    stopifnot(length(calls) == 0L)
  }
  failed <- function(label, expected) {
    path <- file.path(root, paste0(label, ".bundle")); fs::dir_copy(blank, path)
    error <- tryCatch({wb_target_execute_plan(plan, path); NULL}, error = identity)
    stopifnot(inherits(error, "error"))
    cat("EXPECTED_RECEIPT_REJECTION", label, conditionMessage(error), "\n")
    stopifnot(grepl(expected, conditionMessage(error), ignore.case = TRUE))
    assert_clean(path)
    path
  }
  for (event in c("before_first_receipt_insertion", "between_terminal_receipt_insertions",
      "after_receipt_insertions_before_sqlite_commit", "during_payload_publication")) {
    options(scworkbench.target_reproduction_atomicity_test_hook = local({
      selected <- event
      function(event, ...) if (identical(event, selected)) stop("forced receipt/payload atomicity fault")
    }))
    retry <- failed(event, "forced receipt/payload atomicity fault")
  }
  options(scworkbench.target_reproduction_atomicity_test_hook = NULL)
  # Fault injection happens at the private receipt owner while its real TX and
  # prepared bytes exist. This tests its checks rather than a mock schema.
  trace(".wb_target_reproduction_receipts_persist", where = ns, print = FALSE,
    tracer = quote({
      fault <- getOption("scworkbench.completed_receipt_fault")
      if (!is.null(fault)) {
        direct <- which(receipts$primitive_kind == "matrix")
        table <- which(receipts$primitive_kind == "obs_table")
        stopifnot(length(direct) == 1L, length(table) == 1L)
        if (fault %in% c("wrong_workspace_commit", "wrong_workspace_connection")) {
          workspace <- list2env(as.list.environment(workspace, all.names = TRUE), parent = emptyenv())
          class(workspace) <- "wb_promotion_workspace"
          if (fault == "wrong_workspace_commit") workspace$commit_id <- "foreign_commit"
          if (fault == "wrong_workspace_connection") workspace$bundle$con <- NULL
        }
        if (fault == "wrong_content") receipts$replayed_content_sha256[direct] <- strrep("0", 64L)
        if (fault == "wrong_kind") receipts$primitive_kind[direct] <- "space"
        if (fault == "mixed_producer") receipts$replay_run_id[direct] <- "foreign_run"
        if (fault == "missing_artifact") promoted_df$artifact_id[promoted_df$output == receipts$original_output_name[table]] <- NA_character_
        if (fault == "missing_binding") DBI::dbExecute(bundle$con,
          "DELETE FROM prov_run_entity_bindings WHERE snapshot_id=? AND direction='output' AND entity_kind='matrix'",
          params = list(snapshot_id))
        if (fault == "missing_materialization") DBI::dbExecute(bundle$con,
          "DELETE FROM matrix_fragments WHERE matrix_id='fixture_matrix'")
        if (fault == "corrupt_materialization") {
          fragment <- DBI::dbGetQuery(bundle$con,
            "SELECT path FROM matrix_fragments WHERE matrix_id='fixture_matrix'")$path
          stopifnot(length(fragment) == 1L)
          path <- file.path(workspace$pending_root, fragment)
          stopifnot(dir.exists(path))
          files <- list.files(path, recursive = TRUE, full.names = TRUE)
          files <- files[!file.info(files)$isdir & file.info(files)$size > 0]
          preferred <- files[grepl("val_data", basename(files))]
          chosen <- if (length(preferred)) preferred[[1L]] else files[[1L]]
          bytes <- readBin(chosen, "raw", n = file.info(chosen)$size)
          bytes[[1L]] <- as.raw(bitwXor(as.integer(bytes[[1L]]), 1L))
          writeBin(bytes, chosen)
        }
      }
    }))
  traced <- TRUE
  on.exit(if (traced) untrace(".wb_target_reproduction_receipts_persist", where = ns), add = TRUE)
  for (fault in c("wrong_content", "wrong_kind", "mixed_producer", "missing_artifact",
      "missing_binding", "missing_materialization", "corrupt_materialization",
      "wrong_workspace_commit", "wrong_workspace_connection")) {
    options(scworkbench.completed_receipt_fault = fault)
    failed(fault, "receipt|materialization|matrix|fragment|file|HDF5|h5|content|payload|magic|open")
  }
  options(scworkbench.completed_receipt_fault = NULL)
  untrace(".wb_target_reproduction_receipts_persist", where = ns)
  traced <- FALSE
  result <- wb_target_execute_plan(plan, retry)
  stopifnot(result$status == "promoted_and_verified",
    all(result$verification$verification_status == "verified"),
    all(result$verification$replay_equivalence_policy == "exact_canonical_value"))
  receipts <- result$verification
  stopifnot(all(is.na(receipts$replay_artifact_id[receipts$primitive_kind == "matrix"])),
    all(nzchar(receipts$replay_artifact_id[receipts$primitive_kind == "obs_table"])))
  cat("DIRECT_REPLAY_RECEIPT_AUTHORITY_ATOMICITY_AND_RETRY_PASS\n")
  TRUE
}
