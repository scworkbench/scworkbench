source(if (dir.exists("tests/fixtures")) "tests/fixtures/matrix_model_support.R" else
  "fixtures/matrix_model_support.R", local = TRUE)

.engine_mixed_fixture <- function() {
  wb_operation_pack_load("scwbMatrixModelTest", lib.loc = .matrix_model_fixture_library())
  root <- tempfile("mixed_seal_")
  bundle <- wb_init_bundle(root)
  cells <- c("c2", "c1", "c4", "c3")
  wb_define_cells(bundle, cells)
  wb_attach_matrix(bundle, "source", matrix(1:8, 2L,
    dimnames = list(c("f1", "f2"), cells)))
  list(root = root, bundle = bundle, workspace = tempfile("mixed_sessions_"))
}

.engine_mixed_cleanup <- function(fixture) {
  wb_close_bundle(fixture$bundle)
  unlink(c(fixture$root, fixture$workspace), recursive = TRUE)
}

.engine_mixed_run <- function(session, bundle) wb_session_run_op(session, bundle,
  "matrixmodeltest::fit_basis", inputs = list(matrix = "source",
    n_latent = 2L, chunk_size = 2L, min_cells = 1L))

.engine_mixed_snapshot <- function(bundle) {
  tables <- intersect(c("artifacts", "prov_runs", "prov_run_outputs",
    "prov_materializations", "prov_registry_mutations", "prov_run_entity_bindings",
    "matrices", "spaces", "space_payloads", "space_models", "artifact_model_ref"),
    DBI::dbListTables(bundle$con))
  rows <- stats::setNames(vapply(tables, function(table) as.numeric(DBI::dbGetQuery(
    bundle$con, paste0("SELECT COUNT(*) AS n FROM ", DBI::dbQuoteIdentifier(bundle$con, table)))$n), 0), tables)
  store <- scworkbench:::.wb_operation_pack_v2_store(bundle)
  list(rows = rows, transitions = if (dir.exists(store))
    sort(list.files(store, recursive = TRUE, all.files = TRUE, no.. = TRUE,
      include.dirs = TRUE)) else character())
}

test_engine_mixed_fresh_rds_semantic_scope_and_allowlist_contract <- function() {
  fixture <- .engine_mixed_fixture(); on.exit(.engine_mixed_cleanup(fixture), add = TRUE)
  result <- .engine_mixed_run(wb_session_new(), fixture$bundle)
  on.exit(wb_session_discard(result$session), add = TRUE, after = FALSE)
  path <- .wb_pack_call_path(wb_session_view(result$session), result$run$run_id)
  check <- function(load = TRUE) .wb_operation_pack_record_validate(path, load_payloads = load)
  original <- check()
  stopifnot(isTRUE(original$ok), setequal(names(original$retained_payloads),
    c("fit_summary", "space", "model")))
  # Recompute the file digest after substituting the wrong kind. Both the
  # ordinary table and its model companion still need semantic validation.
  for (target in c("fit_summary", "model", "space")) {
    ledger <- original$ledger
    i <- match(target, vapply(ledger$outputs, `[[`, "", "name"))
    payload <- file.path(path, ledger$outputs[[i]]$path)
    bytes <- readBin(payload, "raw", file.size(payload))
    saveRDS(wb_prim_cell_vector(c(c1 = 1), value_type = "continuous"), payload)
    ledger$outputs[[i]]$payload_sha256 <- .wb_operation_pack_v2_file_sha256(payload)
    .wb_pack_write_ledger(ledger, path)
    stopifnot(!isTRUE(check(FALSE)$ok), !isTRUE(check(TRUE)$ok))
    writeBin(bytes, payload)
    .wb_pack_write_ledger(original$ledger, path)
    stopifnot(isTRUE(check()$ok))
  }
  TRUE
}

test_engine_mixed_fresh_rds_published_corruption_rollback_contract <- function() {
  fixture <- .engine_mixed_fixture(); on.exit(.engine_mixed_cleanup(fixture), add = TRUE)
  previous <- getOption("scworkbench.operation_pack_v2_test_hook")
  on.exit(options(scworkbench.operation_pack_v2_test_hook = previous), add = TRUE)
  for (target in c("fit_summary", "model", "space")) {
    session <- wb_session_create(fixture$bundle, fixture$workspace, paste0("corrupt_", target))
    view <- wb_session_view(session)
    source_before <- .engine_mixed_snapshot(fixture$bundle)
    stage_before <- .engine_mixed_snapshot(view)
    fault <- new.env(parent = emptyenv()); fault$fired <- FALSE
    options(scworkbench.operation_pack_v2_test_hook = local({
      output <- target; directory <- view$dir
      function(event, transition_id, ...) if (identical(event, "published")) {
        path <- file.path(directory, "operation_calls", transition_id,
          "outputs", output, "payload.rds")
        stopifnot(file.exists(path)); fault$fired <- TRUE
        writeBin(charToRaw("unreadable-rds-companion"), path)
      }
    }))
    failed <- tryCatch(.engine_mixed_run(session, fixture$bundle), error = identity)
    options(scworkbench.operation_pack_v2_test_hook = NULL)
    stopifnot(isTRUE(fault$fired), inherits(failed, "wb_operation_pack_v2_error"),
      identical(failed$code, "PYBENCH_REOPEN_VALIDATION_FAILED"),
      identical(.engine_mixed_snapshot(fixture$bundle), source_before),
      identical(.engine_mixed_snapshot(view), stage_before), length(session$runs) == 0L)
    # Recovery remains the full persisted-byte/semantic boundary. Its source-only
    # checkpoint has no analytical claim and can execute the exact same request.
    wb_close_bundle(view)
    resumed <- wb_session_resume(fixture$bundle, session$durable$workspace)
    stopifnot(length(resumed$runs) == 0L, is.null(resumed$head_run_id))
    retried <- .engine_mixed_run(resumed, fixture$bundle)
    path <- .wb_pack_call_path(wb_session_view(retried$session), retried$run$run_id)
    stopifnot(isTRUE(scworkbench:::.wb_operation_pack_record_validate(path, load_payloads = TRUE)$ok),
      identical(.engine_mixed_snapshot(fixture$bundle), source_before))
    wb_session_discard(retried$session)
  }
  TRUE
}
