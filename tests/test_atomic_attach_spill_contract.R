# New snapshot rows must not be mistaken for prior published occurrences.
test_atomic_attach_spill_rollback_retry_contract <- function() {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  ns <- asNamespace("scworkbench")
  for (spill in c(FALSE, TRUE)) {
    root <- tempfile("atomic-attach-spill-")
    b <- wb_init_bundle(root)
    tryCatch({
      cells <- paste0("cell", seq_len(12L)); features <- paste0("g", seq_len(3L))
      wb_define_cells(b, cells)
      stopifnot(wb_finalize_recipient_bundle(b)$ready)
      wb_close_bundle(b); b <- wb_open_bundle(root)
      stopifnot(identical(DBI::dbGetQuery(b$con, "PRAGMA journal_mode;")[[1L]], "delete"))
      if (spill) {
        DBI::dbExecute(b$con, "PRAGMA cache_size=-16;")
        DBI::dbExecute(b$con, "PRAGMA cache_spill=ON;")
      }
      values <- Matrix::Matrix(matrix(1L, 3L, 12L, dimnames = list(features, cells)), sparse = TRUE)
      spec <- list(new_counts = list(mat = values, layer = "counts", feature_type = "gene"),
        other_counts = list(mat = values * 2, layer = "counts", feature_type = "gene"))
      observe <- function() {
        tables <- sort(DBI::dbListTables(b$con))
        list(tables = setNames(lapply(tables, function(table) DBI::dbGetQuery(b$con,
          paste0("SELECT * FROM ", DBI::dbQuoteIdentifier(b$con, table), " ORDER BY rowid;"))), tables),
          payload_files = sort(list.files(file.path(root, "mat"), recursive = TRUE, all.files = TRUE)),
          manifest = readBin(file.path(root, "manifest.json"), "raw", file.info(file.path(root, "manifest.json"))$size))
      }
      before <- observe()
      trace(".wb_prov_record_source_identity", where = ns,
        tracer = quote(stop("injected_attach_rollback")), print = FALSE)
      failed <- tryCatch(wb_attach_apply(b, cell_ids = cells, matrices = spec,
        apply_mode = "atomic", emit_report_artifact = TRUE), error = identity,
        finally = untrace(".wb_prov_record_source_identity", where = ns))
      stopifnot(inherits(failed, "error"), grepl("injected_attach_rollback", conditionMessage(failed), fixed = TRUE),
        !RSQLite::sqliteIsTransacting(b$con), identical(before, observe()))
      attached <- wb_attach_apply(b, cell_ids = cells, matrices = spec,
        apply_mode = "atomic", emit_report_artifact = TRUE)
      stopifnot(length(attached$matrices) == 2L,
        identical(wb_art_load(b, attr(attached, "attach_report_artifact_id"))$table_type, "attach_report"))
      for (id in names(spec)) {
        actual <- wb_matrix_read_features(b, id, feature_ids = features, cell_ids = cells)
        stopifnot(identical(as.matrix(actual), as.matrix(spec[[id]]$mat)),
          wb_entity_certificate(b, "matrix", id)$identity$verification_status == "content_verified")
      }
      runs <- DBI::dbGetQuery(b$con, "SELECT run_id FROM prov_runs WHERE op_name='attach_apply';")$run_id
      outputs <- DBI::dbGetQuery(b$con, "SELECT output_name FROM prov_run_outputs WHERE run_id=? ORDER BY output_name;", params = list(runs))$output_name
      stopifnot(length(runs) == 1L, identical(outputs, paste0("matrix_", sort(names(spec)))),
        wb_finalize_recipient_bundle(b)$ready)
      wb_close_bundle(b); b <- wb_open_bundle(root, read_only = TRUE)
      for (id in names(spec)) stopifnot(identical(as.matrix(wb_matrix_read_features(b, id,
        feature_ids = features, cell_ids = cells)), as.matrix(spec[[id]]$mat)))
    }, finally = { try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE) })
  }
  TRUE
}

# A new snapshot of an actually published run still uses its authenticated
# prior outputs, including multiple output slots, rather than in-memory claims.
test_snapshot_preexisting_published_outputs_contract <- function() {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  b <- wb_init_bundle(tempfile("snapshot-prior-"))
  on.exit({ try(wb_close_bundle(b), silent = TRUE); unlink(b$dir, recursive = TRUE) }, add = TRUE)
  cells <- paste0("cell", 1:12); wb_define_cells(b, cells)
  prim <- wb_prim_cell_vector_family(rep("lineage", 12), cells, as.double(1:12))
  run <- wb_new_run("fixture_terminal", inputs = list(parents = character(), cell_set = "all"),
    outputs = list(pseudotime = prim, lineage_weights = prim))
  session <- wb_session_add_run(wb_session_new(), run)
  promoted <- wb_session_promote_current(b, session, outputs = names(run$outputs))
  stopifnot(all(promoted$promoted$status == "ok"))
  before <- DBI::dbGetQuery(b$con, "SELECT output_name,content_sha256,content_identity_scheme,artifact_id FROM prov_run_outputs WHERE run_id=? ORDER BY output_name;", params = list(run$run_id))
  run$outputs$pseudotime$value[] <- 999
  run$outputs$lineage_weights$value[] <- -999
  sid <- .wb_with_bundle_writer_lock(b, operation = "owned snapshot regression", code =
    .wb_prov_write_snapshot(b, setNames(list(run), run$run_id), run$run_id, run$run_id,
      data.frame(run_id = character(), output = character(), artifact_id = character(), status = character())))
  after <- DBI::dbGetQuery(b$con, "SELECT output_name,content_sha256,content_identity_scheme,artifact_id FROM prov_run_outputs WHERE snapshot_id=? ORDER BY output_name;", params = list(sid))
  stopifnot(identical(before, after))
  TRUE
}
