# Fixed native outputs exercise authority, never a trained scientific model.
# Runner installs tests/fixtures/completed-producer before sourcing this file.
test_completed_producer_authority_contract <- function() {
  wb_operation_pack_load("scwbCompletedProducerFixture")
  b <- wb_init_bundle(tempfile("completed-producer-authority-"))
  latest <- NULL
  on.exit({
    if (!is.null(latest)) try(wb_session_discard(latest), silent = TRUE)
    try(wb_close_bundle(b), silent = TRUE)
    unlink(b$dir, recursive = TRUE)
  }, add = TRUE)
  wb_define_cells(b, c("a", "b", "c", "d"))
  wb_attach_matrix(b, "counts", matrix(as.integer(1:8), 2L,
    dimnames = list(c("g1", "g2"), c("a", "b", "c", "d"))), feature_type = "gene")
  x <- wb_session_run_op(wb_session_new(), b, "completedfixture::emit",
    inputs = list(matrix = "counts", cell_ids = c("a", "b"), min_cells = 1L))
  latest <- x$session
  good <- wb_session_run_op(x$session, b, "completedfixture::siblings", inputs = list(
    loadings = wb_ref_run(x$run$run_id, "loadings"),
    fit_summary = wb_ref_run(x$run$run_id, "fit_summary")))
  latest <- good$session
  rejected <- function(expr, pattern) {
    error <- tryCatch({force(expr); NULL}, error = identity)
    stopifnot(inherits(error, "error"))
    cat("EXPECTED_REJECTION", conditionMessage(error), "\n")
    stopifnot(grepl(pattern, conditionMessage(error), ignore.case = TRUE))
    invisible(error)
  }
  rejected(wb_session_run_op(latest, b, "completedfixture::retained_only",
    inputs = list(loadings = wb_ref_run(x$run$run_id, "loadings"))), "retained|provenance|verified")
  stage <- wb_session_view(latest)
  original <- stage$pybench_session_binding
  stage$pybench_session_binding <- list(session_id = x$session$session_id,
    source_runs = list(selected = list(session_id = x$session$session_id,
      run_id = x$run$run_id, operation = x$run$op_name,
      source_schema = x$run$operation_pack$schema_version,
      params = x$run$params, inputs = x$run$inputs, source_pack = x$run$operation_pack,
      output = "loadings")))
  binding <- stage$pybench_session_binding
  source <- function(value = x$run$outputs$loadings)
    .wb_completed_invocation_source(stage, "selected", value)
  stopifnot(identical(source()$ledger$run_id, x$run$run_id))
  for (field in c("session_id", "source_schema", "operation", "output", "run_id")) {
    stage$pybench_session_binding <- binding
    stage$pybench_session_binding$source_runs$selected[[field]] <- "foreign"
    rejected(source(), "scope|completed|native|path|exist|producer|directory|invocation")
  }
  stage$pybench_session_binding <- binding
  bad <- x$run$outputs$loadings; bad$table$loading[[1L]] <- 2
  rejected(source(bad), "content|producer")
  bad <- x$run$outputs$fit_summary
  rejected(source(bad), "content|producer")
  stage$pybench_session_binding$source_runs$selected$output <- "space"
  bad <- x$run$outputs$space; bad$space_id <- "unrelated_same_shape"
  rejected(source(bad), "space|producer")
  stage$pybench_session_binding$source_runs$selected$output <- "model"
  model <- x$run$outputs$model
  stopifnot(identical(source(model)$ledger$run_id, x$run$run_id))
  bad <- model; bad$model_space_id <- "foreign"
  rejected(source(bad), "identity|content|model|linkage|producer")
  tree <- .wb_operation_pack_v3_model_tree_source(stage, model, model$engine, model$model_type)$root
  duplicate <- tempfile("same-model-tree-", tmpdir = stage$dir)
  fs::dir_copy(tree, duplicate)
  bad <- model; bad$model_tree_root <- duplicate
  rejected(source(bad), "tree|producer|path|model")
  unlink(duplicate, recursive = TRUE)
  primary <- file.path(tree, model$model_primary_path)
  bytes <- readBin(primary, "raw", n = file.info(primary)$size)
  writeBin(as.raw(9:16), primary)
  rejected(source(model), "identity|hash|manifest|model|payload|producer")
  writeBin(bytes, primary)
  stage$pybench_session_binding <- binding
  path <- .wb_pack_call_path(stage, x$run$run_id)
  ledger_path <- file.path(path, "invocation.json")
  bytes <- readBin(ledger_path, "raw", n = file.info(ledger_path)$size)
  ledger <- jsonlite::read_json(ledger_path, simplifyVector = FALSE)
  ledger$completion <- "incomplete"
  jsonlite::write_json(ledger, ledger_path, auto_unbox = TRUE, null = "null")
  rejected(source(), "complete|receipt|identity|producer|invocation")
  writeBin(bytes, ledger_path)
  stopifnot(identical(source()$ledger$run_id, x$run$run_id),
    DBI::dbGetQuery(stage$con, "SELECT count(*) n FROM prov_commits")$n[[1L]] == 0L,
    DBI::dbGetQuery(b$con, "SELECT count(*) n FROM prov_commits")$n[[1L]] == 0L)
  stage$pybench_session_binding <- original
  cat("COMPLETED_PRODUCER_AUTHORITY_POSITIVE_AND_NEGATIVES_PASS\n")
  TRUE
}
