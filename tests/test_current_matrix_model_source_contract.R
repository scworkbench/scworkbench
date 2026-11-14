.matrix_model_fixture_library <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    root <- normalizePath(Sys.getenv("SCWORKBENCH_SOURCE_ROOT", unset = "."))
    lib <- tempfile("matrix-model-fixture-library-"); dir.create(lib)
    log <- tempfile("matrix-model-install-", fileext = ".log")
    status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
      paste0("--library=", shQuote(lib)),
      shQuote(file.path(root, "tests/fixtures/current-matrix-model"))),
      env = paste0("R_LIBS=", shQuote(paste(.libPaths(), collapse = .Platform$path.sep))),
      stdout = log, stderr = log)
    if (status != 0L) stop(paste(readLines(log), collapse = "\n"))
    cached <<- lib
    lib
  }
})
.matrix_model_case <- function(mode = "staged") {
  wb_operation_pack_load("scwbMatrixModelTest", lib.loc = .matrix_model_fixture_library())
  root <- tempfile("matrix-model-case-"); dir.create(root)
  bundle <- wb_init_bundle(file.path(root, "source.bundle"))
  cells <- c("c3", "c1", "c4", "c2"); features <- c("f2", "f1")
  values <- matrix(c(.125, 2.5, .75, 4, 1.25, 3, 2.125, 5), 2L,
    dimnames = list(features, cells))
  wb_define_cells(bundle, cells)
  wb_attach_matrix(bundle, "source", values)
  session <- wb_session_new(); scaled <- NULL; source <- "source"
  expected <- values
  if (mode != "attached") {
    scaled <- wb_session_run_op(session, bundle, "matrixmodeltest::scale_matrix",
      inputs = list(matrix = "source", features = features, cell_ids = cells,
        output_matrix_id = "scaled", factor = 2, offset = .125,
        output_mode = "stream", chunk_size = 2L, min_cells = 1L))
    session <- scaled$session; source <- "scaled"; expected <- values * 2 + .125
    if (mode == "retained") {
      kept <- wb_session_promote_current(bundle, session, outputs = "matrix")
      stopifnot(all(kept$promoted$status == "ok"))
      wb_session_discard(session); session <- wb_session_new()
    }
  }
  fit <- wb_session_run_op(session, bundle, "matrixmodeltest::fit_basis",
    inputs = list(matrix = source, n_latent = 2L, chunk_size = 2L, min_cells = 1L))
  list(root = root, bundle = bundle, fit = fit, scaled = scaled, source = source,
    expected = expected, cells = cells, features = features)
}
.matrix_model_inspect <- function(f, session = f$fit$session,
    model = wb_ref_run(f$fit$run$run_id, "model")) {
  wb_session_run_op(session, f$bundle, "matrixmodeltest::inspect_basis",
    inputs = list(model = model, query = f$source, chunk_size = 2L, min_cells = 1L))
}
.matrix_model_close <- function(f, session = f$fit$session) {
  try(wb_session_discard(session), silent = TRUE)
  try(wb_close_bundle(f$bundle), silent = TRUE)
  unlink(f$root, recursive = TRUE)
}

test_current_matrix_model_staged_source_lifecycle_contract <- function() {
  for (mode in c("attached", "staged", "retained")) local({
    f <- .matrix_model_case(mode); current <- f$fit$session
    on.exit(.matrix_model_close(f, current))
    link <- f$fit$run$outputs$model$model_source_linkage
    view <- wb_session_view(current)
    observed <- scworkbench:::.wb_operation_pack_v3_phase5_primitive_identity(
      scworkbench:::.wb_operation_pack_v3_matrix_identity_bundle(view, f$source),
      wb_prim_matrix(f$source))
    stopifnot(identical(link$source_matrix_content_identity, observed),
      identical(link$source_matrix_snapshot_id, observed$sha256))
    inspected <- .matrix_model_inspect(f); current <- inspected$session
    stopifnot(identical(inspected$run$outputs$projection$table,
      data.frame(cell_id = f$cells, basis_sum = as.numeric(colSums(f$expected)),
        stringsAsFactors = FALSE)))
    selectors <- list(wb_ref_run(f$fit$run$run_id, "model"),
      wb_ref_run(inspected$run$run_id, "projection"))
    if (mode == "staged") selectors <- c(list(
      wb_ref_run(f$scaled$run$run_id, "matrix")), selectors)
    before <- wb_operation_pack_sdk_state(f$bundle)
    old <- options(scworkbench.promotion_transaction_test_hook = function(event, ...) {
      if (event == "after_payload_move_before_database_commit") stop("MATRIX_MODEL_ROLLBACK")
    })
    on.exit(options(old), add = TRUE)
    rejected <- tryCatch(wb_session_promote_current(f$bundle, current,
      outputs = selectors), error = identity)
    options(old)
    stopifnot(inherits(rejected, "error"),
      grepl("MATRIX_MODEL_ROLLBACK", conditionMessage(rejected), fixed = TRUE),
      identical(before, wb_operation_pack_sdk_state(f$bundle)))
    promoted <- wb_session_promote_current(f$bundle, current, outputs = selectors)
    stopifnot(all(promoted$promoted$status %in% c("ok", "skipped")))
    id <- promoted$promoted$artifact_id[promoted$promoted$run_id == f$fit$run$run_id &
      promoted$promoted$output == "model"]
    stopifnot(length(id) == 1L)
    wb_session_discard(current); current <- NULL
    stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready)
    wb_close_bundle(f$bundle)
    relocated <- file.path(f$root, "relocated.bundle")
    stopifnot(file.rename(file.path(f$root, "source.bundle"), relocated))
    f$bundle <- wb_open_bundle(relocated, read_only = TRUE)
    loaded <- wb_art_load(f$bundle, id, expected_kind = "model_ref")
    stopifnot(loaded$engine == "matrixmodeltest", loaded$model_type == "identity_basis")
    wb_close_bundle(f$bundle); f$bundle <- wb_open_bundle(relocated)
    retained <- .matrix_model_inspect(f, wb_session_new(), wb_ref_artifact(id, "model"))
    current <- retained$session
    stopifnot(identical(retained$run$outputs$projection$table,
      inspected$run$outputs$projection$table))
  })
  TRUE
}

.matrix_model_flip <- function(path, last = TRUE) {
  original <- readBin(path, "raw", file.info(path)$size)
  stopifnot(length(original) > 0L)
  mode <- as.character(file.info(path)$mode)
  changed <- original; index <- if (last) length(changed) else 1L
  changed[[index]] <- as.raw(bitwXor(as.integer(changed[[index]]), 1L))
  Sys.chmod(path, "0644"); writeBin(changed, path)
  function() {writeBin(original, path); Sys.chmod(path, mode)}
}

test_current_matrix_model_changed_source_and_payload_contract <- function() {
  f <- .matrix_model_case("staged")
  on.exit(.matrix_model_close(f))
  view <- wb_session_view(f$fit$session)
  for (fault in c("source_bytes", "source_feature_order", "model_bytes", "substituted_model")) {
    restore <- function() NULL
    session <- f$fit$session
    if (fault == "source_bytes") {
      fragment <- wb_matrix_fragments(view, f$source)$path[[1L]]
      path <- if (grepl("^/", fragment)) fragment else file.path(view$dir, fragment)
      leaf <- file.path(path, "val")
      stopifnot(file.exists(leaf))
      restore <- .matrix_model_flip(leaf)
    }
    if (fault == "source_feature_order") {
      stopifnot(DBI::dbExecute(view$con,
        "UPDATE features SET rowid=-rowid WHERE matrix_id=?;", params = list(f$source)) == 2L)
      restore <- function() DBI::dbExecute(view$con,
        "UPDATE features SET rowid=-rowid WHERE matrix_id=?;", params = list(f$source))
    }
    if (fault == "model_bytes") {
      model <- f$fit$run$outputs$model
      tree <- model$model_tree_root
      if (!grepl("^/", tree)) tree <- file.path(view$dir, tree)
      restore <- .matrix_model_flip(file.path(tree, model$model_primary_path), last = FALSE)
    }
    if (fault == "substituted_model") {
      # Keep the actual producer untouched; a caller's altered output metadata
      # cannot become an alternative authenticated producer association.
      id <- f$fit$run$run_id
      session$runs[[id]]$outputs$model$model_space_id <- "foreign_fitted_space"
      session$runs[[id]]$outputs$model$in_space_id <- "foreign_fitted_space"
    }
    result <- wb_operation_pack_sdk_run(f$bundle, "matrixmodeltest::inspect_basis",
      list(model = wb_ref_run(f$fit$run$run_id, "model"), query = f$source,
        chunk_size = 2L, min_cells = 1L), session = session)
    restore()
    evidence <- getOption("scworkbench.matrix_model_negative_evidence", NULL)
    if (!is.null(evidence)) jsonlite::write_json(list(fault = fault,
      code = result$error$code, message = conditionMessage(result$error),
      unchanged = result$unchanged, staging_unchanged = result$staging_unchanged),
      file.path(evidence, paste0(fault, ".json")), auto_unbox = TRUE, pretty = TRUE)
    stopifnot(!result$ok, result$unchanged, result$staging_unchanged,
      result$error$code %in% c("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "PRIMITIVE_SOURCE_STALE", "OPERATION_PACK_INVOCATION_INVALID"))
    healthy <- .matrix_model_inspect(f)
    stopifnot(identical(healthy$run$outputs$projection$table$basis_sum,
      as.numeric(colSums(f$expected))))
  }
  TRUE
}

# Both staged and committed representations must use the same canonical source
# field so strict retained-output comparison remains meaningful on reselection.
test_current_matrix_model_selective_reselection_contract <- function() {
  for(mode in c('all_once','select_then_retry_closure_then_remaining','select_then_remaining'))local({
    f<-.matrix_model_case('attached');current<-f$fit$session
    on.exit(.matrix_model_close(f,current))
    inspected<-.matrix_model_inspect(f);current<-inspected$session
    fit_targets<-lapply(names(f$fit$run$outputs),function(name)wb_ref_run(f$fit$run$run_id,name))
    projection<-wb_ref_run(inspected$run$run_id,'projection');first<-NULL
    if(mode!='all_once') {
      first<-wb_session_promote_current(f$bundle,current,outputs=list(wb_ref_run(f$fit$run$run_id,'model')))
      stopifnot(all(first$promoted$status%in%c('ok','skipped')))
      id<-first$promoted$artifact_id[first$promoted$output=='model']
      rows<-DBI::dbGetQuery(f$bundle$con,'SELECT * FROM artifact_model_ref WHERE artifact_id=?;',params=list(id))
      state<-wb_operation_pack_sdk_state(f$bundle)
      actual<-wb_art_load(f$bundle,id,'model_ref')
      stopifnot(identical(actual$model_source_linkage,f$fit$run$outputs$model$model_source_linkage),is.null(actual$model_linkage),
        identical(state,wb_operation_pack_sdk_state(f$bundle)),
        identical(rows,DBI::dbGetQuery(f$bundle$con,'SELECT * FROM artifact_model_ref WHERE artifact_id=?;',params=list(id))))
    }
    if(mode=='select_then_retry_closure_then_remaining') {
      retry<-wb_session_promote_current(f$bundle,current,outputs=fit_targets)
      stopifnot(all(retry$promoted$status=='skipped'))
      a<-first$promoted[order(first$promoted$output),c('output','artifact_id','snapshot_id')]
      z<-retry$promoted[order(retry$promoted$output),c('output','artifact_id','snapshot_id')]
      rownames(a)<-NULL;rownames(z)<-NULL;stopifnot(identical(a,z))
    }
    targets<-if(mode=='all_once')c(fit_targets,list(projection))else list(projection)
    kept<-wb_session_promote_current(f$bundle,current,outputs=targets)
    stopifnot(all(kept$promoted$status%in%c('ok','skipped')))
    if(!is.null(first))stopifnot(identical(rows,DBI::dbGetQuery(f$bundle$con,'SELECT * FROM artifact_model_ref WHERE artifact_id=?;',params=list(id))))
    wb_session_discard(current);current<-NULL
    stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready)
  })
  TRUE
}
