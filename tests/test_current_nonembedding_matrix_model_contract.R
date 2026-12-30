source(if (dir.exists("tests/fixtures")) "tests/fixtures/matrix_model_support.R" else
  "fixtures/matrix_model_support.R", local = TRUE)

.nonembedding_case <- function(summary = TRUE) {
  wb_operation_pack_load("scwbMatrixModelTest", lib.loc = .matrix_model_fixture_library())
  root <- tempfile("nonembedding-model-"); b <- wb_init_bundle(root)
  cells <- c("c3", "c1", "c4", "c2"); query_cells <- c("q2", "q1", "q3"); features <- c("f2", "f1")
  values <- matrix(seq_len(8L)/8, 2L, dimnames = list(features, cells))
  query <- matrix(seq_len(6L)/16, 2L, dimnames = list(features, query_cells))
  wb_define_cells(b, c(cells, query_cells))
  wb_attach_apply(b, matrices = list(source = values, query = query))
  fit <- wb_session_run_op(wb_session_new(), b,
    paste0("matrixmodeltest::", if (summary) "fit_reference" else "fit_reference_only"),
    inputs = list(matrix = "source", cell_ids = cells[c(4, 1)], model_id_out = "owned_reference",
      chunk_size = 1L, min_cells = 1L))
  list(root = root, bundle = b, fit = fit, cells = cells[c(4, 1)], query_cells = query_cells,
    features = features, query = query, source = "source")
}
.nonembedding_apply <- function(f, session = f$fit$session, model = wb_ref_run(f$fit$run$run_id, "model"))
  wb_session_run_op(session, f$bundle, "matrixmodeltest::inspect_basis",
    inputs = list(model = model, query = "query", chunk_size = 1L, min_cells = 1L))

test_nonembedding_matrix_model_lifecycle_contract <- function() {
  for (summary in c(TRUE, FALSE)) local({
    f <- .nonembedding_case(summary); current <- f$fit$session
    on.exit({try(wb_session_discard(current), silent = TRUE); try(wb_close_bundle(f$bundle), silent = TRUE);unlink(f$root, recursive = TRUE)})
    model <- f$fit$run$outputs$model; link <- model$model_source_linkage
    stopifnot(identical(link$schema, "scworkbench.operation_pack.matrix_model_source_linkage.v2"),
      identical(model$in_space_id, ""), identical(model$model_space_id, "owned_reference"),
      identical(as.character(unlist(link$fitted_cell_ids, use.names = FALSE)), f$cells),
      !any(c("paired_fitted_space_id", "latent_dimension_count") %in% names(link)), nrow(wb_spaces(f$bundle)) == 0L)
    applied <- .nonembedding_apply(f); current <- applied$session
    expected <- data.frame(cell_id = f$query_cells, basis_sum = as.numeric(colSums(f$query)), stringsAsFactors = FALSE)
    stopifnot(identical(applied$run$outputs$projection$table, expected))
    selectors <- list(wb_ref_run(f$fit$run$run_id, "model"), wb_ref_run(applied$run$run_id, "projection"))
    before <- wb_operation_pack_sdk_state(f$bundle)
    old <- options(scworkbench.promotion_transaction_test_hook = function(event, ...) {
      if (event == "after_payload_move_before_database_commit") stop("NONEMBEDDING_ROLLBACK")
    })
    failed <- tryCatch(wb_session_promote_current(f$bundle, current, outputs = selectors), error = identity,
      finally = options(old))
    stopifnot(inherits(failed, "error"), grepl("NONEMBEDDING_ROLLBACK", conditionMessage(failed), fixed = TRUE),
      identical(before, wb_operation_pack_sdk_state(f$bundle)))
    kept <- wb_session_promote_current(f$bundle, current, outputs = selectors)
    stopifnot(all(kept$promoted$status %in% c("ok", "skipped")))
    id <- kept$promoted$artifact_id[kept$promoted$run_id == f$fit$run$run_id & kept$promoted$output == "model"]
    stopifnot(length(id) == 1L, wb_entity_certificate(f$bundle, "artifact", id)$identity$verification_status == "content_verified",
      nrow(wb_spaces(f$bundle)) == 0L)
    invisible(wb_session_discard(current)); current <- NULL
    stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready); wb_close_bundle(f$bundle)
    moved <- paste0(f$root, "-moved");stopifnot(file.rename(f$root, moved));f$root <- moved
    f$bundle <- wb_open_bundle(moved, read_only = TRUE)
    retained <- wb_art_load(f$bundle, id, expected_kind = "model_ref")
    stopifnot(identical(retained$model_source_linkage, link), identical(retained$in_space_id, ""))
    wb_close_bundle(f$bundle); f$bundle <- wb_open_bundle(moved)
    again <- .nonembedding_apply(f, wb_session_new(), wb_ref_artifact(id, "model"));current <- again$session
    stopifnot(identical(again$run$outputs$projection$table, expected), nrow(wb_spaces(f$bundle)) == 0L)
  })
  TRUE
}

test_nonembedding_matrix_model_authentication_contract <- function() {
  f <- .nonembedding_case(); on.exit({try(wb_session_discard(f$fit$session),silent=TRUE);try(wb_close_bundle(f$bundle),silent=TRUE);unlink(f$root,recursive=TRUE)})
  view <- wb_session_view(f$fit$session)
  for (fault in c("model_bytes", "source_feature_order", "model_id", "fitted_cells", "missing_summary")) {
    session <- f$fit$session;restore <- function() NULL
    if (fault == "model_bytes") {
      value <- f$fit$run$outputs$model
      tree <- if (grepl("^/", value$model_tree_root)) value$model_tree_root else file.path(view$dir,value$model_tree_root)
      restore <- .matrix_model_flip(file.path(tree,value$model_primary_path))
    }
    if (fault == "source_feature_order") {
      DBI::dbExecute(view$con,"UPDATE features SET rowid=-rowid WHERE matrix_id='source';")
      restore <- function() DBI::dbExecute(view$con,"UPDATE features SET rowid=-rowid WHERE matrix_id='source';")
    }
    if (fault %in% c("model_id", "fitted_cells")) {
      value <- session$runs[[f$fit$run$run_id]]$outputs$model; link <- value$model_source_linkage
      if (fault == "model_id") {link$model_id <- "foreign";value$model_space_id <- "foreign"}
      else {link$fitted_cell_ids <- rev(link$fitted_cell_ids);link$fitted_cell_order_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",link$fitted_cell_ids)}
      link$linkage_identity <- NULL
      link$linkage_identity <- .wb_operation_pack_v2_identity_scoped(link$schema,"linkage excluding linkage_identity",link)
      value$model_source_linkage <- link;session$runs[[f$fit$run$run_id]]$outputs$model <- value
    }
    if (fault == "missing_summary") {
      path <- file.path(.wb_pack_call_path(view,f$fit$run$run_id),"outputs","fit_summary","payload.rds")
      saved <- paste0(path,".held");stopifnot(file.rename(path,saved));restore <- function() stopifnot(file.rename(saved,path))
    }
    result <- tryCatch(wb_operation_pack_sdk_run(f$bundle,"matrixmodeltest::inspect_basis",
      list(model=wb_ref_run(f$fit$run$run_id,"model"),query="query",chunk_size=1L,min_cells=1L),session=session),finally=restore())
    stopifnot(!result$ok,result$unchanged,result$staging_unchanged)
  }
  stopifnot(identical(.nonembedding_apply(f)$run$outputs$projection$table$basis_sum,as.numeric(colSums(f$query))))
  TRUE
}

test_nonembedding_matrix_model_declaration_contract <- function() {
  root <- normalizePath(Sys.getenv("SCWORKBENCH_SOURCE_ROOT", unset = "."))
  manifest <- jsonlite::read_json(file.path(root,"tests/fixtures/current-matrix-model/inst/scworkbench/operation-pack.json"),simplifyVector=FALSE)
  stopifnot(is.list(.wb_pack_normalize(manifest)))
  index <- which(vapply(manifest$operations,function(x)x$name=="fit_reference",logical(1)))
  for (fault in c("one_null", "missing_id", "unknown_id_parameter", "model_as_sibling")) {
    bad <- manifest;policy <- bad$operations[[index]]$outputs[[1L]]$matrix_trained_contained_model_closure_policy
    if (fault=="one_null") policy$latent_dimensions_parameter <- "chunk_size"
    if (fault=="missing_id") policy$model_id_parameter <- NULL
    if (fault=="unknown_id_parameter") policy$model_id_parameter <- "absent"
    if (fault=="model_as_sibling") policy$required_sibling_terminals <- list("model")
    bad$operations[[index]]$outputs[[1L]]$matrix_trained_contained_model_closure_policy <- policy
    stopifnot(inherits(tryCatch(.wb_pack_normalize(bad),error=identity),"error"))
  }
  TRUE
}

test_matrix_model_derivation_source_contract <- function() {
  root <- normalizePath(Sys.getenv("SCWORKBENCH_SOURCE_ROOT", unset = "."))
  manifest <- jsonlite::read_json(file.path(root, "tests/fixtures/current-matrix-model/inst/scworkbench/operation-pack.json"))
  index <- which(vapply(manifest$operations, function(x) x$name == "fit_reference", logical(1)))
  for (fault in c("two_sources", "no_source", "matrix_as_parent", "unknown_parent")) {
    bad <- manifest
    output <- bad$operations[[index]]$outputs[[1]]
    policy <- output$matrix_trained_contained_model_closure_policy
    if (fault != "no_source") policy$source_model_input <- policy$source_matrix_input
    if (fault == "unknown_parent") policy$source_model_input <- "unknown"
    if (fault != "two_sources") policy$source_matrix_input <- NULL
    bad$operations[[index]]$outputs[[1]]$matrix_trained_contained_model_closure_policy <- policy
    stopifnot(inherits(tryCatch(.wb_pack_normalize(bad), error=identity), "error"))
  }
  TRUE
}
