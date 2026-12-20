# Public lifecycle regression using the separately installed current
# scwbGraphPilot SDK fixture. No scientific callback is defined by this test.
test_current_model_selected_staged_lifecycle_contract <- function(public_ancestor = TRUE) {
  registry <- getFromNamespace(".wb_operation_pack_registry", "scworkbench")
  original_registry <- list(packs = registry$packs, operations = registry$operations)
  on.exit({registry$packs <- original_registry$packs; registry$operations <- original_registry$operations}, add = TRUE)
  wb_operation_pack_load("scwbGraphPilot",
    lib.loc = getOption("scworkbench.current_model_fixture_library", NULL))
  run_case <- function(subset) {
    root <- tempfile("current-model-workflow-"); dir.create(root)
    f <- wb_operation_pack_sdk_fixture(file.path(root, "bundle")); b <- f$bundle
    sessions <- list()
    on.exit({for (s in sessions) try(wb_session_discard(s), silent = TRUE)
      try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
    coordinates <- matrix(as.double(seq_len(length(f$cells) * 3L)),
      nrow = length(f$cells), dimnames = list(f$cells, c("d3", "d1", "d2")))
    wb_attach_space(b, "seed", data.frame(cell_id = rownames(coordinates),
      coordinates, check.names = FALSE), source = "current_model_contract")
    wb_attach_space(b, "foreign", data.frame(cell_id = rownames(coordinates),
      coordinates, check.names = FALSE), source = "current_model_contract")
    supplied <- coordinates
    coordinates <- wb_space(b, "seed"); attr(coordinates, "scworkbench_payload_read") <- NULL
    stopifnot(identical(unname(coordinates), unname(supplied)))
    selection <- if (subset) f$selected else f$cells
    controls <- list(cell_ids = selection, min_cells = 1L)
    args <- function(model = NULL, cells = selection, dims = c(3L, 1L), source = "seed") {
      x <- list(source = wb_prim_space(source), dims = dims,
        cell_ids = cells, min_cells = 1L)
      if (!is.null(model)) x$model <- model
      x
    }
    fit <- wb_session_run_op(wb_session_new(), b, "graphpilot::fit_numeric_model", inputs = args())
    sessions[[1L]] <- fit$session
    reference <- wb_ref_run(fit$run$run_id, "model")
    rejected <- list()
    # Subset-trained models require the original authenticated fitted view.
    # Full-source models may legitimately transform a differently ordered query.
    for (fault in if (subset) c("order", "missing", "dimensions", "source") else character()) {
      inputs <- switch(fault, order = args(reference, cells = rev(selection)),
        missing = args(reference, cells = selection[-1L]),
        dimensions = args(reference, dims = c(1L, 3L)),
        source = args(reference, source = "foreign"))
      result <- wb_operation_pack_sdk_run(b, "graphpilot::transform_numeric_model",
        inputs, session = fit$session)
      stopifnot(!result$ok, result$unchanged, result$staging_unchanged,
        identical(result$error$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"))
      rejected[[fault]] <- result$error$code
    }
    transformed <- wb_session_run_op(fit$session, b, "graphpilot::transform_numeric_model",
      inputs = args(reference)); sessions[[2L]] <- transformed$session
    source <- coordinates[selection, c(3L, 1L), drop = FALSE]
    state <- c(1.25, colMeans(source) / 16)
    model <- transformed$run$outputs$model
    tree <- model$model_tree_root
    if (!grepl("^/", tree)) tree <- file.path(transformed$session$staging_bundle$dir, tree)
    expected <- writeBin(as.double(state), raw(), size = 8L, endian = "little")
    actual <- readBin(file.path(tree, model$model_primary_path), "raw", length(expected))
    predictions <- rowSums(sweep(source, 2L, state[-1L], `*`)) + state[[1L]]
    # Continuous values use round-trip decimal storage. Compare the exact
    # predictions, including the low bits lost by generic character formatting.
    check_predictions <- function(embedding) {
      stopifnot(identical(embedding$value_type, "continuous"),
        identical(embedding$cell_id, selection),
        identical(as.double(embedding$value), as.double(predictions), num.eq = FALSE))
    }
    stopifnot(identical(actual, expected))
    check_predictions(transformed$run$outputs$embedding)
    staged <- wb_operation_pack_sdk_state(b)
    saved <- options(scworkbench.promotion_transaction_test_hook = function(event, ...) {
      if (event == "after_payload_move_before_database_commit") stop("MODEL_WORKFLOW_ROLLBACK")
    })
    on.exit(options(saved), add = TRUE)
    selectors <- list(wb_ref_run(transformed$run$run_id, "model"))
    if (public_ancestor) selectors <- c(list(reference), selectors)
    failure <- tryCatch(wb_session_promote_current(b, transformed$session,
      outputs = selectors), error = identity)
    options(saved)
    stopifnot(inherits(failure, "error"), grepl("MODEL_WORKFLOW_ROLLBACK", conditionMessage(failure)),
      identical(staged, wb_operation_pack_sdk_state(b)))
    promoted <- wb_session_promote_current(b, transformed$session, outputs = selectors)
    if (public_ancestor) {
      stopifnot(nrow(promoted$promoted) == 4L, all(promoted$promoted$status == "ok"))
    } else {
      public <- promoted$promoted[!is.na(promoted$promoted$artifact_id), , drop = FALSE]
      internal_status <- promoted$promoted[promoted$promoted$run_id == fit$run$run_id, , drop = FALSE]
      stopifnot(nrow(promoted$promoted) == 3L, nrow(public) == 2L,
        all(public$status == "ok"), nrow(internal_status) == 1L,
        identical(internal_status$status, "skipped"), all(is.na(internal_status$artifact_id)))
    }
    id <- promoted$promoted$artifact_id[promoted$promoted$run_id == transformed$run$run_id &
      promoted$promoted$output == "model"]
    embedding_id <- promoted$promoted$artifact_id[promoted$promoted$run_id == transformed$run$run_id &
      promoted$promoted$output == "embedding"]
    stopifnot(length(id) == 1L, length(embedding_id) == 1L)
    wb_session_discard(transformed$session); sessions <- list()
    if (!public_ancestor) {
      # Internal ancestry has committed output associations but no public
      # artifact. Its exact invocation-owned primary must survive retirement
      # of the descendant's duplicate input read and a subsequent reopen.
      internal <- DBI::dbGetQuery(b$con, paste0(
        "SELECT output_name,artifact_id FROM prov_run_outputs ",
        "WHERE run_id=? ORDER BY output_name;"), params = list(fit$run$run_id))
      stopifnot(nrow(internal) == 2L, all(is.na(internal$artifact_id)),
        setequal(internal$output_name, c("model", "embedding")))
      call <- getFromNamespace(".wb_pack_call_path", "scworkbench")(b, fit$run$run_id)
      primary <- file.path(call, "outputs", "model", "model_tree", "model.bin")
      fit_bytes <- writeBin(as.double(c(1.5, colMeans(source) / 8)),
        raw(), size = 8L, endian = "little")
      stopifnot(identical(readBin(primary, "raw", length(fit_bytes)), fit_bytes))
      wb_close_bundle(b); b <- wb_open_bundle(file.path(root, "bundle"))
      stopifnot(identical(readBin(primary, "raw", length(fit_bytes)), fit_bytes))
      reads <- list.dirs(file.path(b$dir, "operation_calls"), recursive = TRUE)
      stopifnot(!any(grepl("/model_payload_reads/[^/]+/tree$", reads)))
    }
    inspected <- wb_session_run_op(wb_session_new(), b, "graphpilot::inspect_numeric_model",
      inputs = c(list(coordinates = wb_prim_space("seed"), model = wb_ref_artifact(id, "model")), controls))
    sessions[[1L]] <- inspected$session
    expected_summary <- data.frame(coefficient = c("intercept", colnames(source)),
      value = as.double(state), fitted_n = length(selection), stringsAsFactors = FALSE)
    evidence <- getOption("scworkbench.current_model_evidence", NULL)
    if (!is.null(evidence)) saveRDS(list(actual = inspected$run$outputs$summary$table, expected = expected_summary, subset = subset, rejected = rejected), paste0(evidence, ".summary-", subset))
    stopifnot(identical(inspected$run$outputs$summary$table, expected_summary))
    wb_session_promote_current(b, inspected$session, outputs = "summary")
    wb_session_discard(inspected$session); sessions <- list()
    before <- wb_space(b, "seed"); attr(before, "scworkbench_payload_read") <- NULL
    stopifnot(identical(before, coordinates))
    stopifnot(wb_finalize_recipient_bundle(b)$ready)
    wb_close_bundle(b)
    b <- wb_open_bundle(file.path(root, "bundle"), read_only = TRUE)
    check_predictions(wb_art_load(b, embedding_id, expected_kind = "cell_vector"))
    retained <- wb_art_load(b, id, expected_kind = "model_ref")
    stopifnot(identical(readBin(file.path(retained$model_tree_root,
      retained$model_primary_path), "raw", length(expected)), expected))
    list(subset = subset, selected = selection, binary_exact = TRUE,
      predictions_exact = TRUE, rollback = TRUE, closure = TRUE, fresh_read = TRUE,
      finalized_readonly = TRUE, rejected = rejected)
  }
  result <- lapply(if (public_ancestor) c(FALSE, TRUE) else TRUE, run_case)
  destination <- getOption("scworkbench.current_model_evidence", NULL)
  if (!is.null(destination)) saveRDS(result, destination, version = 3L)
  TRUE
}

test_current_model_internal_ancestor_retirement_contract <- function() {
  test_current_model_selected_staged_lifecycle_contract(public_ancestor = FALSE)
}
