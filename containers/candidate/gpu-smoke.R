# Tiny synthetic CUDA fit and inference checks through the public operations.
library(scworkbench)
args <- commandArgs(TRUE)
stopifnot(length(args) %in% c(2L, 3L), args[1L] %in% c("write", "read"))
root <- args[2L]
bundle_path <- file.path(root, "bundle")
state_path <- file.path(root, "state.rds")

assert_device <- function(table, fields, counts) {
  stopifnot(nrow(table) == 1L, isTRUE(table$use_gpu[[1L]]),
    all(vapply(fields, function(field) identical(table[[field]], "cuda:0"), logical(1))),
    all(vapply(counts, function(field) isTRUE(table[[field]] >= 1L), logical(1))))
}

check_outputs <- function(b, state) {
  stopifnot(all(vapply(state$models, function(id) {
    identical(wb_art_load(b, id, expected_kind = "model_ref")$kind, "model_ref")
  }, logical(1))))
  stored <- lapply(state$summaries, function(id) wb_art_load(b, id, expected_kind = "obs_table")$table)
  assert_device(stored$scvi_fit, "observed_training_device", "training_batches_observed")
  assert_device(stored$scvi_decode,
    c("model_load_device", "observed_encoder_device", "observed_decoder_device"),
    c("encoder_batches_observed", "decoder_batches_observed"))
  assert_device(stored$peakvi_fit,
    c("observed_training_device", "observed_latent_device"), "training_batches_observed")
  assert_device(stored$peakvi_project,
    c("model_load_device", "observed_latent_device"), "latent_batches_observed")
  stopifnot(stored$scvi_fit$completed_epochs == 1L, stored$peakvi_fit$completed_epochs == 1L,
    isTRUE(stored$scvi_decode$model_files_unchanged),
    isTRUE(stored$scvi_decode$model_state_unchanged),
    identical(stored$peakvi_project$transformation, "transfer_without_refit"),
    identical(as.matrix(wb_slice(b, "cuda_rho")), state$rho),
    identical(wb_space(b, "cuda_peakvi_query"), state$peakvi_query))
}

if (args[1L] == "read") {
  stopifnot(nrow(wb_operation_packs()) == 0L)
  stopifnot(isTRUE(wb_bundle_validation_report(bundle_path, level = "recipient")$ok))
  b <- wb_open_bundle(bundle_path, validate = FALSE, read_only = TRUE)
  check_outputs(b, readRDS(state_path))
  wb_close_bundle(b)
  cat("CUDA_RECIPIENT_PASS\n")
} else {
  lock_path <- if (length(args) == 3L) args[3L] else "/opt/scworkbench-image/sources.json"
  lock <- jsonlite::fromJSON(lock_path)$accelerator
  python <- Sys.getenv("SCWB_LATENT_PYTHON")
  stopifnot(file.exists(python), identical(lock$kind, "cuda"))
  Sys.setenv(MPLCONFIGDIR = tempdir())
  probe <- system2(python, c("-c", shQuote(paste(
    "import sys, torch, scvi;",
    "assert torch.__version__ == sys.argv[1] and torch.version.cuda == sys.argv[2], 'CUDA lock mismatch';",
    "assert torch.cuda.is_available() and torch.cuda.device_count() == 1, 'one visible CUDA GPU required';",
    "assert torch.ones(1, device='cuda:0').sum().item() == 1;",
    "print(torch.__version__, torch.version.cuda, torch.cuda.get_device_name(0), scvi.__version__)")),
    shQuote(c(lock$torch, lock$runtime))), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(probe, "status"))) stop(paste(probe, collapse = "\n"))
  cat("CUDA_RUNTIME ", paste(probe, collapse = " "), "\n", sep = "")
  wb_operation_pack_load("scwbLatent")

  stopifnot(!file.exists(root), dir.create(root))
  b <- wb_init_bundle(bundle_path)
  reference <- paste0("ref_", c(3L, 1L, 2L, 4:24))
  query <- paste0("query_", c(3L, 1L, 2L, 4:8))
  genes <- paste0("gene_", c(3L, 1L, 2L, 4:32))
  peaks <- sub("gene_", "peak_", genes, fixed = TRUE)
  wb_define_cells(b, c(reference, query))
  attach_fixture <- function(id, ids, features, feature_type, binarize = FALSE) {
    values <- (seq_len(length(features) * length(ids)) * 7L) %% 11L
    if (binarize) values <- as.integer(values >= 5L)
    x <- matrix(values, length(features), dimnames = list(features, ids))
    wb_attach_matrix(b, id, Matrix::Matrix(x, sparse = TRUE),
      layer = "counts", feature_type = feature_type, cell_ids = ids)
  }
  attach_fixture("rna_ref", reference, genes, "gene")
  attach_fixture("rna_query", query, genes, "gene")
  attach_fixture("atac_ref", reference, peaks, "peak", TRUE)
  attach_fixture("atac_query", query, peaks, "peak", TRUE)

  run <- function(op, inputs, outputs) {
    result <- wb_session_run_op(wb_session_new(), b, paste0("scwblatent::", op),
      inputs = c(list(use_gpu = TRUE, min_cells = 1L), inputs))
    promoted <- wb_session_promote_current(b, result$session, outputs = outputs)$promoted
    stopifnot(all(promoted$status == "ok"), all(outputs %in% promoted$output))
    wb_session_discard(result$session)
    setNames(promoted$artifact_id[match(outputs, promoted$output)], outputs)
  }
  fit_settings <- list(n_latent = 2L, n_layers = 1L, n_hidden = 16L,
    max_epochs = 1L, early_stopping = FALSE, seed = 17L, chunk_size = 5L)
  scvi <- run("scvi_train", c(list(matrix = "rna_ref"), fit_settings),
    c("model", "fit_summary"))
  peakvi <- run("peakvi_fit", c(list(matrix = "atac_ref"), fit_settings),
    c("model", "fit_summary"))
  query_settings <- function(model, matrix, space) list(
    model = wb_ref_artifact(model, "model"), query_matrix = matrix,
    space_id_out = space, chunk_size = 4L,
    pickle_execution_trust = "operator_verified_source_v1")
  decoded <- run("scvi_project_decode", c(query_settings(scvi[["model"]], "rna_query", "cuda_scvi_query"),
    list(output_matrix_id = "cuda_rho", posterior_samples = 3L, query_batch_size = 4L)),
    "projection_summary")
  projected <- run("peakvi_project", query_settings(peakvi[["model"]], "atac_query", "cuda_peakvi_query"),
    "projection_summary")

  rho <- as.matrix(wb_slice(b, "cuda_rho"))
  coords <- wb_space(b, "cuda_peakvi_query")
  stopifnot(identical(rownames(rho), genes), identical(colnames(rho), query),
    all(is.finite(rho)), max(abs(colSums(rho) - 1)) < 2e-5,
    identical(coords$cell_id, query), all(is.finite(coords$x)), all(is.finite(coords$y)))
  state <- list(models = c(scvi[["model"]], peakvi[["model"]]), rho = rho, peakvi_query = coords,
    summaries = list(scvi_fit = scvi[["fit_summary"]], scvi_decode = decoded[["projection_summary"]],
      peakvi_fit = peakvi[["fit_summary"]], peakvi_project = projected[["projection_summary"]]))
  check_outputs(b, state)
  saveRDS(state, state_path)
  stopifnot(isTRUE(wb_finalize_recipient_bundle(b)$ready))
  wb_close_bundle(b)
  cat("CUDA_SCVI_FIT_DECODE_PASS\nCUDA_PEAKVI_FIT_PROJECT_PASS\n")
}
