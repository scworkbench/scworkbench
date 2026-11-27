# A tiny synthetic bundle. Run "write" and "read" in separate processes.
library(scworkbench)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, args[[1L]] %in% c("write", "read"),
  system2("id", "-u", stdout = TRUE) != "0", nrow(wb_operation_packs()) == 0L)
bundle_path <- args[[2L]]

if (args[[1L]] == "write") {
  source("/opt/scworkbench-image/activate.R")
  activated <- scwb_image_activate()
  stopifnot(identical(scwb_image_activate(), activated), !file.exists(bundle_path))
  bundle <- wb_init_bundle(bundle_path)
  cells <- paste0("cell", seq_len(12L), ifelse(seq_len(12L) %% 2L, "-A", "-B"))
  wb_define_cells(bundle, cells,
    metadata = data.frame(cell_id = cells, score = seq_len(12L)))

  seed <- wb_session_run_op(wb_session_new(), bundle, "metadata_cell_vector",
    inputs = list(source_column = "score", vector_name = "score_vector",
      value_type = "continuous", cell_set = "all", min_cells = 1L))
  kept <- wb_session_promote_current(bundle, seed$session, outputs = "vector")
  stopifnot(nrow(kept$promoted) == 1L)
  wb_session_discard(seed$session)
  wb_close_bundle(bundle)

  bundle <- wb_open_bundle(bundle_path)
  selected <- wb_sel_vector(wb_sel_all(bundle),
    vector_id = paste0("artifact:", kept$promoted$artifact_id), min = 7)
  stopifnot(identical(as.character(selected), cells[7:12]))
  session <- wb_session_run_op(wb_session_new(), bundle, "cell_set_derive",
    inputs = list(cell_ids = as.character(selected), target_cell_set = "set:retained",
      recipe = wb_recipe(selected), min_cells = 1L))
  result <- wb_session_run_op(session$session, bundle, "scwbrna::cell_suffix_label",
    inputs = list(cell_set = "set:retained", min_cells = 1L, sep = "-", default_label = "other"))
  stopifnot(identical(result$run$operation_pack$pack_sha256,
    wb_operation_pack_inspect("scwbrna")$identity$pack_sha256))
  continued <- wb_session_promote_current(bundle, result$session, outputs = list(
    wb_ref_run(session$run$run_id, "manifest"), wb_ref_run(result$run$run_id, "labels"),
    wb_ref_run(result$run$run_id, "label_table")))
  stopifnot(nrow(continued$promoted) == 3L)
  wb_session_discard(result$session)
  stopifnot(isTRUE(wb_finalize_recipient_bundle(bundle)$ready))
  wb_close_bundle(bundle)
  cat("SMOKE_WRITE_PASS packs=", length(activated$packs),
    " operations=", length(activated$operations), "\n", sep = "")
} else {
  stopifnot(isTRUE(wb_validate_bundle(bundle_path, read_only = TRUE)))
  bundle <- wb_open_bundle(bundle_path, read_only = TRUE)
  artifacts <- wb_art_list(bundle)
  stopifnot(nrow(artifacts) >= 3L,
    all(vapply(artifacts$artifact_id, function(id) {
      inherits(wb_art_load(bundle, id), "wb_primitive")
    }, logical(1))),
    setequal(wb_cells(bundle, "set:retained"), paste0("cell", 7:12, rep(c("-A", "-B"), 3L))),
    any(wb_prov_bundle_dag(bundle)$nodes$op_name == "scwbrna::cell_suffix_label", na.rm = TRUE))
  wb_close_bundle(bundle)
  cat("SMOKE_READ_PASS\n")
}
