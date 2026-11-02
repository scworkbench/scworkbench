args <- commandArgs(TRUE)
if (length(args)) .libPaths(c(args[[1L]], .libPaths()))
library(scworkbench)
wb_operation_pack_load("@PACKAGE@")
cases <- list(logical_matrix_lifecycle = function() {
  f <- wb_operation_pack_sdk_matrix_fixture(tempfile("matrix_contract_"), "fragmented")
  on.exit({try(wb_close_bundle(f$bundle), silent = TRUE); unlink(f$bundle$dir, recursive = TRUE)}, add = TRUE)
  r <- wb_session_run_op(wb_session_new(), f$bundle, "@NAMESPACE@::scale_matrix",
    inputs = list(matrix = f$source, features = f$features[c(3L,1L)], cell_set = f$cell_set,
      min_cells = 1L, output_matrix_id = "scaled", chunk_size = 2L))
  expected <- f$values[f$features[c(3L,1L)], f$selected, drop = FALSE] * 2 + 1
  observed <- as.matrix(wb_slice(r$session$staging_bundle, "scaled",
    features = f$features[c(3L,1L)], cells = f$selected))
  stopifnot(identical(observed, expected))
  wb_session_promote_current(f$bundle, r$session, outputs = "matrix")
  invisible(wb_session_discard(r$session))
  stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready)
})
report <- wb_operation_pack_sdk_cases(cases)
if (length(args) >= 2L) saveRDS(report, args[[2L]])
quit(status = if (isTRUE(report$qualified)) 0L else 1L)
