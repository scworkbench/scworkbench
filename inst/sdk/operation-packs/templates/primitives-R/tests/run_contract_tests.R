args <- commandArgs(TRUE)
if (length(args)) .libPaths(c(args[[1L]], .libPaths()))
library(scworkbench)
wb_operation_pack_load("@PACKAGE@")
cases <- list(zero_cell_keyed_lifecycle = function() {
  root <- tempfile("table_contract_")
  b <- wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
  left <- data.frame(panel = c("p2", "p1"), value = c(5.5, -2))
  right <- data.frame(panel = c("p1", "p2"), value = c(.5, 1.25))
  r <- wb_session_run_op(wb_session_new(), b, "@NAMESPACE@::keyed_contrast",
    inputs = list(left = wb_prim_obs_table(left), right = wb_prim_obs_table(right),
      keys = "panel", value = "value"))
  stopifnot(identical(r$run$outputs$contrast$table$value, c(4.25, -2.5)))
  wb_session_promote_current(b, r$session, outputs = "contrast")
})
report <- wb_operation_pack_sdk_cases(cases)
if (length(args) >= 2L) saveRDS(report, args[[2L]])
quit(status = if (isTRUE(report$qualified)) 0L else 1L)
