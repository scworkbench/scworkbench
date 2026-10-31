library(scworkbench)
root <- tempfile("table_contract_")
b <- wb_init_bundle(root)
wb_operation_pack_load("@PACKAGE@")
left <- data.frame(panel = c("p2", "p1"), value = c(5.5, -2))
right <- data.frame(panel = c("p1", "p2"), value = c(.5, 1.25))
r <- wb_session_run_op(wb_session_new(), b, "@NAMESPACE@::keyed_contrast",
  inputs = list(left = wb_prim_obs_table(left), right = wb_prim_obs_table(right),
    keys = "panel", value = "value"))
stopifnot(identical(r$outputs$contrast$table$value, c(4.25, -2.5)))
wb_session_promote_current(b, r$session, outputs = "contrast")
wb_close_bundle(b)
unlink(root, recursive = TRUE)
cat("PASS: zero-cell keyed table primitive lifecycle\n")
