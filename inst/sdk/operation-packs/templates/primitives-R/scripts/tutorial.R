library(scworkbench)
wb_operation_pack_load("@PACKAGE@")
root <- tempfile("current-table-")
b <- wb_init_bundle(root)
left <- data.frame(panel=c("p2","p1"), value=c(5.5,-2),
  count=c(NA_integer_,2L), label=c("NA",NA_character_))
right <- data.frame(panel=c("p1","p2"), value=c(.5,1.25))
first <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::keyed_contrast",
  inputs=list(left=wb_prim_obs_table(left),right=wb_prim_obs_table(right),
    keys="panel",value="value"))
second <- wb_session_run_op(first$session,b,"@NAMESPACE@::keyed_contrast",
  inputs=list(left=wb_ref_run(first$run$run_id,"contrast"),
    right=wb_prim_obs_table(right),keys="panel",value="value"))
expected <- left;expected$value <- c(3,-3)
stopifnot(identical(second$run$outputs$contrast$table,expected))
saved <- wb_session_promote_current(b,second$session,outputs=list(
  wb_ref_run(first$run$run_id,"contrast"),wb_ref_run(second$run$run_id,"contrast")))
stopifnot(all(saved$promoted$status=="ok"))
wb_session_discard(second$session)
id <- saved$promoted$artifact_id[saved$promoted$run_id==first$run$run_id]
fresh <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::keyed_contrast",
  inputs=list(left=wb_ref_artifact(id,"contrast"),right=wb_prim_obs_table(right),keys="panel",value="value"))
stopifnot(identical(fresh$run$outputs$contrast$table,expected),!length(wb_cells(b)))
wb_session_discard(fresh$session)
wb_finalize_recipient_bundle(b)
wb_close_bundle(b)
cat("CURRENT_TABLE_PUBLIC_AUTHOR_CHAIN_PASS",root,"\n")
