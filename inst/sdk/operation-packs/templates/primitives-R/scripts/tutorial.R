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

# Cell-independent feature science through the same contract and owners.
feature_root <- tempfile("current-features-")
b <- wb_init_bundle(feature_root)
x <- wb_prim_feature_table(data.frame(feature_id=c("f3","f1"),
  value=c(pi,2^-40), count=c(NA_integer_,2L)))
first <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::produce_features",inputs=list(x=x,delta=1))
second <- wb_session_run_op(first$session,b,"@NAMESPACE@::produce_features",
  inputs=list(x=wb_ref_run(first$run$run_id,"features"),delta=.25))
expected <- x$table;expected$value <- (expected$value+1)+.25
stopifnot(identical(second$run$outputs$features$table,expected),!length(wb_cells(b)))
selectors <- unlist(lapply(c(first$run$run_id,second$run$run_id),function(id)
  lapply(c("features","summary"),function(name)wb_ref_run(id,name))),recursive=FALSE)
saved <- wb_session_promote_current(b,second$session,outputs=selectors)
stopifnot(all(saved$promoted$status=="ok"));wb_session_discard(second$session)
id <- saved$promoted$artifact_id[saved$promoted$run_id==first$run$run_id & saved$promoted$output=="features"]
fresh <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::produce_features",
  inputs=list(x=wb_ref_artifact(id,"features"),delta=.25))
stopifnot(identical(fresh$run$outputs$features$table,expected))
wb_session_discard(fresh$session);wb_finalize_recipient_bundle(b);wb_close_bundle(b)
cat("CURRENT_FEATURE_PUBLIC_AUTHOR_CHAIN_PASS",feature_root,"\n")

# Ordered selected-cell science through the same current contract.
vector_root <- tempfile("current-vector-")
b <- wb_init_bundle(vector_root)
wb_define_cells(b,c("c4","c1","c3","c2"))
selected <- c("c3","c4","c1")
x <- wb_prim_cell_vector(c(c1=2,c2=7,c3=0.5,c4=-3),"continuous")
first <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_vector",
  inputs=list(x=x,cell_ids=selected,min_cells=1L))
second <- wb_session_run_op(first$session,b,"@NAMESPACE@::shift_vector",
  inputs=list(x=wb_ref_run(first$run$run_id,"result"),delta=.25,cell_ids=selected,min_cells=1L))
expected <- wb_prim_cell_vector(setNames(c(1.75,-1.75,3.25),selected),"continuous")
stopifnot(identical(second$run$outputs$result,expected),first$run$params$delta==1)
saved <- wb_session_promote_current(b,second$session,outputs=list(
  wb_ref_run(first$run$run_id,"result"),wb_ref_run(second$run$run_id,"result")))
stopifnot(all(saved$promoted$status=="ok"));wb_session_discard(second$session)
id <- saved$promoted$artifact_id[saved$promoted$run_id==first$run$run_id]
fresh <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_vector",
  inputs=list(x=wb_ref_artifact(id,"result"),delta=.25,cell_ids=selected,min_cells=1L))
stopifnot(identical(fresh$run$outputs$result,expected))
wb_session_discard(fresh$session);wb_finalize_recipient_bundle(b);wb_close_bundle(b)
cat("CURRENT_VECTOR_PUBLIC_AUTHOR_CHAIN_PASS",vector_root,"\n")

# Runtime sparse family memberships, with no Cartesian padding.
family_root <- tempfile("current-family-")
b <- wb_init_bundle(family_root);wb_define_cells(b,c("c4","c1","c3","c2"))
selected <- c("c3","c4","c1")
x <- wb_prim_cell_vector_family(c("late|2","early:1","late|2","early:1","late|2"),
  c("c1","c4","c3","c1","c2"),c(pi,NA_real_,2^-40,-2,8))
first <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_family",
  inputs=list(x=x,cell_ids=selected,min_cells=1L))
second <- wb_session_run_op(first$session,b,"@NAMESPACE@::shift_family",
  inputs=list(x=wb_ref_run(first$run$run_id,"result"),delta=.25,cell_ids=selected,min_cells=1L))
expected <- wb_prim_cell_vector_family(c("late|2","late|2","early:1","early:1"),
  c("c3","c1","c4","c1"),(c(2^-40,pi,NA_real_,-2)+1)+.25)
stopifnot(identical(second$run$outputs$result,expected),first$run$params$delta==1)
saved <- wb_session_promote_current(b,second$session,outputs=list(
  wb_ref_run(first$run$run_id,"result"),wb_ref_run(second$run$run_id,"result")))
stopifnot(all(saved$promoted$status=="ok"));wb_session_discard(second$session)
id <- saved$promoted$artifact_id[saved$promoted$run_id==first$run$run_id]
fresh <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_family",
  inputs=list(x=wb_ref_artifact(id,"result"),delta=.25,cell_ids=selected,min_cells=1L))
stopifnot(identical(fresh$run$outputs$result,expected))
wb_session_discard(fresh$session);wb_finalize_recipient_bundle(b);wb_close_bundle(b)
cat("CURRENT_SPARSE_FAMILY_PUBLIC_AUTHOR_CHAIN_PASS",family_root,"\n")

# Registered multidimensional spaces use the same current contract.
coordinate_equal <- function(actual, expected) is.double(actual) &&
  identical(as.numeric(actual),as.numeric(expected)) &&
  identical(dim(actual),dim(expected)) && identical(dimnames(actual),dimnames(expected))
space_root <- tempfile("current-space-")
b <- wb_init_bundle(space_root);cells <- c("c4","c1","c3","c2")
wb_define_cells(b,cells)
coords <- matrix(as.double(1:12),4,dimnames=list(cells,c("PC3","PC1","PC2")))
wb_add_space(b,"basis",coords);selected <- c("c3","c4","c1")
first <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_space",
  inputs=list(x=wb_prim_space("basis"),delta=1,target_id="shift1",cell_ids=selected,min_cells=1L))
second <- wb_session_run_op(first$session,b,"@NAMESPACE@::shift_space",
  inputs=list(x=wb_ref_run(first$run$run_id,"result"),delta=.25,target_id="shift2",cell_ids=selected,min_cells=1L))
expected <- coords[selected,,drop=FALSE]+1+.25
stopifnot(coordinate_equal(wb_space(wb_session_view(second$session),"shift2",cells=selected),expected))
saved <- wb_session_promote_current(b,second$session,outputs=list(
  wb_ref_run(first$run$run_id,"result"),wb_ref_run(second$run$run_id,"result")))
stopifnot(all(saved$promoted$status=="ok"));wb_session_discard(second$session)
fresh <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_space",
  inputs=list(x=wb_prim_space("shift1"),delta=.25,target_id="shift3",cell_ids=selected,min_cells=1L))
stopifnot(coordinate_equal(wb_space(wb_session_view(fresh$session),"shift3",cells=selected),expected))
wb_session_discard(fresh$session);wb_finalize_recipient_bundle(b);wb_close_bundle(b)
cat("CURRENT_SPACE_PUBLIC_AUTHOR_CHAIN_PASS",space_root,"\n")

# Two-component spaces keep x/y roles through the same native owners.
space2d_equal <- function(actual, expected) identical(actual$cell_id,rownames(expected)) &&
  coordinate_equal(as.matrix(actual[,c("x","y"),drop=FALSE]),expected)
space2d_root <- tempfile("current-space2d-")
b <- wb_init_bundle(space2d_root);cells <- c("c4","c1","c3","c2")
wb_define_cells(b,cells);coords <- matrix(as.double(1:8),4,dimnames=list(cells,c("x","y")))
wb_add_space(b,"basis2d",coords);selected <- c("c3","c4","c1")
first <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_2d",
  inputs=list(x=wb_prim_space_2d("basis2d"),delta=1,target_id="plane1",cell_ids=selected,min_cells=1L))
second <- wb_session_run_op(first$session,b,"@NAMESPACE@::shift_2d",
  inputs=list(x=wb_ref_run(first$run$run_id,"result"),delta=.25,target_id="plane2",cell_ids=selected,min_cells=1L))
expected <- coords[selected,,drop=FALSE]+1+.25
stopifnot(space2d_equal(wb_space(wb_session_view(second$session),"plane2",cells=selected),expected))
saved <- wb_session_promote_current(b,second$session,outputs=list(
  wb_ref_run(first$run$run_id,"result"),wb_ref_run(second$run$run_id,"result")))
stopifnot(all(saved$promoted$status=="ok"));wb_session_discard(second$session)
fresh <- wb_session_run_op(wb_session_new(),b,"@NAMESPACE@::shift_2d",
  inputs=list(x=wb_prim_space_2d("plane1"),delta=.25,target_id="plane3",cell_ids=selected,min_cells=1L))
stopifnot(space2d_equal(wb_space(wb_session_view(fresh$session),"plane3",cells=selected),expected))
wb_session_discard(fresh$session);wb_finalize_recipient_bundle(b);wb_close_bundle(b)
cat("CURRENT_SPACE_2D_PUBLIC_AUTHOR_CHAIN_PASS",space2d_root,"\n")
