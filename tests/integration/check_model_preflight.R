# Run in two fresh processes: check_model_preflight.R stage PATH, then read PATH.
library(scworkbench)
args <- commandArgs(TRUE)
stopifnot(length(args)==2L, args[1] %in% c("stage","read"))
path <- args[2]
stage <- args[1]=="stage"
for (pkg in c("scwbRepresentation","scwbLatent"))
  invisible(wb_operation_pack_load(pkg))
cells <- paste0("c",1:30)
if (stage) {
  b <- wb_init_bundle(path)
  invisible(wb_define_cells(b,cells))
  coords <- outer(1:30,1:4,function(i,j)sin(i*j/7)+cos(i/(j+1)))
  rownames(coords) <- cells
  invisible(wb_add_space(b,"latent",coords))
  fit <- wb_session_run_op(wb_session_new(),b,"scwbrepresentation::umap_fit",
    inputs=list(space="latent",dims=c(3L,1L,2L),space_id_out="umap.fit",
                n_neighbors=5L,nn_method="nndescent",min_dist=.2,seed=17L))
  s <- fit$session
  model <- wb_ref_run(fit$run$run_id,"model")
  space <- wb_ref_run(fit$run$run_id,"space_2d")
} else {
  b <- wb_open_bundle(path)
  s <- NULL
  model <- readRDS(paste0(path,".rds"))
  space <- wb_ref_entity("space","umap.fit")
}
check <- function(x, op="scwbrepresentation::umap_transform", session=s)
  wb_client_compatibility(b,op,"model",x,session)
refs <- list(space=space,model=model)
a <- check(refs)
print(a)
stopifnot(identical(a$selected,"model"),a$status=="unique",
  check(refs,"scwblatent::peakvi_project")$status=="incompatible",
  check(c(refs,list(other=model)))$status=="ambiguous",
  check(c(refs,list(missing=NULL)))$status=="unknown")
if (stage) {
  bad <- s
  bad$runs[[model$run_id]]$outputs$model$engine <- "altered"
  stopifnot(check(refs,session=bad)$status=="unknown")
  p <- wb_session_promote_current(b,s,outputs=list(model))
  id <- p$promoted$artifact_id[p$promoted$output=="model"]
  stopifnot(length(id)==1L)
  saveRDS(wb_ref_artifact(id,"model"),paste0(path,".rds"))
} else {
  stopifnot(check(list(wrong=wb_ref_artifact(model$artifact_id,"other")))$status=="unknown")
  DBI::dbBegin(b$con)
  stopifnot(DBI::dbExecute(b$con,"UPDATE artifact_model_ref SET engine='other' WHERE artifact_id=?",params=list(model$artifact_id))==1L,
    check(refs)$status=="unknown")
  DBI::dbRollback(b$con)
  DBI::dbBegin(b$con)
  stopifnot(DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET lifecycle_state='retracted' WHERE entity_kind='model_ref'")==1L,
    check(refs)$status=="unknown")
  DBI::dbRollback(b$con)
}
wb_close_bundle(b)
cat("PASS model preflight",args[1],"\n")
