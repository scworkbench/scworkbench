library(scworkbench)
args <- commandArgs(TRUE)
root <- args[2]
path <- file.path(root,"bundle")
options(error=function(){traceback(5);quit(status=1)})
if (args[1]=="writer") {
  options(scworkbench.native_tables=TRUE)
  b <- wb_init_bundle(path)
  wb_define_cells(b,c("c2","c1"))
  wb_attach_matrix(b,"RNA",Matrix::Matrix(matrix(1:12,ncol=2L,
    dimnames=list(paste0("g",1:6),c("c2","c1"))),sparse=TRUE))
  src <- file.path(root,"sets.rds")
  saveRDS(data.frame(A=c("g1","g3"),B=c("g2","g4")),src)
  s <- wb_session_create(b,file.path(root,"sessions"),"table")
  r <- wb_session_run_op(s,b,"feature_set_import",
    inputs=list(matrix=wb_prim_matrix("RNA"),min_cells=1L,source_path=src,source_format="rds",
      namespace="synthetic",species="mouse",gene_id_type="gene_symbol",overwrite=TRUE,
      strict=FALSE,source_id="synthetic",source_version="v1",created_by="test"))
  stopifnot(scworkbench:::.wb_sql_table_native(r$run$outputs$import_manifest))
  writeLines(r$session$durable$workspace,file.path(root,"workspace"))
  wb_close_bundle(r$session$staging_bundle)
} else {
  b <- wb_open_bundle(path)
  s <- wb_session_resume(b,readLines(file.path(root,"workspace")))
  p <- s$runs[[s$head_run_id]]$outputs$import_manifest
  stopifnot(scworkbench:::.wb_sql_table_native(p))
  result <- wb_session_promote_current(b,s,outputs="import_manifest")
  id <- result$promoted$artifact_id[result$promoted$output=="import_manifest"][1L]
  x <- wb_art_load(b,id)
  dag <- wb_prov_bundle_dag(b)
  stopifnot(any(dag$edges$edge_type=="MUTATES_REGISTRY"))
  stopifnot(identical(x$table,p$table),scworkbench:::.wb_sql_table_native(x))
  cat("PASS cross-process native checkpoint recovery, publication and retrieval\n")
}
wb_close_bundle(b)
