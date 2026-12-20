# Optional cross-pack regression. Requires scwbRNA and scwbRepresentation.
library(scworkbench)
options(error=function(){traceback(3);quit(status=1)})
invisible(wb_operation_pack_load("scwbRepresentation"))
invisible(wb_operation_pack_load("scwbRNA"))
main <- function() {
 path <- tempfile()
 on.exit(unlink(path,recursive=TRUE))
 ids <- paste0("c",1:32)
 b <- wb_init_bundle(path)
 wb_define_cells(b,ids,metadata=data.frame(cell_id=ids,lineage=rep(c("A","B"),16)))
 set.seed(4)
 x <- matrix(rpois(200*32,seq(.05,1,length.out=200)),200,dimnames=list(paste0("g",1:200),ids))
 wb_attach_matrix(b,"rna",Matrix::Matrix(x,sparse=TRUE),feature_type="gene")
 wb_cell_set_define(b,"set:sample",wb_sel_meta(b,col="lineage",values="A"))
 h <- wb_session_run_op(wb_session_new(),b,"scwbrna::hvg_select",inputs=list(matrix="rna", method="vst", n_features=10L, chunk_size=50L))
 p <- wb_session_promote_current(b,h$session,outputs=c("selected_features","fit_summary"))$promoted
 id <- p$artifact_id[p$output=="selected_features"][[1]]
 wb_session_discard(h$session)
 tbl <- wb_art_load(b,id,expected_kind="feature_table")
 genes <- scwbRNA::selected_feature_ids(tbl$table)
 wb_close_bundle(b)
 b <- wb_open_bundle(path)
 recipe <- list(type="ranked",ranking=wb_ref_artifact(id,"selected_features"))
 bad <- tryCatch(wb_feature_set_register(b,"ranked","rna",rev(genes),recipe=recipe),error=identity)
 stopifnot(inherits(bad,"error"),grepl("disagrees",conditionMessage(bad)))
 wb_feature_set_register(b,"ranked","rna",genes,recipe=recipe)
 wb_close_bundle(b)
 b <- wb_open_bundle(path)
 r <- wb_session_run_op(wb_session_new(),b,"scwbrepresentation::pca_fit",inputs=list(matrix="rna",cell_set="set:sample",feature_ids=wb_ref_feature_set("rna","ranked"),n_components=2L,backend="prcomp",center=TRUE,scale=FALSE,chunk_size=2L,space_id_out="pca"))
 stopifnot(identical(unlist(r$run$params$feature_ids,use.names=FALSE),genes),
   length(r$run$inputs$selection_bindings)==2L)
 saved <- wb_session_promote_current(b,r$session,outputs="fit_summary")$promoted
 stopifnot(all(saved$status=="ok"))
 wb_session_discard(r$session)
 wb_close_bundle(b)
 b <- wb_open_bundle(path)
 d <- wb_prov_bundle_dag(b)
 edge <- function(from,to,type) any(d$edges$from==from & d$edges$to==to &
   d$edges$edge_type==type,na.rm=TRUE)
 artifact <- paste0("artifact:",id)
 selection <- paste0("selection:",wb_selection_history(b,"ranked","rna")[[1]]$revision)
 cells <- paste0("selection:",wb_selection_history(b,"set:sample")[[1]]$revision)
 consumer <- paste0("run:",r$run$run_id)
 stopifnot(edge(paste0("run:",h$run$run_id),artifact,"PRODUCES"),
   edge(artifact,selection,"DERIVED_FROM"),edge(selection,consumer,"CONSUMES"),
   edge(cells,consumer,"CONSUMES"))
 cat("PASS VST -> registered selection -> PCA, including reopened DAG\n")
 wb_close_bundle(b)
}
main()
