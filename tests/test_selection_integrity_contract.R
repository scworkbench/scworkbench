test_selection_integrity_contract <- function() {
  path <- tempfile("selector-test-")
  b <- wb_init_bundle(path)
  on.exit({
    try(wb_close_bundle(b),silent=TRUE)
    unlink(path,recursive=TRUE)
  })
  ids <- paste0("c",1:8)
  wb_define_cells(b,ids,metadata=data.frame(cell_id=ids,lineage=rep(c("A","B"),4)))
  counts <- matrix(seq_len(24),3,dimnames=list(c("g1","g2","g3"),ids))
  wb_attach_matrix(b,"rna",Matrix::Matrix(counts,sparse=TRUE),feature_type="gene")
  rejects <- function(expr,pattern) {
    err <- tryCatch(force(expr),error=identity)
    stopifnot(inherits(err,"error"),grepl(pattern,conditionMessage(err)))
  }
  a <- wb_sel_meta(b,col="lineage",values="A")
  other <- wb_sel_meta(b,col="lineage",values="B")
  wb_cell_set_define(b,"set:old",a)
  rejects(wb_cell_set_define(b,"set:old",as.character(other),recipe=wb_recipe(a)),
    "disagrees")
  stopifnot(length(wb_selection_history(b,"set:old"))==1L)
  wb_cell_set_define(b,"set:all_ab",wb_sel_or(a,other))
  wb_cell_set_define(b,"set:trimmed",as.character(a)[-1],parent_set="set:old",
    recipe=list(type="exclude",ids="c1"))
  wb_cell_set_replace(b,"set:old",ids[c(2,4)],created_by="reviewer")
  stopifnot(nrow(wb_get_cell_set_recipe(b,"set:old"))==0L)
  rejects(wb_cell_set_define(b,"set:import",ids,origin="imported"),"source identity")
  wb_cell_set_define(b,"set:import",ids,origin="imported",source="external:123")
  wb_feature_set_replace(b,"genes","rna",c("g3","g1"),created_by="PI")
  plan <- list(type="feature_plan",plan=list(universe="rna",
    rules=list(list(type="feature_set",sets="genes"))))
  rejects(wb_feature_set_replace(b,"plan","rna",c("g3","g1"),recipe=plan),"disagrees")
  wb_feature_set_replace(b,"plan","rna",c("g1","g3"),recipe=plan)
  wb_feature_set_replace(b,"plan","rna","g2",created_by="reviewer")
  wb_feature_set_import_list(b,"rna",sets=list(external=c("g2","g1")),namespace="fixture")
  rejects(wb_session_run_op(wb_session_new(),b,"cell_set_derive",
    inputs=list(cell_ids=as.character(other),min_cells=1L,target_cell_set="set:probe",
      recipe=wb_recipe(a))),"disagrees")
  d <- wb_session_run_op(wb_session_new(),b,"cell_set_derive",
    inputs=list(cell_ids=as.character(a),min_cells=1L,target_cell_set="set:probe",
      recipe=wb_recipe(a)))
  wb_session_promote_current(b,d$session,outputs="manifest")
  wb_session_discard(d$session)
  wb_close_bundle(b)
  b <- wb_open_bundle(path)
  old <- wb_selection_history(b,"set:old")
  trimmed <- wb_selection_history(b,"set:trimmed")
  probe <- wb_selection_history(b,"set:probe")[[1]]
  plan <- wb_selection_history(b,"plan","rna")
  imp <- wb_selection_history(b,"external","rna")[[1]]
  stopifnot(length(old)==2L,old[[1]]$origin=="manual",old[[1]]$created_by=="reviewer",
    old[[1]]$verified==0L,old[[2]]$verified==1L,identical(old[[2]]$members,as.character(a)),
    trimmed[[1]]$verified==1L,trimmed[[1]]$parent==old[[2]]$revision,
    probe$verified==1L,identical(probe$members,as.character(a)),
    length(plan)==2L,plan[[1]]$verified==0L,plan[[2]]$verified==1L,
    is.na(wb_feature_set_info(b,"plan","rna")$recipe_json),
    imp$origin=="imported",nchar(imp$source_content_sha256)==64L)
  TRUE
}
