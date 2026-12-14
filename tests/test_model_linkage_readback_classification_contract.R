# Classification-only coverage of the actual getter branch. These inert lists
# are not authenticated model/source fixtures and never become read grants.
test_model_linkage_readback_classification_contract <- function() {
  branch <- NULL
  visit <- function(expr) {
    if (missing(expr) || !is.call(expr)) return(invisible(NULL))
    if (identical(expr[[1]],as.name('if')) && length(expr)>=3L &&
        is.call(expr[[3]]) && identical(expr[[3]][[1]],as.name('<-')) &&
        identical(expr[[3]][[2]],quote(p$model_source_linkage))) branch <<- expr
    for(child in as.list(expr)[-1L])visit(child)
  }
  visit(body(wb_art_load));stopifnot(!is.null(branch))
  space_fields <- list(source_space_id='inert_source',fitted_cell_order_identity=list())
  cases <- list(
    legacy=list(value=list(schema='scworkbench.operation_pack.model_linkage.v1'),source=FALSE),
    space_v2=list(value=c(list(schema='scworkbench.operation_pack.model_source_linkage.v2',source_space_content_identity=list(),source_snapshot_id='inert_snapshot'),space_fields),source=TRUE),
    space_v3=list(value=c(list(schema='scworkbench.operation_pack.model_source_linkage.v3'),space_fields),source=TRUE),
    matrix_v1=list(value=list(schema='scworkbench.operation_pack.matrix_model_source_linkage.v1',source_matrix_id='inert_matrix'),source=TRUE),
    matrix_v2=list(value=list(schema='scworkbench.operation_pack.matrix_model_source_linkage.v2',source_matrix_id='inert_matrix'),source=TRUE),
    matrix_unknown=list(value=list(schema='scworkbench.operation_pack.matrix_model_source_linkage.v999',source_matrix_id='inert_matrix'),source=FALSE),
    incomplete_space_v3=list(value=list(schema='scworkbench.operation_pack.model_source_linkage.v3'),source=FALSE))
  for(case in cases) {
    env<-list2env(list(linkage=case$value,p=list()),parent=environment(wb_art_load));eval(branch,env)
    name<-if(case$source)'model_source_linkage'else'model_linkage'
    stopifnot(identical(env$p[[name]],case$value),length(env$p)==1L)
  }
  TRUE
}
