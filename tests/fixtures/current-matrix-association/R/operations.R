register_operation_pack <- function() scworkbench::wb_operation_pack_register(
 system.file('scworkbench','operation-pack.json',package='scwbMatrixAssociationTest'),
 list(`matrixassociationtest::emit`=.emit,`matrixassociationtest::observe`=.observe))
.table <- function(w,n,x) w$write_terminal_primitive(n,scworkbench::wb_prim_obs_table(x,paste0('matrix_association_',n),'generic'))
.emit <- function(readers,writers,params,context) {
 input<-context$inputs$matrix
 x<-readers$matrix(features=input$features,cells=input$cells)
 v<-as.matrix(x$values);dimnames(v)<-list(x$feature_id,x$cell_id)
 writers$write_matrix('matrix',scworkbench::wb_prim_matrix_values(v))
 .table(writers,'evidence',data.frame(note='generic sibling evidence',stringsAsFactors=FALSE))
 invisible(NULL)
}
.observe <- function(readers,writers,params,context) {
 evidence<-readers$evidence()
 a<-context$inputs$matrix$producer_association
 b<-context$inputs$evidence$reference
 getrun<-function(x) if(!is.null(x$source_run_id))x$source_run_id else x$run_id
 getsnapshot<-function(x) if(!is.null(x$source_snapshot_id))x$source_snapshot_id else x$snapshot_id
 matrix_run<-getrun(a$producer_occurrence);table_run<-getrun(b$producer_occurrence)
 same<-identical(a$status,'recorded')&&!is.null(matrix_run)&&identical(matrix_run,table_run)&&
   identical(a$producer_occurrence$output,'matrix')&&identical(b$output_role,'evidence')
 if(!is.null(a$producer_occurrence$snapshot_id))same<-same&&identical(getsnapshot(a$producer_occurrence),getsnapshot(b$producer_occurrence))
 if(isTRUE(params$require_pair)&&!same)stop('MATRIX_ASSOCIATION_PAIR_REQUIRED')
 .table(writers,'observation',data.frame(status=a$status,matrix_id=a$entity_id,
   matrix_run=if(is.null(matrix_run))NA_character_ else matrix_run,
   table_run=if(is.null(table_run))NA_character_ else table_run,
   paired=same,stringsAsFactors=FALSE))
 invisible(NULL)
}
