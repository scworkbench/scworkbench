a<-commandArgs(TRUE);if(length(a)).libPaths(c(a[[1L]],.libPaths()));library(scworkbench);wb_operation_pack_load('scwbNativeMixedOwners')
r<-wb_operation_pack_sdk_cases(list(existing3_4_5_7_8_and_selected9_same_owner=function(){
 f<-wb_operation_pack_sdk_fixture(tempfile('matrix_subset_mixed_'));b<-f$bundle
 on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 features<-c('gene_1','gene_2')
 v<-wb_session_run_op(wb_session_new(),b,'nativemixed::shift_vector',inputs=list(
  x=wb_prim_cell_vector(setNames(seq_along(f$selected),f$selected),'continuous'),delta=1,cell_set='set:sdk_subset',min_cells=1L))
 vp<-wb_session_promote_current(b,v$session,outputs='result');vid<-vp$promoted$artifact_id[vp$promoted$run_id==v$run$run_id & vp$promoted$output=='result'];wb_session_discard(v$session)
 subset<-wb_session_run_op(wb_session_new(),b,'nativemixed::subset_matrix',inputs=list(
  matrix='counts',features=features,output_matrix_id='selected9',output_mode='stream',factor=2,offset=1,chunk_size=2L,cell_set='set:sdk_subset',min_cells=1L))
 wanted<-f$values[features,f$selected,drop=FALSE]*2+1
 stopifnot(identical(as.matrix(wb_slice(wb_session_view(subset$session),'selected9')),wanted))
 old<-wb_session_run_op(subset$session,b,'nativemixed::scale_matrix',inputs=list(
  matrix=wb_ref_run(subset$run$run_id,'matrix'),output_matrix_id='old5_selected',output_mode='owned',factor=1,offset=0,chunk_size=2L,cell_set='set:sdk_subset',min_cells=1L))
 stopifnot(identical(as.matrix(wb_slice(wb_session_view(old$session),'old5_selected')),wanted))
 p<-wb_session_run_op(old$session,b,'nativemixed::matrix_to_graph',inputs=list(matrix=wb_ref_run(old$run$run_id,'matrix'),cell_set='set:sdk_subset',min_cells=1L))
 q<-wb_session_run_op(p$session,b,'nativemixed::staged_graph_and_cell_metadata',inputs=list(
  source=wb_ref_run(p$run$run_id,'result'),metadata=wb_ref_artifact(vid,'result'),cell_set='set:sdk_subset',min_cells=1L))
 graph<-wb_session_run_op(q$session,b,'nativemixed::transform_bound_graph',inputs=list(source=wb_ref_run(q$run$run_id,'result')))
 table<-wb_session_run_op(graph$session,b,'nativemixed::graph_table_scale',inputs=list(x=wb_ref_run(q$run$run_id,'summary'),delta=2,min_cells=1L))
 stopifnot(identical(table$run$outputs$result$table$value,30))
 dag<-wb_session_dag(table$session)
 for(pair in list(c(subset$run$run_id,old$run$run_id),c(old$run$run_id,p$run$run_id),c(p$run$run_id,q$run$run_id)))
  stopifnot(any(dag$edges$from==paste0('run:',pair[[1L]])&dag$edges$to==paste0('run:',pair[[2L]])))
 promoted<-wb_session_promote_current(b,table$session,outputs=list(wb_ref_run(graph$run$run_id,'result'),wb_ref_run(table$run$run_id,'result')))
 id<-promoted$promoted$artifact_id[promoted$promoted$run_id==graph$run$run_id & promoted$promoted$output=='result']
 stopifnot(all(promoted$promoted$status%in%c('ok','skipped')),
  identical(vapply(wb_art_graph_slice(b,id,'nodes'),`[[`,character(1),'node_id'),f$selected),
  identical(as.matrix(wb_slice(b,'selected9')),wanted),identical(as.matrix(wb_slice(b,'old5_selected')),wanted))
 wb_session_discard(table$session)
 wb_operation_pack_sdk_recipient(b,tempfile('subset_mixed_recipient_'),'nativemixed::subset_matrix')
 TRUE
}))
if(length(a)>=2L)saveRDS(r,a[[2L]]);quit(status=if(r$qualified)0L else 1L)
