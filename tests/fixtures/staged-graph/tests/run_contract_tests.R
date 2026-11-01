args <- commandArgs(TRUE)
if(length(args)) .libPaths(c(args[[1L]], .libPaths()))
library(scworkbench)
wb_operation_pack_load('scwbNativeMixedOwners')
f <- wb_operation_pack_sdk_fixture(tempfile('staged_graph_')); b <- f$bundle
retained <- bound_id <- NULL
cases <- list()
cases$unbound_staged_graph_transform <- function() {
 matrix_run <- wb_session_run_op(wb_session_new(),b,'nativemixed::scale_matrix',
   inputs=list(matrix='counts',output_matrix_id='staged_scaled',output_mode='stream',factor=2,
     offset=1,chunk_size=2L,cell_set='set:sdk_subset',min_cells=1L))
 p <- wb_session_run_op(matrix_run$session,b,'nativemixed::matrix_to_graph',
   inputs=list(matrix=wb_ref_run(matrix_run$run$run_id,'matrix'),cell_set='set:sdk_subset',min_cells=1L))
 q <- wb_session_run_op(p$session,b,'nativemixed::transform_graph',
   inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 r <- wb_session_run_op(q$session,b,'nativemixed::staged_graph_to_table',
   inputs=list(source=wb_ref_run(q$run$run_id,'result')))
 stopifnot(r$run$outputs$summary$table$nodes==as.character(length(f$selected)))
 dag <- wb_session_dag(r$session)
 for(pair in list(c(matrix_run$run$run_id,p$run$run_id),c(p$run$run_id,q$run$run_id),c(q$run$run_id,r$run$run_id)))
   stopifnot(any(dag$edges$from==paste0('run:',pair[[1]]) & dag$edges$to==paste0('run:',pair[[2]])))
 promotion <- wb_session_promote_current(b,r$session,
   outputs=list(wb_ref_run(q$run$run_id,'result'),wb_ref_run(r$run$run_id,'summary')))
 retained <<- promotion$promoted$artifact_id[promotion$promoted$run_id==q$run$run_id & promotion$promoted$output=='result']
 nodes <- wb_art_graph_slice(b,retained,'nodes')
 attrs <- wb_art_graph_slice(b,retained,'attribute_values')
 stopifnot(identical(vapply(nodes,`[[`,character(1),'node_id'),f$selected),
   length(wb_art_graph_slice(b,retained,'edges'))==0L,length(wb_art_graph_slice(b,retained,'incidences'))==0L,
   identical(vapply(attrs,`[[`,character(1),'value'),paste0('rank',seq_along(f$selected))))
 wb_session_discard(r$session)
}
cases$topology_staged_transform <- function() {
 p <- wb_session_run_op(wb_session_new(),b,'nativemixed::matrix_to_topology',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 q <- wb_session_run_op(p$session,b,'nativemixed::transform_graph',
   inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 promotion <- wb_session_promote_current(b,q$session,outputs='result')
 id <- promotion$promoted$artifact_id[promotion$promoted$run_id==q$run$run_id & promotion$promoted$output=='result']
 edges <- wb_art_graph_slice(b,id,'edges');incidences <- wb_art_graph_slice(b,id,'incidences')
 attrs <- wb_art_graph_slice(b,id,'attribute_values')
 stopifnot(length(edges)==1L,identical(edges[[1L]]$edge_id,'edge1'),
   identical(edges[[1L]]$kind,'ordinary'),identical(edges[[1L]]$direction,'undirected'),
   length(incidences)==2L,
   identical(vapply(incidences,`[[`,character(1),'node_id'),f$selected[1:2]),
   identical(vapply(attrs,`[[`,character(1),'value'),paste0('rank',seq_along(f$selected))))
 wb_session_discard(q$session)
}
cases$bound_staged_axis_transform <- function() {
 v <- wb_session_run_op(wb_session_new(),b,'nativemixed::shift_vector',
   inputs=list(x=wb_prim_cell_vector(setNames(seq_along(f$selected),f$selected),'continuous'),
     delta=1,cell_set='set:sdk_subset',min_cells=1L))
 vp <- wb_session_promote_current(b,v$session,outputs='result')
 vid <- vp$promoted$artifact_id[vp$promoted$run_id==v$run$run_id & vp$promoted$output=='result']
 wb_session_discard(v$session)
 p <- wb_session_run_op(wb_session_new(),b,'nativemixed::matrix_to_graph',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 q <- wb_session_run_op(p$session,b,'nativemixed::staged_graph_and_cell_metadata',
   inputs=list(source=wb_ref_run(p$run$run_id,'result'),metadata=wb_ref_artifact(vid,'result'),cell_set='set:sdk_subset',min_cells=1L))
 r <- wb_session_run_op(q$session,b,'nativemixed::transform_bound_graph',
   inputs=list(source=wb_ref_run(q$run$run_id,'result')))
 strict <- wb_operation_pack_sdk_run(b,'nativemixed::strict_graph_table_scale',
   list(x=wb_ref_run(q$run$run_id,'summary'),delta=2,min_cells=1L),session=r$session)
 stopifnot(!strict$ok,strict$unchanged,grepl('PRIMITIVE_REFERENCE_REQUIRED',conditionMessage(strict$error),fixed=TRUE))
 table <- wb_session_run_op(r$session,b,'nativemixed::graph_table_scale',
   inputs=list(x=wb_ref_run(q$run$run_id,'summary'),delta=2,min_cells=1L))
 stopifnot(identical(table$run$outputs$result$table$value,30))
 dag <- wb_session_dag(table$session)
 stopifnot(any(dag$edges$from==paste0('run:',q$run$run_id) & dag$edges$to==paste0('run:',table$run$run_id)))
 promoted <- wb_session_promote_current(b,table$session,
   outputs=list(wb_ref_run(r$run$run_id,'result'),wb_ref_run(table$run$run_id,'result')))
 bound_id <<- promoted$promoted$artifact_id[promoted$promoted$run_id==r$run$run_id & promoted$promoted$output=='result']
 bindings <- wb_art_graph_slice(b,bound_id,'bindings')
 mapping <- wb_art_graph_slice(b,bound_id,'binding_mappings')
 attrs <- Filter(function(x)x$scope=='node' && x$field_ordinal=='1',wb_art_graph_slice(b,bound_id,'attribute_values'))
 stopifnot(length(bindings)==1L,identical(bindings[[1L]]$binding_id,'annotations'),
   identical(vapply(mapping,`[[`,character(1),'axis_id'),f$selected),
   identical(vapply(attrs,`[[`,character(1),'value'),paste0('rank',seq_along(f$selected))),
   wb_art_graph_info(b,bound_id)$source_authority$status=='verified')
 wb_session_discard(table$session)
}
# Reuse of a bound graph is a reader operation; the transform deliberately adds a unique field once.
cases$retained_new_session_reuse <- function() {
 for(id in c(retained,bound_id)) {
   r <- wb_session_run_op(wb_session_new(),b,'nativemixed::staged_graph_to_table',
     inputs=list(source=wb_ref_artifact(id,'result')))
   stopifnot(r$run$outputs$summary$table$nodes==as.character(length(f$selected)))
   wb_session_promote_current(b,r$session,outputs='summary');wb_session_discard(r$session)
 }
}
for(point in c('before_publication','published')) cases[[paste0('staged_rollback_',point)]] <- local({fault<-point;function(){
 p <- wb_session_run_op(wb_session_new(),b,'nativemixed::matrix_to_graph',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 failed <- wb_operation_pack_sdk_run(b,'nativemixed::transform_graph',
   list(source=wb_ref_run(p$run$run_id,'result')),session=p$session,fault=fault)
 stopifnot(!failed$ok,failed$unchanged,grepl('SDK injected publication failure',conditionMessage(failed$error),fixed=TRUE))
 retry <- wb_session_run_op(p$session,b,'nativemixed::transform_graph',
   inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 wb_session_discard(retry$session)
}})
cases$manual_graph_not_a_staged_occurrence <- function() {
 graph <- wb_prim_graph(lapply(f$selected,function(id)list(node_id=id)),list(),list(),direction_mode='undirected')
 result <- wb_operation_pack_sdk_run(b,'nativemixed::transform_graph',list(source=graph))
 stopifnot(!result$ok,result$unchanged,grepl('GRAPH_SOURCE_AUTHORITY_REQUIRED',conditionMessage(result$error),fixed=TRUE))
}
cases$staged_reader_completion_and_lifetime <- function() {
 p <- wb_session_run_op(wb_session_new(),b,'nativemixed::matrix_to_graph',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 for(name in c('incomplete_graph','retired_graph')) {
   result <- wb_operation_pack_sdk_run(b,paste0('nativemixed::',name),
     list(source=wb_ref_run(p$run$run_id,'result')),session=p$session)
   stopifnot(!result$ok,result$unchanged,
     grepl(if(name=='incomplete_graph')'GRAPH_READER_INCOMPLETE' else 'GRAPH_READER_RETIRED',conditionMessage(result$error),fixed=TRUE))
 }
 wb_session_discard(p$session)
}
cases$staged_graph_to_table_only_retention <- function() {
 p <- wb_session_run_op(wb_session_new(),b,'nativemixed::matrix_to_graph',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 child <- wb_session_run_op(p$session,b,'nativemixed::staged_graph_to_table',
   inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 promoted <- wb_session_promote_current(b,child$session,outputs='summary')
 id <- promoted$promoted$artifact_id[promoted$promoted$run_id==child$run$run_id & promoted$promoted$output=='summary']
 stopifnot(length(id)==1L,wb_art_load(b,id)$table$nodes==as.character(length(f$selected)))
 wb_session_discard(child$session)
}
cases$relocated_recipient <- function() {
 audit <- wb_operation_pack_sdk_recipient(b,tempfile('staged_graph_recipient_'),'nativemixed::transform_graph')
 b <<- NULL
 report <- wb_bundle_validation_report(audit$path,level='recipient')
 stopifnot(report$ok,identical(report$pre_validation_fingerprint,report$post_validation_fingerprint))
}
report<-wb_operation_pack_sdk_cases(cases)
if(length(args)>=2L)saveRDS(report,args[[2L]])
if(!is.null(b))wb_close_bundle(b)
quit(status=if(report$qualified)0L else 1L)
