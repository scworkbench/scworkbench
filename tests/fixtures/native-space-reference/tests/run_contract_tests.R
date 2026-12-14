args<-commandArgs(TRUE);if(length(args)).libPaths(c(args[[1L]],.libPaths()))
library(scworkbench);wb_operation_pack_load('scwbNativeSpaceStaged')
fit_cells<-c('f3','f1','f2',paste0('f',4:65));query_cells<-c('q2','q1')
fit_labels<-c('PC3','PC1','PC2','PC5','PC4');query_labels<-c('Q3','Q1','Q2','Q5','Q4')
basis<-matrix(as.double(1:325),65,dimnames=list(fit_cells,fit_labels))
query_values<-matrix(as.double(101:110),2,dimnames=list(query_cells,query_labels))
setup<-function(two=FALSE){
 b<-wb_init_bundle(tempfile('space_reference_'));wb_define_cells(b,c(query_cells,fit_cells))
 wb_add_space(b,'basis',if(two)basis[,1:2]else basis)
 wb_add_space(b,'query',if(two)query_values[,1:2]else query_values)
 wb_add_space(b,'same_shape_other',if(two)basis[,1:2]+1000 else basis+1000)
 p<-wb_session_run_op(wb_session_new(),b,if(two)'nativespacefixture::shift_2d'else'nativespacefixture::shift_space',
  inputs=list(x=if(two)wb_prim_space_2d('basis')else wb_prim_space('basis'),target_id='retained_fit',delta=1,min_cells=1L))
 list(bundle=b,producer=p,two=two,expected=if(two)basis[,1:2]+1 else basis+1,
   query=if(two)query_values[,1:2]else query_values)
}
coords<-function(b,id){
 x<-wb_space(b,id)
 if(is.data.frame(x))x<-as.matrix(x[,setdiff(names(x),'cell_id'),drop=FALSE])
 attr(x,'scworkbench_payload_read')<-NULL;x
}
query_op<-function(two)if(two)'nativespacefixture::query_reference_2d'else'nativespacefixture::query_reference'
summary_op<-function(two)if(two)'nativespacefixture::reference_summary_2d'else'nativespacefixture::reference_summary'
space_ref<-function(id,two)if(two)wb_prim_space_2d(id)else wb_prim_space(id)
recipient_values<-function(b,operation,expected){
 recipient<-wb_operation_pack_sdk_recipient(b,tempfile('reference_values_recipient_'),operation)
 oracle<-tempfile('reference_values_',fileext='.rds');saveRDS(expected,oracle)
 script<-file.path(dirname(normalizePath(sub('^--file=','',commandArgs()[grepl('^--file=',commandArgs())][[1L]]))),'recipient_values.R')
 log<-tempfile('reference_values_',fileext='.log')
 status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(script),
  shQuote(recipient$path),shQuote(oracle),shQuote(operation)),stdout=log,stderr=log)
 if(status!=0L)stop(paste(readLines(log),collapse='\n'))
 TRUE
}
query_case<-function(two){function(){
 f<-setup(two);b<-f$bundle;p<-f$producer;on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 q<-wb_session_run_op(p$session,b,query_op(two),inputs=list(fit=wb_ref_run(p$run$run_id,'result'),
  query=space_ref('query',two),target_id='query_shifted',delta=1,min_cells=1L))
 actual<-coords(wb_session_view(q$session),'query_shifted');expected<-f$query+mean(f$expected)
 stopifnot(identical(as.numeric(actual),as.numeric(expected)),identical(rownames(actual),query_cells),identical(dim(actual),dim(expected)),
  identical(as.numeric(coords(wb_session_view(q$session),'retained_fit')),as.numeric(f$expected)))
 if(!two)stopifnot(identical(colnames(actual),query_labels),mean(f$expected)==164)
 dag<-wb_session_dag(q$session)
 stopifnot(any(dag$edges$from==paste0('run:',p$run$run_id)&dag$edges$to==paste0('run:',q$run$run_id)))
 # A typed reference reader observes the query output's intrinsic labels too;
 # wb_space's plotting-compatible2D data frame deliberately names them x/y.
 observed<-wb_session_run_op(q$session,b,summary_op(two),inputs=list(fit=wb_ref_run(q$run$run_id,'result'),delta=0,min_cells=1L))
 stopifnot(observed$run$outputs$result$table$rows==2L,
   observed$run$outputs$result$table$dimension_order==paste(if(two)c('x','y') else colnames(expected),collapse=','))
 promoted<-wb_session_promote_current(b,observed$session,outputs=list(
  wb_ref_run(p$run$run_id,'result'),wb_ref_run(q$run$run_id,'result'),wb_ref_run(observed$run$run_id,'result')))
 stopifnot(all(promoted$promoted$status%in%c('ok','skipped')))
 wb_session_discard(observed$session)
 stopifnot(identical(as.numeric(coords(b,'retained_fit')),as.numeric(f$expected)),
  identical(rownames(coords(b,'retained_fit')),fit_cells))
 fresh<-wb_session_run_op(wb_session_new(),b,query_op(two),inputs=list(fit=space_ref('retained_fit',two),
  query=space_ref('query',two),target_id='fresh_query',delta=1,min_cells=1L))
 stopifnot(identical(as.numeric(coords(wb_session_view(fresh$session),'fresh_query')),as.numeric(expected)))
 wb_session_promote_current(b,fresh$session,outputs='result');wb_session_discard(fresh$session)
 if (two) {
  colnames(f$expected) <- c("x","y")
  colnames(expected) <- c("x","y")
 }
 recipient_values(b,query_op(two),list(retained_fit=f$expected,query=f$query,
  query_shifted=expected,fresh_query=expected))
 TRUE
}}
cases<-list(reference_space_disjoint_query=query_case(FALSE),reference_2d_disjoint_query=query_case(TRUE))
cases$reference_noncell_table_chain<-function(){
 f<-setup();b<-f$bundle;p<-f$producer;on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 wb_session_promote_current(b,p$session,outputs='result');wb_session_discard(p$session)
 first<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::reference_summary',
  inputs=list(fit=wb_prim_space('retained_fit'),delta=0,min_cells=1L))
 x<-first$run$outputs$result$table
 stopifnot(x$rows==65L,x$dimensions==5L,x$value==53300,x$average==164,x$first_cell=='f3',x$dimension_order==paste(fit_labels,collapse=','))
 expired<-tryCatch(scwbNativeSpaceStaged::probe_expired_reference_reader(),error=identity)
 stopifnot(inherits(expired,'error'),identical(expired$code,'PRIMITIVE_READER_CLOSED'))
 child<-wb_session_run_op(first$session,b,'nativespacefixture::staged_table',inputs=list(x=wb_ref_run(first$run$run_id,'result'),delta=2,min_cells=1L))
 stopifnot(child$run$outputs$result$table$value==53302)
 promoted<-wb_session_promote_current(b,child$session,outputs='result')
 id<-promoted$promoted$artifact_id[promoted$promoted$run_id==child$run$run_id & promoted$promoted$output=='result']
 stopifnot(wb_art_load(b,id)$table$value==53302);wb_session_discard(child$session)
 fresh<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::reference_summary',inputs=list(fit=wb_prim_space('retained_fit'),delta=0,min_cells=1L))
 stopifnot(fresh$run$outputs$result$table$value==53300);wb_session_discard(fresh$session)
 for(selection in list(list(cell_ids=query_cells),list(cell_set='core'))){
  result<-wb_operation_pack_sdk_run(b,'nativespacefixture::reference_summary',
   c(list(fit=wb_prim_space('retained_fit'),delta=0,min_cells=1L),selection))
  stopifnot(!result$ok,result$unchanged,identical(result$error$code,'PRIMITIVE_CELL_SELECTION_FORBIDDEN'))
 }
 recipient_values(b,'nativespacefixture::reference_summary',list(retained_fit=f$expected))
 TRUE
}
cases$reference_stale_and_override_rejection<-function(){
 f<-setup();b<-f$bundle;p<-f$producer;on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 original<-p$run$outputs$result
 unbound<-wb_new_run(p$run$op_name,outputs=list(result=wb_prim_space('retained_fit')))
 unbound_session<-wb_session_add_run(p$session,unbound)
 missing<-wb_operation_pack_sdk_run(b,'nativespacefixture::reference_summary',
  list(fit=wb_ref_run(unbound$run_id,'result'),delta=0,min_cells=1L),session=unbound_session)
 stopifnot(!missing$ok,missing$unchanged,identical(missing$error$code,'PRIMITIVE_SOURCE_UNAVAILABLE'))
 wb_session_promote_current(b,p$session,outputs='result');wb_session_discard(p$session)
 wrong<-original;wrong$space_id<-'same_shape_other'
 result<-wb_operation_pack_sdk_run(b,'nativespacefixture::reference_summary',list(fit=wrong,delta=0,min_cells=1L))
 stopifnot(!result$ok,result$unchanged,identical(result$error$code,'PRIMITIVE_SOURCE_STALE'))
 override<-wb_operation_pack_sdk_run(b,'nativespacefixture::query_reference',list(fit=original,query=wb_prim_space('query'),
  target_id='bad_override',delta=1,attack='override',min_cells=1L))
 stopifnot(!override$ok,override$unchanged,identical(override$error$code,'PYBENCH_PROCESS_FAILED'),
  grepl('Native space reader accepts no selection overrides.',conditionMessage(override$error),fixed=TRUE))
 valid<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::reference_summary',inputs=list(fit=original,delta=0,min_cells=1L))
 stopifnot(valid$run$outputs$result$table$value==53300);wb_session_discard(valid$session)
 TRUE
}
cases$reference_publication_rollback_retry<-function(){
 f<-setup();b<-f$bundle;p<-f$producer;on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 wb_session_promote_current(b,p$session,outputs='result');wb_session_discard(p$session)
 for(point in c('before_publication','published')) {
  inputs<-list(fit=wb_prim_space('retained_fit'),query=wb_prim_space('query'),target_id=paste0('retry_',point),delta=1,min_cells=1L)
  failed<-wb_operation_pack_sdk_run(b,'nativespacefixture::query_reference',inputs,fault=point)
  stopifnot(!failed$ok,failed$unchanged)
  retry<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::query_reference',inputs=inputs)
  stopifnot(identical(as.numeric(coords(wb_session_view(retry$session),inputs$target_id)),as.numeric(f$query+164)),
    identical(as.numeric(coords(b,'retained_fit')),as.numeric(f$expected)))
  wb_session_discard(retry$session)
 }
 TRUE
}
report<-wb_operation_pack_sdk_cases(cases)
if(length(args)>=2L)saveRDS(report,args[[2L]])
quit(status=if(report$qualified)0L else 1L)
