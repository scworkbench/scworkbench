args<-commandArgs(TRUE)
if(length(args)).libPaths(c(args[[1]],.libPaths()))
library(scworkbench)
wb_operation_pack_load('scwbNativeSpaceStaged')
cells<-c('c3','c1','c2');values<-matrix(as.double(1:15),3,dimnames=list(cells,c('PC3','PC1','PC2','PC5','PC4')))
spaces<-setNames(lapply(c('shift_space','project_2d','shift_2d'),function(name)function(){
 root<-tempfile(name);b<-wb_init_bundle(root);on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 wb_define_cells(b,cells);wb_add_space(b,'basis',if(name=='shift_2d')values[,1:2] else values)
 kind<-if(name=='shift_2d')wb_prim_space_2d('basis') else wb_prim_space('basis')
 op<-paste0('nativespacefixture::',name)
 first<-wb_operation_pack_sdk_run(b,op,list(x=kind,target_id='answer',delta=1,min_cells=1L));wb_operation_pack_sdk_assert(first)
 expected<-if(name=='shift_space')values+1 else values[,1:2]+1
 # The result is a registered core handle; staged coordinates live in its getter.
 stage<-wb_session_view(first$result$session)
 actual<-wb_space(stage,'answer');if(is.data.frame(actual))actual<-as.matrix(actual[,-1,drop=FALSE])
 stopifnot(identical(as.numeric(actual),as.numeric(expected)),identical(dim(actual),dim(expected)))
 reuse_op<-if(name=='project_2d')'nativespacefixture::shift_2d' else op
 unbound<-wb_new_run(first$result$run$op_name,outputs=list(result=if(name=='shift_space')wb_prim_space('answer') else wb_prim_space_2d('answer')))
 unbound_session<-wb_session_add_run(first$result$session,unbound)
 rejected_binding<-tryCatch(wb_session_run_op(unbound_session,b,reuse_op,inputs=list(x=wb_ref_run(unbound$run_id,'result'),target_id='unbound_copy',delta=0,min_cells=1L)),error=identity)
 stopifnot(inherits(rejected_binding,'error'),identical(rejected_binding$code,'PRIMITIVE_SOURCE_UNAVAILABLE'))

 child<-wb_session_run_op(first$result$session,b,reuse_op,inputs=list(x=wb_ref_run(first$result$run$run_id,'result'),target_id='answer2',delta=0,min_cells=1L))
 p<-wb_session_promote_current(b,child$session,outputs='result');stopifnot(all(p$promoted$status %in% c('ok','skipped')),all(p$promoted$status[p$promoted$run_id==child$run$run_id & p$promoted$output=='result']=='ok'),all(is.na(p$promoted$artifact_id)))
 wb_session_discard(child$session)
 fresh<-wb_operation_pack_sdk_run(b,reuse_op,list(x=if(name=='shift_space')wb_prim_space('answer2') else wb_prim_space_2d('answer2'),target_id='answer3',delta=0,min_cells=1L));wb_operation_pack_sdk_assert(fresh);wb_session_discard(fresh$result$session)
 for(fault in c('before_publication','published')){
  negative<-wb_operation_pack_sdk_run(b,op,list(x=kind,target_id='faulted',delta=1,min_cells=1L),fault=fault)
  stopifnot(!negative$ok,negative$unchanged)
 }
 negative<-wb_operation_pack_sdk_run(b,op,list(x=kind,target_id='basis',delta=1,min_cells=1L));stopifnot(!negative$ok,negative$unchanged)
 for(attack in c('nonfinite','wrong_cells','wrong_dims','source_id')){
  negative<-wb_operation_pack_sdk_run(b,op,list(x=kind,target_id='bad_axis',delta=1,attack=attack,min_cells=1L))
  stopifnot(!negative$ok,negative$unchanged)
 }

 wb_operation_pack_sdk_recipient(b,tempfile('native_space_recipient_'),op)
 TRUE
}),c('shift_space','project_2d','shift_2d'))
cases<-c(spaces,list(staged_table=function(){
 b<-wb_init_bundle(tempfile('native_staged_table_'));on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 x<-wb_prim_obs_table(data.frame(group=c('b','a'),value=c(2,4)),'native_public','group')
 p<-wb_operation_pack_sdk_run(b,'nativespacefixture::produce_table',list(x=x,delta=1,min_cells=1L));wb_operation_pack_sdk_assert(p)
 rejected<-try(wb_session_run_op(p$result$session,b,'nativespacefixture::strict_table',inputs=list(x=wb_ref_run(p$result$run$run_id,'result'),delta=1,min_cells=1L)),silent=TRUE);stopifnot(inherits(rejected,'try-error'))
 child<-wb_session_run_op(p$result$session,b,'nativespacefixture::staged_table',inputs=list(x=wb_ref_run(p$result$run$run_id,'result'),delta=1,min_cells=1L))
 stopifnot(identical(child$run$outputs$result$table$value,c(4,6)))
 manual<-wb_new_run(p$result$run$op_name,inputs=list(),params=list(),outputs=list(result=p$result$run$outputs$result))
 manual_session<-wb_session_add_run(child$session,manual)
 rejected<-tryCatch(wb_session_run_op(manual_session,b,'nativespacefixture::staged_table',inputs=list(x=wb_ref_run(manual$run_id,'result'),delta=0,min_cells=1L)),error=identity)
 stopifnot(inherits(rejected,'error'),identical(rejected$code,'PYBENCH_INPUT_IDENTITY_MISMATCH'))

 promoted<-wb_session_promote_current(b,child$session,outputs='result');id<-promoted$promoted$artifact_id[promoted$promoted$output=='result'];wb_session_discard(child$session)
 retained<-wb_operation_pack_sdk_run(b,'nativespacefixture::staged_table',list(x=wb_ref_artifact(id,'result'),delta=0,min_cells=1L));wb_operation_pack_sdk_assert(retained);wb_session_discard(retained$result$session)
 unavailable<-wb_operation_pack_sdk_run(b,'nativespacefixture::staged_table',list(x=x,delta=0,min_cells=1L));stopifnot(!unavailable$ok,unavailable$unchanged)
 wb_operation_pack_sdk_recipient(b,tempfile('native_staged_recipient_'),'nativespacefixture::staged_table')
 TRUE
}))
cases$staged_feature_siblings<-function(){
 b<-wb_init_bundle(tempfile('native_features_'));on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 x<-wb_prim_feature_table(data.frame(feature_id=c('f3','f1'),value=c(2,4)),'native_features')
 first<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::produce_features',inputs=list(x=x,delta=1,min_cells=1L))
 second<-wb_session_run_op(first$session,b,'nativespacefixture::produce_features',inputs=list(x=x,delta=1,min_cells=1L))
 mismatch<-try(wb_session_run_op(second$session,b,'nativespacefixture::combine_features',inputs=list(features=wb_ref_run(first$run$run_id,'features'),summary=wb_ref_run(second$run$run_id,'summary'),delta=1,min_cells=1L)),silent=TRUE)
 stopifnot(inherits(mismatch,'try-error'))
 combined<-wb_session_run_op(second$session,b,'nativespacefixture::combine_features',inputs=list(features=wb_ref_run(first$run$run_id,'features'),summary=wb_ref_run(first$run$run_id,'summary'),delta=1,min_cells=1L))
 stopifnot(identical(combined$run$outputs$result$table$feature_id,c('f3','f1')),identical(combined$run$outputs$result$table$value,c(11,13)))
 p<-wb_session_promote_current(b,combined$session,outputs='result')
 id<-p$promoted$artifact_id[p$promoted$run_id==combined$run$run_id & p$promoted$output=='result']
 stopifnot(identical(wb_art_load(b,id)$table$value,c(11,13)))
 wb_session_discard(combined$session)
 wb_operation_pack_sdk_recipient(b,tempfile('native_features_recipient_'),'nativespacefixture::combine_features')
 TRUE
}
report<-wb_operation_pack_sdk_cases(cases)
if(length(args)>=2)saveRDS(report,args[[2]])
quit(status=if(report$qualified)0L else 1L)
