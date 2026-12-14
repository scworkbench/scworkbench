a<-commandArgs(TRUE);if(length(a)).libPaths(c(a[[1L]],.libPaths()));library(scworkbench);wb_operation_pack_load('scwbNativeMatrixFixture')
wanted<-c('f3','f4');selected<-c('c1','c2','c3')
expected<-matrix(c(1,.5,3,2.5,4,3.5),2,dimnames=list(wanted,selected))
with_fixture<-function(code,layout='single'){
 f<-wb_operation_pack_sdk_matrix_fixture(tempfile('declared_subset_'),layout)
 on.exit(try(wb_close_bundle(f$bundle),silent=TRUE),add=TRUE);code(f);TRUE
}
inputs<-function(f,id,matrix='source',mode='stream',features=wanted,fault='none')list(
 matrix=matrix,features=features,output_matrix_id=id,cell_set=f$cell_set,min_cells=1L,chunk_size=2L,output_mode=mode,test_fault=fault)
run<-function(f,id,matrix='source',mode='stream',features=wanted,session=wb_session_new())
 wb_session_run_op(session,f$bundle,'nativematrixfixture::subset_matrix_only',inputs=inputs(f,id,matrix,mode,features))
check<-function(b,id,values){stopifnot(identical(as.matrix(wb_slice(b,id)),values));TRUE}
cases<-list()
cases$ordered_subset_owned_stream_and_layouts<-function(){
 for(layout in c('single','fragmented'))with_fixture(function(f){
  stopifnot(identical(f$selected,selected))
  original<-as.matrix(wb_slice(f$bundle,'source'))
  # Current inputs are registered. Both owned and streamed output are supported.
  rejected <- wb_operation_pack_sdk_run(f$bundle,"nativematrixfixture::subset_matrix_only",
    inputs(f,"unregistered",wb_prim_matrix_values(f$values)))
  stopifnot(!rejected$ok,rejected$unchanged,rejected$error$code=="PRIMITIVE_SOURCE_UNAVAILABLE")
  wb_attach_matrix(f$bundle,"attached",f$values,feature_type="feature")
  for(input in c("source","attached"))for(mode in c("stream","owned")){
   id <- paste("selected",input,mode,sep="_")
   r <- run(f,id,input,mode)
   check(wb_session_view(r$session),id,expected)
   p<-wb_session_promote_current(f$bundle,r$session,outputs='matrix')
   stopifnot(all(p$promoted$status=='ok'),all(is.na(p$promoted$artifact_id)),nrow(wb_art_list(f$bundle))==0L,
    identical(wb_matrix_info(f$bundle,id)$layer[[1L]],'fixture_continuous'))
   wb_session_discard(r$session);check(f$bundle,id,expected);check(f$bundle,'source',original)
  }
 },layout)
 TRUE
}
cases$staged_subsets_fresh_reuse_and_old5_consumer<-function()with_fixture(function(f){
 first<-run(f,'first_subset')
 child<-run(f,'child_subset',wb_ref_run(first$run$run_id,'matrix'),features='f4',session=first$session)
 child_expected<-matrix(c(-.375,.125,.375),1,dimnames=list('f4',selected))
 check(wb_session_view(child$session),'child_subset',child_expected)
 dag<-wb_session_dag(child$session)
 stopifnot(any(dag$edges$from==paste0('run:',first$run$run_id)&dag$edges$to==paste0('run:',child$run$run_id)))
 p<-wb_session_promote_current(f$bundle,child$session,outputs='matrix');wb_session_discard(child$session)
 stopifnot(all(is.na(p$promoted$artifact_id)),nrow(wb_art_list(f$bundle))==0L)
 check(f$bundle,'first_subset',expected);check(f$bundle,'child_subset',child_expected)
 fresh<-run(f,'fresh_subset','child_subset',features='f4')
 fresh_expected<-matrix(c(-.59375,-.46875,-.40625),1,dimnames=list('f4',selected))
 check(wb_session_view(fresh$session),'fresh_subset',fresh_expected)
 old<-wb_session_run_op(fresh$session,f$bundle,'nativematrixfixture::matrix_only',inputs=list(
  matrix=wb_ref_run(fresh$run$run_id,'matrix'),output_matrix_id='old5_child',cell_set=f$cell_set,min_cells=1L,chunk_size=2L))
 check(wb_session_view(old$session),'old5_child',matrix(c(-.6484375,-.6171875,-.6015625),1,dimnames=list('f4',selected)))
 wb_session_promote_current(f$bundle,old$session,outputs='matrix');wb_session_discard(old$session)
})
cases$selection_and_io_rejections<-function()with_fixture(function(f){
 bad<-list(NULL,character(),NA_character_,c('f3','f3'),c('f3','absent'),list('f3',2))
 for(i in seq_along(bad)){
  x<-inputs(f,paste0('bad_selection_',i));x$features<-bad[[i]]
  r<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::subset_matrix_only',x)
  stopifnot(!r$ok,r$unchanged)
 }
 faults<-c('incomplete','skip_read','repeat_read','overread','reverse_read','reverse_features','reverse_cells',
  'foreign_cells','wrong_shape','na','nan','inf','repeat_block','after_first_block','wrong_layer',
  'foreign_features_read','duplicate_features_read','missing_features_read','extra_read',
  'foreign_features_write','duplicate_features_write','missing_features_write','extra_block')
 for(fault in faults){
  r<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::subset_matrix_only',inputs(f,paste0('bad_',fault),fault=fault))
  stopifnot(!r$ok,r$unchanged)
 }
 good<-run(f,'good_after_rejection');check(wb_session_view(good$session),'good_after_rejection',expected)
 wb_session_promote_current(f$bundle,good$session,outputs='matrix');wb_session_discard(good$session)
 conflict<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::subset_matrix_only',inputs(f,'good_after_rejection'))
 stopifnot(!conflict$ok,conflict$unchanged)
})
cases$publication_and_promotion_rollback_retry<-function()with_fixture(function(f){
 for(point in c('before_publication','published')){
  x<-inputs(f,paste0('retry_',point))
  bad<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::subset_matrix_only',x,fault=point)
  stopifnot(!bad$ok,bad$unchanged)
  r<-run(f,x$output_matrix_id);check(wb_session_view(r$session),x$output_matrix_id,expected)
  wb_session_promote_current(f$bundle,r$session,outputs='matrix');wb_session_discard(r$session)
 }
 r<-run(f,'promotion_retry');before<-wb_operation_pack_sdk_state(f$bundle)
 previous<-options(scworkbench.promotion_transaction_test_hook=function(event,...){
  if(event=='after_payload_move_before_database_commit')stop('Actual subset promotion publication failure.')
 });on.exit(options(previous),add=TRUE)
 failed<-tryCatch(wb_session_promote_current(f$bundle,r$session,outputs='matrix'),error=identity)
 options(previous)
 stopifnot(inherits(failed,'error'),grepl('Actual subset promotion publication failure.',conditionMessage(failed),fixed=TRUE),
  identical(before,wb_operation_pack_sdk_state(f$bundle)))
 wb_session_promote_current(f$bundle,r$session,outputs='matrix');wb_session_discard(r$session)
 check(f$bundle,'promotion_retry',expected)
})
cases$relocated_pack_free_exact_subset_inspection<-function()with_fixture(function(f){
 values<-list(source=f$values)
 for(mode in c('stream','owned')){
  id<-paste0('recipient_',mode);r<-run(f,id,mode=mode)
  wb_session_promote_current(f$bundle,r$session,outputs='matrix');wb_session_discard(r$session);values[[id]]<-expected
 }
 received<-wb_operation_pack_sdk_recipient(f$bundle,tempfile('matrix_subset_recipient_'),'nativematrixfixture::subset_matrix_only')
 oracle<-tempfile(fileext='.rds');saveRDS(values,oracle);log<-tempfile(fileext='.log')
 status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(normalizePath('tests/inspect_recipient.R')),
  shQuote(received$path),shQuote(oracle)),env=paste0('R_LIBS=',shQuote(paste(unique(c(dirname(find.package('scworkbench')),.Library.site,.Library)),collapse=.Platform$path.sep))),stdout=log,stderr=log)
 cat(paste(readLines(log,warn=FALSE),collapse='\n'),'\n');stopifnot(status==0L)
})
r<-wb_operation_pack_sdk_cases(cases);if(length(a)>=2L)saveRDS(r,a[[2L]]);quit(status=if(r$qualified)0L else 1L)
