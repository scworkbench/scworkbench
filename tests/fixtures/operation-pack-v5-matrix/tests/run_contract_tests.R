args<-commandArgs(TRUE)
if(length(args)) .libPaths(c(args[[1]],.libPaths()))
library(scworkbench)
source(file.path('tests','oracle_fixtures.R'))
f<-decoupling_oracle_fixtures()$matrix
wb_operation_pack_load('scwbNativeMatrixFixture')
fixture<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_matrix_contract_'))
b<-fixture$bundle
run<-function(target,matrix='source',session=wb_session_new(),mode='stream')
 wb_session_run_op(session,b,'nativematrixfixture::transform',inputs=list(matrix=matrix,
  output_matrix_id=target,cell_set=fixture$cell_set,min_cells=1L,chunk_size=2L,output_mode=mode))
expected<-list(source=f$input)
cases<-list()
cases$C_selected_owned_and_streamed <- function() {
 stopifnot(identical(fixture$values,f$input),identical(fixture$selected,f$selected_cells))
 for(input in c('backed','owned')) for(mode in c('stream','owned')) {
  target<-paste('c',input,mode,sep='_')
  value<-if(input=='backed')'source' else wb_prim_matrix_values(f$input)
  r<-run(target,value,mode=mode)
  stopifnot(identical(as.matrix(wb_slice(r$session$staging_bundle,target)),f$selected_expected))
  if(input=='owned') {
   reference<-r$run$inputs$user_inputs$matrix
   stopifnot(reference$ref_type=='native_intake',is.null(reference$values),
    identical(as.matrix(wb_slice(r$session$staging_bundle,reference)),f$input[,f$selected_cells,drop=FALSE]))
  }
  wb_session_promote_current(b,r$session,outputs='summary')
  stopifnot(identical(as.matrix(wb_slice(b,target)),f$selected_expected),
   identical(wb_matrix_info(b,target)$layer[[1]],'fixture_continuous'))
  invisible(wb_session_discard(r$session))
  expected[[target]]<<-f$selected_expected
 }
}
cases$D_cross_physical_boundary <- function() {
 other<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_fragmented_contract_'),layout='fragmented')
 on.exit({try(wb_close_bundle(other$bundle),silent=TRUE);unlink(other$bundle$dir,recursive=TRUE)},add=TRUE)
 stopifnot(nrow(wb_matrix_fragments(other$bundle,'source'))==2L,
  identical(as.matrix(wb_slice(other$bundle,'source')),f$input))
 r<-wb_session_run_op(wb_session_new(),other$bundle,'nativematrixfixture::transform',inputs=list(
  matrix='source',output_matrix_id='crossing',cell_set=other$cell_set,min_cells=1L,chunk_size=2L))
 stopifnot(identical(as.matrix(wb_slice(r$session$staging_bundle,'crossing')),f$selected_expected))
 wb_session_promote_current(other$bundle,r$session,outputs='summary')
 stopifnot(identical(as.matrix(wb_slice(other$bundle,'crossing')),f$selected_expected),
  wb_finalize_recipient_bundle(other$bundle)$ready)
 invisible(wb_session_discard(r$session))
}
cases$E_chain_same_ground_and_native_input_refs <- function() {
 first<-run('chain_first')
 second<-run('chain_second',wb_ref_run(first$run$run_id,'matrix'),first$session)
 stopifnot(first$run$run_id %in% second$run$inputs$parents,
  identical(as.matrix(wb_slice(second$session$staging_bundle,'chain_second')),f$selected_expected*.25-.5))
 wb_session_promote_current(b,second$session,outputs='summary');invisible(wb_session_discard(second$session))
 third<-run('chain_third','chain_second')
 stopifnot(identical(as.matrix(wb_slice(third$session$staging_bundle,'chain_third')),(f$selected_expected*.25-.5)*.25-.5))
 wb_session_promote_current(b,third$session,outputs='summary');invisible(wb_session_discard(third$session))
 expected$chain_first<<-f$selected_expected;expected$chain_second<<-f$selected_expected*.25-.5
 expected$chain_third<<-(f$selected_expected*.25-.5)*.25-.5
 sources<-list()
 for(i in 1:3) {
  target<-paste0('same_ground_',i);r<-run(target)
  sources[[i]]<-r$run$inputs$primitive_input_references$matrix$source
  wb_session_promote_current(b,r$session,outputs='summary');invisible(wb_session_discard(r$session))
  expected[[target]]<<-f$selected_expected
 }
 stopifnot(identical(sources[[1]],sources[[2]]),identical(sources[[2]],sources[[3]]))
 first<-run('intake_first',wb_prim_matrix_values(f$input))
 reference<-first$run$inputs$user_inputs$matrix
 second<-run('intake_second',reference,first$session)
 stopifnot(first$run$run_id %in% second$run$inputs$parents)
 session_dag<-wb_session_dag(second$session)
 stopifnot(any(session_dag$edges$from==paste0('run:',first$run$run_id) &
  session_dag$edges$to==paste0('run:',second$run$run_id) &
  session_dag$edges$edge_type=='input_scope_ref'),
  !any(session_dag$edges$from==session_dag$edges$to & session_dag$edges$edge_type=='input_scope_ref'))
 wb_session_promote_current(b,second$session,outputs='summary');invisible(wb_session_discard(second$session))
 third<-run('intake_third',reference)
 stopifnot(identical(as.matrix(wb_slice(third$session$staging_bundle,'intake_third')),f$selected_expected),
  identical(as.matrix(wb_slice(b,reference)),f$input[,f$selected_cells,drop=FALSE]))
 wb_session_promote_current(b,third$session,outputs='summary');invisible(wb_session_discard(third$session))
 dag<-wb_prov_bundle_dag(b)
 for(child in c(second$run$run_id,third$run$run_id)) stopifnot(any(
  dag$edges$from==paste0('run:',first$run$run_id) &
  dag$edges$to==paste0('run:',child) & dag$edges$edge_type=='input_scope_ref' &
  dag$edges$label=='input:matrix'))
 for(target in c('intake_first','intake_second','intake_third')) expected[[target]]<<-f$selected_expected
}
cases$matrix_only_owned_stream_retention_reuse_recipient <- function() {
 bare<-wb_operation_pack_sdk_matrix_fixture(tempfile('matrix_only_contract_'))
 on.exit({try(wb_close_bundle(bare$bundle),silent=TRUE);unlink(bare$bundle$dir,recursive=TRUE)},add=TRUE)
 result_values<-list(source=f$input)
 invoke<-function(target,matrix='source',mode='stream',session=wb_session_new())
  wb_session_run_op(session,bare$bundle,'nativematrixfixture::matrix_only',inputs=list(
   matrix=matrix,output_matrix_id=target,output_mode=mode,cell_set=bare$cell_set,
   min_cells=1L,chunk_size=2L))
 stopifnot(identical(names(wb_op_interface('nativematrixfixture::matrix_only')$produces),'matrix'),
  wb_op_interface('nativematrixfixture::matrix_only')$produces$matrix$promotable_directly,
  wb_op_interface('nativematrixfixture::matrix_only')$produces$matrix$durability_role=='direct_materialization')
 for(input in c('backed','owned')) for(mode in c('stream','owned')) {
  target<-paste('only',input,mode,sep='_')
  r<-invoke(target,if(input=='backed') 'source' else wb_prim_matrix_values(f$input),mode)
  stopifnot(identical(names(r$run$outputs),'matrix'),
   identical(as.matrix(wb_slice(wb_session_view(r$session),target)),f$selected_expected))
  promoted<-wb_session_promote_current(bare$bundle,r$session,outputs='matrix')
  stopifnot(all(promoted$promoted$status=='ok'),all(is.na(promoted$promoted$artifact_id)),
   nrow(wb_art_list(bare$bundle))==0L,
   all(wb_prov_list_heads(bare$bundle)$n_artifacts==0L),
   identical(as.matrix(wb_slice(bare$bundle,target)),f$selected_expected))
  invisible(wb_session_discard(r$session));result_values[[target]]<-f$selected_expected
 }
 first<-invoke('only_chain_first')
 second<-invoke('only_chain_second',wb_ref_run(first$run$run_id,'matrix'),session=first$session)
 stopifnot(first$run$run_id %in% second$run$inputs$parents)
 wb_session_promote_current(bare$bundle,second$session,outputs='matrix')
 invisible(wb_session_discard(second$session))
 third<-invoke('only_fresh','only_chain_second')
 wb_session_promote_current(bare$bundle,third$session)
 invisible(wb_session_discard(third$session))
 result_values$only_chain_first<-f$selected_expected
 result_values$only_chain_second<-f$selected_expected*.25-.5
 result_values$only_fresh<-(f$selected_expected*.25-.5)*.25-.5
 received<-wb_operation_pack_sdk_recipient(bare$bundle,tempfile('matrix_only_recipient_'),
  'nativematrixfixture::matrix_only')
 expected_file<-tempfile(fileext='.rds');saveRDS(result_values,expected_file)
 log<-tempfile(fileext='.log')
 status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',
  shQuote(normalizePath('tests/inspect_recipient.R')),shQuote(received$path),shQuote(expected_file)),
  env=paste0('R_LIBS=',shQuote(paste(unique(c(dirname(find.package('scworkbench')),.Library.site,.Library)),collapse=.Platform$path.sep))),stdout=log,stderr=log)
 cat(paste(readLines(log,warn=FALSE),collapse='\n'),'\n');stopifnot(status==0L)
}
cases$F_fresh_pack_free_read_only_recipient <- function() {
 path<-tempfile('native_matrix_recipient_')
 received<-wb_operation_pack_sdk_recipient(b,path,'nativematrixfixture::transform')
 reference_values<-tempfile(fileext='.rds');saveRDS(expected,reference_values)
 log<-tempfile(fileext='.log')
 status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',
  shQuote(normalizePath('tests/inspect_recipient.R')),shQuote(received$path),shQuote(reference_values)),
  env=paste0('R_LIBS=',shQuote(paste(unique(c(dirname(find.package('scworkbench')),.Library.site,.Library)),collapse=.Platform$path.sep))),stdout=log,stderr=log)
 cat(paste(readLines(log,warn=FALSE),collapse='\n'),'\n')
 stopifnot(status==0L)
}
report<-wb_operation_pack_sdk_cases(cases)
try(wb_close_bundle(b),silent=TRUE)
if(length(args)>=2L) saveRDS(report,args[[2]])
print(report)
quit(status=if(isTRUE(report$qualified))0L else 1L)
