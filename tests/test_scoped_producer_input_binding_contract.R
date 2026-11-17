.scoped_binding_fixture_library <- local({
 cached<-NULL
 function(){
  if(!is.null(cached))return(cached)
  root<-normalizePath(Sys.getenv('SCWORKBENCH_SOURCE_ROOT',unset='.'))
  lib<-tempfile('producer-space-library-');dir.create(lib);log<-tempfile(fileext='.log')
  status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
   shQuote(file.path(root,'tests/fixtures/current-producer-space-binding'))),
   env=paste0('R_LIBS=',shQuote(paste(.libPaths(),collapse=.Platform$path.sep))),stdout=log,stderr=log)
  if(status!=0L)stop(paste(readLines(log),collapse='\n'))
  cached<<-lib;lib
 }
})
.scoped_binding_case <- function(){
 wb_operation_pack_load('scwbProducerSpaceTest',lib.loc=.scoped_binding_fixture_library())
 root<-tempfile('scoped-input-binding-');b<-wb_init_bundle(root)
 cells<-c('c4','c2','c1','c3');wb_define_cells(b,cells)
 x<-matrix(as.double(1:12),4L,dimnames=list(cells,c('axis3','axis1','axis2')))
 wb_add_space(b,'F',x);wb_add_space(b,'other',x)
 h<-wb_session_run_op(wb_session_new(),b,'producerspacetest::emit',inputs=list(reference_space='F',min_cells=1L))
 list(root=root,bundle=b,h=h,values=x)
}
.scoped_binding_inspect <- function(f,model=wb_ref_run(f$h$run$run_id,'artifact'),
 session=f$h$session,space='F',operation='inspect')
 wb_session_run_op(session,f$bundle,paste0('producerspacetest::',operation),
 inputs=list(artifact=model,reference_space=space,min_cells=1L))
.scoped_binding_close <- function(f,session=f$h$session){
 try(wb_session_discard(session),silent=TRUE);try(wb_close_bundle(f$bundle),silent=TRUE)
 unlink(f$root,recursive=TRUE)
}
.scoped_binding_error <- function(expr){
 error<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(error,'error'));error
}

test_scoped_producer_input_binding_lifecycle <- function(){
 f<-.scoped_binding_case();current<-f$h$session
 on.exit(.scoped_binding_close(f,current))
 r<-.scoped_binding_inspect(f);current<-r$session
 grant<-r$run$outputs$observation$meta$binding
 stopifnot(identical(grant$consumed_input$space_id,'F'),
   identical(grant$consumed_input$content_identity,grant$reference_space$content_identity),
   identical(grant$reference_space$dimension_labels,colnames(f$values)),
   is.null(grant$artifact$artifact_id),is.null(grant$artifact$producer_occurrence$snapshot_id),
   !is.null(grant$artifact$producer_occurrence$session_id),
   identical(grant$consumed_input$native_input_record_identity$scheme,"scworkbench.operation_pack.native_consumed_input.v1"),
   !any(c("input_descriptor_identity","dimension_order_identity")%in%names(grant$consumed_input)),
   !is.null(grant$reference_space$input_descriptor_identity),
   !any(c('ledger','path','bundle','input_map')%in%names(grant)))
 selectors<-list(wb_ref_run(f$h$run$run_id,'artifact'),wb_ref_run(r$run$run_id,'observation'))
 before<-wb_operation_pack_sdk_state(f$bundle)
 opts<-options(scworkbench.promotion_transaction_test_hook=function(event,...){
  if(event=='after_payload_move_before_database_commit')stop('SCOPED_BINDING_ROLLBACK')})
 e<-tryCatch(wb_session_promote_current(f$bundle,current,outputs=selectors),error=identity,finally=options(opts))
 stopifnot(inherits(e,'error'),grepl('SCOPED_BINDING_ROLLBACK',conditionMessage(e),fixed=TRUE),
   identical(before,wb_operation_pack_sdk_state(f$bundle)))
 kept<-wb_session_promote_current(f$bundle,current,outputs=selectors)
 id<-kept$promoted$artifact_id[kept$promoted$run_id==f$h$run$run_id & kept$promoted$output=='artifact']
 stopifnot(length(id)==1L);invisible(wb_session_discard(current));current<-NULL
 stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready);wb_close_bundle(f$bundle)
 moved<-paste0(f$root,'-moved');stopifnot(file.rename(f$root,moved));f$root<-moved
 f$bundle<-wb_open_bundle(moved,read_only=TRUE);stopifnot(wb_art_load(f$bundle,id)$table$total==sum(f$values))
 wb_close_bundle(f$bundle);f$bundle<-wb_open_bundle(moved)
 r<-.scoped_binding_inspect(f,wb_ref_artifact(id,'artifact'),wb_session_new());current<-r$session
 retained<-r$run$outputs$observation$meta$binding
 stopifnot(identical(retained$artifact$artifact_id,id),!is.null(retained$source_snapshot_id),
   is.null(retained$artifact$producer_occurrence$session_id),
   identical(retained$consumed_input$content_identity,grant$consumed_input$content_identity),
   identical(retained$reference_space$dimension_order_identity,grant$reference_space$dimension_order_identity))
 TRUE
}

test_scoped_producer_input_binding_declarations_and_sources <- function(){
 root<-normalizePath(Sys.getenv('SCWORKBENCH_SOURCE_ROOT',unset='.'))
 manifest<-jsonlite::read_json(file.path(root,'tests/fixtures/current-producer-space-binding/inst/scworkbench/operation-pack.json'))
 for(fault in c('absent_artifact','space_as_artifact','nonreference_space','duplicate_reader')){
  bad<-manifest
  if(fault=='absent_artifact')bad$operations[[2]]$producer_lineage_reads[[1]]$artifact_input<-'absent'
  if(fault=='space_as_artifact')bad$operations[[2]]$producer_lineage_reads[[1]]$artifact_input<-'reference_space'
  if(fault=='nonreference_space')bad$operations[[2]]$inputs[[2]]$participation<-'selected'
  if(fault=='duplicate_reader')bad$operations[[2]]$producer_lineage_reads[[2]]<-bad$operations[[2]]$producer_lineage_reads[[1]]
  .scoped_binding_error(.wb_pack_normalize(bad))
 }
 f<-.scoped_binding_case();on.exit(.scoped_binding_close(f))
 for(args in list(list(space='other'),list(operation='wrong_slot'),
  list(model=wb_prim_obs_table(f$h$run$outputs$artifact$table,'producer_space_evidence','generic')))){
  result<-wb_operation_pack_sdk_run(f$bundle,paste0('producerspacetest::',args$operation%||%'inspect'),
   list(artifact=args$model%||%wb_ref_run(f$h$run$run_id,'artifact'),reference_space=args$space%||%'F',min_cells=1L),
   session=f$h$session)
  stopifnot(!result$ok,result$unchanged,result$staging_unchanged)
 }
 stopifnot(identical(.scoped_binding_inspect(f)$run$outputs$observation$table$total,sum(f$values)))
 TRUE
}

.scoped_binding_payload_edit <- function(view,space_id,permute=FALSE){
 row<-.wb_space_payload_registry_row(view,space_id);path<-file.path(view$dir,row$path[[1]])
 target<-Sys.readlink(path);mtime<-file.info(path)$mtime;backup<-tempfile(fileext='.h5')
 stopifnot(file.copy(path,backup))
 if(nzchar(target))stopifnot(unlink(path)==0L,file.copy(backup,path))
 values<-rhdf5::h5read(path,'coordinates')
 if(permute)values<-values[,rev(seq_len(ncol(values))),drop=FALSE] else values[1,1]<-values[1,1]+1
 rhdf5::h5write(values,path,'coordinates')
 function(){
  if(nzchar(target)){unlink(path);stopifnot(file.symlink(target,path))}
  else{stopifnot(file.copy(backup,path,overwrite=TRUE));Sys.setFileTime(path,mtime)}
  unlink(backup)
 }
}

test_scoped_producer_input_binding_replacement_and_closure <- function(){
 f<-.scoped_binding_case();on.exit(.scoped_binding_close(f));view<-wb_session_view(f$h$session)
 # Valid new registered payload under the SAME ID must not satisfy old producer input.
 for(permute in c(FALSE,TRUE))local({
  row<-.wb_space_payload_registry_row(view,'F');restore<-.scoped_binding_payload_edit(view,'F',permute)
  path<-file.path(view$dir,row$path[[1]])
  digest<-.wb_prov_sha256_file(path)
  DBI::dbExecute(view$con,"UPDATE space_payloads SET content_sha256=? WHERE space_id='F';",params=list(digest))
  on.exit({DBI::dbExecute(view$con,"UPDATE space_payloads SET content_sha256=? WHERE space_id='F';",params=list(row$content_sha256[[1]]));restore()})
  e<-.scoped_binding_error(.scoped_binding_inspect(f));stopifnot(grepl('consumed-space content differs',conditionMessage(e),fixed=TRUE))
 })
 call<-.wb_pack_call_path(view,f$h$run$run_id)
 for(name in c('artifact','sibling'))local({
  path<-file.path(call,'outputs',name,'payload.rds');held<-paste0(path,'.held');stopifnot(file.rename(path,held))
  on.exit(stopifnot(file.rename(held,path)))
  result<-wb_operation_pack_sdk_run(f$bundle,'producerspacetest::inspect',
   list(artifact=wb_ref_run(f$h$run$run_id,'artifact'),reference_space='F',min_cells=1L),session=f$h$session)
  stopifnot(!result$ok,result$unchanged,result$staging_unchanged)
 })
 stopifnot(.scoped_binding_inspect(f)$run$outputs$observation$table$total==sum(f$values))
 TRUE
}

test_scoped_producer_input_binding_publication_recheck <- function(){
 f<-.scoped_binding_case();on.exit(.scoped_binding_close(f));view<-wb_session_view(f$h$session)
 before<-wb_operation_pack_sdk_state(f$bundle);restore<-NULL;seen<-FALSE
 # 'audited' is immediately before the existing final source-current check;
 # 'before_publication' is after that check, immediately before atomic rename.
 opts<-options(scworkbench.operation_pack_v2_test_hook=function(event,...){
  if(event=='audited'&&!seen){seen<<-TRUE;restore<<-.scoped_binding_payload_edit(view,'F')}
 })
 e<-tryCatch(.scoped_binding_inspect(f),error=identity,finally={options(opts);if(is.function(restore))restore()})
 stopifnot(seen,inherits(e,'error'),identical(before,wb_operation_pack_sdk_state(f$bundle)))
 r<-.scoped_binding_inspect(f);stopifnot(r$run$outputs$observation$table$total==sum(f$values))
 invisible(wb_session_discard(r$session));TRUE
}
