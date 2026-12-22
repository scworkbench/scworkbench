# The contract runner installs the local output-provenance fixture.
test_completed_collection_authority_contract <- function(root = NULL) {
  wb_operation_pack_load('scwbOutputProvenanceFixture')
  if(is.null(root)){root<-tempfile('completed-collection-');on.exit(unlink(root,recursive=TRUE),add=TRUE)}
  dir.create(root);b<-wb_init_bundle(file.path(root,'source.bundle'));wb_define_cells(b,letters[1:5])
  wb_attach_matrix(b,'counts',matrix(as.integer(c(1,5,2,1,3,2,4,1,5,0)),2L,
    dimnames=list(c('g1','g2'),letters[1:5])),feature_type='gene')
  wb_cell_set_add(b,'left',letters[1:3]);wb_cell_set_add(b,'right',letters[3:5])
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
  fs::dir_copy(b$dir,file.path(root,'blank.bundle'));b<-wb_open_bundle(b$dir)
  x<-wb_session_run_op(wb_session_new(),b,'provenancefixture::emit',inputs=list(matrix='counts',cell_set='set:left',min_cells=1L))
  z<-wb_session_run_op(x$session,b,'provenancefixture::emit',inputs=list(matrix='counts',cell_set='set:right',min_cells=1L))
  members<-list(list(id='left',order=1L,signal=wb_ref_run(x$run$run_id,'signal')),
    list(id='right',order=2L,signal=wb_ref_run(z$run$run_id,'signal')))
  run<-function(values=members,op='completed_collection')wb_session_run_op(z$session,b,paste0('provenancefixture::',op),inputs=list(members=values,min_cells=1L))
  reject<-function(expr,pattern){
    error<-tryCatch({force(expr);NULL},error=base::identity)
    stopifnot(inherits(error,'error'));cat('EXPECTED_COLLECTION_REJECTION',conditionMessage(error),'\n')
    stopifnot(grepl(pattern,conditionMessage(error),ignore.case=TRUE));invisible(error)
  }
  reject(run(op='retained_collection'),'symbolic artifact')
  observed<-list();captured<-NULL
  old<-options(scworkbench.completed_collection_capture=function(bundle,key,slot,ref){captured<<-list(bundle=bundle,key=key,slot=slot,ref=ref)},
    scworkbench.completed_collection_grants=function(grants)observed<<-c(observed,grants),
    scworkbench.output_provenance_fixture_collection_hook=NULL,
    scworkbench.output_provenance_fixture_collection_read_fault=NULL,scworkbench.operation_pack_v2_test_hook=NULL)
  on.exit(options(old),add=TRUE)
  ns<-asNamespace('scworkbench')
  trace('.wb_completed_collection_source',where=ns,print=FALSE,tracer=quote({getOption('scworkbench.completed_collection_capture')(bundle,key,slot,ref)}))
  trace('.wb_operation_pack_v3_add_phase5_readers',where=ns,print=FALSE,tracer=quote({getOption('scworkbench.completed_collection_grants')(request$artifact_collection_grants)}))
  on.exit({untrace('.wb_completed_collection_source',where=ns);untrace('.wb_operation_pack_v3_add_phase5_readers',where=ns)},add=TRUE)
  good<-run()
  stopifnot(good$run$outputs$result$table$total==29,
    all(c(x$run$run_id,z$run$run_id)%in%good$run$inputs$parents),
    DBI::dbGetQuery(b$con,'SELECT count(*) n FROM prov_commits')$n[[1L]]==0L,
    DBI::dbGetQuery(wb_session_view(good$session)$con,'SELECT count(*) n FROM prov_commits')$n[[1L]]==0L)
  refs<-unlist(lapply(observed[[1L]]$items,function(item)item$references),recursive=FALSE)
  for(ref in refs)stopifnot(is.null(ref$artifact_id),is.null(ref$lifecycle_identity),
    ref$source_mode=='completed_staged_producer_v1',!is.null(ref$producer_occurrence$session_id),
    !is.null(ref$producer_occurrence$transition_id),!is.null(ref$source_receipt_identity),
    !any(c('value','values','table','payload')%in%names(ref)))
  exact<-captured
  mutated<-exact$bundle;mutated$pybench_session_binding$session_id<-'foreign_session'
  reject(.wb_completed_collection_source(mutated,exact$key,exact$slot,exact$ref),'scope|producer')
  changed<-exact$ref;changed$output<-'summary'
  reject(.wb_completed_collection_source(exact$bundle,exact$key,exact$slot,changed),'binding')
  for(mode in c('missing_run','missing_output','wrong_kind','duplicate_order','duplicate_reference','raw_value')){
    bad<-members
    if(mode=='missing_run')bad[[1L]]$signal$run_id<-'missing_run'
    if(mode=='missing_output')bad[[1L]]$signal$output<-'missing_output'
    if(mode=='wrong_kind')bad[[1L]]$signal$output<-'summary'
    if(mode=='duplicate_order')bad[[2L]]$order<-1L
    if(mode=='duplicate_reference')bad[[2L]]$signal<-bad[[1L]]$signal
    if(mode=='raw_value')bad[[1L]]$signal<-x$run$outputs$signal
    reject(run(bad),'run|producer|output|kind|order|reference|unique|allowlist')
  }
  foreign_bundle<-wb_open_bundle(file.path(root,"blank.bundle"))
  foreign<-wb_session_run_op(wb_session_new(),foreign_bundle,'provenancefixture::emit',inputs=list(matrix='counts',cell_set='set:left',min_cells=1L))
  bad<-members;bad[[1L]]$signal<-wb_ref_run(foreign$run$run_id,'signal')
  reject(run(bad),'run|session');wb_session_discard(foreign$session)
  wb_close_bundle(foreign_bundle)
  for(fault in c('reordered','repeated','skipped')) {
    options(scworkbench.output_provenance_fixture_collection_read_fault=fault)
    reject(run(),'order|schedule|exactly once|read')
  }
  options(scworkbench.output_provenance_fixture_collection_read_fault=NULL)
  path<-file.path(.wb_pack_call_path(wb_session_view(z$session),x$run$run_id),'outputs','signal','payload.rds')
  bytes<-readBin(path,'raw',n=file.info(path)$size)
  options(scworkbench.output_provenance_fixture_collection_hook=function()writeBin(as.raw(1:4),path))
  reject(run(),'producer|completed|native|payload|invocation')
  writeBin(bytes,path);options(scworkbench.output_provenance_fixture_collection_hook=NULL)
  options(scworkbench.operation_pack_v2_test_hook=function(event,...)if(event=='before_publication')stop('forced collection publication fault'))
  reject(run(),'forced collection publication fault');options(scworkbench.operation_pack_v2_test_hook=NULL)
  retry<-run();stopifnot(retry$run$outputs$result$table$total==29,
    DBI::dbGetQuery(b$con,'SELECT count(*) n FROM prov_commits')$n[[1L]]==0L,
    DBI::dbGetQuery(wb_session_view(retry$session)$con,'SELECT count(*) n FROM prov_commits')$n[[1L]]==0L)
  p<-wb_session_promote_current(b,retry$session,outputs=list(wb_ref_run(retry$run$run_id,'result'),
    wb_ref_run(x$run$run_id,'signal'),wb_ref_run(z$run$run_id,'signal')))
  ids<-function(run)p$promoted$artifact_id[p$promoted$run_id==run & p$promoted$output=='signal']
  retained<-members;retained[[1L]]$signal<-wb_ref_artifact(ids(x$run$run_id),'signal');retained[[2L]]$signal<-wb_ref_artifact(ids(z$run$run_id),'signal')
  wb_session_discard(retry$session)
  old_run<-wb_session_run_op(wb_session_new(),b,'provenancefixture::retained_collection',inputs=list(members=retained,min_cells=1L))
  stopifnot(identical(old_run$run$outputs$result$table,good$run$outputs$result$table));wb_session_discard(old_run$session)
  new_run<-wb_session_run_op(wb_session_new(),b,'provenancefixture::completed_collection',inputs=list(members=retained,min_cells=1L))
  stopifnot(identical(new_run$run$outputs$result$table,good$run$outputs$result$table))
  promotion<-wb_session_promote_current(b,new_run$session,outputs='result');wb_session_discard(new_run$session)
  plan<-wb_target_reproduction_plan(b,paste0('artifact:',promotion$promoted$artifact_id[[1L]]))
  saveRDS(plan,file.path(root,'plan.rds'));wb_close_bundle(b)
  replay<-file.path(root,'replay.bundle');fs::dir_copy(file.path(root,'blank.bundle'),replay)
  result<-wb_target_execute_plan(plan,replay)
  stopifnot(result$status=='promoted_and_verified',all(result$verification$replay_equivalence_policy=='exact_canonical_value'))
  jsonlite::write_json(result,file.path(root,'EXACT_REPLAY.json'),pretty=TRUE,auto_unbox=TRUE)
  destination<-file.path(root,'retained-lifecycle.bundle');fs::dir_copy(file.path(root,'source.bundle'),destination)
  lifecycle<-wb_open_bundle(destination)
  wb_entity_supersede(lifecycle,'artifact',ids(x$run$run_id),ids(z$run$run_id),reason='owned lifecycle contract')
  for(op in c('retained_collection','completed_collection'))reject(
    wb_session_run_op(wb_session_new(),lifecycle,paste0('provenancefixture::',op),inputs=list(members=retained,min_cells=1L)),
    'current|superseded|lifecycle')
  wb_close_bundle(lifecycle)
  cat('COMPLETED_COLLECTION_STAGED_RETAINED_AUTHORITY_FRESH_AUDIT_AND_EXACT_REPLAY_PASS\n');TRUE
}
