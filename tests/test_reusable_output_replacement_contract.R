# Generic lifecycle qualification. Scientific callbacks remain unchanged in
# existing native and ABI3 fixture packages; no replacement executor lives here.
.replacement_fixture <- function(kind, matrix_subset = FALSE) {
  registry <- .wb_operation_pack_registry
  image <- list(packs=registry$packs,operations=registry$operations)
  oldlibs <- .libPaths(); lib <- tempfile('replacement_packs_');dir.create(lib)
  fixtures <- if(kind=='matrix')c(if(matrix_subset)'matrix-subset'else'operation-pack-v5-matrix','computed-matrix-publication') else
    c('native-space-staged','operation-pack-v3-space-association')
  packages <- if(kind=='matrix')c('scwbNativeMatrixFixture','scwbComputedMatrixFixture') else
    c('scwbNativeSpaceStaged','scwbFitAssociationFixture')
  for(i in seq_along(fixtures)) {
    log <- tempfile(fileext='.log')
    rc <- system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
      shQuote(normalizePath(file.path('tests/fixtures',fixtures[[i]])))),stdout=log,stderr=log)
    if(rc!=0L)stop(paste(readLines(log),collapse='\n'))
  }
  .libPaths(c(lib,oldlibs));for(package in packages)wb_operation_pack_load(package,lib.loc=lib)
  root <- tempfile(paste0('replacement_',kind,'_'));b <- wb_init_bundle(root)
  cells <- c('c4','c1','c6','c2','c5','c3');features <- c('f3','f1','f4','f2')
  x <- matrix(as.double(c(2,0,5,1,8,3,0,4,1,9,2,6,7,1,3,0,4,2,8,1,0,7,5,3)),4,
    dimnames=list(features,cells))
  coords <- matrix(as.double(1:12),6,dimnames=list(cells,c('PC3','PC1')))
  wb_define_cells(b,cells);wb_attach_matrix(b,'source',Matrix::Matrix(x,sparse=TRUE),feature_type='gene');wb_add_space(b,'basis',coords)
  sessions <- list();track <- function(result){sessions[[length(sessions)+1L]] <<- result$session;result}
  output <- if(kind=='matrix')'matrix'else'result'
  native <- function(input,target,session=wb_session_new())track(if(kind=='matrix')
    wb_session_run_op(session,b,'nativematrixfixture::matrix_only',inputs=list(matrix=input,
      output_matrix_id=target,transform='affine',output_mode='stream',chunk_size=2L,min_cells=1L)) else
    wb_session_run_op(session,b,'nativespacefixture::shift_space',inputs=list(
      x=if(is.character(input))wb_prim_space(input)else input,target_id=target,delta=1,min_cells=1L)))
  generic <- function(overwrite=FALSE,session=wb_session_new())track(if(kind=='matrix')
    wb_session_run_op(session,b,'scwbcomputedmatrixfixture::computed',inputs=list(matrix='source',
      output_matrix_id='answer',chunk_size=2L,min_cells=1L,transform='relative',layer='replacement_relative',overwrite=overwrite)) else
    wb_session_run_op(session,b,'fitassociationfixture::retain_fit',inputs=list(matrix='source',space='basis',
      seed_loadings=wb_prim_feature_table(data.frame(feature_id=features,a=as.double(1:4),b=as.double(5:8))),
      seed_summary=wb_prim_obs_table(data.frame(value=1)),fitted_space_id='answer',overwrite=overwrite,offset=100,min_cells=1L)))
  values <- function(id,bundle=b) {
    if(kind=='matrix')return(as.matrix(wb_slice(bundle,id)))
    z<-wb_space(bundle,id)
    if(is.data.frame(z)){stopifnot(identical(names(z),c('cell_id','x','y')));z<-as.matrix(z[,c('x','y'),drop=FALSE])}
    attr(z,'scworkbench_payload_read')<-NULL;z
  }
  expected <- if(kind=='matrix')sweep(x,2,colSums(x),'/')else coords+100
  if(kind=='space')colnames(expected)<-c('x','y')
  list(b=b,kind=kind,x=x,coords=coords,output=output,native=native,generic=generic,values=values,expected=expected,
    closure=if(kind=='matrix')'summary'else c('loadings','summary'),
    close=function(){for(s in sessions)try(invisible(wb_session_discard(s)),silent=TRUE)
      try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)
      registry$packs<-image$packs;registry$operations<-image$operations
      for(package in packages)if(package %in% loadedNamespaces())try(unloadNamespace(package),silent=TRUE)
      .libPaths(oldlibs);unlink(lib,recursive=TRUE)})
}
.replacement_error <- function(expr,pattern=NULL) {
  error<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(error,'error'))
  if(!is.null(pattern))stopifnot(grepl(pattern,conditionMessage(error),ignore.case=TRUE))
  list(code=error$code,message=conditionMessage(error),class=class(error))
}
.replacement_record <- function(name,value) {
  path<-getOption('scworkbench.replacement_evidence',NULL)
  if(!is.null(path)){dir.create(path,recursive=TRUE,showWarnings=FALSE)
    saveRDS(value,file.path(path,paste0(name,'.rds')),version=3L)
    jsonlite::write_json(value,file.path(path,paste0(name,'.json')),auto_unbox=TRUE,pretty=TRUE,null='null')}
  invisible(value)
}
.replacement_output_rows <- function(b,runs) {
  z<-DBI::dbReadTable(b$con,'prov_run_outputs');z[z$run_id %in% runs,,drop=FALSE]
}
.replacement_request <- function(bundle,result) {
  path<-file.path(bundle$dir,'operation_pack_v2',result$run$operation_pack_transition$transition_id,'request.json')
  receipt<-file.path(dirname(path),'receipt.json')
  list(relative=substring(path,nchar(bundle$dir)+2L),bytes=readBin(path,'raw',file.info(path)$size),
    request=jsonlite::read_json(path,simplifyVector=FALSE),
    receipt_relative=substring(receipt,nchar(bundle$dir)+2L),receipt_bytes=readBin(receipt,'raw',file.info(receipt)$size),
    receipt=jsonlite::read_json(receipt,simplifyVector=FALSE))
}
.replacement_contract <- function(kind) {
  f<-.replacement_fixture(kind);on.exit(f$close(),add=TRUE);b<-f$b
  first<-f$native(if(kind=='matrix')'source'else'basis','answer')
  predecessor_record<-.replacement_request(first$session$staging_bundle,first)
  wb_session_promote_current(b,first$session,outputs=f$output);original<-first$run$outputs[[f$output]]
  invisible(wb_session_discard(first$session))
  child<-f$native('answer','old_child');input_record<-.replacement_request(child$session$staging_bundle,child)
  wb_session_promote_current(b,child$session,outputs=f$output);invisible(wb_session_discard(child$session))
  old_runs<-c(first$run$run_id,child$run$run_id);old_outputs<-.replacement_output_rows(b,old_runs)
  stopifnot(nrow(old_outputs)==2L,all(old_outputs$output_name==f$output))
  old_values<-f$values('answer');child_values<-f$values('old_child')
  before_certificate<-wb_entity_certificate(b,kind,'answer');before_child<-wb_entity_certificate(b,kind,'old_child')
  bindings<-function()DBI::dbGetQuery(b$con,'SELECT * FROM prov_run_entity_bindings WHERE entity_kind=? AND entity_id=? ORDER BY rowid',params=list(kind,'answer'))
  run_rows<-function(){z<-DBI::dbReadTable(b$con,'prov_runs');z[z$run_id %in% old_runs,,drop=FALSE]}
  old_bindings<-bindings();old_run_rows<-run_rows()
  dag_before<-wb_prov_bundle_dag(b,include_superseded=TRUE)
  stopifnot(any(vapply(before_child$relationships$upstream$items,function(z)z$kind==kind&&z$id=='answer',logical(1))))
  state<-wb_operation_pack_sdk_state(b)
  conflict<-.replacement_error(f$generic(),'exist|overwrite|conflict')
  native_conflict<-.replacement_error(f$native(if(kind=='matrix')'source'else'basis','answer'),'exist|overwrite|conflict')
  stopifnot(identical(state,wb_operation_pack_sdk_state(b)))
  # Freeze completed generic publication, then fail actual durable promotion.
  stage<-.wb_session_stage_bundle(b,wb_session_new())
  on.exit(try(invisible(wb_session_discard(stage$session)),silent=TRUE),add=TRUE)
  staged_before<-wb_operation_pack_sdk_state(stage$bundle)
  publication_options<-options(scworkbench.operation_pack_v2_test_hook=function(event,...){
    if(event=='published')stop('REPLACEMENT_PUBLICATION_FAULT')})
  on.exit(options(publication_options),add=TRUE)
  publication_failure<-.replacement_error(f$generic(TRUE,stage$session),'REPLACEMENT_PUBLICATION_FAULT')
  options(publication_options)
  stopifnot(dir.exists(stage$bundle$dir),identical(staged_before,wb_operation_pack_sdk_state(stage$bundle)),
    identical(state,wb_operation_pack_sdk_state(b)))
  candidate<-f$generic(TRUE,stage$session)
  # Controlled owner-side negative: a real target registry preimage changes
  # after grant issuance. Restore only that exact metadata before same-session retry.
  table<-if(kind=='matrix')'matrices'else'spaces';field<-paste0(kind,'_id')
  description<-DBI::dbGetQuery(b$con,paste0('SELECT description FROM ',table,' WHERE ',field,'=?'),params=list('answer'))$description[[1L]]
  update<-paste0('UPDATE ',table,' SET description=? WHERE ',field,'=?')
  DBI::dbExecute(b$con,update,params=list('owned target preimage fault','answer'))
  changed_state<-wb_operation_pack_sdk_state(b)
  authority_failure<-.replacement_error(wb_session_promote_current(b,candidate$session,outputs=f$closure),'changed after.*grant')
  stopifnot(identical(changed_state,wb_operation_pack_sdk_state(b)))
  DBI::dbExecute(b$con,update,params=list(description,'answer'))
  stopifnot(identical(state,wb_operation_pack_sdk_state(b)))
  old<-options(scworkbench.promotion_transaction_test_hook=function(event,...){
    if(event=='after_payload_move_before_database_commit')stop('REPLACEMENT_MOVE_FAULT')})
  on.exit(options(old),add=TRUE)
  failure<-.replacement_error(wb_session_promote_current(b,candidate$session,outputs=f$closure),'REPLACEMENT_MOVE_FAULT')
  options(old)
  stopifnot(identical(state,wb_operation_pack_sdk_state(b)),identical(f$values('answer'),old_values),
    identical(.replacement_output_rows(b,old_runs),old_outputs))
  promoted<-wb_session_promote_current(b,candidate$session,outputs=f$closure)
  invisible(wb_session_discard(candidate$session))
  stopifnot(identical(f$values('answer'),f$expected),identical(f$values('old_child'),child_values),
    identical(.replacement_output_rows(b,old_runs),old_outputs))
  retained_path<-file.path(b$dir,input_record$relative)
  stopifnot(identical(readBin(retained_path,'raw',file.info(retained_path)$size),input_record$bytes))
  for(record in list(predecessor_record,input_record)){
    request_path<-file.path(b$dir,record$relative);receipt_path<-file.path(b$dir,record$receipt_relative)
    stopifnot(identical(readBin(request_path,'raw',file.info(request_path)$size),record$bytes),
      identical(readBin(receipt_path,'raw',file.info(receipt_path)$size),record$receipt_bytes))
  }
  stopifnot(identical(old_run_rows,run_rows()))
  current<-wb_entity_certificate(b,kind,'answer');after_child<-wb_entity_certificate(b,kind,'old_child')
  stopifnot(any(vapply(current$relationships$upstream$items,function(z)z$node_id=='matrix:source',logical(1))))
  if(kind=='space')stopifnot(any(vapply(current$relationships$upstream$items,function(z)z$node_id=='space:basis',logical(1))))
  stopifnot(identical(current$producer$run_id,candidate$run$run_id),
    identical(after_child$producer$run_id,child$run$run_id),
    identical(after_child$identity$verification_status,'content_verified'),identical(after_child$lifecycle$state,'current'),
    any(vapply(after_child$relationships$upstream$items,function(z)z$kind==kind&&z$id=='answer'&&
      identical(z$source_occurrence$run_id,first$run$run_id)&&identical(z$source_occurrence$output,f$output),logical(1))),
    any(vapply(after_child$relationships$upstream$items,function(z)z$node_id==paste0('run:',first$run$run_id),logical(1))),
    !any(vapply(after_child$relationships$upstream$items,function(z)z$node_id==paste0('run:',candidate$run$run_id),logical(1))))
  original_inputs<-old_bindings[old_bindings$direction=='input',,drop=FALSE]
  retained_inputs<-bindings();retained_inputs<-retained_inputs[retained_inputs$direction=='input'&retained_inputs$run_id==child$run$run_id,,drop=FALSE]
  rownames(original_inputs)<-rownames(retained_inputs)<-NULL
  stopifnot(identical(original_inputs,retained_inputs),all(is.na(retained_inputs$content_hash)))
  snapshot_graph<-wb_prov_bundle_dag(b,snapshot_id=after_child$producer$snapshot_id,include_superseded=TRUE)
  snapshot_relations<-.wb_certificate_relationships(snapshot_graph,paste0(kind,':old_child'))
  stopifnot(any(vapply(snapshot_relations$upstream$items,function(z)z$node_id==paste0('run:',first$run$run_id),logical(1))),
    !any(vapply(snapshot_relations$upstream$items,function(z)z$node_id==paste0('run:',candidate$run$run_id),logical(1))))
  # Plain matrix primitives are logical current-name references; native spaces
  # carry an original authenticated content identity. Do not conflate them.
  if(kind=='space')original_reuse<-.replacement_error(f$native(original,'old_handle'),'superseded|stale') else {
    logical<-f$native(original,'logical_current');original_reuse<-list(status='logical_current_name',
      actual=f$values('logical_current',logical$session$staging_bundle));
    stopifnot(identical(original_reuse$actual,f$expected*.25-.5));invisible(wb_session_discard(logical$session))
  }
  fresh<-f$native('answer','fresh_reuse');wb_session_promote_current(b,fresh$session,outputs=f$output)
  invisible(wb_session_discard(fresh$session))
  expected_fresh<-if(kind=='matrix')f$expected*.25-.5 else f$expected+1
  stopifnot(identical(f$values('fresh_reuse'),expected_fresh))
  .replacement_record(paste0(kind,'_same_id'),list(old_runs=old_runs,new_run=candidate$run$run_id,output_role=f$output,
    predecessor_transition=predecessor_record,child_transition=input_record,
    original_run_rows=old_run_rows,bindings_before=old_bindings,bindings_after=bindings(),dag_before=dag_before,
    retirement_owner=list(symbol='.wb_operation_pack_v3_retire_materialization_binding',
      file='R/operation_pack_v3_materializations.R',table='prov_run_entity_bindings',
      predicate="entity_kind=? AND entity_id=? AND direction='output' (historical inputs preserved)",
      staging_and_durable_callers=c('R/operation_pack_v3_materializations.R','R/promotion_transitive.R')),
    old_outputs=old_outputs,old_input_descriptor=input_record$request$inputs,old_request_sha256=digest::digest(input_record$bytes,algo='sha256',serialize=FALSE),
    old_certificate=before_certificate,old_child_before=before_child,replacement=current,old_child_after=after_child,
    old_basis_current_association='original_occurrence_preserved_not_current_not_redirected',old_child_values=child_values,
    conflict=conflict,native_add_only_conflict=native_conflict,publication_fault=publication_failure,
    authority_conflict=authority_failure,promotion_fault=failure,promoted=promoted$promoted,
    original_handle_reuse=original_reuse,dag=wb_prov_bundle_dag(b,include_superseded=TRUE)))
  .replacement_projection_controls(f,first,child,candidate,predecessor_record,input_record)
  finalizer<-wb_finalize_recipient_bundle(b)
  .replacement_record(paste0(kind,'_same_id_finalizer'),finalizer)
  stopifnot(finalizer$ready)
  .replacement_recipient(f,list(answer=f$expected,old_child=child_values,fresh_reuse=expected_fresh))
  TRUE
}

test_reusable_matrix_same_id_replacement_contract <- function() {
  stopifnot(isTRUE(.replacement_contract('matrix')));TRUE
}
test_reusable_space_same_id_replacement_contract <- function() {
  stopifnot(isTRUE(.replacement_contract('space')));TRUE
}

.replacement_recipient <- function(f,values,labels=NULL,lifecycle=list()) {
  root<-tempfile('replacement_relocated_');dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  copy<-file.path(root,'bundle');fs::dir_copy(f$b$dir,copy)
  if(is.null(labels)&&f$kind=='space')labels<-list(answer=c('x','y'),old_child=c('PC3','PC1'),fresh_reuse=c('x','y'))
  expected<-file.path(root,'expected.rds');saveRDS(list(kind=f$kind,values=values,labels=labels,lifecycle=lifecycle),expected,version=3L)
  report<-file.path(root,'recipient.json');log<-file.path(root,'recipient.log')
  rc<-system2(file.path(R.home('bin'),'Rscript'),c(shQuote(normalizePath('tests/fixtures/replacement_recipient.R')),
    shQuote(copy),shQuote(expected),shQuote(report)),stdout=log,stderr=log)
  if(rc!=0L){
    evidence<-getOption('scworkbench.replacement_evidence',NULL)
    if(!is.null(evidence))fs::dir_copy(root,file.path(evidence,'failed_recipient'))
    stop(paste(readLines(log),collapse='\n'))
  }
  result<-jsonlite::read_json(report);stopifnot(isTRUE(result$ok))
  .replacement_record(paste0(f$kind,'_recipient_',if(length(lifecycle))'supersession'else'same_id'),result)
  evidence<-getOption('scworkbench.replacement_evidence',NULL)
  if(!is.null(evidence))fs::dir_copy(root,file.path(evidence,
    paste0('recipient_',if(length(lifecycle))'supersession'else'same_id')))
  invisible(result)
}

.replacement_supersession_contract <- function(kind) {
  f<-.replacement_fixture(kind);on.exit(f$close(),add=TRUE);b<-f$b
  first<-f$native(if(kind=='matrix')'source'else'basis','answer')
  wb_session_promote_current(b,first$session,outputs=f$output);invisible(wb_session_discard(first$session))
  child<-f$native('answer','old_child');wb_session_promote_current(b,child$session,outputs=f$output)
  invisible(wb_session_discard(child$session))
  # The successor actually consumes its predecessor through issued native IO.
  next_run<-f$native('answer','successor');wb_session_promote_current(b,next_run$session,outputs=f$output)
  invisible(wb_session_discard(next_run$session))
  before<-list(lifecycle=wb_entity_lifecycle(b),edges=wb_entity_supersessions(b),
    outputs=.replacement_output_rows(b,c(first$run$run_id,next_run$run$run_id)))
  values<-list(answer=f$values('answer'),successor=f$values('successor'))
  successor_certificate<-wb_entity_certificate(b,kind,'successor')
  stopifnot(any(vapply(successor_certificate$relationships$upstream$items,function(z)z$kind==kind&&z$id=='answer',logical(1))))
  invalid<-list(self=.replacement_error(wb_entity_supersede(b,kind,'answer','answer',reason='invalid self')),
    missing=.replacement_error(wb_entity_supersede(b,kind,'missing','answer',reason='invalid missing successor')))
  # An actual staged successor does not become durable supersession authority.
  draft<-f$native('answer','draft');invalid$unpromoted<-.replacement_error(
    wb_entity_supersede(b,kind,'draft','answer',reason='unpromoted successor'))
  invisible(wb_session_discard(draft$session))
  DBI::dbExecute(b$con,paste0("CREATE TRIGGER replacement_supersession_fault BEFORE INSERT ON entity_supersessions BEGIN SELECT RAISE(ABORT,'REPLACEMENT_SUPERSESSION_FAULT'); END;"))
  fault<-.replacement_error(wb_entity_supersede(b,kind,'successor','answer',reason='actual native successor'),'REPLACEMENT_SUPERSESSION_FAULT')
  stopifnot(identical(before$lifecycle,wb_entity_lifecycle(b)),identical(before$edges,wb_entity_supersessions(b)),
    identical(before$outputs,.replacement_output_rows(b,c(first$run$run_id,next_run$run$run_id))))
  DBI::dbExecute(b$con,'DROP TRIGGER replacement_supersession_fault')
  wb_entity_supersede(b,kind,'successor','answer',reason='actual native successor')
  old<-wb_entity_certificate(b,kind,'answer');current<-wb_entity_certificate(b,kind,'successor')
  old_child<-wb_entity_certificate(b,kind,'old_child')
  stopifnot(!any(vapply(old_child$relationships$upstream$items,function(z)z$node_id==paste0('run:',next_run$run$run_id)||z$node_id==paste0(kind,':successor'),logical(1))),
    any(vapply(old_child$relationships$upstream$items,function(z)z$node_id==paste0('run:',first$run$run_id),logical(1))))
  stopifnot(old$lifecycle$state=='superseded',current$lifecycle$state=='current',
    identical(values$answer,f$values('answer')),identical(values$successor,f$values('successor')),
    identical(before$outputs,.replacement_output_rows(b,c(first$run$run_id,next_run$run$run_id))))
  edges<-wb_entity_supersessions(b)
  stopifnot(any(edges$successor_kind==kind&edges$successor_id=='successor'&edges$predecessor_id=='answer'))
  invalid$historical_predecessor<-.replacement_error(wb_entity_supersede(b,kind,'successor','answer',reason='already historical'))
  attempt<-tryCatch(f$native('answer','old_basis_read'),error=identity)
  old_basis<-if(inherits(attempt,'error'))list(status='rejected',code=attempt$code,message=conditionMessage(attempt))else{
    actual<-f$values('old_basis_read',attempt$session$staging_bundle)
    expected<-if(kind=='matrix')values$answer*.25-.5 else values$answer+1
    stopifnot(identical(actual,expected));invisible(wb_session_discard(attempt$session))
    list(status='readable_superseded_basis',current_basis=FALSE,values=actual)
  }
  fresh<-f$native('successor','fresh_reuse');wb_session_promote_current(b,fresh$session,outputs=f$output)
  invisible(wb_session_discard(fresh$session));values$fresh_reuse<-f$values('fresh_reuse')
  expected<-if(kind=='matrix')values$successor*.25-.5 else values$successor+1
  stopifnot(identical(values$fresh_reuse,expected))
  .replacement_record(paste0(kind,'_supersession'),list(predecessor_run=first$run$run_id,successor_run=next_run$run$run_id,
    output_role=f$output,immutable_output_rows=before$outputs,predecessor=old,successor=current,old_child=old_child,
    actual_edges=edges,invalid=invalid,transaction_fault=fault,old_basis=old_basis,
    dag=wb_prov_bundle_dag(b,include_superseded=TRUE)))
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  .replacement_recipient(f,values,labels=if(kind=='space')setNames(rep(list(c('PC3','PC1')),length(values)),names(values))else NULL,
    lifecycle=list(answer='superseded',successor='current',fresh_reuse='current'))
  TRUE
}

test_reusable_matrix_native_supersession_contract <- function() {
  stopifnot(isTRUE(.replacement_supersession_contract('matrix')));TRUE
}
test_reusable_space_native_supersession_contract <- function() {
  stopifnot(isTRUE(.replacement_supersession_contract('space')));TRUE
}

.replacement_projection_controls <- function(f,first,child,replacement,producer_record,child_record) {
  b<-f$b;kind<-f$kind
  checked<-function(){
    cert<-wb_entity_certificate(b,kind,'old_child')
    stopifnot(any(vapply(cert$relationships$upstream$items,function(z)
      z$kind==kind&&z$id=='answer'&&identical(z$source_occurrence$run_id,first$run$run_id),logical(1))),
      !any(vapply(cert$relationships$upstream$items,function(z)z$node_id==paste0('run:',replacement$run$run_id)||z$node_id==paste0(kind,':answer'),logical(1))))
    cert
  }
  before_bindings<-DBI::dbReadTable(b$con,'prov_run_entity_bindings')
  source_dir<-dirname(file.path(b$dir,producer_record$relative));files<-file.path(source_dir,c('request.json','receipt.json','state.json'))
  original<-lapply(files,function(path)readBin(path,'raw',file.info(path)$size))
  restore<-function()for(i in seq_along(files))writeBin(original[[i]],files[[i]])
  on.exit(restore(),add=TRUE)
  request<-producer_record$request;receipt<-producer_record$receipt
  auth<-if(!is.null(request$operation))'operation'else'operation_authentication'
  request[[auth]]$name<-'unrelated::self_rehashed_producer'
  request_id<-request$request_identity;request$request_identity<-NULL
  request_id$sha256<-.wb_operation_pack_sha256(request);request$request_identity<-request_id
  receipt$request_identity<-request_id;receipt_id<-receipt$receipt_identity;receipt$receipt_identity<-NULL
  receipt_id$sha256<-.wb_operation_pack_sha256(receipt);receipt$receipt_identity<-receipt_id
  state<-jsonlite::read_json(files[[3L]]);state$receipt_identity<-receipt_id
  .wb_operation_pack_v3_assert_self_identity(request,'request_identity','TEST_REQUEST_INVALID','test')
  .wb_operation_pack_v3_assert_self_identity(receipt,'receipt_identity','TEST_RECEIPT_INVALID','test')
  for(i in seq_along(files))jsonlite::write_json(list(request,receipt,state)[[i]],files[[i]],auto_unbox=TRUE,null='null')
  .wb_operation_pack_v3_assert_self_identity(jsonlite::read_json(files[[1L]]),'request_identity','TEST_REOPENED_REQUEST_INVALID','test')
  .wb_operation_pack_v3_assert_self_identity(jsonlite::read_json(files[[2L]]),'receipt_identity','TEST_REOPENED_RECEIPT_INVALID','test')
  rehashed<-checked();restore()
  # Whole-header substitution cannot replace the source tuple recorded in the call.
  replacement_dir<-file.path(b$dir,'operation_pack_v2',replacement$run$operation_pack_transition$transition_id)
  for(i in seq_along(files)){
    path<-file.path(replacement_dir,basename(files[[i]]));writeBin(readBin(path,'raw',file.info(path)$size),files[[i]])
  }
  substituted<-checked();restore()
  # Missing JSON headers do not erase separately recorded native source context.
  child_path<-file.path(b$dir,child_record$relative);hidden<-paste0(child_path,'.unavailable')
  stopifnot(file.rename(child_path,hidden));on.exit(if(file.exists(hidden))file.rename(hidden,child_path),add=TRUE)
  no_header<-checked();stopifnot(file.rename(hidden,child_path))
  # No old scientific data is loaded to compose the historical dependency.
  payload<-file.path(source_dir,'outputs');unavailable<-file.path(source_dir,'.payload-unavailable')
  stopifnot(file.rename(payload,unavailable));on.exit(if(dir.exists(unavailable))file.rename(unavailable,payload),add=TRUE)
  no_payload<-checked();validation<-wb_bundle_validation_report(b$dir,'recipient')
  stopifnot(!any(validation$diagnostics$code=='RUN_TYPED_INPUT_BINDING_MISSING'))
  stopifnot(file.rename(unavailable,payload),identical(before_bindings,DBI::dbReadTable(b$con,'prov_run_entity_bindings')))
  for(i in seq_along(files))stopifnot(identical(original[[i]],readBin(files[[i]],'raw',file.info(files[[i]])$size)))
  stopifnot(identical(child_record$bytes,readBin(child_path,'raw',file.info(child_path)$size)))
  .replacement_record(paste0(kind,'_projection_controls'),list(self_rehashed_wrong_producer=rehashed,
    substituted_headers=substituted,missing_consumer_header=no_header,missing_old_payload=no_payload,
    payload_unavailable_validation=validation,original_binding_rows_unchanged=TRUE,original_headers_restored_exactly=TRUE,
    assurance='Association remains recorded from immutable call/source/output identities; no current-name getter certifies the old source, and payload availability is separate.'))
  invisible(TRUE)
}

.replacement_same_content_contract <- function(kind) {
  f<-.replacement_fixture(kind);on.exit(f$close(),add=TRUE);b<-f$b
  first<-f$native(if(kind=='matrix')'source'else'basis','answer')
  wb_session_promote_current(b,first$session,outputs=f$output);invisible(wb_session_discard(first$session))
  one<-f$generic(TRUE);wb_session_promote_current(b,one$session,outputs=f$closure);invisible(wb_session_discard(one$session))
  before<-wb_entity_certificate(b,kind,'answer')
  child<-f$native('answer','same_child');wb_session_promote_current(b,child$session,outputs=f$output)
  invisible(wb_session_discard(child$session));old_values<-f$values('same_child')
  expected_child<-if(kind=='matrix')f$expected*.25-.5 else f$expected+1
  stopifnot(identical(old_values,expected_child))
  rows<-DBI::dbGetQuery(b$con,"SELECT * FROM prov_run_entity_bindings WHERE run_id=? AND direction='input' ORDER BY binding_name",params=list(child$run$run_id))
  two<-f$generic(TRUE);wb_session_promote_current(b,two$session,outputs=f$closure);invisible(wb_session_discard(two$session))
  current<-wb_entity_certificate(b,kind,'answer');child_certificate<-wb_entity_certificate(b,kind,'same_child')
  stopifnot(identical(before$identity$content_sha256,current$identity$content_sha256),
    identical(before$identity$content_identity_scheme,current$identity$content_identity_scheme),
    identical(f$values('same_child'),old_values),identical(current$producer$run_id,two$run$run_id),
    any(vapply(child_certificate$relationships$upstream$items,function(z)
      z$kind==kind&&z$id=='answer'&&identical(z$source_occurrence$run_id,one$run$run_id),logical(1))),
    !any(vapply(child_certificate$relationships$upstream$items,function(z)z$node_id==paste0('run:',two$run$run_id),logical(1))),
    identical(rows,DBI::dbGetQuery(b$con,"SELECT * FROM prov_run_entity_bindings WHERE run_id=? AND direction='input' ORDER BY binding_name",params=list(child$run$run_id))))
  .replacement_record(paste0(kind,'_same_content'),list(original_source_run=one$run$run_id,replacement_run=two$run$run_id,
    equal_content=before$identity,recorded_source=child$run$inputs$primitive_source_occurrences,
    child_certificate=child_certificate,current=current,original_input_rows=rows))
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  .replacement_recipient(f,list(answer=f$expected,same_child=expected_child),
    labels=if(kind=='space')list(answer=c('x','y'),same_child=c('x','y'))else NULL)
  TRUE
}

test_reusable_matrix_same_content_occurrence_contract <- function() {
  stopifnot(isTRUE(.replacement_same_content_contract('matrix')));TRUE
}
test_reusable_space_same_content_occurrence_contract <- function() {
  stopifnot(isTRUE(.replacement_same_content_contract('space')));TRUE
}

test_reusable_space_unknown_source_contract <- function() {
  f<-.replacement_fixture('space');on.exit(f$close(),add=TRUE);b<-f$b
  # Owned negative foundation: registered values without inventing a producer.
  # Public assembly ingestion normally records one, as the preserved first
  # fixture attempt demonstrated. This is not an author publication recipe.
  .wb_with_mutation_context(bundle=b,route='ingestion',code={
    .wb_space_payload_write(b,'answer',f$coords,source='unrecorded_fixture_basis')
  })
  wb_refresh_manifest(b)
  stopifnot(nrow(DBI::dbGetQuery(b$con,"SELECT 1 FROM prov_run_entity_bindings WHERE entity_kind='space' AND entity_id='answer' AND direction='output'"))==0L)
  child<-f$native('answer','old_child');fact<-child$run$inputs$primitive_source_occurrences$x
  stopifnot(fact$status=='unknown',is.null(fact$producer_occurrence))
  wb_session_promote_current(b,child$session,outputs=f$output);invisible(wb_session_discard(child$session))
  original_rows<-DBI::dbGetQuery(b$con,"SELECT * FROM prov_run_entity_bindings WHERE run_id=? AND direction='input' ORDER BY binding_name",params=list(child$run$run_id))
  replacement<-f$generic(TRUE);wb_session_promote_current(b,replacement$session,outputs=f$closure)
  invisible(wb_session_discard(replacement$session));certificate<-wb_entity_certificate(b,'space','old_child')
  stopifnot(any(vapply(certificate$relationships$upstream$items,function(z)z$kind=='space'&&z$id=='answer'&&
    identical(z$source_occurrence$status,'unknown')&&identical(z$content_identity$sha256,fact$content_identity$sha256),logical(1))),
    !any(vapply(certificate$relationships$upstream$items,function(z)z$node_id==paste0('run:',replacement$run$run_id)||z$node_id=='space:answer',logical(1))),
    identical(original_rows,DBI::dbGetQuery(b$con,"SELECT * FROM prov_run_entity_bindings WHERE run_id=? AND direction='input' ORDER BY binding_name",params=list(child$run$run_id))),
    all(is.na(original_rows$content_hash)))
  .replacement_record('space_unknown_source',list(original_fact=fact,certificate=certificate,original_input_rows=original_rows,
    current_replacement=wb_entity_certificate(b,'space','answer')))
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  expected_child<-f$coords+1;colnames(expected_child)<-c('x','y')
  .replacement_recipient(f,list(answer=f$expected,old_child=expected_child),
    labels=list(answer=c('x','y'),old_child=c('PC3','PC1')))
  TRUE
}
