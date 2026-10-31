# Generic core authority/lifecycle tests. Scientific literal oracles and public
# method assertions reside in the synthetic pack's installed contract script.
.native_matrix_pack <- function() {
  lib<-tempfile('native_matrix_test_lib_');dir.create(lib)
  log<-tempfile(fileext='.log')
  status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',
    paste0('--library=',shQuote(lib)),shQuote(normalizePath('tests/fixtures/operation-pack-v5-matrix'))),stdout=log,stderr=log)
  if(status!=0L) stop(paste(readLines(log),collapse='\n'))
  old<-.libPaths();.libPaths(c(lib,old));wb_operation_pack_load('scwbNativeMatrixFixture',lib.loc=lib)
  function() {
    try(wb_operation_pack_unload('nativematrixfixture'),silent=TRUE)
    registry<-.wb_operation_pack_registry;pack<-registry$packs$nativematrixfixture
    for(name in pack$operation_names %||% character()) registry$operations[[name]]<-NULL
    registry$packs$nativematrixfixture<-NULL
    if('scwbNativeMatrixFixture' %in% loadedNamespaces()) try(unloadNamespace('scwbNativeMatrixFixture'),silent=TRUE)
    .libPaths(old);unlink(lib,recursive=TRUE)
  }
}
.native_matrix_inputs <- function(f,target='result',fault='none') list(matrix='source',
  output_matrix_id=target,cell_set=f$cell_set,min_cells=1L,chunk_size=2L,test_fault=fault)
.native_matrix_close <- function(f) {try(wb_close_bundle(f$bundle),silent=TRUE);unlink(f$bundle$dir,recursive=TRUE)}
.native_matrix_capture <- function() {
  capture<-new.env(parent=emptyenv());capture$bundle<-NULL
  old<-options(scworkbench.native_matrix_test_capture=capture)
  trace('.wb_operation_pack_v5_sources_assert_current',where=asNamespace('scworkbench'),print=FALSE,
    tracer=quote({collector<-getOption('scworkbench.native_matrix_test_capture');
      if(is.environment(collector)) collector$bundle<-bundle}))
  list(value=capture,close=function() {
    untrace('.wb_operation_pack_v5_sources_assert_current',where=asNamespace('scworkbench'))
    options(old)
  })
}

test_operation_pack_v5_matrix_public_lifecycle_contract <- function() {
  report<-wb_operation_pack_check('tests/fixtures/operation-pack-v5-matrix',
    level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(report$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(isTRUE(report$qualified),report$tests$executed==5L,
    report$tests$passed==5L,report$tests$failed==0L,report$tests$skipped==0L)
  TRUE
}

test_operation_pack_v5_matrix_selection_rejection_contract <- function() {
  cleanup<-.native_matrix_pack();on.exit(cleanup(),add=TRUE)
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_rejections_'));on.exit(.native_matrix_close(f),add=TRUE)
  for(fault in c('incomplete','skip_read','repeat_read','overread','reverse_read',
      'reverse_features','reverse_cells','foreign_cells','wrong_shape','na','nan','inf','repeat_block','wrong_layer')) {
    result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',
      .native_matrix_inputs(f,paste0('bad_',fault),fault))
    stopifnot(!result$ok,result$unchanged,inherits(result$error,'error'))
  }
  for(values in list(matrix(Inf,2,2),matrix(NA_real_,2,2),matrix(1,2,2)))
    stopifnot(inherits(tryCatch(wb_prim_matrix_values(values),error=identity),'error'))
  values<-f$values;rownames(values)[[2]]<-rownames(values)[[1]]
  stopifnot(inherits(tryCatch(wb_prim_matrix_values(values),error=identity),'error'))
  good<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f))
  stopifnot(good$ok)
  legacy_default<-wb_session_promote_current(f$bundle,good$result$session)
  stopifnot(identical(as.character(legacy_default$promoted$output),'summary'))
  invisible(wb_session_discard(good$result$session))
  conflict<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f))
  stopifnot(!conflict$ok,conflict$unchanged)
  TRUE
}

test_operation_pack_v5_matrix_atomicity_contract <- function() {
  cleanup<-.native_matrix_pack();on.exit(cleanup(),add=TRUE)
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_atomic_'));on.exit(.native_matrix_close(f),add=TRUE)
  writes<-0L
  old<-options(scworkbench.operation_pack_v3_fragment_test_hook=function(event,...) {
    if(event=='after_fragment_write') writes<<-writes+1L
  });on.exit(options(old),add=TRUE)
  result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',
    .native_matrix_inputs(f,'partial','after_first_block'))
  stopifnot(!result$ok,result$unchanged,writes==1L);options(old)
  for(point in c('before_publication','published')) {
    result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',
      .native_matrix_inputs(f,paste0('fault_',point)),fault=point)
    stopifnot(!result$ok,result$unchanged)
  }
  captured<-.native_matrix_capture();on.exit(captured$close(),add=TRUE)
  oldhook<-options(scworkbench.operation_pack_v2_test_hook=function(event,...) {
    if(event=='before_reopened') {
      work<-captured$value$bundle
      stopifnot(!is.null(work))
      DBI::dbExecute(work$con,paste0("CREATE TRIGGER native_membership_fail ",
        "BEFORE INSERT ON matrix_cells WHEN NEW.matrix_id='fault_member' ",
        "BEGIN SELECT RAISE(ABORT,'actual native membership failure'); END;"))
    }
  });on.exit(options(oldhook),add=TRUE)
  result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f,'fault_member'))
  stopifnot(!result$ok,result$unchanged,grepl('actual native membership failure',conditionMessage(result$error),fixed=TRUE))
  options(oldhook)
  retry<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f,'fault_member'))
  stopifnot(retry$ok)
  before<-wb_operation_pack_sdk_state(f$bundle)
  oldpromotion<-options(scworkbench.promotion_transaction_test_hook=function(event,...) {
    if(event=='after_payload_move_before_database_commit') stop('actual promotion payload move failure')
  });on.exit(options(oldpromotion),add=TRUE)
  failed<-tryCatch(wb_session_promote_current(f$bundle,retry$result$session,outputs='summary'),error=identity)
  stopifnot(inherits(failed,'error'),identical(before,wb_operation_pack_sdk_state(f$bundle)))
  options(oldpromotion)
  wb_session_promote_current(f$bundle,retry$result$session,outputs='summary')
  stopifnot('fault_member' %in% wb_matrices(f$bundle)$matrix_id)
  invisible(wb_session_discard(retry$result$session))
  TRUE
}

test_operation_pack_v5_matrix_source_binding_contract <- function() {
  cleanup<-.native_matrix_pack();on.exit(cleanup(),add=TRUE)
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_binding_'));on.exit(.native_matrix_close(f),add=TRUE)
  wb_attach_matrix(f$bundle,'replacement',f$values+100,feature_type='feature')
  captured<-.native_matrix_capture();on.exit(captured$close(),add=TRUE)
  oldhook<-getOption('scworkbench.operation_pack_v2_test_hook',NULL)
  on.exit(options(scworkbench.operation_pack_v2_test_hook=oldhook),add=TRUE)
  for(mode in c('substitute','unavailable')) {
    options(scworkbench.operation_pack_v2_test_hook=local({what<-mode;function(event,...) {
      if(event!='before_dispatch') return(invisible(NULL))
      work<-captured$value$bundle;stopifnot(!is.null(work))
      if(what=='substitute') {
        replacement<-wb_matrix_fragments(work,'replacement')$path[[1]]
        DBI::dbExecute(work$con,"UPDATE matrix_fragments SET path=? WHERE matrix_id='source';",params=list(replacement))
      } else DBI::dbExecute(work$con,"DELETE FROM matrix_fragment_cells WHERE fragment_id IN (SELECT fragment_id FROM matrix_fragments WHERE matrix_id='source');")
      if(what=='unavailable') DBI::dbExecute(work$con,"DELETE FROM matrix_fragment_features WHERE fragment_id IN (SELECT fragment_id FROM matrix_fragments WHERE matrix_id='source');")
      if(what=='unavailable') DBI::dbExecute(work$con,"DELETE FROM matrix_fragments WHERE matrix_id='source';")
    }}))
    result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f,paste0('bad_',mode)))
    # The test deliberately changes the private source registry after binding;
    # that adversarial edit is not engine rollback work. Durable source remains
    # unchanged and the failed private workspace must be discarded.
    stopifnot(!result$ok,identical(result$before,result$after),
      !dir.exists(captured$value$bundle$dir))
    if(mode=='substitute') stopifnot(identical(result$error$code,'PRIMITIVE_SOURCE_STALE'))
  }
  options(scworkbench.operation_pack_v2_test_hook=oldhook)
  result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f))
  stopifnot(result$ok)
  invisible(wb_session_discard(result$result$session))
  TRUE
}

.native_flip_value_byte <- function(path) {
  bytes<-readBin(path,'raw',n=file.info(path)$size)
  stopifnot(length(bytes)>0L)
  bytes[[length(bytes)]]<-as.raw(bitwXor(as.integer(bytes[[length(bytes)]]),1L))
  writeBin(bytes,path)
}

test_operation_pack_v5_matrix_explicit_inspection_contract <- function() {
  cleanup<-.native_matrix_pack();on.exit(cleanup(),add=TRUE)
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_inspection_'));on.exit(.native_matrix_close(f),add=TRUE)
  result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f))
  stopifnot(result$ok)
  transition<-result$result$run$operation_pack_transition$transition_id
  record<-file.path(result$result$session$staging_bundle$dir,'operation_pack_v2',transition)
  copy<-tempfile('native_corrupt_record_');dir.create(copy)
  stopifnot(all(file.copy(list.files(record,full.names=TRUE,all.files=TRUE,no..=TRUE),copy,recursive=TRUE)),
    isTRUE(.wb_operation_pack_v2_record_validate(copy,load_payloads=TRUE)$ok))
  value_file<-file.path(copy,'outputs','matrix','fragments','part_000001','val')
  .native_flip_value_byte(value_file)
  stopifnot(!isTRUE(.wb_operation_pack_v2_record_validate(copy,load_payloads=TRUE)$ok))
  unlink(copy,recursive=TRUE)
  owned_inputs <- .native_matrix_inputs(f,'owned_result')
  owned_inputs$matrix <- wb_prim_matrix_values(f$values)
  owned <- wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',owned_inputs)
  stopifnot(owned$ok)
  owned_record <- file.path(owned$result$session$staging_bundle$dir,'operation_pack_v2',
    owned$result$run$operation_pack_transition$transition_id)
  intake_copy <- tempfile('native_corrupt_intake_');dir.create(intake_copy)
  stopifnot(all(file.copy(list.files(owned_record,full.names=TRUE,all.files=TRUE,no..=TRUE),
    intake_copy,recursive=TRUE)),isTRUE(.wb_operation_pack_v2_record_validate(intake_copy,load_payloads=TRUE)$ok))
  .native_flip_value_byte(file.path(intake_copy,'inputs','matrix','matrix','val'))
  stopifnot(!isTRUE(.wb_operation_pack_v2_record_validate(intake_copy,load_payloads=TRUE)$ok))
  unlink(intake_copy,recursive=TRUE);invisible(wb_session_discard(owned$result$session))
  wb_session_promote_current(f$bundle,result$result$session,outputs='summary')
  invisible(wb_session_discard(result$result$session))
  stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready)
  source<-wb_matrix_fragments(f$bundle,'source')$path[[1]]
  root<-f$bundle$dir;wb_close_bundle(f$bundle)
  relocated<-tempfile('native_corrupt_source_');dir.create(relocated)
  stopifnot(all(file.copy(list.files(root,full.names=TRUE,all.files=TRUE,no..=TRUE),relocated,recursive=TRUE)))
  .native_flip_value_byte(file.path(relocated,source,'val'))
  report<-wb_bundle_validation_report(relocated,'recipient')
  stopifnot(!isTRUE(report$ok),nrow(report$diagnostics)>0L)
  unlink(relocated,recursive=TRUE)
  TRUE
}

test_operation_pack_v5_matrix_minimal_read_contract <- function() {
  cleanup<-.native_matrix_pack();on.exit(cleanup(),add=TRUE)
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_minimal_'));on.exit(.native_matrix_close(f),add=TRUE)
  forbidden<-c('.wb_operation_pack_v3_slice_result','.wb_operation_pack_v3_matrix_consumed_identity')
  for(name in forbidden) trace(name,where=asNamespace('scworkbench'),print=FALSE,
    tracer=quote(stop('Legacy numerical source proof reached from native delivery.')))
  on.exit(for(name in forbidden) untrace(name,where=asNamespace('scworkbench')),add=TRUE)
  result<-wb_operation_pack_sdk_run(f$bundle,'nativematrixfixture::transform',.native_matrix_inputs(f))
  stopifnot(result$ok)
  transition<-result$result$run$operation_pack_transition$transition_id
  path<-file.path(result$result$session$staging_bundle$dir,'operation_pack_v2',transition)
  request<-jsonlite::read_json(file.path(path,'request.json'),simplifyVector=FALSE)
  receipt<-jsonlite::read_json(file.path(path,'receipt.json'),simplifyVector=FALSE)
  stopifnot(is.null(request$typed_slice_grants),is.null(receipt$typed_slice_usage),
    length(receipt$native_reads)==1L,receipt$native_reads[[1]]$call_count==2L,
    receipt$native_reads[[1]]$cell_count==3L,receipt$native_reads[[1]]$completion=='complete',
    !dir.exists(file.path(path,'inputs')),
    request$inputs[[1]]$descriptor$source_reference$source_kind=='retained_matrix')
  matrix_contract <- request$input_contracts[[1]]
  stopifnot(is.null(matrix_contract$features),is.null(matrix_contract$cells),
    nrow(wb_matrix_fragments(result$result$session$staging_bundle,'result'))==1L,
    !dir.exists(file.path(path,'outputs','matrix','.logical_blocks')))
  text<-paste(readLines(file.path(path,'request.json')),collapse='\n')
  stopifnot(!grepl('"values":',text,fixed=TRUE))
  invisible(wb_session_discard(result$result$session))
  TRUE
}


test_operation_pack_v5_matrix_direct_retention_contract <- function() {
  cleanup<-.native_matrix_pack();on.exit(cleanup(),add=TRUE)
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('native_direct_'));on.exit(.native_matrix_close(f),add=TRUE)
  operation<-'nativematrixfixture::matrix_only'
  stopifnot(isTRUE(.wb_validate_promotion_output_contract()))
  for(fault in c('after_first_block','before_publication','published')) {
    inputs<-.native_matrix_inputs(f,paste0('direct_bad_',fault),
      if(fault=='after_first_block') fault else 'none')
    bad<-wb_operation_pack_sdk_run(f$bundle,operation,inputs,
      fault=if(fault=='after_first_block') NULL else fault)
    stopifnot(!bad$ok,bad$unchanged)
  }
  good<-wb_operation_pack_sdk_run(f$bundle,operation,.native_matrix_inputs(f,'direct_saved'))
  stopifnot(good$ok)
  before<-wb_operation_pack_sdk_state(f$bundle)
  old<-options(scworkbench.promotion_transaction_test_hook=function(event,...) {
    if(event=='after_payload_move_before_database_commit') stop('direct matrix promotion move fault')
  });on.exit(options(old),add=TRUE)
  bad<-tryCatch(wb_session_promote_current(f$bundle,good$result$session,outputs='matrix'),error=identity)
  stopifnot(inherits(bad,'error'),identical(before,wb_operation_pack_sdk_state(f$bundle)))
  options(old)
  promoted<-wb_session_promote_current(f$bundle,good$result$session)
  stopifnot(all(promoted$promoted$status=='ok'),all(is.na(promoted$promoted$artifact_id)),
    nrow(wb_art_list(f$bundle))==0L,all(wb_prov_list_heads(f$bundle)$n_artifacts==0L))
  invisible(wb_session_discard(good$result$session))
  workspace<-tempfile('native_direct_durable_');on.exit(unlink(workspace,recursive=TRUE),add=TRUE)
  session<-wb_session_create(f$bundle,workspace,'direct_matrix')
  inputs<-.native_matrix_inputs(f,'direct_durable');inputs$matrix<-'direct_saved'
  durable<-wb_session_run_op(session,f$bundle,operation,inputs=inputs)
  promoted<-wb_session_promote_current(f$bundle,durable$session,outputs='matrix')
  stopifnot(promoted$session$durable$state=='promoted',
    length(promoted$session$durable$promotion_receipt$artifact_ids)==0L,
    all(promoted$promoted$status=='ok'),nrow(wb_art_list(f$bundle))==0L)
  wb_close_bundle(promoted$session$staging_bundle)
  reopened<-wb_session_open(promoted$session$durable$workspace)
  stopifnot(reopened$durable$state=='promoted',
    length(reopened$durable$promotion_receipt$artifact_ids)==0L)
  invisible(wb_session_discard(reopened))
  stopifnot(wb_finalize_recipient_bundle(f$bundle)$ready)
  TRUE
}
