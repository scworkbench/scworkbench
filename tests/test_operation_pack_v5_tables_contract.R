# Core owns admission, reference authority and lifecycle. Numerical assertions
# reside in the synthetic pack's public contract script.
test_operation_pack_v5_manifest_boundary_contract <- function() {
  path <- 'tests/fixtures/operation-pack-v5-tables/inst/scworkbench/operation-pack.json'
  manifest <- jsonlite::read_json(path, simplifyVector = FALSE)
  stopifnot(isTRUE(wb_operation_pack_manifest_validate(manifest)$ok))
  catalog <- wb_operation_pack_capabilities(pack_abi_version = '5')
  stopifnot(identical(catalog$pack_abi_version, '5'),
    identical(unlist(catalog$primitive_kinds), c('matrix', 'feature_table', 'obs_table')),
    identical(catalog$trust_policy, 'stable_foundation_inputs_v1'))
  reject <- function(value) stopifnot(inherits(tryCatch(
    wb_operation_pack_manifest_validate(value), error = identity), 'error'))
  value <- manifest; value$backend <- 'Python'; reject(value)
  value <- manifest; value$operations[[1]]$inputs[[1]]$kind <- 'matrix'; reject(value)
  value <- manifest; value$operations[[1]]$inputs[[1]]$participation <- NULL; reject(value)
  value <- manifest; value$operations[[1]]$cell_axis_policy <- 'infer'; reject(value)
  value <- manifest; value$operations[[1]]$trust_policy <- 'legacy'; reject(value)
  value <- manifest; value$operations[[2]]$outputs[[1]]$axis_source <- 'seed_summary'; reject(value)
  value <- manifest; value$operations[[1]]$outputs[[1]]$depends_on <- list('absent'); reject(value)
  value <- manifest; value$operations[[1]]$inputs[[1]]$reference_policy <- 'unchecked'; reject(value)
  TRUE
}

test_operation_pack_v5_public_table_lifecycle_contract <- function() {
  result <- wb_operation_pack_check('tests/fixtures/operation-pack-v5-tables',
    level = 'contract', trusted = TRUE, lib.loc = .libPaths())
  cat(paste(result$diagnostics$contract, collapse = '\n'), '\n')
  stopifnot(isTRUE(result$qualified), result$tests$executed == 6L,
    result$tests$passed == 6L, result$tests$failed == 0L, result$tests$skipped == 0L)
  TRUE
}

.wb_v5_table_fixture_install <- function() {
  lib <- tempfile('v5_authority_lib_'); dir.create(lib)
  log <- tempfile('v5_authority_install_')
  status <- system2(file.path(R.home('bin'), 'R'), c('CMD', 'INSTALL',
    paste0('--library=', shQuote(lib)),
    shQuote(normalizePath('tests/fixtures/operation-pack-v5-tables'))), stdout=log,stderr=log)
  if (status != 0L) stop(paste(readLines(log),collapse='\n'))
  old <- .libPaths(); .libPaths(c(lib,old))
  wb_operation_pack_load('scwbNativeTablesFixture', lib.loc=lib)
  list(lib=lib,old=old)
}

test_operation_pack_v5_ancestry_lifecycle_contract <- function() {
  installed <- .wb_v5_table_fixture_install()
  root <- tempfile('v5_authority_'); b <- wb_init_bundle(root)
  on.exit({
    try(wb_close_bundle(b),silent=TRUE)
    try(wb_operation_pack_unload('nativetablesfixture'),silent=TRUE)
    if ('scwbNativeTablesFixture' %in% loadedNamespaces())
      try(unloadNamespace('scwbNativeTablesFixture'),silent=TRUE)
    .libPaths(installed$old)
    unlink(c(root,installed$lib),recursive=TRUE)
  },add=TRUE)
  loadings <- data.frame(feature_id=c('f3','f1','f2'),
    PC2=c(1/sqrt(2),1/sqrt(2),0),PC1=c(0,0,1))
  summary <- data.frame(fit_schema='pca_fixture.v1',centered=TRUE,scaled=FALSE,
    n_features=3L,n_components=2L,reconstruction_mode='contrast',
    feature_metric='unweighted_euclidean',loading_orientation='features_by_components')
  producer <- wb_session_run_op(wb_session_new(),b,'nativetablesfixture::retain_tables',
    inputs=list(seed_summary=wb_prim_obs_table(summary),seed_loadings=wb_prim_feature_table(loadings)))
  published <- wb_session_promote_current(b,producer$session,outputs=c('loadings','summary'))
  ids <- stats::setNames(as.character(published$promoted$artifact_id),published$promoted$output)
  inputs <- list(loadings=wb_ref_artifact(ids[['loadings']], 'loadings'),summary=wb_ref_artifact(ids[['summary']], 'summary'),
    delta=wb_prim_obs_table(data.frame(comparison_id='a',f3=2,f1=-2,f2=3)))
  dispatch <- function() wb_session_run_op(wb_session_new(),b,
    'nativetablesfixture::reconstruct',inputs=inputs)
  result <- dispatch()
  stopifnot(inherits(result$run$outputs$reconstructed,'wb_primitive'))
  id <- ids[['loadings']]
  DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET lifecycle_state='superseded' WHERE entity_kind='artifact' AND entity_id=?",params=list(id))
  bad <- tryCatch(dispatch(),error=identity)
  stopifnot(inherits(bad,'error'))
  # Promotion must reauthenticate the source, even after successful execution.
  bad <- tryCatch(wb_session_promote_current(b,result$session,outputs='reconstructed'),error=identity)
  stopifnot(inherits(bad,'error'))
  DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET lifecycle_state='current',provenance_bound=0 WHERE entity_kind='artifact' AND entity_id=?",params=list(id))
  stopifnot(inherits(tryCatch(dispatch(),error=identity),'error'))
  DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET provenance_bound=1 WHERE entity_kind='artifact' AND entity_id=?",params=list(id))
  # The actual public retraction owner writes the tombstone and preserves bytes.
  wb_art_delete(b,id)
  stopifnot(nrow(DBI::dbGetQuery(b$con,"SELECT * FROM entity_tombstones WHERE entity_kind='artifact' AND entity_id=?",params=list(id))) == 1L,
    inherits(tryCatch(dispatch(),error=identity),'error'))
  TRUE
}


test_operation_pack_v5_retained_space_association_contract <- function() {
  oldlibs<-.libPaths();lib<-tempfile('fit_association_lib_');dir.create(lib)
  packages<-c('scwbNativeTablesFixture','scwbFitAssociationFixture')
  namespaces<-c('nativetablesfixture','fitassociationfixture')
  on.exit({
    for(namespace in namespaces) {
      pack<-.wb_operation_pack_registry$packs[[namespace]]
      for(name in pack$operation_names %||% character()) .wb_operation_pack_registry$operations[[name]]<-NULL
      .wb_operation_pack_registry$packs[[namespace]]<-NULL
    }
    for(package in packages) if(package %in% loadedNamespaces()) try(unloadNamespace(package),silent=TRUE)
    .libPaths(oldlibs);unlink(lib,recursive=TRUE)
  },add=TRUE)
  for(path in c('tests/fixtures/operation-pack-v5-tables','tests/fixtures/operation-pack-v3-space-association')) {
    log<-tempfile(fileext='.log')
    status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
      shQuote(normalizePath(path))),stdout=log,stderr=log)
    if(status!=0L) stop(paste(readLines(log),collapse='\n'))
  }
  .libPaths(c(lib,oldlibs))
  for(package in packages) wb_operation_pack_load(package,lib.loc=lib)
  f<-new.env();sys.source('tests/fixtures/operation-pack-v5-tables/tests/oracle_fixtures.R',f)
  oracle<-f$decoupling_oracle_fixtures()$fit
  root<-tempfile('fit_space_association_');b<-wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)},add=TRUE)
  cells<-paste0('fit_cell_',1:3);wb_define_cells(b,cells)
  coordinates<-matrix(as.double(1:6),nrow=3L,dimnames=list(cells,c('PC1','PC2')))
  wb_add_space(b,'fit_input',coordinates,source='fit_association_contract')
  loadings<-data.frame(feature_id=rownames(oracle$loadings),oracle$loadings,check.names=FALSE)
  wb_attach_matrix(b,'fit_source',matrix(as.double(1:9),nrow=3L,
    dimnames=list(rownames(oracle$loadings),cells)),feature_type='feature')
  seeds<-list(seed_loadings=wb_prim_feature_table(loadings),seed_summary=wb_prim_obs_table(oracle$summary))
  producer<-wb_session_run_op(wb_session_new(),b,'fitassociationfixture::retain_fit',
    inputs=c(list(matrix='fit_source'),seeds,list(space='fit_input',fitted_space_id='logical_fit',min_cells=1L)))
  fitted_id<-as.character(producer$run$outputs$space$space_id)
  promoted<-wb_session_promote_current(b,producer$session,outputs=c('loadings','summary'))
  ids<-stats::setNames(as.character(promoted$promoted$artifact_id),promoted$promoted$output)
  coordinates<-.wb_as_coord_matrix(wb_space(b,fitted_id))
  invisible(wb_session_discard(producer$session))
  inputs<-list(loadings=wb_ref_artifact(ids[['loadings']],'loadings'),
    summary=wb_ref_artifact(ids[['summary']],'summary'),
    delta=wb_prim_obs_table(data.frame(comparison_id=rownames(oracle$delta),oracle$delta,check.names=FALSE)))
  current<-inputs;current$current_space_id<-fitted_id
  good<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',current)
  stopifnot(good$ok)
  record<-.wb_operation_pack_v2_record_validate(file.path(.wb_operation_pack_v2_store(wb_session_view(good$result$session)),
    good$result$run$operation_pack_transition$transition_id),load_payloads=FALSE)
  stopifnot(isTRUE(record$ok))
  references<-Filter(function(x) x$name=='loadings',record$request$input_contracts)[[1]]$reference
  association<-references$source_associations[[1]]
  stopifnot(association$kind=='space',association$source_id==fitted_id,association$status=='current',
    identical(association$source_content_identity,association$current_content_identity))
  invisible(wb_session_discard(good$result$session))
  capture<-new.env(parent=emptyenv());capture$bundle<-NULL;capture$changed<-FALSE
  oldoptions<-options(scworkbench.association_test_capture=capture)
  traced<-TRUE
  trace('.wb_operation_pack_v5_sources_assert_current',where=asNamespace('scworkbench'),print=FALSE,
    tracer=quote({collector<-getOption('scworkbench.association_test_capture');
      if(is.environment(collector)) collector$bundle<-bundle}))
  on.exit({if(traced)untrace('.wb_operation_pack_v5_sources_assert_current',where=asNamespace('scworkbench'));
    options(oldoptions)},add=TRUE)
  oldhook<-getOption('scworkbench.operation_pack_v2_test_hook',NULL)
  on.exit(options(scworkbench.operation_pack_v2_test_hook=oldhook),add=TRUE)
  options(scworkbench.operation_pack_v2_test_hook=function(event,...) {
    if(event=='before_dispatch') {
      DBI::dbExecute(capture$bundle$con,
        "UPDATE space_payloads SET content_sha256=? WHERE space_id=?;",
        params=list(paste(rep('0',64),collapse=''),fitted_id))
      capture$changed<-TRUE
    }
  })
  stale<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',current)
  stopifnot(!stale$ok,capture$changed,identical(stale$before,stale$after),
    stale$error$code=='PRIMITIVE_SOURCE_STALE',!dir.exists(capture$bundle$dir))
  options(scworkbench.operation_pack_v2_test_hook=oldhook)
  untrace('.wb_operation_pack_v5_sources_assert_current',where=asNamespace('scworkbench'));traced<-FALSE
  options(oldoptions)
  # A producer lacking a real space binding cannot assert this association.
  unassociated<-wb_session_run_op(wb_session_new(),b,'nativetablesfixture::retain_tables',inputs=seeds)
  promoted<-wb_session_promote_current(b,unassociated$session,outputs=c('loadings','summary'))
  other<-stats::setNames(as.character(promoted$promoted$artifact_id),promoted$promoted$output)
  invisible(wb_session_discard(unassociated$session))
  # This owned negative fixture invokes the EXISTING authenticated replacement
  # owner. It does not relax the public writer's bound-identity guard or invent
  # a model/ref/table producer label. The actual same-ID payload changes.
  replacement<-coordinates+100
  .wb_with_mutation_context(bundle=b,route='ingestion',code={
    .wb_space_payload_write(b,fitted_id,replacement,source='owned_association_fault',
      overwrite=TRUE,authenticated_replace=TRUE,provenance_identity='owned_association_fault')
  })
  observed<-.wb_as_coord_matrix(wb_space(b,fitted_id))
  stopifnot(identical(dim(observed),dim(coordinates)),
    identical(rownames(observed),rownames(coordinates)),
    identical(as.double(observed),as.double(replacement)),
    all(wb_entity_lifecycle(b,entity_kind='artifact',entity_id=unname(ids))$lifecycle_state=='current'))
  bad<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',current)
  stopifnot(!bad$ok,bad$unchanged)
  historical<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',inputs)
  stopifnot(historical$ok)
  record<-.wb_operation_pack_v2_record_validate(file.path(.wb_operation_pack_v2_store(wb_session_view(historical$result$session)),
    historical$result$run$operation_pack_transition$transition_id),load_payloads=FALSE)
  stopifnot(isTRUE(record$ok))
  association_after<-Filter(function(x) x$name=='loadings',record$request$input_contracts)[[1]]$reference$source_associations[[1]]
  stopifnot(association_after$status=='changed',
    identical(association_after$source_content_identity,association$source_content_identity),
    !identical(association_after$source_content_identity,association_after$current_content_identity))
  invisible(wb_session_discard(historical$result$session))
  current$loadings<-wb_ref_artifact(other[['loadings']],'loadings')
  current$summary<-wb_ref_artifact(other[['summary']],'summary')
  unavailable<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',current)
  stopifnot(!unavailable$ok,unavailable$unchanged)
  # Restore the owned fault, then exercise a LAWFUL public registered
  # replacement through the unchanged ABI3 publication policy and promotion.
  .wb_with_mutation_context(bundle=b,route='ingestion',code={
    .wb_space_payload_write(b,fitted_id,coordinates,source='owned_association_restore',
      overwrite=TRUE,authenticated_replace=TRUE,provenance_identity='owned_association_restore')
  })
  replacement_fit<-wb_session_run_op(wb_session_new(),b,'fitassociationfixture::retain_fit',
    inputs=c(list(matrix='fit_source'),seeds,list(space='fit_input',
      fitted_space_id=fitted_id,overwrite=TRUE,offset=100,min_cells=1L)))
  replacement_commit<-wb_session_promote_current(b,replacement_fit$session,outputs=c('loadings','summary'))
  replacement_ids<-stats::setNames(as.character(replacement_commit$promoted$artifact_id),replacement_commit$promoted$output)
  invisible(wb_session_discard(replacement_fit$session))
  actual<-.wb_as_coord_matrix(wb_space(b,fitted_id))
  stopifnot(identical(dim(actual),dim(coordinates)),identical(rownames(actual),rownames(coordinates)),
    identical(colnames(actual),colnames(coordinates)),identical(as.double(actual),as.double(coordinates+100)),
    all(wb_entity_lifecycle(b,entity_kind='artifact',entity_id=unname(ids))$lifecycle_state=='current'))
  old_current<-inputs;old_current$current_space_id<-fitted_id
  rejected<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',old_current)
  stopifnot(!rejected$ok,rejected$unchanged)
  old_pair<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',inputs)
  stopifnot(old_pair$ok)
  invisible(wb_session_discard(old_pair$result$session))
  new_current<-old_current
  new_current$loadings<-wb_ref_artifact(replacement_ids[['loadings']],'loadings')
  new_current$summary<-wb_ref_artifact(replacement_ids[['summary']],'summary')
  accepted<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',new_current)
  stopifnot(accepted$ok,
    identical(wb_art_load(b,ids[['loadings']])$table,wb_art_load(b,replacement_ids[['loadings']])$table),
    identical(wb_art_load(b,ids[['summary']])$table,wb_art_load(b,replacement_ids[['summary']])$table))
  invisible(wb_session_discard(accepted$result$session))
  new_current$loadings<-inputs$loadings
  cross_pair<-wb_operation_pack_sdk_run(b,'nativetablesfixture::reconstruct',new_current)
  stopifnot(!cross_pair$ok,cross_pair$unchanged,wb_finalize_recipient_bundle(b)$ready)
  TRUE
}
