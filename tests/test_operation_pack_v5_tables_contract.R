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
