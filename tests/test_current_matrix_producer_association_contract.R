.matrix_association_library <- local({
 cached<-NULL
 function(){
  if(!is.null(cached))return(cached)
  root<-normalizePath(Sys.getenv('SCWORKBENCH_SOURCE_ROOT',unset='.'))
  lib<-tempfile('matrix-association-lib-');dir.create(lib)
  status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),shQuote(file.path(root,'tests/fixtures/current-matrix-association'))),env=paste0('R_LIBS=',shQuote(paste(.libPaths(),collapse=.Platform$path.sep))))
  stopifnot(status==0L);cached<<-lib;lib
 }
})
test_current_matrix_producer_association_contract <- function(){
 wb_operation_pack_load('scwbMatrixAssociationTest',lib.loc=.matrix_association_library())
 root<-tempfile('matrix-association-');dir.create(root)
 bundle<-wb_init_bundle(file.path(root,'source.bundle'))
 session<-wb_session_new();on.exit({try(wb_session_discard(session),silent=TRUE);try(wb_close_bundle(bundle),silent=TRUE);unlink(root,recursive=TRUE)})
 cells<-c('c3','c1','c2');features<-c('f2','f1');x<-matrix(c(.25,2,.5,4,.75,6),2,dimnames=list(features,cells))
 wb_define_cells(bundle,cells);wb_attach_matrix(bundle,'attached',x)
 emit<-function(id)wb_session_run_op(session,bundle,'matrixassociationtest::emit',inputs=list(matrix='attached',output_matrix_id=id,min_cells=1L))
 first<-emit('computed_a');session<-first$session
 second<-emit('computed_b');session<-second$session
 observe<-function(matrix,evidence,strict=TRUE)wb_session_run_op(session,bundle,'matrixassociationtest::observe',inputs=list(matrix=matrix,evidence=evidence,require_pair=strict,min_cells=1L))
 a<-wb_ref_run(first$run$run_id,'evidence');foreign<-wb_ref_run(second$run$run_id,'evidence')
 attached<-observe('attached',a,FALSE);session<-attached$session
 stopifnot(attached$run$outputs$observation$table$status=='recorded',!attached$run$outputs$observation$table$paired)
 staged<-observe('computed_a',a);session<-staged$session
 stopifnot(staged$run$outputs$observation$table$status=='recorded',staged$run$outputs$observation$table$paired)
 reject<-function(matrix,evidence){
  result<-wb_operation_pack_sdk_run(bundle,'matrixassociationtest::observe',list(matrix=matrix,evidence=evidence,require_pair=TRUE,min_cells=1L),session=session)
  stopifnot(!result$ok,result$unchanged,result$staging_unchanged,grepl('MATRIX_ASSOCIATION_PAIR_REQUIRED',conditionMessage(result$error),fixed=TRUE))
  TRUE
 }
 stopifnot(reject('computed_a',foreign),reject('computed_b',a))
 kept<-wb_session_promote_current(bundle,session,outputs=list(wb_ref_run(first$run$run_id,'matrix'),a,wb_ref_run(second$run$run_id,'matrix'),foreign))
 stopifnot(all(kept$promoted$status%in%c('ok','skipped')))
 id<-kept$promoted$artifact_id[kept$promoted$run_id==first$run$run_id&kept$promoted$output=='evidence']
 foreign_id<-kept$promoted$artifact_id[kept$promoted$run_id==second$run$run_id&kept$promoted$output=='evidence']
 wb_session_discard(session);session<-wb_session_new()
 retained<-observe('computed_a',wb_ref_artifact(id,'evidence'));session<-retained$session
 stopifnot(retained$run$outputs$observation$table$status=='recorded',retained$run$outputs$observation$table$paired,reject('computed_a',wb_ref_artifact(foreign_id,'evidence')))
 # Foundation intake has no issued invocation occurrence: ambiguous or changed
 # recorded bindings make the existing metadata owner return unknown.
 view<-wb_session_view(session)
 row<-DBI::dbGetQuery(view$con,"SELECT * FROM prov_run_entity_bindings WHERE entity_kind='matrix' AND entity_id='attached' AND direction='output'")
 stopifnot(nrow(row)==1L)
 extra<-row;extra$binding_name<-'ambiguous_fixture'
 DBI::dbAppendTable(view$con,'prov_run_entity_bindings',extra)
 observed_unknown<-observe('attached',wb_ref_artifact(id,'evidence'),FALSE);session<-observed_unknown$session
 stopifnot(observed_unknown$run$outputs$observation$table$status=='unknown',reject('attached',wb_ref_artifact(id,'evidence')))
 DBI::dbExecute(view$con,"DELETE FROM prov_run_entity_bindings WHERE entity_kind='matrix' AND entity_id='attached' AND binding_name='ambiguous_fixture'")
 DBI::dbExecute(view$con,"UPDATE prov_run_entity_bindings SET content_hash=? WHERE entity_kind='matrix' AND entity_id='attached' AND direction='output'",params=list(paste(rep('0',64),collapse='')))
 observed_unknown<-observe('attached',wb_ref_artifact(id,'evidence'),FALSE);session<-observed_unknown$session
 stopifnot(observed_unknown$run$outputs$observation$table$status=='unknown',reject('attached',wb_ref_artifact(id,'evidence')))
 DBI::dbExecute(view$con,"UPDATE prov_run_entity_bindings SET content_hash=? WHERE entity_kind='matrix' AND entity_id='attached' AND direction='output'",params=list(row$content_hash[[1L]]))
 wb_session_discard(session);session<-NULL
 stopifnot(wb_finalize_recipient_bundle(bundle)$ready);wb_close_bundle(bundle)
 stopifnot(file.rename(file.path(root,'source.bundle'),file.path(root,'relocated.bundle')))
 bundle<-wb_open_bundle(file.path(root,'relocated.bundle'));session<-wb_session_new()
 relocated<-observe('computed_a',wb_ref_artifact(id,'evidence'));session<-relocated$session
 stopifnot(relocated$run$outputs$observation$table$status=='recorded',relocated$run$outputs$observation$table$paired)
 evidence<-getOption('scworkbench.matrix_association_evidence',NULL)
 if(!is.null(evidence))jsonlite::write_json(list(status='PASS',attached='recorded_ingestion_not_sibling',staged='recorded',retained='recorded',relocated='recorded',foreign_same_values_rejected=TRUE,substituted_matrix_same_values_rejected=TRUE,foundation_ambiguous_binding_rejected=TRUE,foundation_changed_binding_identity_rejected=TRUE,negative_destination_unchanged=TRUE,negative_staging_unchanged=TRUE),evidence,auto_unbox=TRUE,pretty=TRUE)
 if(!is.null(evidence)) {
  wb_session_discard(session);session<-NULL;wb_close_bundle(bundle)
  fs::dir_copy(file.path(root,'relocated.bundle'),file.path(dirname(evidence),'producer-absent.bundle'))
  saveRDS(list(cells=cells,features=features,values=x,evidence_id=id),file.path(dirname(evidence),'READBACK_EXPECTED.rds'))
 }
 TRUE
}
