# Coordinated no-fit integration: install core completed-producer fixture,
# scwbRepresentation and scwbLatent before this focused composite check.
# Supplied root retains inspectable plans, receipts and closed bundles.
test_completed_producer_replay_contract <- function(root = NULL) {
for(pack in c('scwbCompletedProducerFixture','scwbRepresentation','scwbLatent'))wb_operation_pack_load(pack)
ns<-asNamespace('scworkbench')
  if(is.null(root)) {root<-tempfile('completed-producer-replay-');on.exit(unlink(root,recursive=TRUE),add=TRUE)}
  dir.create(root)
b<-wb_init_bundle(file.path(root,'source.bundle'))
wb_define_cells(b,c('a','b','c','d'))
wb_attach_matrix(b,'counts',matrix(as.integer(1:8),2L,dimnames=list(c('g1','g2'),c('a','b','c','d'))),feature_type='gene')
wb_cell_set_add(b,'fit',c('a','b'));wb_cell_set_add(b,'query',c('c','d'))
contrasts<-wb_import_table(b,wb_prim_obs_table(data.frame(feature=rep(c('g1','g2'),2),observation=rep(c('x','y'),each=2),value=as.double(1:4))),
 'contrasts',list(inputs=list(wb_source_input(source_id='fixed_fixture',role='ground_table',format='wb_primitive',scope='in_memory'))),c('feature','observation'))
stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
fs::dir_copy(file.path(root,'source.bundle'),file.path(root,'blank.bundle'));b<-wb_open_bundle(file.path(root,'source.bundle'))
x<-wb_session_run_op(wb_session_new(),b,'completedfixture::emit',inputs=list(matrix='counts',cell_set='set:fit',min_cells=1L))
y<-wb_session_run_op(x$session,b,'completedfixture::project',inputs=list(query_matrix='counts',model=wb_ref_run(x$run$run_id,'model'),cell_set='set:query',min_cells=1L))
union_args<-function(model,summary,reference,query)list(reference_space=reference,query_space=query,model=model,projection_summary=summary,space_id_out='fixture_union',min_cells=1L)
u<-wb_session_run_op(y$session,b,'scwblatent::model_bound_latent_union',inputs=union_args(wb_ref_run(x$run$run_id,'model'),wb_ref_run(y$run$run_id,'projection_summary'),wb_ref_run(x$run$run_id,'space'),wb_ref_run(y$run$run_id,'space')))
pca_args<-function(loadings,summary)list(contrasts=contrasts,loadings=loadings,fit_summary=summary,mode='centered_unscaled_contrast',feature_col='feature',observation_col='observation',value_col='value')
z<-wb_session_run_op(x$session,b,'scwbrepresentation::pca_contrast_project',inputs=pca_args(wb_ref_run(x$run$run_id,'loadings'),wb_ref_run(x$run$run_id,'fit_summary')))
stage<-wb_session_view(z$session)
stopifnot(DBI::dbGetQuery(b$con,'SELECT count(*) n FROM prov_commits')$n[[1L]]==0L,
 DBI::dbGetQuery(stage$con,'SELECT count(*) n FROM prov_commits')$n[[1L]]==0L)
ids<-function(outputs)lapply(outputs,function(value)get('.wb_prov_payload_identity',ns)(NULL,value)$content_sha256)
stage_pca<-ids(z$run$outputs);stage_union<-ids(u$run$outputs['union_summary'])
before_coordinates<-wb_space(stage,'fixture_union');attr(before_coordinates,'scworkbench_payload_read')<-NULL
selectors<-list(wb_ref_run(x$run$run_id,'model'),wb_ref_run(x$run$run_id,'loadings'),wb_ref_run(x$run$run_id,'fit_summary'),wb_ref_run(y$run$run_id,'projection_summary'))
promoted<-wb_session_promote_current(b,y$session,outputs=selectors)
artifact<-function(rid,name){rows<-promoted$promoted;id<-rows$artifact_id[rows$run_id==rid&rows$output==name];stopifnot(length(id)==1L);id}
model_id<-artifact(x$run$run_id,'model');load_id<-artifact(x$run$run_id,'loadings');summary_id<-artifact(x$run$run_id,'fit_summary');projection_id<-artifact(y$run$run_id,'projection_summary')
fit_space<-x$run$outputs$space$space_id;query_space<-y$run$outputs$space$space_id
invisible(wb_session_discard(y$session))
rp<-wb_session_run_op(wb_session_new(),b,'scwbrepresentation::pca_contrast_project',inputs=pca_args(wb_ref_artifact(load_id,'loadings'),wb_ref_artifact(summary_id,'fit_summary')))
ru<-wb_session_run_op(wb_session_new(),b,'scwblatent::model_bound_latent_union',inputs=union_args(wb_ref_artifact(model_id,'model'),wb_ref_artifact(projection_id,'projection_summary'),fit_space,query_space))
after_coordinates<-wb_space(wb_session_view(ru$session),'fixture_union');attr(after_coordinates,'scworkbench_payload_read')<-NULL
stopifnot(identical(stage_pca,ids(rp$run$outputs)),identical(stage_union,ids(ru$run$outputs['union_summary'])),identical(before_coordinates,after_coordinates))
cat('STAGED_RETAINED_FULL_SCIENTIFIC_IDENTITIES_AND_UNION_COORDINATES_EQUAL\n')
pp<-wb_session_promote_current(b,rp$session,outputs=names(rp$run$outputs));invisible(wb_session_discard(rp$session))
pu<-wb_session_promote_current(b,ru$session,outputs='union_summary');invisible(wb_session_discard(ru$session))
m<-wb_session_run_op(wb_session_new(),b,'completedfixture::matrix_copy',inputs=list(matrix='counts',cell_set='all',min_cells=1L))
pm<-wb_session_promote_current(b,m$session,outputs=names(m$run$outputs));invisible(wb_session_discard(m$session))
matrix_plan<-wb_target_reproduction_plan(b,paste0('artifact:',pm$promoted$artifact_id[pm$promoted$output=='summary']))
pca_plan<-wb_target_reproduction_plan(b,paste0('artifact:',pp$promoted$artifact_id[pp$promoted$output=='summary']))
union_plan<-wb_target_reproduction_plan(b,paste0('artifact:',pu$promoted$artifact_id[pu$promoted$output=='union_summary']))
saveRDS(matrix_plan,file.path(root,'matrix-plan.rds'));saveRDS(pca_plan,file.path(root,'pca-plan.rds'));saveRDS(union_plan,file.path(root,'union-plan.rds'))
jsonlite::write_json(list(pca=pca_plan$durable_outputs,union=union_plan$durable_outputs),file.path(root,'LOGICAL_BINDINGS.json'),pretty=TRUE,auto_unbox=TRUE)
wb_close_bundle(b)
for(target in c('pca','union','matrix')){
 destination<-file.path(root,paste0(target,'-replay.bundle'));fs::dir_copy(file.path(root,'blank.bundle'),destination)
 plan<-switch(target,pca=pca_plan,union=union_plan,matrix=matrix_plan)
 result<-wb_target_execute_plan(plan,destination)
 stopifnot(result$status=='promoted_and_verified',all(result$verification$verification_status=='verified'),all(result$verification$replay_equivalence_policy=='exact_canonical_value'))
 jsonlite::write_json(result,file.path(root,paste0(toupper(target),'_REPLAY.json')),pretty=TRUE,auto_unbox=TRUE)
 cat('EXACT_FRESH_SOURCE_ONLY_REPLAY_PASS',target,'\n')
}
jsonlite::write_json(list(status='PASS_STAGED_RETAINED_AND_EXACT_REPLAY',zero_commits_before_explicit_promotion=TRUE,pca_full_content_identical=TRUE,union_summary_full_content_identical=TRUE,union_coordinates_identical=TRUE,new_scientific_fits=0),file.path(root,'RESULT.json'),pretty=TRUE,auto_unbox=TRUE)

  TRUE
}
