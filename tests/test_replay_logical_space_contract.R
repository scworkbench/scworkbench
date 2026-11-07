# Logical names are replayed; execution occurrences and native trees remain fresh.
test_replay_logical_space_contract <- function() {
  wb_operation_pack_load('scwbCompletedProducerFixture')
  root <- tempfile('logical-space-replay-');dir.create(root)
  on.exit(unlink(root,recursive=TRUE),add=TRUE)
  b <- wb_init_bundle(file.path(root,'source.bundle'))
  wb_define_cells(b,c('a','b','c','d'))
  wb_attach_matrix(b,'counts',matrix(as.integer(1:8),2L,
    dimnames=list(c('g1','g2'),c('a','b','c','d'))),feature_type='gene')
  wb_cell_set_add(b,'fit',c('a','b'));wb_cell_set_add(b,'query',c('c','d'))
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
  blank <- file.path(root,'blank.bundle');fs::dir_copy(b$dir,blank);b <- wb_open_bundle(b$dir)
  x <- wb_session_run_op(wb_session_new(),b,'completedfixture::emit',inputs=list(matrix='counts',cell_set='set:fit',min_cells=1L))
  y <- wb_session_run_op(x$session,b,'completedfixture::project',inputs=list(query_matrix='counts',
    model=wb_ref_run(x$run$run_id,'model'),cell_set='set:query',min_cells=1L,space_id_out='explicit_query'))
  p <- wb_session_promote_current(b,y$session,outputs='projection_summary');wb_session_discard(y$session)
  plan <- wb_target_reproduction_plan(b,paste0('artifact:',p$promoted$artifact_id[p$promoted$output=='projection_summary']))
  wb_close_bundle(b)
  targets <- .wb_target_replay_space_targets(plan)
  stopifnot(identical(targets[[x$run$run_id]]$targets$space,x$run$outputs$space$space_id),
    is.null(targets[[y$run$run_id]]))
  reject_map <- function(bad)stopifnot(inherits(tryCatch(.wb_target_replay_space_targets(bad),error=identity),'error'))
  rows <- plan$durable_outputs
  selected <- which(rows$run_id==x$run$run_id & rows$entity_kind=='space' & rows$binding_name=='space')
  stopifnot(length(selected)==1L)
  bad <- plan;bad$durable_outputs <- rows[-selected,,drop=FALSE];reject_map(bad)
  bad <- plan;extra <- rows[selected,,drop=FALSE];extra$entity_id <- 'ambiguous';bad$durable_outputs <- rbind(rows,extra);reject_map(bad)
  bad <- plan;bad$durable_outputs$entity_kind[selected] <- 'matrix';reject_map(bad)
  model_row <- which(rows$run_id==x$run$run_id & rows$entity_kind=='model_ref')
  bad <- plan;bad$durable_outputs$entity_id[model_row] <- 'scvi|foreign|foreign';reject_map(bad)
  bad <- plan;extra <- rows[selected,,drop=FALSE];extra$run_id <- y$run$run_id;extra$binding_name <- 'space';bad$durable_outputs <- rbind(rows,extra);reject_map(bad)
  ns <- asNamespace('scworkbench');connection <- NULL
  old <- options()[c('scworkbench.logical_space_capture','scworkbench.logical_space_fault',
    'scworkbench.target_reproduction_test_hook','scworkbench.operation_pack_v2_test_hook')]
  on.exit(options(old),add=TRUE)
  options(scworkbench.logical_space_capture=function(con)connection<<-con)
  trace('.wb_target_replay_space_allocate',where=ns,print=FALSE,tracer=quote({
    capture <- getOption('scworkbench.logical_space_capture');if(is.function(capture))capture(bundle$con)
  }))
  traced <- TRUE;on.exit(if(traced)untrace('.wb_target_replay_space_allocate',where=ns),add=TRUE)
  registry <- .wb_operation_pack_registry;record <- registry$operations[['completedfixture::emit']]
  pack <- registry$packs[[record$namespace]];original <- pack$registration$runners[['completedfixture::emit']]
  on.exit({pack$registration$runners[['completedfixture::emit']]<-original;registry$packs[[record$namespace]]<-pack},add=TRUE)
  pack$registration$runners[['completedfixture::emit']] <- function(readers,writers,params,context) {
    original(readers,writers,params,context)
    if(identical(getOption('scworkbench.logical_space_fault'),'callback'))stop('forced logical-space callback fault')
  }
  registry$packs[[record$namespace]] <- pack
  for(fault in c('callback','verification','publication')) {
    options(scworkbench.logical_space_fault=fault)
    options(scworkbench.target_reproduction_test_hook=function(event,...) {
      stopifnot(is.null(connection@ref$wb_target_replay_space_targets))
      if(identical(getOption('scworkbench.logical_space_fault'),'verification'))stop('forced logical-space verification fault')
      NULL
    })
    options(scworkbench.operation_pack_v2_test_hook=function(event,...) {
      if(identical(event,'before_publication') && identical(getOption('scworkbench.logical_space_fault'),'publication'))
        stop('forced logical-space publication fault')
    })
    destination <- file.path(root,paste0(fault,'.bundle'));fs::dir_copy(blank,destination)
    error <- tryCatch(wb_target_execute_plan(plan,destination),error=identity)
    stopifnot(inherits(error,'error'),grepl('forced logical-space',conditionMessage(error)),
      is.null(connection@ref$wb_target_replay_space_targets))
    cat('SCOPED_LOGICAL_TARGET_CLEARED',fault,'\n')
  }
  options(scworkbench.logical_space_fault=NULL,scworkbench.operation_pack_v2_test_hook=NULL)
  result <- wb_target_execute_plan(plan,destination)
  stopifnot(result$status=='promoted_and_verified',is.null(connection@ref$wb_target_replay_space_targets),
    !any(result$run_map$replay_run_id %in% plan$run_order))
  replay <- wb_open_bundle(destination)
  stopifnot(all(c(x$run$outputs$space$space_id,'explicit_query') %in% wb_spaces(replay)$space_id))
  wb_close_bundle(replay)
  untrace('.wb_target_replay_space_allocate',where=ns);traced <- FALSE
  cat('LOGICAL_SPACE_BINDINGS_NEGATIVES_SCOPE_AND_RETRY_PASS\n');TRUE
}
