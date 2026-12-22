# SDK authority/lifetime regressions: real workspaces and graph stages, not mocks.
test_sdk_failed_fresh_workspace_cleanup_contract <- function() {
 root <- tempfile('sdk_fresh_owner_');b <- wb_init_bundle(root);wb_define_cells(b,'c1')
 on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)},add=TRUE)
 stage_root <- .wb_session_stage_root()
 inventory <- function()sort(list.dirs(stage_root,recursive=FALSE,full.names=TRUE))
 for(explicit in c(FALSE,TRUE)) {
   before <- inventory();s <- if(explicit)wb_session_new()else NULL
   r <- wb_operation_pack_sdk_run(b,'missingpack::missing_operation',list(),session=s)
   stopifnot(!r$ok,r$unchanged,r$staging_unchanged,
     grepl("Operation 'missingpack::missing_operation' requires its exact compatible operation pack.",conditionMessage(r$error),fixed=TRUE),
     identical(inventory(),before))
   if(explicit) {
     stopifnot(is.null(s$staging_bundle),is.null(s$staging_dir))
     invisible(wb_session_discard(s));stopifnot(identical(inventory(),before))
   }
   cat('SDK_FRESH_FAILURE_CLEANUP_PASS explicit=',explicit,'\n',sep='')
 }
 caps <- wb_operation_pack_capabilities("R", "graph")
 guide <- system.file("sdk", "operation-packs", "GRAPH_GUIDE.md", package = "scworkbench")
 # Check that both examples identify the producer output, independent of prose.
 examples <- paste(readLines(guide), collapse = " ")
 stopifnot(length(caps$capabilities) == 1L,
   grepl('wb_ref_run(subgraph$run$run_id, "result")', examples, fixed = TRUE),
   grepl('wb_ref_artifact(graph_id, "result")', examples, fixed = TRUE))
 TRUE
}

test_sdk_existing_workspace_and_borrowed_graph_custody_contract <- function() {
 root <- tempfile('sdk_graph_owners_');dir.create(root);lib <- file.path(root,'library');dir.create(lib)
 ns <- asNamespace('scworkbench');registry <- .wb_operation_pack_registry
 previous_packs <- registry$packs;previous_ops <- registry$operations;old_lib <- .libPaths()
 b <- NULL;sessions <- list();stages <- list()
 on.exit({
   for(s in rev(sessions))try(wb_session_discard(s),silent=TRUE)
   for(stage in stages)try(.wb_graph_stage_discard(stage),silent=TRUE)
   if(!is.null(b))try(wb_close_bundle(b),silent=TRUE)
   registry$packs <- previous_packs;registry$operations <- previous_ops
   if ("scwbNativeMixedOwners" %in% loadedNamespaces() &&
       identical(dirname(getNamespaceInfo(asNamespace("scwbNativeMixedOwners"), "path")), lib))
     unloadNamespace("scwbNativeMixedOwners")
   .libPaths(old_lib);unlink(root,recursive=TRUE)
 },add=TRUE)
 log <- file.path(root,'install.log')
 status <- system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
   shQuote(normalizePath('tests/fixtures/staged-graph'))),stdout=log,stderr=log)
 if(status!=0L)stop(paste(readLines(log),collapse='\n'))
 .libPaths(c(lib,old_lib));wb_operation_pack_load('scwbNativeMixedOwners')
 f <- wb_operation_pack_sdk_fixture(file.path(root,'source'));b <- f$bundle
 inventory <- function()sort(list.dirs(.wb_session_stage_root(),recursive=FALSE,full.names=TRUE))
 produce <- function(s=wb_session_new())wb_session_run_op(s,b,'nativemixed::matrix_to_graph',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 guard <- function(p) {
   stage <- attr(p$run$outputs$result,'graph_stage',exact=TRUE)
   value <- .wb_operation_pack_v8_stage_guard(stage)
   stopifnot(!is.null(value));value
 }
 for(point in c('before_publication','published')) {
   p <- produce();sessions[[length(sessions)+1L]] <- p$session
   stage <- attr(p$run$outputs$result,'graph_stage',exact=TRUE);stages[[length(stages)+1L]] <- stage
   before <- inventory();source_before <- guard(p);seal_before <- stage$seal
   workspace <- p$session$staging_dir
   failed <- wb_operation_pack_sdk_run(b,'nativemixed::transform_graph',
     list(source=wb_ref_run(p$run$run_id,'result')),fault=point,session=p$session)
   stopifnot(!failed$ok,failed$unchanged,failed$staging_unchanged,
     grepl('SDK injected publication failure.',conditionMessage(failed$error),fixed=TRUE),
     identical(before,inventory()),dir.exists(workspace),identical(source_before,guard(p)),identical(seal_before,stage$seal))
   retry <- wb_session_run_op(p$session,b,'nativemixed::transform_graph',
     inputs=list(source=wb_ref_run(p$run$run_id,'result')))
   sessions[[length(sessions)+1L]] <- retry$session
   stopifnot(identical(guard(p),source_before),is.environment(attr(retry$run$outputs$result,'graph_stage',exact=TRUE)))
   invisible(wb_session_discard(retry$session))
   cat('SDK_EXISTING_GRAPH_FAULT_RETRY_PASS',point,'\n')
 }
 # A newly staged clone must not acquire ownership of these pre-existing runs.
 p <- produce();sessions[[length(sessions)+1L]] <- p$session
 stage <- attr(p$run$outputs$result,'graph_stage',exact=TRUE);stages[[length(stages)+1L]] <- stage
 borrowed <- wb_session_new();borrowed$runs <- p$session$runs
 borrowed$head_run_id <- p$session$head_run_id;borrowed$active <- p$session$active
 before <- inventory();source_before <- guard(p)
 # Keep the producer live. A second writer needs its own source bundle.
 competing <- tryCatch(wb_operation_pack_sdk_run(b,'missingpack::missing_operation',list(),session=borrowed),error=identity)
 stopifnot(inherits(competing,'scwb_session_reserved'),identical(source_before,guard(p)))
 peer <- wb_operation_pack_sdk_fixture(file.path(root,'peer'))$bundle
 failed <- tryCatch(wb_operation_pack_sdk_run(peer,'missingpack::missing_operation',list(),session=borrowed),
   finally=wb_close_bundle(peer))
 stopifnot(!failed$ok,failed$unchanged,failed$staging_unchanged,identical(before,inventory()),
   is.null(borrowed$staging_bundle),is.null(borrowed$staging_dir),identical(source_before,guard(p)))
 retry <- wb_session_run_op(p$session,b,'nativemixed::staged_graph_to_table',
   inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 sessions[[length(sessions)+1L]] <- retry$session
 stopifnot(retry$run$outputs$summary$table$nodes==as.character(length(f$selected)))
 invisible(wb_session_discard(retry$session))
 cat('SDK_UNSTAGED_BORROWED_GRAPH_CUSTODY_PASS\n')
 # A durable caller owns its workspace/CURRENT even when the helper rejects.
 durable <- wb_session_create(b,file.path(root,'sessions'),'sdk_owner')
 p <- produce(durable);sessions[[length(sessions)+1L]] <- p$session
 stage <- attr(p$run$outputs$result,'graph_stage',exact=TRUE);stages[[length(stages)+1L]] <- stage
 workspace <- p$session$durable$workspace;pointer <- file.path(workspace,'CURRENT.json')
 before <- inventory();current_before <- readBin(pointer,'raw',n=file.info(pointer)$size);source_before <- guard(p)
 failed <- wb_operation_pack_sdk_run(b,'missingpack::missing_operation',list(),session=p$session)
 stopifnot(!failed$ok,failed$unchanged,failed$staging_unchanged,dir.exists(workspace),
   identical(before,inventory()),identical(source_before,guard(p)),
   identical(current_before,readBin(pointer,'raw',n=file.info(pointer)$size)))
 wb_close_bundle(wb_session_view(p$session))
 resumed <- wb_session_resume(b,workspace);sessions[[length(sessions)+1L]] <- resumed
 stopifnot(identical(resumed$durable$workspace,workspace),
   identical(current_before,readBin(pointer,'raw',n=file.info(pointer)$size)),identical(before,inventory()))
 retry <- wb_session_run_op(resumed,b,'nativemixed::staged_graph_to_table',
   inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 sessions[[length(sessions)+1L]] <- retry$session
 stopifnot(retry$run$outputs$summary$table$nodes==as.character(length(f$selected)))
 invisible(wb_session_discard(retry$session));.wb_graph_stage_discard(stage)
 cat('SDK_DURABLE_CURRENT_RESUME_REUSE_PASS\n')
 TRUE
}
