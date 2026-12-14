# Finite public methods live in the fixture; core assertions own authority,
# invocation lifetime, dependency closure, rollback and portable inspection.
test_staged_graph_public_source_contract <- function() {
 result <- wb_operation_pack_check('tests/fixtures/staged-graph',level='contract',trusted=TRUE,lib.loc=.libPaths())
 cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
 stopifnot(result$qualified,result$tests$executed==10L,result$tests$passed==10L,
   result$tests$failed==0L,result$tests$skipped==0L)
 TRUE
}

test_staged_graph_occurrence_integrity_contract <- function() {
 lib <- tempfile('staged_graph_lib_');dir.create(lib)
 before_lib <- .libPaths();root <- tempfile('staged_graph_integrity_')
 b <- NULL;session <- NULL
 on.exit({
   if(!is.null(session))try(wb_session_discard(session),silent=TRUE)
   if(!is.null(b))try(wb_close_bundle(b),silent=TRUE)
   try(wb_operation_pack_unload('nativemixed'),silent=TRUE)
   .libPaths(before_lib);unlink(c(root,lib),recursive=TRUE)
 },add=TRUE)
 log <- tempfile('staged_graph_install_')
 status <- system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
   shQuote(normalizePath('tests/fixtures/staged-graph'))),stdout=log,stderr=log)
 if(status!=0L)stop(paste(readLines(log),collapse='\n'))
 .libPaths(c(lib,before_lib));wb_operation_pack_load('scwbNativeMixedOwners')
 original <- jsonlite::read_json('tests/fixtures/native-mixed-owners/inst/scworkbench/operation-pack.json',simplifyVector=FALSE)
 registered <- .wb_operation_pack_registry$packs$nativemixed$registration
 for(op in original$operations) {
   actual <- Filter(function(x)identical(x$qualified_name,op$qualified_name),registered$manifest$operations)
   stopifnot(length(actual)==1L,identical(.wb_operation_pack_canonical_json(actual[[1L]]),
     .wb_operation_pack_canonical_json(op)))
 }
 for(file in c('graph.R','matrix.R','vector.R'))
   stopifnot(identical(readBin(file.path('tests/fixtures/native-mixed-owners/R',file),'raw',n=1e7),
     readBin(file.path('tests/fixtures/staged-graph/R',file),'raw',n=1e7)))
 for(op in original$operations) {
   abi <- original$operation_abis[[op$qualified_name]]
   expected <- .wb_operation_pack_v2_id(paste0('scworkbench.operation_pack.definition.v',abi),op)
   stopifnot(identical(registered$identity$operation_definition_identities[[op$qualified_name]],expected),
     identical(registered$identity$route_identities[[abi]]$distribution_identity,registered$identity$distribution_identity))
 }
 manifest_file <- system.file('scworkbench','operation-pack.json',package='scwbNativeMixedOwners')
 stopifnot(identical(registered$identity$manifest_source_identity$sha256,
   .wb_operation_pack_v2_file_sha256(manifest_file)))
 caps <- wb_operation_pack_capabilities(pack_abi_version='8')
 stopifnot(identical(caps$minimum_scworkbench,'0.1.4'),
   identical(unlist(caps$operation_abis,use.names=FALSE),c('3','4','5','7','8')),
   any(vapply(caps$declaration_branches,function(x)
     grepl('source_policy',x$schema_path,fixed=TRUE) &&
       'completed_staged_or_retained_v1' %in% unlist(x$values),logical(1))))
 for(change in c('missing','extra','unknown','wrong_contract','global_process_protocol')) {
   manifest <- registered$manifest
   if(change=='global_process_protocol')manifest$compatibility$process_protocol<-list(minimum='native-r-graph-v1',maximum='native-r-graph-v1')
   if(change=='missing')manifest$operation_abis[[1L]]<-NULL
   if(change=='extra')manifest$operation_abis$'nativemixed::absent'<-'8'
   if(change=='unknown')manifest$operation_abis[[1L]]<-'9'
   if(change=='wrong_contract')manifest$operation_abis$'nativemixed::transform_graph'<-'4'
   stopifnot(inherits(try(.wb_operation_pack_v8_normalize(manifest),silent=TRUE),'try-error'))
 }
 f <- wb_operation_pack_sdk_fixture(root);b <- f$bundle
 p <- wb_session_run_op(wb_session_new(),b,'nativemixed::matrix_to_graph',
   inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
 ns <- asNamespace('scworkbench');original_import <- get('.wb_graph_import_parts',ns);calls <- 0L
 replacement <- function(...) {calls <<- calls + 1L;original_import(...)}
 unlockBinding('.wb_graph_import_parts',ns);assign('.wb_graph_import_parts',replacement,ns);lockBinding('.wb_graph_import_parts',ns)
 child <- tryCatch(wb_session_run_op(p$session,b,'nativemixed::transform_graph',
   inputs=list(source=wb_ref_run(p$run$run_id,'result'))),finally={
     unlockBinding('.wb_graph_import_parts',ns);assign('.wb_graph_import_parts',original_import,ns);lockBinding('.wb_graph_import_parts',ns)
   });session <- child$session
 stopifnot(calls==1L)
 work <- session$staging_bundle
 path <- file.path(.wb_operation_pack_v2_store(work),child$run$operation_pack_transition$transition_id)
 checked <- .wb_operation_pack_v2_record_validate(path,load_payloads=TRUE)
 stopifnot(checked$ok)
 request <- checked$request;receipt <- checked$receipt;grant <- request$graph_read_grants[[1L]]
 stage <- attr(p$run$outputs$result,'graph_stage',exact=TRUE)
 issued <- list(stage=stage,guard=.wb_operation_pack_v8_stage_guard(stage))
 stopifnot(!is.null(issued$guard),is.null(grant$source_artifact_id),is.null(grant$source_snapshot_identity))
 .wb_operation_pack_v8_source_current(work,grant,issued)
 altered <- request
 altered$inputs[[1L]]$descriptor$staged_source$output_name <- 'other'
 error <- tryCatch(.wb_operation_pack_v8_record_assert(altered,receipt,path),error=identity)
 stopifnot(inherits(error,'error'),identical(error$code,'GRAPH_GRANT_INVALID'))
 altered_grant <- grant;altered_grant$staged_source$output_name <- 'other'
 error <- tryCatch(.wb_operation_pack_v8_source_headers(altered_grant$staged_source,
   .wb_operation_pack_v2_store(work)),error=identity)
 stopifnot(inherits(error,'error'))
 parent <- .wb_operation_pack_v8_source_headers(grant$staged_source,.wb_operation_pack_v2_store(work))
 files <- file.path(parent$path,c('request.json','receipt.json','state.json'))
 backups <- lapply(files,function(file)readBin(file,'raw',n=file.info(file)$size))
 restore <- function()for(i in seq_along(files))writeBin(backups[[i]],files[[i]])
 tryCatch({
   changed_request <- parent$request;changed_receipt <- parent$receipt
   changed_request$params$changed_after_production <- TRUE
   changed_request$request_identity <- NULL
   changed_request$request_identity <- .wb_operation_pack_v2_identity_scoped(
     parent$request$request_identity$scheme,'request excluding request_identity',changed_request)
   changed_receipt$request_identity <- changed_request$request_identity
   changed_receipt$receipt_identity <- NULL
   changed_receipt$receipt_identity <- .wb_operation_pack_v2_identity_scoped(
     parent$receipt$receipt_identity$scheme,'receipt excluding receipt_identity',changed_receipt)
   state <- jsonlite::read_json(files[[3L]],simplifyVector=FALSE);state$receipt_identity<-changed_receipt$receipt_identity
   for(i in seq_along(files))jsonlite::write_json(list(changed_request,changed_receipt,state)[[i]],files[[i]],auto_unbox=TRUE,null='null')
   error <- tryCatch(.wb_operation_pack_v8_source_current(work,grant,issued),error=identity)
   stopifnot(inherits(error,'error'),identical(error$code,'GRAPH_SOURCE_AUTHORITY_INVALID'))
 },finally=restore())
 .wb_operation_pack_v8_source_current(work,grant,issued)
 # Full explicit record validation still reads actual serialized graph data.
 parts <- file.path(parent$path,'outputs','result','graph.parts.ndjson')
 original <- readBin(parts,'raw',n=file.info(parts)$size)
 tryCatch({
   writeBin(charToRaw('{broken graph transport\n'),parts)
   bad <- .wb_operation_pack_v2_record_validate(parent$path,load_payloads=TRUE)
   stopifnot(!bad$ok)
 },finally=writeBin(original,parts))
 stopifnot(.wb_operation_pack_v2_record_validate(parent$path,load_payloads=TRUE)$ok)
 .wb_graph_stage_discard(stage)
 error <- tryCatch(.wb_operation_pack_v8_source_current(work,grant,issued),error=identity)
 stopifnot(inherits(error,'error'),identical(error$code,'GRAPH_SOURCE_AUTHORITY_INVALID'))
 TRUE
}

test_staged_graph_process_recovery_contract <- function() {
 package <- normalizePath(find.package('scworkbench'),mustWork=TRUE)
 stopifnot(file.exists(file.path(package,'Meta','package.rds')))
 root <- tempfile('staged_graph_process_');dir.create(root);dir.create(file.path(root,'packs'))
 on.exit(unlink(root,recursive=TRUE),add=TRUE)
 log <- file.path(root,'install.log')
 status <- system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(file.path(root,'packs'))),
   shQuote(normalizePath('tests/fixtures/ordinary-open-graph'))),stdout=log,stderr=log)
 if(status!=0L)stop(paste(readLines(log),collapse='\n'))
 script <- normalizePath('tests/fixtures/staged_graph_recovery_process.R')
 dll <- digest::digest(file=getLoadedDLLs()[['scworkbench']][['path']],algo='sha256')
 old <- Sys.getenv('R_LIBS',unset=NA_character_)
 on.exit(if(is.na(old))Sys.unsetenv('R_LIBS')else Sys.setenv(R_LIBS=old),add=TRUE)
 Sys.setenv(R_LIBS=paste(.libPaths(),collapse=.Platform$path.sep))
 for(mode in c('writer','loader','attacks','resume')) {
   log<-file.path(root,paste0(mode,'.log'))
   status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(script),mode,
     shQuote(root),shQuote(dirname(package)),dll),stdout=log,stderr=log)
   output<-readLines(log,warn=FALSE);cat('STAGED_GRAPH_CHILD',mode,'exit',status,'\n');writeLines(output)
   stopifnot(status==0L,any(trimws(output)==paste('STAGED_GRAPH_PROCESS_OK',mode)))
 }
 TRUE
}
