# Scientific arithmetic lives in the public fixture. These tests own selection,
# source authority, unchanged routes, retained audit and SDK discoverability.
test_matrix_subset_public_contract <- function() {
  r<-wb_operation_pack_check('tests/fixtures/matrix-subset',level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(r$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(r$qualified,r$tests$executed==5L,r$tests$passed==5L,r$tests$failed==0L,r$tests$skipped==0L)
  TRUE
}
test_matrix_subset_owning_routes_contract <- function() {
  r<-wb_operation_pack_check('tests/fixtures/matrix-subset-mixed',level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(r$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(r$qualified,r$tests$executed==1L,r$tests$passed==1L,r$tests$failed==0L,r$tests$skipped==0L)
  mixed <- wb_operation_pack_manifest_validate("tests/fixtures/matrix-subset-mixed/inst/scworkbench/operation-pack.json")$manifest
  old<-jsonlite::read_json('tests/fixtures/staged-graph/inst/scworkbench/operation-pack.json',simplifyVector=FALSE)
  for(op in old$operations){
    expected <- .wb_operation_pack_v2_id("scworkbench.operation.definition", op)
    actual <- Filter(function(x) identical(x$qualified_name, op$qualified_name), mixed$operations)
    stopifnot(length(actual)==1L, identical(.wb_operation_pack_v2_id("scworkbench.operation.definition", actual[[1L]]), expected))
  }
  for(file in c('matrix.R','vector.R','graph.R','staged_graph.R'))stopifnot(identical(
    readBin(file.path('tests/fixtures/staged-graph/R',file),'raw',n=1e7),
    readBin(file.path('tests/fixtures/matrix-subset-mixed/R',file),'raw',n=1e7)))
  TRUE
}
test_matrix_subset_binding_authority_contract <- function() {
  lib<-tempfile('matrix_subset_authority_lib_');dir.create(lib);old_lib<-.libPaths()
  registry<-.wb_operation_pack_registry;old_packs<-registry$packs;old_operations<-registry$operations
  b<-session<-restore<-NULL
  on.exit({
    if(is.function(restore))restore()
    if(!is.null(session))try(wb_session_discard(session),silent=TRUE)
    if(!is.null(b))try(wb_close_bundle(b),silent=TRUE)
    registry$packs<-old_packs;registry$operations<-old_operations
    if('scwbNativeMatrixFixture'%in%loadedNamespaces())try(unloadNamespace('scwbNativeMatrixFixture'),silent=TRUE)
    .libPaths(old_lib);unlink(lib,recursive=TRUE)
  },add=TRUE)
  log<-tempfile(fileext='.log')
  status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
    shQuote(normalizePath('tests/fixtures/matrix-subset'))),stdout=log,stderr=log)
  if(status!=0L)stop(paste(readLines(log),collapse='\n'))
  .libPaths(c(lib,old_lib));wb_operation_pack_load('scwbNativeMatrixFixture')
  registration<-.wb_operation_pack_registry$packs$nativematrixfixture$registration
  manifest <- jsonlite::read_json("tests/fixtures/matrix-subset/inst/scworkbench/operation-pack.json")
  stopifnot(length(manifest$operations)==3L, identical(.wb_operation_pack_canonical_json(manifest),.wb_operation_pack_canonical_json(registration$manifest)))
  for(op in manifest$operations) stopifnot(identical(
    registration$identity$operation_definition_identities[[op$qualified_name]],
    .wb_operation_pack_v2_id("scworkbench.operation.definition",op)))
  for(bad in c("missing","duplicate","unknown","selector","block")){
    m <- manifest
    if(bad=="missing") m$operations[[3L]]$inputs[[1L]]$participation <- NULL
    if(bad=="duplicate") m$operations[[3L]] <- m$operations[[1L]]
    if(bad=="unknown") m$operations[[3L]]$inputs[[1L]]$read_mode <- "unknown"
    if(bad=="selector") m$operations[[3L]]$inputs[[1L]]$feature_selection_parameter <- "undeclared"
    if(bad=="block") m$operations[[3L]]$inputs[[1L]]$block_size_parameter <- "undeclared"
    stopifnot(inherits(try(wb_operation_pack_manifest_validate(m),silent=TRUE),"try-error"))
  }
  f<-wb_operation_pack_sdk_matrix_fixture(tempfile('matrix_subset_authority_'));b<-f$bundle
  wb_attach_matrix(b,'same_shape_other',f$values+100,feature_type='feature')
  wanted<-c('f3','f4');x<-list(matrix='source',features=wanted,output_matrix_id='selected',cell_set=f$cell_set,min_cells=1L,chunk_size=2L)
  r<-wb_session_run_op(wb_session_new(),b,'nativematrixfixture::subset_matrix_only',inputs=x);session<-r$session
  path <- .wb_pack_call_path(session$staging_bundle,r$run$run_id)
  record <- .wb_operation_pack_record_validate(path,load_payloads=TRUE)
  ledger <- record$ledger
  value <- record$retained_payloads$matrix
  source <- .wb_operation_pack_v5_matrix_source(session$staging_bundle,"source")
  stopifnot(record$ok, identical(unlist(ledger$parameters$features,use.names=FALSE),wanted),
    identical(ledger$inputs[[1L]]$source$content_identity,source$content_identity),
    identical(value$feature_id,wanted), identical(value$cell_id,f$selected),
    ledger$reads[[1L]]$call_count==2L, ledger$reads[[1L]]$completion=="complete",
    !dir.exists(file.path(path,"inputs")))
  # The invocation must still agree with its retained feature selection.
  file <- file.path(path,"invocation.json")
  original <- readBin(file,"raw",n=file.info(file)$size)
  altered <- ledger
  altered$parameters$features <- rev(altered$parameters$features)
  tryCatch({
    jsonlite::write_json(altered,file,auto_unbox=TRUE,null="null",digits=NA)
    rejected <- try(wb_session_promote_current(b,session,outputs="matrix"),silent=TRUE)
    stopifnot(inherits(rejected,"try-error"), !"selected" %in% wb_matrices(b)$matrix_id)
  }, finally=writeBin(original,file))
  # Reuse the exact staged output, then its registered retained matrix.
  child_x <- x
  child_x$matrix <- wb_ref_run(r$run$run_id,"matrix")
  child_x$features <- "f1"
  child_x$output_matrix_id <- "outside_scope"
  outside <- wb_operation_pack_sdk_run(b,"nativematrixfixture::subset_matrix_only",child_x,session=session)
  stopifnot(!outside$ok,outside$unchanged)
  child_x$features <- "f4"
  child_x$output_matrix_id <- "scope_child"
  child <- wb_session_run_op(session,b,"nativematrixfixture::subset_matrix_only",inputs=child_x)
  session <- child$session
  expected <- (f$values["f4",f$selected,drop=FALSE]*.25-.5)*.25-.5
  stopifnot(identical(as.matrix(wb_slice(wb_session_view(session),"scope_child")),expected))
  dag <- wb_session_dag(session)
  stopifnot(any(dag$edges$from==paste0("run:",r$run$run_id) &
    dag$edges$to==paste0("run:",child$run$run_id) & dag$edges$edge_type=="input_run_ref"))
  wb_session_promote_current(b,session,outputs="matrix")
  wb_session_discard(session);session<-NULL
  child_x$matrix <- "selected"
  child_x$output_matrix_id <- "retained_scope"
  retained <- wb_session_run_op(wb_session_new(),b,"nativematrixfixture::subset_matrix_only",inputs=child_x)
  session <- retained$session
  stopifnot(identical(as.matrix(wb_slice(wb_session_view(session),"retained_scope")),expected))
  wb_session_discard(session);session<-NULL
  # Existing source guard must still authenticate the original full foundation,
  # independently of the smaller requested logical axes.
  ns<-asNamespace('scworkbench');original<-get('.wb_operation_pack_v5_sources_assert_current',ns)
  work<-NULL
  replacement<-function(bundle,request,inputs){work<<-bundle;original(bundle,request,inputs)}
  unlockBinding('.wb_operation_pack_v5_sources_assert_current',ns);assign('.wb_operation_pack_v5_sources_assert_current',replacement,ns);lockBinding('.wb_operation_pack_v5_sources_assert_current',ns)
  previous<-getOption('scworkbench.operation_pack_v2_test_hook',NULL)
  restore<-function(){options(scworkbench.operation_pack_v2_test_hook=previous);unlockBinding('.wb_operation_pack_v5_sources_assert_current',ns);assign('.wb_operation_pack_v5_sources_assert_current',original,ns);lockBinding('.wb_operation_pack_v5_sources_assert_current',ns)}
  options(scworkbench.operation_pack_v2_test_hook=function(event,...){if(event=='before_dispatch'){
    stopifnot(!is.null(work));other<-wb_matrix_fragments(work,'same_shape_other')$path[[1L]]
    DBI::dbExecute(work$con,"UPDATE matrix_fragments SET path=? WHERE matrix_id='source'",params=list(other))
  }})
  x$output_matrix_id<-'bad_source'
  failed<-wb_operation_pack_sdk_run(b,'nativematrixfixture::subset_matrix_only',x)
  stopifnot(!failed$ok,identical(failed$before,failed$after),!dir.exists(work$dir),identical(failed$error$code,'PRIMITIVE_SOURCE_STALE'))
  restore();restore<-NULL
  x$output_matrix_id<-'retry_source'
  retry<-wb_session_run_op(wb_session_new(),b,'nativematrixfixture::subset_matrix_only',inputs=x);session<-retry$session
  stopifnot(identical(as.matrix(wb_slice(wb_session_view(session),'retry_source')),f$values[wanted,f$selected,drop=FALSE]*.25-.5))
  TRUE
}
test_matrix_subset_sdk_discovery_contract <- function() {
  caps <- wb_operation_pack_capabilities("R", "matrix")
  stopifnot(length(caps$capabilities) == 1L,
    file.exists(system.file("sdk", "operation-packs", "MATRIX_SELECTIONS.md", package="scworkbench")))
  path<-tempfile('matrix_subset_sdk_');on.exit(unlink(path,recursive=TRUE),add=TRUE)
  result<-wb_operation_pack_scaffold(path,'scwbSubsetDiscovery','subsetdiscovery','Public Author','author@example.org')
  stopifnot(identical(result$contract,caps$contract),
    identical(jsonlite::read_json(result$manifest)$operations[[1L]]$inputs[[1L]]$feature_selection_parameter,'features'),wb_operation_pack_check(path,level='static')$qualified)
  check<-wb_operation_pack_check(path,level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(check$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(check$qualified,check$tests$executed==1L,check$tests$passed==1L,check$tests$skipped==0L)
  TRUE
}

# Generic native9 occurrence capture uses accepted history owners, including
# equal-content replacement and explicitly unknown initial foundations.
test_matrix_subset_producer_history_contract <- function() {
  env <- new.env(parent = environment())
  sys.source('tests/test_reusable_output_replacement_contract.R', env)
  f <- env$.replacement_fixture('matrix', matrix_subset = TRUE)
  on.exit(f$close(), add = TRUE); b <- f$b
  sessions <- list(); on.exit(for(s in sessions)try(wb_session_discard(s),silent=TRUE),add=TRUE)
  features <- c('f2','f3')
  consume <- function(source, target) {
    r <- wb_session_run_op(wb_session_new(), b,
      'nativematrixfixture::subset_matrix_only', inputs=list(matrix=source,
        features=features,output_matrix_id=target,output_mode='stream',
        transform='affine',chunk_size=2L,min_cells=1L))
    sessions[[length(sessions)+1L]] <<- r$session
    stopifnot(identical(names(r$run$outputs),'matrix'))
    r
  }
  retain <- function(r, outputs='matrix') {
    wb_session_promote_current(b,r$session,outputs=outputs)
    invisible(wb_session_discard(r$session))
  }
  # Intake has a real producer. Make that producer binding unavailable only
  # in this owned test bundle, observe unknown (never guess it), then restore
  # the exact original rows before the retained-history cases.
  source_rows <- DBI::dbGetQuery(b$con,"SELECT rowid,* FROM prov_run_entity_bindings WHERE direction='output' AND entity_kind='matrix' AND entity_id='source' ORDER BY rowid")
  restore_source <- TRUE
  on.exit(if(restore_source)DBI::dbAppendTable(b$con,'prov_run_entity_bindings',source_rows),add=TRUE,after=FALSE)
  DBI::dbExecute(b$con,"DELETE FROM prov_run_entity_bindings WHERE direction='output' AND entity_kind='matrix' AND entity_id='source'")
  unknown <- consume('source','unknown_child')
  stopifnot(identical(unknown$run$inputs$primitive_source_occurrences$matrix$status,'unknown'))
  invisible(wb_session_discard(unknown$session))
  DBI::dbAppendTable(b$con,'prov_run_entity_bindings',source_rows);restore_source <- FALSE
  stopifnot(identical(source_rows,DBI::dbGetQuery(b$con,"SELECT rowid,* FROM prov_run_entity_bindings WHERE direction='output' AND entity_kind='matrix' AND entity_id='source' ORDER BY rowid")))
  first <- f$generic();retain(first,f$closure)
  original <- wb_entity_certificate(b,'matrix','answer')
  child <- consume('answer','subset_child')
  header <- env$.replacement_request(child$session$staging_bundle,child)
  retain(child)
  expected <- f$expected[features,,drop=FALSE]*.25-.5
  stopifnot(identical(f$values('subset_child'),expected),
    identical(wb_feature_ids(b,'subset_child'),features),
    identical(child$run$inputs$primitive_source_occurrences$matrix$status,'recorded'),
    identical(child$run$inputs$primitive_source_occurrences$matrix$producer_occurrence$run_id,
      first$run$run_id))
  rows <- DBI::dbGetQuery(b$con,"SELECT * FROM prov_run_entity_bindings WHERE run_id=? AND direction='input' ORDER BY binding_name",params=list(child$run$run_id))
  second <- f$generic(TRUE);retain(second,f$closure)
  current <- wb_entity_certificate(b,'matrix','answer')
  certificate <- wb_entity_certificate(b,'matrix','subset_child')
  stopifnot(identical(original$identity$content_sha256,current$identity$content_sha256),
    identical(current$producer$run_id,second$run$run_id),
    identical(f$values('subset_child'),expected),
    any(vapply(certificate$relationships$upstream$items,function(z)
      z$kind=='matrix'&&z$id=='answer'&&identical(z$source_occurrence$run_id,first$run$run_id),logical(1))),
    !any(vapply(certificate$relationships$upstream$items,function(z)
      z$node_id==paste0('run:',second$run$run_id),logical(1))),
    identical(rows,DBI::dbGetQuery(b$con,"SELECT * FROM prov_run_entity_bindings WHERE run_id=? AND direction='input' ORDER BY binding_name",params=list(child$run$run_id))))
  fresh <- consume('answer','fresh_child');retain(fresh)
  stopifnot(identical(fresh$run$inputs$primitive_source_occurrences$matrix$producer_occurrence$run_id,
    second$run$run_id),identical(f$values('fresh_child'),expected))
  path <- file.path(b$dir,header$relative)
  stopifnot(identical(header$bytes,readBin(path,'raw',file.info(path)$size)))
  env$.replacement_record('native9_history',list(first_run=first$run$run_id,
    replacement_run=second$run$run_id,old_child=child$run$run_id,
    fresh_child=fresh$run$run_id,features=features,expected=expected,
    unknown_source=unknown$run$inputs$primitive_source_occurrences,
    old_source=child$run$inputs$primitive_source_occurrences,
    fresh_source=fresh$run$inputs$primitive_source_occurrences,
    old_child_certificate=certificate,current=current,input_rows=rows,
    original_headers_exact=TRUE))
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  env$.replacement_recipient(f,list(answer=f$expected,subset_child=expected,
    fresh_child=expected))
  TRUE
}
