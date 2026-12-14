# Finite scientific transforms stay in the pack; generic source and promotion
# authority remains core-owned and is exercised against actual stored records.
test_reference_space_public_contract <- function() {
  result <- wb_operation_pack_check('tests/fixtures/native-space-reference',
    level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(result$qualified,result$tests$executed==5L,result$tests$passed==5L,
    result$tests$failed==0L,result$tests$skipped==0L)
  TRUE
}

test_reference_space_source_and_mixed_promotion_contract <- function() {
  lib<-tempfile('reference_space_lib_');dir.create(lib)
  old_lib<-.libPaths();b<-NULL;session<-NULL;restore<-NULL
  on.exit({
    if(is.function(restore))restore()
    if(!is.null(session))try(wb_session_discard(session),silent=TRUE)
    if(!is.null(b))try(wb_close_bundle(b),silent=TRUE)
    try(wb_operation_pack_unload('nativespacefixture'),silent=TRUE)
    if ("scwbNativeSpaceStaged" %in% loadedNamespaces() &&
        identical(dirname(getNamespaceInfo(asNamespace("scwbNativeSpaceStaged"), "path")), lib))
      unloadNamespace("scwbNativeSpaceStaged")
    .libPaths(old_lib);unlink(lib,recursive=TRUE)
  },add=TRUE)
  log<-tempfile('reference_space_install_')
  status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),
    shQuote(normalizePath('tests/fixtures/native-space-reference'))),stdout=log,stderr=log)
  if(status!=0L)stop(paste(readLines(log),collapse='\n'))
  .libPaths(c(lib,old_lib));wb_operation_pack_load('scwbNativeSpaceStaged')
  original<-jsonlite::read_json('tests/fixtures/native-space-staged/inst/scworkbench/operation-pack.json',simplifyVector=FALSE)
  registered<-.wb_operation_pack_registry$packs$nativespacefixture$registration
  stopifnot(identical(original$entry_point,registered$manifest$entry_point),length(original$operations)==8L)
  for(op in original$operations){
    actual<-Filter(function(x)identical(x$qualified_name,op$qualified_name),registered$manifest$operations)
    stopifnot(length(actual)==1L,identical(.wb_operation_pack_canonical_json(actual[[1L]]),.wb_operation_pack_canonical_json(op)),
      identical(registered$identity$operation_definition_identities[[op$qualified_name]],
        .wb_operation_pack_v2_id('scworkbench.operation.definition',op)))
  }
  old<-new.env(parent=baseenv());extended<-new.env(parent=baseenv())
  sys.source('tests/fixtures/native-space-staged/R/register.R',old)
  sys.source('tests/fixtures/native-space-reference/R/register.R',extended)
  for(name in setdiff(ls(old,all.names=TRUE),'register_operation_pack'))
    stopifnot(identical(formals(old[[name]]),formals(extended[[name]])),identical(body(old[[name]]),body(extended[[name]])))
  b<-wb_init_bundle(tempfile('reference_space_authority_'))
  fit_cells<-c('f3','f1','f2',paste0('f',4:65));query_cells<-c('q2','q1')
  labels<-c('PC3','PC1','PC2','PC5','PC4')
  values<-matrix(as.double(1:325),65,dimnames=list(fit_cells,labels))
  wb_define_cells(b,c(query_cells,fit_cells));wb_add_space(b,'basis',values)
  wb_add_space(b,'query',matrix(as.double(101:110),2,dimnames=list(query_cells,paste0('Q',1:5))))
  p<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::shift_space',
    inputs=list(x=wb_prim_space('basis'),target_id='retained_fit',delta=1,min_cells=1L));session<-p$session
  q<-wb_session_run_op(session,b,'nativespacefixture::query_reference',
    inputs=list(fit=wb_ref_run(p$run$run_id,'result'),query=wb_prim_space('query'),target_id='shifted_query',delta=1,min_cells=1L));session<-q$session
  path <- .wb_pack_call_path(session$staging_bundle, q$run$run_id)
  record <- .wb_operation_pack_record_validate(path)
  fit <- Filter(function(x) identical(x$name, "fit"), record$ledger$inputs)[[1L]]
  source <- .wb_space_payload_native_source(session$staging_bundle, "retained_fit")$source
  observed <- wb_space(session$staging_bundle, "retained_fit")
  stopifnot(record$ok, identical(fit$source$reference, "space:retained_fit"),
    identical(fit$source$content_identity, source$content_identity),
    identical(fit$source$producer_occurrence, list(run_id=p$run$run_id, output="result")),
    identical(source$source_kind, "registered_space"),
    identical(dim(observed), c(65L,5L)), identical(rownames(observed), fit_cells),
    identical(colnames(observed), labels), identical(as.numeric(observed), as.numeric(values+1)),
    is.null(source$source_artifact_id), is.null(source$source_snapshot_identity))
  s<-wb_session_run_op(session,b,'nativespacefixture::reference_summary',
    inputs=list(fit=wb_ref_run(p$run$run_id,'result'),delta=0,min_cells=1L));session<-s$session
  selected<-list(wb_ref_run(p$run$run_id,'result'),wb_ref_run(q$run$run_id,'result'),wb_ref_run(s$run$run_id,'result'))
  # Inject actual snapshot incompleteness within the promotion transaction. This
  # is a core test seam, never an author callback or fabricated source witness.
  ns<-asNamespace('scworkbench');writer<-get('.wb_prov_write_snapshot',ns)
  replacement<-function(bundle,...){
    sid<-writer(bundle,...)
    n<-DBI::dbExecute(bundle$con,'DELETE FROM prov_run_outputs WHERE snapshot_id=? AND artifact_id IS NOT NULL',params=list(sid))
    stopifnot(n==1L);sid
  }
  unlockBinding('.wb_prov_write_snapshot',ns);assign('.wb_prov_write_snapshot',replacement,ns);lockBinding('.wb_prov_write_snapshot',ns)
  restore<-function(){unlockBinding('.wb_prov_write_snapshot',ns);assign('.wb_prov_write_snapshot',writer,ns);lockBinding('.wb_prov_write_snapshot',ns)}
  before<-wb_operation_pack_sdk_state(b)
  rejected<-tryCatch(wb_session_promote_current(b,session,outputs=selected),error=identity)
  restore();restore<-NULL
  stopifnot(inherits(rejected,'error'),grepl('detached artifact lineage',conditionMessage(rejected),fixed=TRUE),
    identical(before,wb_operation_pack_sdk_state(b)))
  promoted<-wb_session_promote_current(b,session,outputs=selected)
  rows<-promoted$promoted
  stopifnot(nrow(rows)==3L,all(rows$status=='ok'),!anyNA(rows$run_id),
    sum(is.na(rows$artifact_id))==2L,
    all(is.na(rows$lineage_status[is.na(rows$artifact_id)])),
    identical(rows$lineage_status[!is.na(rows$artifact_id)],'complete'))
  id<-rows$artifact_id[!is.na(rows$artifact_id)]
  stopifnot(wb_art_load(b,id)$table$value==53300,
    identical(as.numeric(wb_space(b,'retained_fit')),as.numeric(values+1)))
  wb_session_discard(session);session<-NULL
  # A real fresh root has no parent-run edges. Zero parents cannot substitute
  # for its own output link (the inherited early-return defect).
  root<-wb_session_run_op(wb_session_new(),b,'nativespacefixture::reference_summary',
    inputs=list(fit=wb_prim_space('retained_fit'),delta=0,min_cells=1L));session<-root$session
  publication_state<-function(){
    tables<-c('artifacts','prov_heads','prov_commits','prov_runs','prov_run_outputs','prov_run_edges')
    list(state=wb_operation_pack_sdk_state(b),counts=setNames(vapply(tables,function(table)
      as.integer(DBI::dbGetQuery(b$con,paste0('SELECT COUNT(*) AS n FROM ',table))$n[[1L]]),integer(1)),tables))
  }
  deleted<-root_edges<-NULL
  root_fault<-function(bundle,...){
    sid<-writer(bundle,...)
    root_edges<<-DBI::dbGetQuery(bundle$con,'SELECT COUNT(*) AS n FROM prov_run_edges WHERE snapshot_id=?',params=list(sid))$n[[1L]]
    deleted<<-DBI::dbExecute(bundle$con,
      'DELETE FROM prov_run_outputs WHERE snapshot_id=? AND run_id=? AND output_name=? AND artifact_id IS NOT NULL',
      params=list(sid,root$run$run_id,'result'))
    stopifnot(deleted==1L,root_edges==0L);sid
  }
  unlockBinding('.wb_prov_write_snapshot',ns);assign('.wb_prov_write_snapshot',root_fault,ns);lockBinding('.wb_prov_write_snapshot',ns)
  restore<-function(){unlockBinding('.wb_prov_write_snapshot',ns);assign('.wb_prov_write_snapshot',writer,ns);lockBinding('.wb_prov_write_snapshot',ns)}
  before_root<-publication_state()
  rejected_root<-tryCatch(wb_session_promote_current(b,session,outputs='result'),error=identity)
  restore();restore<-NULL
  stopifnot(deleted==1L,root_edges==0L,inherits(rejected_root,'error'),
    grepl('detached artifact lineage',conditionMessage(rejected_root),fixed=TRUE),
    identical(before_root,publication_state()))
  retained<-wb_session_promote_current(b,session,outputs='result')$promoted
  stopifnot(nrow(retained)==1L,retained$status=='ok',retained$lineage_status=='complete',
    retained$parent_run_count==0L,retained$parent_run_promoted_count==0L,
    wb_art_load(b,retained$artifact_id)$table$value==53300)
  links<-DBI::dbGetQuery(b$con,
    'SELECT COUNT(*) AS n FROM prov_run_outputs WHERE snapshot_id=? AND run_id=? AND output_name=? AND artifact_id=?',
    params=list(retained$snapshot_id,root$run$run_id,'result',retained$artifact_id))$n[[1L]]
  edges<-DBI::dbGetQuery(b$con,'SELECT COUNT(*) AS n FROM prov_run_edges WHERE snapshot_id=?',
    params=list(retained$snapshot_id))$n[[1L]]
  stopifnot(links==1L,edges==0L)
  TRUE
}
