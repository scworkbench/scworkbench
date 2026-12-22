# Generic open/recovery authority, with only tiny existing-pack arithmetic.
.oo_source <- Sys.getenv("SCWORKBENCH_SOURCE_ROOT",unset=".")
.oo_helpers <- new.env(parent=environment())
.oo_file <- file.path(.oo_source,"tests/test_repeated_recovery_validation_contract.R")
if (!file.exists(.oo_file) && !nzchar(Sys.getenv("SCWORKBENCH_SOURCE_ROOT")))
  .oo_file <- "test_repeated_recovery_validation_contract.R"
sys.source(.oo_file,.oo_helpers)
.oo_fixture <- .oo_helpers$.rr_fixture
.oo_error <- .oo_helpers$.rr_error
.oo_files <- .oo_helpers$.rr_files
.oo_close <- function(b) if(!is.null(b) && DBI::dbIsValid(b$con))wb_close_bundle(b)
.oo_spy <- function() {
  counts<-new.env();counts$records<-character();counts$dag<-0L
  ns<-asNamespace("scworkbench");.GlobalEnv$.oo_trace_counts<-counts
  trace(".wb_operation_pack_record_validate",where=ns,print=FALSE,
    tracer=quote(.GlobalEnv$.oo_trace_counts$records<-c(.GlobalEnv$.oo_trace_counts$records,as.character(path))))
  trace("wb_prov_bundle_dag",where=ns,print=FALSE,tracer=function()counts$dag<-counts$dag+1L)
  list(counts=counts,reset=function(){counts$records<-character();counts$dag<-0L},
    close=function(){untrace(".wb_operation_pack_record_validate",where=ns);untrace("wb_prov_bundle_dag",where=ns);rm(".oo_trace_counts",envir=.GlobalEnv)})
}

test_ordinary_open_retirement_scope_contract <- function() {
  f<-.oo_fixture(3L);b<-f$bundle;x<-NULL
  on.exit({if(!is.null(x))try(wb_session_discard(x$session),silent=TRUE);.oo_close(b);unlink(f$root,recursive=TRUE)},add=TRUE)
  ref<-wb_ref_artifact("ground","source_table")
  x<-wb_session_run_op(wb_session_new(),b,"scwbstatistics::keyed_numeric_compare",
    inputs=list(a=ref,b=ref,a_keys="id",b_keys="id",a_values="value",b_values="value",compare_space="raw"))
  old<-options(scworkbench.promotion_transaction_test_hook=function(event,...){
    if(event=="after_database_commit_before_retirement")stop("OWNED_PENDING_RETIREMENT")
  })
  error<-tryCatch(.oo_error(wb_session_promote_current(b,x$session,outputs=names(x$run$outputs))),finally=options(old))
  stopifnot(grepl("OWNED_PENDING_RETIREMENT",conditionMessage(error),fixed=TRUE))
  call<-.wb_pack_call_path(b,x$run$run_id)
  wb_session_discard(x$session);x<-NULL;wb_close_bundle(b);b<-NULL
  before<-.oo_files(f$root);.oo_error(wb_open_bundle(f$root,read_only=TRUE));stopifnot(identical(before,.oo_files(f$root)))
  spy<-.oo_spy();on.exit(spy$close(),add=TRUE)
  b<-wb_open_bundle(f$root)
  stopifnot(length(spy$counts$records)>=2L,all(spy$counts$records==call),spy$counts$dag==1L)
  wb_finalize_recipient_bundle(b);wb_close_bundle(b);b<-NULL
  spy$reset();b<-wb_open_bundle(f$root);stopifnot(!length(spy$counts$records),spy$counts$dag==0L)
  wb_close_bundle(b);b<-NULL
  spy$reset();b<-wb_open_bundle(f$root,read_only=TRUE);stopifnot(!length(spy$counts$records),spy$counts$dag==0L)
  TRUE
}

test_ordinary_open_unknown_residue_preservation_contract <- function() {
  for (fault in c("missing_ledger","malformed_ledger","unknown_pending","partial_pending","committed_pending","unknown_promotion","nonempty_promotion","unsafe_private_root","unsafe_record")) {
    cat("OPEN_RESIDUE_CASE",fault,"\n");flush.console()
    f<-.oo_fixture();b<-f$bundle;call<-.wb_pack_call_path(b,f$run_id)
    if(fault=="missing_ledger")unlink(file.path(call,"invocation.json"))
    if(fault=="malformed_ledger")writeLines("{",file.path(call,"invocation.json"))
    if(fault %in% c("unknown_pending","partial_pending","committed_pending")) {
      path<-file.path(b$dir,"operation_calls",".pending",if(fault=="unknown_pending")"unknown"else"transition_owned")
      dir.create(path,recursive=TRUE)
      if(fault=="partial_pending")writeLines("preserve",file.path(path,"unknown.bin"))
      if(fault=="committed_pending"){
        ledger<-jsonlite::read_json(file.path(call,"invocation.json"));ledger$completion<-"published"
        .wb_pack_write_ledger(ledger,path)
      }
    }
    if(fault %in% c("unknown_promotion","nonempty_promotion")) {
      id<-if(fault=="unknown_promotion")"unknown"else DBI::dbGetQuery(b$con,"SELECT commit_id FROM prov_commits WHERE state='complete' LIMIT 1;")$commit_id[[1L]]
      path<-file.path(b$dir,"provenance",".pending",id);dir.create(path,recursive=TRUE)
      if(fault=="nonempty_promotion")writeLines("primary? preserve",file.path(path,"unknown.bin"))
    }
    if(fault=="unsafe_private_root"){
      outside<-file.path(b$dir,"owned-empty");dir.create(outside)
      dir.create(file.path(b$dir,"provenance"),showWarnings=FALSE)
      pending<-file.path(b$dir,"provenance",".pending")
      if(dir.exists(pending)){stopifnot(!length(list.files(pending,all.files=TRUE,no..=TRUE)));unlink(pending,recursive=TRUE)}
      stopifnot(file.symlink(outside,pending))
    }
    if(fault=="unsafe_record"){
      moved<-paste0(call,".owned");stopifnot(file.rename(call,moved),file.symlink(moved,call))
    }
    wb_close_bundle(b);b<-NULL
    before<-.oo_files(f$root)
    for(read_only in c(FALSE,TRUE)) {
      error<-.oo_error(wb_open_bundle(f$root,read_only=read_only))
      stopifnot(grepl("preserved",conditionMessage(error),fixed=TRUE),identical(before,.oo_files(f$root)))
    }
    unlink(f$root,recursive=TRUE)
  }
  TRUE
}

test_ordinary_open_metadata_visibility_contract <- function() {
  f<-.oo_fixture();b<-f$bundle
  on.exit({.oo_close(b);unlink(f$root,recursive=TRUE)},add=TRUE)
  stopifnot(!length(.wb_operation_pack_open_inventory(b)$recover))
  row<-DBI::dbGetQuery(b$con,"SELECT artifact_id,primitive_kind FROM prov_run_outputs WHERE run_id=? AND artifact_id IS NOT NULL LIMIT 1;",params=list(f$run_id))
  stopifnot(nrow(row)==1L)
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con,"UPDATE prov_run_outputs SET primitive_kind='model_ref' WHERE artifact_id=?;",params=list(row$artifact_id))
  .oo_error(.wb_operation_pack_open_inventory(b));stopifnot(RSQLite::sqliteIsTransacting(b$con))
  DBI::dbRollback(b$con);stopifnot(!length(.wb_operation_pack_open_inventory(b)$recover))
  db<-DBI::dbGetQuery(b$con,"PRAGMA database_list;")$file[[1L]]
  other<-DBI::dbConnect(RSQLite::SQLite(),db)
  DBI::dbExecute(other,"UPDATE prov_run_outputs SET primitive_kind='model_ref' WHERE artifact_id=?;",params=list(row$artifact_id))
  .oo_error(.wb_operation_pack_open_inventory(b))
  DBI::dbExecute(other,"UPDATE prov_run_outputs SET primitive_kind=? WHERE artifact_id=?;",params=list(row$primitive_kind,row$artifact_id))
  DBI::dbDisconnect(other)
  stopifnot(!length(.wb_operation_pack_open_inventory(b)$recover))
  TRUE
}

test_ordinary_open_complete_private_and_published_recovery_contract <- function() {
  f<-.oo_fixture();b<-f$bundle;private<-tempfile("owned-private-open-");x<-NULL;p<-NULL
  on.exit({if(!is.null(x))try(wb_session_discard(x$session),silent=TRUE);.oo_close(p);.oo_close(b);unlink(c(f$root,private),recursive=TRUE)},add=TRUE)
  ref<-wb_ref_artifact("ground","source_table")
  x<-wb_session_run_op(wb_session_new(),b,"scwbstatistics::keyed_numeric_compare",
    inputs=list(a=ref,b=ref,a_keys="id",b_keys="id",a_values="value",b_values="value",compare_space="raw"))
  stage<-wb_session_view(x$session)
  # Copy only the complete operation into an ordinary, closed source snapshot.
  # A private stage is no longer itself an independently openable bundle.
  wb_close_bundle(b)
  fs::dir_copy(f$root,private)
  call_path<-.wb_pack_call_path(stage,x$run$run_id)
  fs::dir_copy(call_path,file.path(private,"operation_calls",basename(call_path)))
  invisible(wb_session_discard(x$session));x<-NULL
  spy<-.oo_spy();on.exit(spy$close(),add=TRUE)
  p<-wb_open_bundle(private)
  stopifnot(!length(spy$counts$records),spy$counts$dag==0L)
  # Locate the unpromoted complete generation by its retained table paths.
  records<-setdiff(list.dirs(file.path(private,"operation_calls"),recursive=FALSE,full.names=TRUE),file.path(private,"operation_calls",".pending"))
  ledgers<-lapply(records,function(path)jsonlite::read_json(file.path(path,"invocation.json")))
  idx<-which(vapply(ledgers,function(l)any(vapply(l$outputs,function(o)!is.null(o$path),logical(1))),logical(1)))
  stopifnot(length(idx)==1L);call<-records[[idx]];ledger<-ledgers[[idx]]
  .wb_pack_write_ledger(ledger,call,"published")
  wb_close_bundle(p);p<-NULL
  .oo_error(wb_open_bundle(private,read_only=TRUE))
  spy$reset();p<-wb_open_bundle(private)
  stopifnot(length(spy$counts$records)==2L,all(spy$counts$records==call),spy$counts$dag==0L,
    identical(jsonlite::read_json(file.path(call,"invocation.json"))$completion,"complete"))
  wb_close_bundle(p);p<-NULL;spy$reset();p<-wb_open_bundle(private,read_only=TRUE)
  stopifnot(!length(spy$counts$records),spy$counts$dag==0L)
  TRUE
}


.oo_matrix_fixture <- function() {
  b<-wb_init_bundle(tempfile("owned-open-matrix-"));cells<-c("a","b","c","d")
  wb_define_cells(b,cells)
  wb_attach_matrix(b,"counts",matrix(as.integer(1:8),2L,dimnames=list(c("g1","g2"),cells)),feature_type="gene")
  b
}

test_ordinary_open_model_tree_and_read_copy_residue_contract <- function() {
  wb_operation_pack_load("scwbCompletedProducerFixture")
  b<-.oo_matrix_fixture();root<-b$dir;x<-NULL
  on.exit({if(!is.null(x))try(wb_session_discard(x$session),silent=TRUE);.oo_close(b);unlink(root,recursive=TRUE)},add=TRUE)
  x<-wb_session_run_op(wb_session_new(),b,"completedfixture::emit",
    inputs=list(matrix="counts",cell_ids=c("a","b"),min_cells=1L))
  promoted<-wb_session_promote_current(b,x$session,outputs=names(x$run$outputs))
  id<-promoted$promoted$artifact_id[promoted$promoted$output=="model"][[1L]]
  model<-wb_art_load(b,id);primary<-model$model_tree_root;before<-.oo_files(primary)
  call<-.wb_pack_call_path(b,x$run$run_id);copy<-file.path(call,"outputs","model","model_tree")
  fs::dir_copy(primary,copy);wb_session_discard(x$session);x<-NULL
  wb_close_bundle(b);b<-NULL
  .oo_error(wb_open_bundle(root,read_only=TRUE))
  b<-wb_open_bundle(root)
  stopifnot(!dir.exists(copy),identical(before,.oo_files(primary)),
    identical(wb_art_load(b,id)$model_tree_manifest,model$model_tree_manifest))
  # An unrecognized input-model copy cannot be retired without an authenticated
  # retained primary, even when this invocation itself is committed/complete.
  unowned<-file.path(call,"model_payload_reads","unowned","tree");dir.create(unowned,recursive=TRUE)
  writeBin(as.raw(1:8),file.path(unowned,"model.pt"))
  wb_close_bundle(b);b<-NULL;disk<-.oo_files(root)
  error<-.oo_error(wb_open_bundle(root))
  stopifnot(grepl("preserved",conditionMessage(error),fixed=TRUE),dir.exists(unowned),
    identical(disk,.oo_files(root)),identical(before,.oo_files(primary)))
  TRUE
}

test_ordinary_open_graph_sidecar_retirement_contract <- function() {
  wb_operation_pack_load("scwbOrdinaryOpenGraphFixture")
  b<-.oo_matrix_fixture();root<-b$dir;x<-NULL
  on.exit({if(!is.null(x))try(wb_session_discard(x$session),silent=TRUE);.oo_close(b);unlink(root,recursive=TRUE)},add=TRUE)
  x<-wb_session_run_op(wb_session_new(),b,"ordinaryopenfixture::graph",
    inputs=list(matrix="counts",cell_set="all",min_cells=1L))
  promoted<-wb_session_promote_current(b,x$session,outputs="result")
  id<-promoted$promoted$artifact_id[[1L]];graph<-wb_art_load(b,id)
  identity<-.wb_prov_payload_identity(b,graph)
  call<-.wb_pack_call_path(b,x$run$run_id)
  paths<-file.path(call,"outputs","result",c("graph.h5","payload.json"))
  for(path in paths)writeLines("owned obsolete sidecar",path)
  wb_session_discard(x$session);x<-NULL;wb_close_bundle(b);b<-NULL
  .oo_error(wb_open_bundle(root,read_only=TRUE))
  b<-wb_open_bundle(root)
  stopifnot(!any(file.exists(paths)),identical(identity,.wb_prov_payload_identity(b,wb_art_load(b,id))))
  wb_finalize_recipient_bundle(b);wb_close_bundle(b);b<-NULL
  b<-wb_open_bundle(root,read_only=TRUE)
  stopifnot(identical(identity,.wb_prov_payload_identity(b,wb_art_load(b,id))))
  TRUE
}


test_ordinary_open_postcommit_process_death_contract <- function() {
  work<-tempfile("owned-open-death-");dir.create(work)
  root<-file.path(work,"bundle");marker<-file.path(work,"committed");child<-file.path(work,"child.R");log<-file.path(work,"child.log")
  b<-NULL
  on.exit({.oo_close(b);unlink(work,recursive=TRUE)},add=TRUE)
  literal<-function(x)paste(deparse(as.character(x)),collapse="")
  writeLines(c(
    "library(scworkbench)",
    sprintf("b<-wb_init_bundle(%s)",literal(root)),
    "wb_operation_pack_load('scwbStatistics')",
    "ref<-wb_import_table(b,wb_prim_obs_table(data.frame(id=c('a','b'),value=c(.2,.4))),'ground',list(inputs=list(wb_source_input(source_id='owned_process_death',role='ground_table',format='wb_primitive',scope='in_memory'))),'id')",
    "x<-wb_session_run_op(wb_session_new(),b,'scwbstatistics::keyed_numeric_compare',inputs=list(a=ref,b=ref,a_keys='id',b_keys='id',a_values='value',b_values='value',compare_space='raw'))",
    sprintf("options(scworkbench.promotion_transaction_test_hook=function(event,...){if(event=='after_database_commit_before_retirement'){writeLines('durable COMMIT reached',%s);tools::pskill(Sys.getpid(),9L);Sys.sleep(10);stop('SIGKILL failed')}})",literal(marker)),
    "wb_session_promote_current(b,x$session,outputs=names(x$run$outputs))",
    "stop('process-death hook was not reached')"
  ),child)
  status<-suppressWarnings(system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(child)),stdout=log,stderr=log))
  cat("OWNED_POSTCOMMIT_CHILD_ACTUAL_EXIT",status,"\n");flush.console()
  stopifnot(status==137L,file.exists(marker))
  lock<-wb_bundle_writer_lock_info(root,stale_after_seconds=0)
  stopifnot(isTRUE(lock$locked))
  # The established explicit stale-lock recovery is separate from data recovery;
  # ordinary open must never steal a dead/unknown writer's lock automatically.
  wb_recover_bundle_writer_lock(root,"RECOVER STALE SCWORKBENCH WRITER LOCK",stale_after_seconds=0,allow_unknown_owner=TRUE)
  .oo_error(wb_open_bundle(root,read_only=TRUE))
  spy<-.oo_spy();on.exit(spy$close(),add=TRUE)
  b<-wb_open_bundle(root)
  stopifnot(length(spy$counts$records)>=2L,length(unique(spy$counts$records))==1L,
    spy$counts$dag==1L,!length(.wb_operation_pack_open_inventory(b)$recover),
    !length(.wb_operation_pack_open_inventory(b)$private))
  stopifnot(nrow(wb_art_list(b))==3L)
  wb_finalize_recipient_bundle(b);wb_close_bundle(b);b<-NULL
  spy$reset();b<-wb_open_bundle(root,read_only=TRUE)
  stopifnot(!length(spy$counts$records),spy$counts$dag==0L)
  wb_close_bundle(b);b<-NULL
  stopifnot(wb_bundle_validation_report(root,level="recipient")$ok)
  TRUE
}

# Recovery must prove ownership of every pending entry before deleting any one.
test_ordinary_open_pending_generation_ownership_contract <- function() {
  for (fault in c("valid","empty","three_field","extra_file","extra_dir","bad_payload","unsafe_payload","mixed_unknown_first","mixed_unknown_last")) {
    cat("PENDING_OWNERSHIP_CASE",fault,"\n");flush.console()
    f<-.oo_fixture();b<-f$bundle;x<-NULL
    ref<-wb_ref_artifact("ground","source_table")
    x<-wb_session_run_op(wb_session_new(),b,"scwbstatistics::keyed_numeric_compare",
      inputs=list(a=ref,b=ref,a_keys="id",b_keys="id",a_values="value",b_values="value",compare_space="raw"))
    stage<-wb_session_view(x$session)
    source<-.wb_pack_call_path(stage,x$run$run_id)
    pending<-file.path(b$dir,"operation_calls",".pending");dir.create(pending,recursive=TRUE,showWarnings=FALSE)
    valid<-file.path(pending,if(fault=="mixed_unknown_first")"transition_zvalid"else"transition_avalid")
    fs::dir_copy(source,valid)
    ledger<-jsonlite::read_json(file.path(valid,"invocation.json"));.wb_pack_write_ledger(ledger,valid,"published")
    wb_session_discard(x$session);x<-NULL
    stopifnot(isTRUE(.wb_operation_pack_record_validate(valid)$ok))
    target<-valid
    if(fault %in% c("mixed_unknown_first","mixed_unknown_last")) {
      target<-file.path(pending,if(fault=="mixed_unknown_first")"transition_aunknown"else"transition_zunknown")
      dir.create(target)
    }
    if(fault %in% c("three_field","mixed_unknown_first","mixed_unknown_last")) {
      jsonlite::write_json(list(schema="scworkbench.operation.invocation",completion="published",run_id="owned_uncommitted"),file.path(target,"invocation.json"),auto_unbox=TRUE)
      writeLines("must survive",file.path(target,"unknown.bin"))
    }
    if(fault=="extra_file")writeLines("must survive",file.path(target,"unknown.bin"))
    if(fault=="extra_dir")dir.create(file.path(target,"unknown"))
    payload<-file.path(valid,ledger$outputs[[1L]]$path)
    if(fault=="bad_payload")writeLines("invalid",payload)
    if(fault=="unsafe_payload"){
      outside<-file.path(b$dir,"owned-outside");writeLines("must survive",outside)
      unlink(payload);stopifnot(file.symlink(outside,payload))
    }
    if(fault=="empty"){
      unlink(valid,recursive=TRUE);dir.create(valid)
    }
    wb_close_bundle(b);b<-NULL;before<-.oo_files(f$root)
    .oo_error(wb_open_bundle(f$root,read_only=TRUE));stopifnot(identical(before,.oo_files(f$root)))
    if(fault %in% c("valid","empty")) {
      b<-wb_open_bundle(f$root);stopifnot(!dir.exists(valid));wb_close_bundle(b);b<-NULL
      b<-wb_open_bundle(f$root,read_only=TRUE);wb_close_bundle(b);b<-NULL
    } else {
      error<-.oo_error(wb_open_bundle(f$root))
      stopifnot(grepl("preserved",conditionMessage(error),fixed=TRUE),identical(before,.oo_files(f$root)),dir.exists(valid))
    }
    unlink(f$root,recursive=TRUE)
  }
  TRUE
}
