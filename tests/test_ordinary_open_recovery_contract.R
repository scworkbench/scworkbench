# Generic open/recovery authority, with only tiny existing-pack arithmetic.
.oo_source <- Sys.getenv("SCWORKBENCH_SOURCE_ROOT",unset=".")
.oo_helpers <- new.env(parent=environment())
sys.source(file.path(.oo_source,"tests/test_repeated_recovery_validation_contract.R"),.oo_helpers)
.oo_fixture <- .oo_helpers$.rr_fixture
.oo_error <- .oo_helpers$.rr_error
.oo_files <- .oo_helpers$.rr_files
.oo_close <- function(b) if(!is.null(b) && DBI::dbIsValid(b$con))wb_close_bundle(b)
.oo_spy <- function() {
  counts<-new.env();counts$records<-character();counts$dag<-0L
  ns<-asNamespace("scworkbench")
  trace(".wb_operation_pack_record_validate",where=ns,print=FALSE,
    tracer=substitute({COUNTS$records<-c(COUNTS$records,as.character(path))},list(COUNTS=counts)))
  trace("wb_prov_bundle_dag",where=ns,print=FALSE,tracer=function()counts$dag<-counts$dag+1L)
  list(counts=counts,reset=function(){counts$records<-character();counts$dag<-0L},
    close=function(){untrace(".wb_operation_pack_record_validate",where=ns);untrace("wb_prov_bundle_dag",where=ns)})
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
  for (fault in c("missing_ledger","malformed_ledger","unknown_pending","partial_pending","committed_pending","unknown_promotion","nonempty_promotion","unsafe_record")) {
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
  wb_finalize_recipient_bundle(stage);wb_close_bundle(stage)
  fs::dir_copy(stage$dir,private)
  try(wb_session_discard(x$session),silent=TRUE);x<-NULL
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
