# Actual graph transport/currentness and publication faults. No scientific fit.
source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_graph_support.R" else
  "fixtures/current_graph_support.R", local = TRUE)

.pg_registry <- function(b) {
  tables<-sort(DBI::dbListTables(b$con))
  setNames(lapply(tables,function(table)DBI::dbGetQuery(b$con,
    paste0('SELECT * FROM ',DBI::dbQuoteIdentifier(b$con,table),' ORDER BY rowid;'))),tables)
}
.pg_files <- function(root) {
  files<-sort(list.files(root,recursive=TRUE,all.files=TRUE,no..=TRUE,full.names=TRUE))
  files<-files[!file.info(files)$isdir]
  setNames(vapply(files,function(path)digest::digest(file=path,algo='sha256'),''),
    substring(files,nchar(root)+2L))
}

test_graph_promotion_publication_rollback_retry_contract <- function() {
  .pg_fixture(function(x) {
    before<-.pg_registry(x$bundle); files<-.pg_files(x$root)
    source_before<-.pg_files(x$session$staging_bundle$dir)
    seen<-FALSE
    options(scworkbench.promotion_transaction_test_hook=function(event,...) {
      if(event=='after_payload_move_before_database_commit') {
        stopifnot(nrow(DBI::dbGetQuery(x$bundle$con,'SELECT * FROM artifact_graph_meta;'))>0L,
          RSQLite::sqliteIsTransacting(x$bundle$con),
          identical(source_before,.pg_files(x$session$staging_bundle$dir)))
        seen<<-TRUE;stop('ACTUAL_PROMOTION_ROW_WRITE_FAULT')
      }
    })
    failure<-tryCatch(wb_session_promote_current(x$bundle,x$session,outputs='result'),error=identity)
    options(scworkbench.promotion_transaction_test_hook=NULL)
    stopifnot(seen,inherits(failure,'error'),grepl('ACTUAL_PROMOTION_ROW_WRITE_FAULT',conditionMessage(failure)),
      identical(before,.pg_registry(x$bundle)),identical(files,.pg_files(x$root)),
      identical(source_before,.pg_files(x$session$staging_bundle$dir)),
      DBI::dbIsValid(x$stage$con),!RSQLite::sqliteIsTransacting(x$bundle$con))
    kept<-wb_session_promote_current(x$bundle,x$session,outputs='result')
    stopifnot(identical(kept$promoted$status,'ok'),
      identical(source_before,.pg_files(x$session$staging_bundle$dir)),
      identical(wb_art_graph_info(x$bundle,kept$promoted$artifact_id)$content_identity,
        x$run$outputs$result$content_identity))
  })
}

test_graph_promotion_postcommit_recovery_and_source_custody_contract <- function() {
  .pg_fixture(function(x) {
    source_before<-.pg_files(x$session$staging_bundle$dir);seen<-FALSE
    options(scworkbench.promotion_transaction_test_hook=function(event,...) {
      if(event=='after_database_commit_before_retirement') {
        seen<<-TRUE
        stopifnot(!RSQLite::sqliteIsTransacting(x$bundle$con),nrow(wb_art_list(x$bundle,type='graph'))==1L,
          identical(source_before,.pg_files(x$session$staging_bundle$dir)))
        stop('COMMITTED_BEFORE_RETIREMENT_FAULT')
      }
    })
    failure<-tryCatch(wb_session_promote_current(x$bundle,x$session,outputs='result'),error=identity)
    options(scworkbench.promotion_transaction_test_hook=NULL)
    stopifnot(seen,inherits(failure,'error'),grepl('COMMITTED_BEFORE_RETIREMENT_FAULT',conditionMessage(failure)),
      identical(source_before,.pg_files(x$session$staging_bundle$dir)))
    id<-wb_art_list(x$bundle,type='graph')$artifact_id
    call<-.wb_pack_call_path(x$bundle,x$run$run_id)
    stopifnot(file.exists(file.path(call,'outputs/result/graph.h5')))
    wb_close_bundle(x$bundle)
    recovered<-wb_open_bundle(x$root)
    on.exit(wb_close_bundle(recovered),add=TRUE)
    checked<-.wb_operation_pack_record_validate(call,bundle=recovered)
    stopifnot(checked$ok,!.wb_promotion_retirement_pending(call,checked),
      !file.exists(file.path(call,'outputs/result/graph.h5')),
      identical(source_before,.pg_files(x$session$staging_bundle$dir)),
      identical(wb_art_graph_info(recovered,id)$content_identity,x$run$outputs$result$content_identity))
    retry<-wb_session_promote_current(recovered,x$session,outputs='result')
    stopifnot(identical(retry$promoted$status,'skipped'),identical(retry$promoted$artifact_id,id),
      nrow(wb_art_list(recovered,type='graph'))==1L,wb_finalize_recipient_bundle(recovered)$ready)
  })
}

test_graph_promotion_late_source_and_copy_mutation_contract <- function() {
  .pg_fixture(function(x) {
    before<-.pg_registry(x$bundle);source_before<-.pg_files(x$session$staging_bundle$dir)
    bytes<-readBin(x$stage$path,'raw',n=file.info(x$stage$path)$size);seen<-FALSE
    options(scworkbench.promotion_transaction_test_hook=function(event,...) {
      if(event=='after_first_private_terminal_write') {
        seen<<-TRUE;con<-file(x$stage$path,'ab');writeBin(as.raw(88L),con);close(con)
      }
    })
    failure<-tryCatch(wb_session_promote_current(x$bundle,x$session,outputs='result'),error=identity)
    options(scworkbench.promotion_transaction_test_hook=NULL)
    stopifnot(seen,inherits(failure,'error'),grepl('Verified graph source changed',conditionMessage(failure)),
      identical(before,.pg_registry(x$bundle)),identical(source_before,.pg_files(x$session$staging_bundle$dir)))
    writeBin(bytes,x$stage$path)
    ns<-asNamespace('scworkbench');original<-get('.wb_prepare_staged_payload',ns)
    replacement<-function(staging_bundle,workspace,rel_path) {
      result<-original(staging_bundle,workspace,rel_path)
      writeLines('changed copied invocation',file.path(workspace$mappings[[rel_path]]$pending,'invocation.json'))
      result
    }
    unlockBinding('.wb_prepare_staged_payload',ns);assign('.wb_prepare_staged_payload',replacement,ns);lockBinding('.wb_prepare_staged_payload',ns)
    failure<-tryCatch(wb_session_promote_current(x$bundle,x$session,outputs='result'),error=identity)
    unlockBinding('.wb_prepare_staged_payload',ns);assign('.wb_prepare_staged_payload',original,ns);lockBinding('.wb_prepare_staged_payload',ns)
    stopifnot(inherits(failure,'error'),grepl('Invocation bytes changed',conditionMessage(failure)),
      identical(before,.pg_registry(x$bundle)),identical(source_before,.pg_files(x$session$staging_bundle$dir)))
    retry<-wb_session_promote_current(x$bundle,x$session,outputs='result')
    stopifnot(identical(retry$promoted$status,'ok'))
  })
}

test_graph_promotion_retirement_live_database_mutation_contract <- function() {
  .pg_fixture(function(x) {
    source_before<-.pg_files(x$session$staging_bundle$dir)
    options(scworkbench.promotion_transaction_test_hook=function(event,...) {
      if(event=='after_retire_payload') DBI::dbExecute(x$bundle$con,
        "UPDATE artifact_graph_meta SET profile='corrupted';")
    })
    failure<-tryCatch(wb_session_promote_current(x$bundle,x$session,outputs='result'),error=identity)
    options(scworkbench.promotion_transaction_test_hook=NULL)
    stopifnot(inherits(failure,'error'),identical(failure$code,'PRIMITIVE_OUTPUT_INVALID'),
      identical(source_before,.pg_files(x$session$staging_bundle$dir)),DBI::dbIsValid(x$stage$con))
  })
}
