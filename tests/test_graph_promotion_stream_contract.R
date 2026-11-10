# Actual graph transport/currentness and publication faults. No scientific fit.
test_graph_promotion_stream_identity_and_corruption_contract <- function() {
  vectors <- .wb_graph_parse(paste(readLines(system.file(
    'protocol/fixtures/graph-v1/content-identities.json', package='scworkbench'),
    warn=FALSE),collapse='\n'))
  for (case in vectors$positive) {
    content <- case$content; attrs <- content$attributes
    graph <- wb_prim_graph(content$nodes,content$edges,content$incidences,
      attrs$graph,attrs$node,attrs$edge,attrs$incidence,direction_mode=content$direction_mode)
    stage <- .wb_graph_stage_small(graph, cache_kib=8192L)
    stage$seal <- .wb_graph_sql_identities(stage$con,'staged',stage$budgets)
    stage$finished <- TRUE
    path <- tempfile('promotion_parts_')
    tryCatch({
      observations <- .wb_graph_export_parts(stage$con,'staged',path,stage$budgets)
      expected <- c(stage$seal,list(component_counts=c(list(header='1'),
        setNames(lapply(.wb_graph_components(),function(component)
          .wb_graph_count(stage$con,'staged',component)),.wb_graph_components())),
        component_observations=observations))
      .wb_operation_pack_v8_stage_readonly(stage)
      guard <- .wb_promotion_graph_source_guard(stage)
      compared <- .wb_graph_import_parts(path,stage$budgets,expected=expected,.compare_stage=stage)
      stopifnot(identical(compared$stage,stage),identical(compared$identity,stage$seal),
        identical(compared$guard,guard),identical(guard,.wb_promotion_graph_source_guard(stage)),
        identical(compared$identity$content_identity$sha256,case$expected_sha256))
      original <- readBin(path,'raw',n=file.info(path)$size)
      writeBin(c(original,charToRaw('{broken\n')),path)
      failure <- tryCatch(.wb_graph_import_parts(path,stage$budgets,expected=expected,
        .compare_stage=stage),error=identity)
      stopifnot(inherits(failure,'error'),DBI::dbIsValid(stage$con),file.exists(stage$path))
      writeBin(original,path)
      if(length(content$nodes)) {
        # Prime the long-lived immutable cache, then change actual file bytes.
        .wb_graph_page(stage$con,'staged','nodes','0',512L,1048576)
        mutation <- DBI::dbConnect(RSQLite::SQLite(),stage$path)
        DBI::dbExecute(mutation,"UPDATE artifact_graph_rows SET record_json='{\"node_id\":\"changed.actual\"}' WHERE component='nodes' AND row_ordinal=0;")
        DBI::dbDisconnect(mutation)
        failure <- tryCatch(.wb_graph_import_parts(path,stage$budgets,expected=expected,
          .compare_stage=stage),error=identity)
        stopifnot(inherits(failure,'error'),DBI::dbIsValid(stage$con),file.exists(stage$path))
      }
    },finally={.wb_graph_stage_discard(stage);unlink(path)})
  }
  TRUE
}

.pg_fixture <- function(code) {
  wb_operation_pack_load('scwbOrdinaryOpenGraphFixture')
  root<-tempfile('promotion_fault_');b<-wb_init_bundle(root);session<-NULL
  old<-options(scworkbench.promotion_transaction_test_hook=NULL)
  on.exit({options(old);if(!is.null(session))try(wb_session_discard(session),silent=TRUE)
    if(DBI::dbIsValid(b$con))try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)},add=TRUE)
  wb_define_cells(b,c('c2','c1'))
  wb_attach_matrix(b,'counts',Matrix::Matrix(matrix(c(1,2,3,4),2L,
    dimnames=list(c('g2','g1'),c('c2','c1'))),sparse=TRUE))
  x<-wb_session_run_op(wb_session_new(),b,'ordinaryopenfixture::graph',
    inputs=list(matrix='counts',cell_set='all',min_cells=1L));session<-x$session
  stage<-attr(x$run$outputs$result,'graph_stage',exact=TRUE)
  .wb_operation_pack_v8_stage_readonly(stage)
  x$bundle<-b;x$stage<-stage;x$root<-root
  code(x)
  TRUE
}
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
      if(event=='graph_component_rows') {
        stopifnot(nrow(DBI::dbGetQuery(x$bundle$con,'SELECT * FROM artifact_graph_rows;'))>0L,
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
    stopifnot(file.exists(file.path(call,'outputs/result/graph.parts.ndjson')))
    wb_close_bundle(x$bundle)
    recovered<-wb_open_bundle(x$root)
    on.exit(wb_close_bundle(recovered),add=TRUE)
    checked<-.wb_operation_pack_record_validate(call,bundle=recovered)
    stopifnot(checked$ok,!.wb_promotion_retirement_pending(call,checked),
      !file.exists(file.path(call,'outputs/result/graph.parts.ndjson')),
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
        "UPDATE artifact_graph_rows SET record_json='{\"node_id\":\"corrupted.retained\"}' WHERE component='nodes' AND row_ordinal=0;")
    })
    failure<-tryCatch(wb_session_promote_current(x$bundle,x$session,outputs='result'),error=identity)
    options(scworkbench.promotion_transaction_test_hook=NULL)
    stopifnot(inherits(failure,'error'),identical(failure$code,'PRIMITIVE_OUTPUT_INVALID'),
      identical(source_before,.pg_files(x$session$staging_bundle$dir)),DBI::dbIsValid(x$stage$con))
  })
}
