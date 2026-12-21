.source_table_declaration <- function(id = 'owned_ground') list(inputs = list(
  wb_source_input(source_id = id, role = 'ground_table', format = 'wb_primitive', scope = 'in_memory')))
.source_table_error <- function(expr, pattern) {
  err <- tryCatch({force(expr); NULL}, error = identity)
  stopifnot(inherits(err, 'error'), grepl(pattern, conditionMessage(err), fixed = TRUE))
  conditionMessage(err)
}
.source_table_values <- function() {
  negative_zero <- raw(8L)
  negative_zero[[if (.Platform$endian == 'little') 8L else 1L]] <- as.raw(128L)
  z <- readBin(negative_zero, double(), n = 1L, size = 8L)
  data.frame(id = c('a','b','c','d'), value = c(pi, 0.0499545077, z, NA_real_),
    integer = c(1L, NA_integer_, -2L, 3L), flag = c(TRUE, NA, FALSE, TRUE),
    text = c('雪', NA_character_, 'NA', 'NaN'),
    missing_double = rep(NA_real_, 4), missing_integer = rep(NA_integer_, 4),
    missing_logical = rep(NA, 4), missing_character = rep(NA_character_, 4))
}

test_source_table_admission_storage_conflict_atomicity_contract <- function(root = tempfile('table_admission_')) {
  dir.create(root, recursive = TRUE); b <- wb_init_bundle(file.path(root, 'source.bundle'))
  on.exit(try(wb_close_bundle(b), silent = TRUE), add = TRUE)
  source <- .source_table_declaration(); table <- .source_table_values()
  .source_table_error(wb_import_table(b,wb_prim_obs_table(table),'bad\nid',source),'without control characters')
  prim <- wb_prim_obs_table(table, table_type = 'owned_design', entity_kind = 'item')
  a <- wb_import_table(b, prim, 'design_a', source, key_columns = 'id')
  stopifnot(identical(a, wb_ref_artifact('design_a', 'source_table')),
    identical(wb_art_load(b, a$artifact_id)$table, table),
    identical(writeBin(wb_art_load(b, a$artifact_id)$table$value, raw(), 8L), writeBin(table$value, raw(), 8L)),
    is.infinite(1 / wb_art_load(b, a$artifact_id)$table$value[[3L]]),
    1 / wb_art_load(b, a$artifact_id)$table$value[[3L]] < 0,
    length(wb_cells(b)) == 0L, nrow(wb_matrices(b)) == 0L,
    wb_entity_certificate(b, 'artifact', a$artifact_id)$identity$verification_status == 'content_verified',
    wb_target_reproduction_plan(b, 'artifact:design_a')$status == 'source_state')
  state <- function() lapply(c('artifacts','artifact_table_rows',
    sort(grep('^scwb_tab_[a-f0-9]{64}$',DBI::dbListTables(b$con),value=TRUE)),'prov_heads','prov_runs','prov_run_outputs','prov_source_inputs'),
    function(t) DBI::dbGetQuery(b$con, paste0('SELECT * FROM ', t)))
  before <- state(); manifest <- readBin(file.path(b$dir,'manifest.json'), 'raw', file.info(file.path(b$dir,'manifest.json'))$size)
  stopifnot(identical(wb_import_table(b, prim, 'design_a', source, 'id', 'reuse'), a), identical(state(), before), identical(manifest, readBin(file.path(b$dir,'manifest.json'),'raw',file.info(file.path(b$dir,'manifest.json'))$size)))
  .source_table_error(wb_import_table(b, prim, 'design_a', source), 'already exists')
  altered <- prim; altered$table$value[[1L]] <- 2
  .source_table_error(wb_import_table(b, altered, 'design_a', source, 'id', 'reuse'), 'Source artifact conflict')
  .source_table_error(wb_import_table(b, prim, 'design_a', .source_table_declaration('other'), 'id', 'reuse'), 'Source artifact conflict')
  .source_table_error(wb_import_table(b, prim, 'design_a', source, character(), 'reuse'), 'Source artifact conflict')
  duplicate <- table; duplicate$id[[2L]] <- duplicate$id[[1L]]
  .source_table_error(wb_import_table(b, wb_prim_obs_table(duplicate), 'bad_keys', source, 'id'), 'nonmissing and unique')
  duplicate$id[[2L]] <- NA_character_
  .source_table_error(wb_import_table(b, wb_prim_obs_table(duplicate), 'bad_keys', source, 'id'), 'nonmissing and unique')
  .source_table_error(wb_import_table(b, prim, 'no_source', list()), 'Source identity preflight')
  .source_table_error(wb_import_table(b, wb_prim_obs_table(data.frame(x=I(list(1)))), 'list', source), 'List/matrix')
  stopifnot(identical(state(), before))
  manifest <- readBin(file.path(b$dir,'manifest.json'), 'raw', file.info(file.path(b$dir,'manifest.json'))$size)
  old <- getOption('scworkbench.source_table_import_test_hook'); on.exit(options(scworkbench.source_table_import_test_hook=old),add=TRUE)
  options(scworkbench.source_table_import_test_hook = function(event, ...) stop('injected source publication failure'))
  .source_table_error(wb_import_table(b, prim, 'retry', source), 'injected source publication failure')
  stopifnot(identical(state(), before), identical(manifest,
    readBin(file.path(b$dir,'manifest.json'), 'raw', file.info(file.path(b$dir,'manifest.json'))$size)))
  options(scworkbench.source_table_import_test_hook = old)
  wb_import_table(b, prim, 'retry', source)
  feature <- table; names(feature)[1L] <- 'feature_id'
  wb_import_table(b, wb_prim_feature_table(feature), 'features', source, 'feature_id')
  wb_import_table(b, wb_prim_obs_table(table[0, ]), 'empty', source, 'id')
  .source_table_error(wb_import_table(b, wb_prim_feature_table(table), 'bad_feature', source), 'feature_id')
  stopifnot(identical(wb_art_load(b,'features')$table, feature), identical(wb_art_load(b,'empty')$table,table[0, ]),
    all(is.na(wb_prov_source_inputs(b)$accession)), all(wb_prov_list_heads(b)$name_prefix == 'ingestion'))
  stopifnot(wb_finalize_recipient_bundle(b)$ready); wb_close_bundle(b)
  b <- wb_open_bundle(file.path(root,'source.bundle'), read_only=TRUE)
  stopifnot(identical(wb_art_load(b,'design_a')$table,table))
  wb_close_bundle(b); b<-NULL
  # Deliberate owned corruption is a negative fixture, never part of the public recipe.
  fs::dir_copy(file.path(root,'source.bundle'), file.path(root,'corrupt.bundle'))
  bad <- wb_open_bundle(file.path(root,'corrupt.bundle'))
  stopifnot(identical(prim$table_storage$format,"scworkbench.table.sql.v1"),
    !nrow(DBI::dbGetQuery(bad$con,"SELECT 1 FROM artifact_table_rows WHERE artifact_id='design_a'")))
  DBI::dbExecute(bad$con,paste0("UPDATE ",scworkbench:::.wb_sql_table_name("design_a")," SET v2=2.141592653589793 WHERE ord=1"))
  stopifnot(wb_entity_certificate(bad,'artifact','design_a')$identity$verification_status=='content_identity_mismatch')
  .source_table_error(wb_import_table(bad,prim,'design_a',source,'id','reuse'),'Source artifact conflict')
  wb_close_bundle(bad)
  report <- wb_bundle_validation_report(file.path(root,'corrupt.bundle'),'content')
  stopifnot(!report$ok, any(report$content_coverage$verification_status=='content_mismatch'))
  jsonlite::write_json(list(status='PASS',negative_zero_bytes=as.integer(writeBin(table$value[[3L]],raw(),8L)),
    source_state=TRUE,feature_table_without_feature_registry=TRUE,duplicate_conflict_policy=TRUE,
    publication_failure_rollback_retry=TRUE,content_alteration_detected=TRUE,
    corruption_diagnostics=report$diagnostics),file.path(root,'RESULT.json'),pretty=TRUE,auto_unbox=TRUE)
  TRUE
}

test_source_table_admission_public_consumer_contract <- function(root = tempfile('table_consumer_')) {
  dir.create(root,recursive=TRUE); wb_operation_pack_load('scwbStatistics')
  b <- wb_init_bundle(file.path(root,'producer.bundle'));on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
  a <- data.frame(item=c('a','b','c','d'), value=c(.2,.4,-.3,0))
  y <- data.frame(item=c('d','b','a','c'), value=c(.1,.3,.1,-.1))
  source <- .source_table_declaration()
  ar <- wb_import_table(b,wb_prim_obs_table(a),'source_a',source,'item')
  br <- wb_import_table(b,wb_prim_obs_table(y),'source_b',source,'item')
  result <- wb_session_run_op(wb_session_new(),b,'scwbstatistics::keyed_numeric_compare',
    inputs=list(a=ar,b=br,a_keys='item',b_keys='item',a_values='value',b_values='value',compare_space='raw'))
  stopifnot(abs(result$run$outputs$summary$table$mse[[1L]]-.0175)<1e-15,
    identical(result$run$inputs$user_inputs$a,ar),identical(result$run$inputs$user_inputs$b,br))
  promoted <- wb_session_promote_current(b,result$session,outputs=list(wb_ref_run(result$run$run_id,'summary')))
  stopifnot(all(promoted$promoted$status=='ok')); wb_session_discard(result$session)
  id <- promoted$promoted$artifact_id[promoted$promoted$output=='summary'][[1L]]
  # Read-only inspection of retained invocation/provenance. No SQL writes in the recipe.
  rows <- DBI::dbGetQuery(b$con,'SELECT symbolic_inputs_json FROM prov_runs WHERE run_id=?',params=list(result$run$run_id))
  symbolic <- jsonlite::fromJSON(rows$symbolic_inputs_json[[1L]],simplifyVector=FALSE)
  stopifnot(identical(symbolic$a$artifact_id,'source_a'),is.null(symbolic$a$table),is.null(symbolic$b$table))
  saveRDS(list(a=a,b=y,summary_id=id,reference_a=ar,reference_b=br),file.path(root,'expected.rds'))
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b);b<-NULL
  fs::dir_copy(file.path(root,'producer.bundle'),file.path(root,'relocated.bundle'))
  TRUE
}

# Intended for a fresh process whose source_dir is kernel read-only.
test_source_table_admission_recipient_contract <- function(source_dir = NULL,
    output_root = tempfile("table-recipient-")) {
  if (is.null(source_dir)) {
    root <- tempfile("table-producer-")
    # Use separate processes so the recipient starts with an empty pack registry.
    script <- tempfile(fileext = ".R")
    writeLines(c(
      "library(scworkbench)",
      "source('tests/test_source_table_admission_contract.R')",
      "args <- commandArgs(TRUE)",
      "if (length(args) == 1L) stopifnot(test_source_table_admission_public_consumer_contract(args[1])) else",
      "  stopifnot(test_source_table_admission_recipient_contract(args[1], args[2]))"
    ), script)
    invoke <- function(...) {
      status <- system2(file.path(R.home("bin"), "Rscript"),
        c("--vanilla", shQuote(c(script, ...))))
      stopifnot(status == 0L)
    }
    invoke(root)
    source_dir <- file.path(root, "relocated.bundle")
    dirs <- list.dirs(source_dir)
    files <- list.files(source_dir, recursive = TRUE, all.files = TRUE,
      no.. = TRUE, full.names = TRUE)
    on.exit(Sys.chmod(dirs, "0700"), add = TRUE)
    stopifnot(all(Sys.chmod(files, "0400")), all(Sys.chmod(dirs, "0500")))
    invoke(source_dir, output_root)
    return(TRUE)
  }
  dir.create(output_root,recursive=TRUE)
  b <- wb_open_bundle(source_dir,read_only=TRUE);on.exit(wb_close_bundle(b),add=TRUE)
  arts <- wb_art_list(b,include_provenance=TRUE)
  ground <- arts[arts$source_op=='source_table_import',,drop=FALSE]
  stopifnot(nrow(ground)==2L,length(wb_list_ops())==5L)
  ids <- Filter(function(id) identical(wb_art_load(b,id)$table_type,'keyed_numeric_compare_summary'),arts$artifact_id)
  stopifnot(length(ids)==1L)
  wb_operation_pack_load('scwbStatistics')
  plan <- wb_target_reproduction_plan(b,paste0('artifact:',ids[[1L]]))
  stopifnot(plan$status=='ok',length(plan$run_order)==1L,
    setequal(plan$boundary_prerequisites$entity_id[plan$boundary_prerequisites$entity_kind=='artifact'],ground$artifact_id))
  # Missing-boundary destination must fail before creating any analytical run.
  missing <- wb_init_bundle(file.path(output_root,'missing.bundle'));wb_close_bundle(missing)
  error <- .source_table_error(wb_target_execute_plan(plan,file.path(output_root,'missing.bundle')),'Missing immutable boundary artifact:')
  missing <- wb_open_bundle(file.path(output_root,'missing.bundle'),read_only=TRUE)
  stopifnot(nrow(wb_prov_list_heads(missing))==0L);wb_close_bundle(missing)
  clone <- wb_init_bundle(file.path(output_root,'replay.bundle'))
  for(i in seq_len(nrow(ground))) {
    row <- ground[i,,drop=FALSE]
    provenance <- jsonlite::fromJSON(row$provenance_json[[1L]],simplifyVector=FALSE)
    # Only existing public getters and importer; no registry/SQL mutation.
    wb_import_table(clone,wb_art_load(b,row$artifact_id[[1L]]),row$artifact_id[[1L]],
      provenance$params$source_identity,key_columns=as.character(unlist(provenance$params$key_columns,use.names=FALSE)))
  }
  wb_close_bundle(clone)
  writeLines(wb_target_emit_r_script(plan,file.path(output_root,'replay.bundle')),
    file.path(output_root,'emitted-replay.R'))
  result <- wb_target_execute_plan(plan,file.path(output_root,'replay.bundle'))
  stopifnot(result$status=='promoted_and_verified',all(result$verification$equivalence_verified==1L))
  clone <- wb_open_bundle(file.path(output_root,'replay.bundle'),read_only=TRUE)
  ids2 <- Filter(function(id) identical(wb_art_load(clone,id)$table_type,'keyed_numeric_compare_summary'),wb_art_list(clone)$artifact_id)
  stopifnot(length(ids2)==1L,identical(wb_art_load(b,ids[[1L]])$table,wb_art_load(clone,ids2[[1L]])$table))
  wb_close_bundle(clone)
  report <- wb_bundle_validation_report(source_dir,'recipient');stopifnot(report$ok)
  attempt <- tryCatch({con<-file(file.path(source_dir,'write-probe'),'wb');close(con);NULL},error=identity)
  stopifnot(inherits(attempt,'error'))
  saveRDS(plan,file.path(output_root,'plan.rds'));saveRDS(result,file.path(output_root,'replay-result.rds'))
  jsonlite::write_json(list(status='PASS_PUBLIC_SOURCE_TABLE_RECIPIENT_AND_TARGET_REPLAY',
    target_replay=result$status,verification=result$verification,
    source_only_destination_publicly_prepared=TRUE,missing_boundary_error=error,
    source_diagnostics=report$diagnostics,source_skips=report$skipped_checks,
    kernel_RO_write_rejected=TRUE,new_fits=0),file.path(output_root,'RESULT.json'),pretty=TRUE,auto_unbox=TRUE)
  TRUE
}

test_source_table_admission_local_file_manifest_recovery_contract <- function(root = tempfile('source_manifest_')) {
  dir.create(root,recursive=TRUE);b<-wb_init_bundle(file.path(root,'source.bundle'))
  on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
  table<-wb_prim_obs_table(data.frame(id='a',value=pi))
  path<-file.path(root,'local-ground.rds');saveRDS(table$table,path)
  source<-list(inputs=list(wb_source_input(path=path,source_id='local_ground',
    role='ground_table',format='rds',scope='external_file')))
  manifest<-function()readBin(file.path(b$dir,'manifest.json'),'raw',file.info(file.path(b$dir,'manifest.json'))$size)
  before<-manifest();old<-getOption('scworkbench.manifest_test_hook')
  on.exit(options(scworkbench.manifest_test_hook=old),add=TRUE)
  options(scworkbench.manifest_test_hook=function(event,...)if(event=='before_publish')stop('injected manifest publication failure'))
  .source_table_error(wb_import_table(b,table,'local_table',source,'id'),'injected manifest publication failure')
  # Existing ingestion semantics: SQL committed, manifest publication failed.
  stopifnot(identical(before,manifest()),identical(wb_art_load(b,'local_table')$table,table$table))
  physical_rows <- function() DBI::dbGetQuery(b$con,paste0('SELECT * FROM ',
    scworkbench:::.wb_sql_table_name('local_table'),' ORDER BY ord'))
  rows<-physical_rows()
  stopifnot(nrow(rows)==1L)
  heads<-wb_prov_list_heads(b)
  options(scworkbench.manifest_test_hook=old)
  ref<-wb_import_table(b,table,'local_table',source,'id','reuse')
  stopifnot(identical(rows,physical_rows()),
    identical(heads,wb_prov_list_heads(b)),!identical(before,manifest()))
  declared<-wb_prov_source_inputs(b)
  stopifnot(all(is.na(declared$accession)),all(declared$checksum_value==wb_source_sha256(path)),
    all(declared$scope=='external_file'),wb_finalize_recipient_bundle(b)$ready)
  jsonlite::write_json(list(status='PASS',local_file_no_invented_accession=TRUE,
    SQL_commit_before_manifest_failure_honest=TRUE,identical_reuse_recovers_manifest_without_row_republication=TRUE),
    file.path(root,'RESULT.json'),pretty=TRUE,auto_unbox=TRUE)
  TRUE
}
