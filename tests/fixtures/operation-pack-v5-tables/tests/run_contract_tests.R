args <- commandArgs(TRUE)
if (length(args)) .libPaths(c(args[[1L]], .libPaths()))
library(scworkbench)
source(file.path('tests', 'oracle_fixtures.R'))
f <- decoupling_oracle_fixtures()
wb_operation_pack_load('scwbNativeTablesFixture')
run <- function(b, op, inputs) wb_session_run_op(wb_session_new(), b,
  paste0('nativetablesfixture::',op), inputs=inputs)
owned <- function(x) wb_prim_obs_table(x)
root <- tempfile('v5_tables_'); b <- wb_init_bundle(root)
finish <- function() {try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)}
retain_pair <- function(summary=f$fit$summary) {
  loadings <- data.frame(feature_id=rownames(f$fit$loadings),
    f$fit$loadings, check.names=FALSE)
  r <- run(b,'retain_tables',list(seed_summary=owned(summary),
    seed_loadings=wb_prim_feature_table(loadings)))
  p <- wb_session_promote_current(b,r$session,outputs=c('loadings','summary'))
  ids <- stats::setNames(as.character(p$promoted$artifact_id),p$promoted$output)
  list(ids=ids,run=r$run,snapshot=p$provenance_snapshot_id)
}
delta <- data.frame(comparison_id=rownames(f$fit$delta),f$fit$delta,check.names=FALSE)
refs <- function(pair,summary=pair) list(loadings=wb_ref_artifact(pair$ids[['loadings']], 'loadings'),
  summary=wb_ref_artifact(summary$ids[['summary']], 'summary'),delta=owned(delta))
expect_error <- function(expr, pattern=NULL) {
  value <- tryCatch(force(expr),error=identity)
  stopifnot(inherits(value,'error'))
  if (!is.null(pattern)) stopifnot(identical(value$code,pattern))
  invisible(value)
}
cases <- list()
cases$A_retained_zero_cell_tuple_values <- function() {
  # Retain both A inputs with genuine producer associations through the same
  # public table path, then consume their artifact refs in a fresh session.
  left <- f$keyed$left; right <- f$keyed$right
  # The fixture producer is fixed to feature/summary tables. A inputs are
  # retained as outputs from identity contrasts against zero-valued tables.
  keep <- function(table) {
    zero <- table;zero$value <- 0
    r <- run(b,'keyed_contrast',list(left=owned(table),right=owned(zero),
      keys=c('panel','unit'),value='value'))
    p <- wb_session_promote_current(b,r$session,outputs='contrast')
    wb_ref_artifact(as.character(p$promoted$artifact_id[[1L]]), 'contrast')
  }
  r <- run(b,'keyed_contrast',list(left=keep(left),right=keep(right),
    keys=c('panel','unit'),value='value'))
  stopifnot(identical(r$run$outputs$contrast$table,f$keyed$expected),
    length(wb_cells(b)) == 0L)
  wb_session_promote_current(b,r$session,outputs='contrast')
}
cases$A_incidental_cell_id_and_delimiter_collision <- function() {
  left <- data.frame(f$collision_keys,value=c(8,3),cell_id=c('foreign_2','foreign_1'))
  right <- left[2:1,];right$value <- c(1,2);rownames(right)<-NULL
  r <- run(b,'keyed_contrast',list(left=owned(left),right=owned(right),
    keys=c('first','second'),value='value'))
  stopifnot(identical(r$run$outputs$contrast$table$value,c(6,2)),
    identical(r$run$outputs$contrast$table$cell_id,left$cell_id))
}
cases$A_bad_keys_types_and_explicit_selection <- function() {
  base <- list(left=owned(f$keyed$left),right=owned(f$keyed$right),keys=c('panel','unit'),value='value')
  bad <- base;bad$right <- owned(rbind(f$keyed$right,f$keyed$right[1L,]))
  expect_error(run(b,'keyed_contrast',bad))
  bad <- base;table <- f$keyed$right;table$unit[[1]] <- 'missing';bad$right <- owned(table)
  expect_error(run(b,'keyed_contrast',bad))
  bad <- base;table <- f$keyed$right;table$value <- as.character(table$value);bad$right <- owned(table)
  expect_error(run(b,'keyed_contrast',bad))
  bad <- base;table <- f$keyed$right;table$unit <- seq_len(nrow(table));bad$right <- owned(table)
  expect_error(run(b,'keyed_contrast',bad))
  bad <- base;bad$cell_ids <- 'foreign'
  expect_error(run(b,'keyed_contrast',bad),'PRIMITIVE_CELL_SELECTION_FORBIDDEN')
  bad <- base;bad$cell_set <- 'set:unused'
  expect_error(run(b,'keyed_contrast',bad),'PRIMITIVE_CELL_SELECTION_FORBIDDEN')
}
pair_a <- pair_b <- NULL
cases$B_real_sibling_occurrences_and_literal_projection <- function() {
  pair_a <<- retain_pair(); pair_b <<- retain_pair()
  stopifnot(!identical(pair_a$run$run_id,pair_b$run$run_id),
    !identical(pair_a$snapshot,pair_b$snapshot))
  stopifnot(identical(wb_art_load(b,pair_a$ids[['loadings']])$table,
      wb_art_load(b,pair_b$ids[['loadings']])$table),
    identical(wb_art_load(b,pair_a$ids[['summary']])$table,
      wb_art_load(b,pair_b$ids[['summary']])$table))
  r <- run(b,'reconstruct',refs(pair_a))
  got <- as.matrix(r$run$outputs$reconstructed$table[,rownames(f$fit$loadings),drop=FALSE])
  stopifnot(max(abs(got-f$fit$expected)) < 1e-14)
  expect_error(run(b,'reconstruct',refs(pair_a,pair_b)))
  wb_session_promote_current(b,r$session,outputs='reconstructed')
}
cases$B_scaled_metadata_wrong_feature_order_and_owned_proof <- function() {
  scaled <- retain_pair(f$fit$unsupported_summary)
  expect_error(run(b,'reconstruct',refs(scaled)))
  bad <- refs(pair_a);bad$delta <- owned(delta[,c('comparison_id','f1','f3','f2')])
  expect_error(run(b,'reconstruct',bad))
  bad <- refs(pair_a);bad$summary <- owned(f$fit$summary)
  expect_error(run(b,'reconstruct',bad),'PRIMITIVE_REFERENCE_REQUIRED')
  # A later equal-valued producer does not retire the immutable original pair.
  r <- run(b,'reconstruct',refs(pair_a))
  stopifnot(max(abs(as.matrix(r$run$outputs$reconstructed$table[,-1])-f$fit$expected))<1e-14)
}
cases$tables_recipient <- function() {
  wb_operation_pack_sdk_recipient(b,tempfile('v5_tables_recipient_'),
    'nativetablesfixture::reconstruct')
}
report <- wb_operation_pack_sdk_cases(cases)
finish()
if (length(args)>=2L) saveRDS(report,args[[2L]])
print(report)
quit(status=if(isTRUE(report$qualified)) 0L else 1L)
