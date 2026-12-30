test_published_native_table_scan_contract <- function() {
  root <- tempfile("published_native_table_")
  b <- wb_init_bundle(root)
  on.exit({wb_close_bundle(b); unlink(root,recursive=TRUE)})
  old <- options(scworkbench.native_tables=TRUE)
  on.exit(options(old), add=TRUE)
  ns <- asNamespace("scworkbench")
  scans <- 0L
  trace(".wb_sql_table_scan", where=ns, print=FALSE, tracer=function() scans <<- scans+1L)
  on.exit(untrace(".wb_sql_table_scan", where=ns), add=TRUE)
  reader <- scworkbench:::.wb_sqlite_aux_read_connect(b$con)
  on.exit(DBI::dbDisconnect(reader),add=TRUE,after=FALSE)
  for (kind in c("obs_table","feature_table")) {
    x <- data.frame(feature_id=paste0("f",1:2001),
      score=rep_len(c(NA_real_,NaN,Inf,-Inf,-0,pi),2001L))
    p <- if (kind=="obs_table") wb_prim_obs_table(x) else wb_prim_feature_table(x)
    run <- wb_new_run("metadata_cell_vector", outputs=list(vector=p))
    saved <- wb_promote_analysis(b, setNames(list(run),run$run_id),
      head_run_id=run$run_id, outputs="vector")
    id <- saved$promoted$artifact_id[[1L]]
    expected <- wb_art_load(b,id)
    name <- scworkbench:::.wb_sql_table_name(id)
    stopifnot(DBI::dbExistsTable(b$con,name))
    check <- function() scworkbench:::.wb_pack_published_primitive(b,run$run_id,
      "vector",.read_connection=reader)
    scans <- 0L
    stopifnot(identical(check()$value,expected),scans==1L,
      !RSQLite::sqliteIsTransacting(reader))
    # Simulate the writer changing the last page between retirement reads.
    stopifnot(DBI::dbExecute(b$con,paste0("UPDATE ",name," SET v1='changed' WHERE ord=2001"))==1L)
    err <- tryCatch(check(),error=identity)
    stopifnot(inherits(err,"error"),grepl("SQL table content mismatch",conditionMessage(err)),
      scans==2L, !RSQLite::sqliteIsTransacting(reader))
    stopifnot(DBI::dbExecute(b$con,paste0("UPDATE ",name," SET v1='f2001' WHERE ord=2001"))==1L,
      identical(check()$value,expected),scans==3L)
  }
  TRUE
}
