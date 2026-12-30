test_graph_reader_cleanup_contract <- function() {
  abandon <- function() {
    graph <- wb_prim_graph(c("a","b"), "e", 1L, 2L, "undirected")
    stage <- scworkbench:::.wb_graph_stage_small(graph, cache_kib = 64L)
    stage$finished <- TRUE
    guard <- scworkbench:::.wb_operation_pack_v8_stage_readonly(stage)
    stopifnot(DBI::dbIsValid(stage$con),
      identical(guard, scworkbench:::.wb_operation_pack_v8_stage_readonly(stage)))
    stage$path
  }
  # Finalizer warnings bypass local calling handlers. Exercise collection
  # in a child so warnings from unrelated tests cannot affect this check.
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  writeLines(c(
    'library(scworkbench, lib.loc = commandArgs(TRUE)[1L])',
    paste0("abandon <- ", paste(deparse(abandon), collapse = "\n")),
    "path <- abandon()",
    "invisible(gc()); invisible(gc())",
    'stopifnot(!any(file.exists(c(path, paste0(path, ".h5")))))',
    'cat("CLEAN")'
  ), script)
  output <- system2(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script), shQuote(dirname(find.package("scworkbench")))),
    stdout = TRUE, stderr = TRUE)
  stopifnot(is.null(attr(output, "status")), any(grepl("CLEAN", output)),
    !any(grepl("dbDisconnect", output, fixed = TRUE)))
  TRUE
}
