test_interrupted_promotion_contract <- function() {
  tmp <- tempfile("interrupted_save_")
  root <- tempfile()
  flag <- tempfile()
  child <- tempfile(fileext = ".R")
  log <- tempfile()
  b <- wb_init_bundle(tmp)
  on.exit({
    try(wb_close_bundle(b), silent = TRUE)
    unlink(c(tmp, root, flag, child, log), recursive = TRUE)
  })
  cells <- paste0("c", 1:3)
  wb_define_cells(b, cells)
  wb_attach_metadata(b, data.frame(cell_id = cells, group = c("a", "b", "a")))
  s <- wb_session_create(b, root, "interrupted_save")
  prior <- wb_session_run_op(s, b, "metadata_cell_vector", inputs = list(
    source_column = "group", vector_name = "completed", value_type = "categorical",
    missing_policy = "error", overwrite = TRUE, cell_set = "all", min_cells = 1L))
  workspace <- prior$session$durable$workspace
  wb_close_bundle(wb_session_view(prior$session))
  wb_close_bundle(b)

  writeLines(c(
    'args <- commandArgs(TRUE)',
    '.libPaths(c(args[1], .libPaths()))',
    'library(scworkbench, lib.loc = args[1])',
    'b <- wb_open_bundle(args[2])',
    's <- wb_session_resume(b, args[3])',
    'options(scworkbench.promotion_transaction_test_hook = function(event, commit_id, ...) {',
    '  if (event == "after_first_private_terminal_write") {',
    '    writeLines(commit_id, args[4])',
    '    tools::pskill(Sys.getpid(), signal = 9L)',
    '  }',
    '})',
    'wb_session_promote_current(b, s, outputs = "vector", created_by = "child")'
  ), child)
  status <- system2(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(c(child, dirname(find.package("scworkbench")), tmp, workspace, flag))),
    stdout = log, stderr = log)
  if (!file.exists(flag)) stop(paste(readLines(log), collapse = "\n"))
  id <- readLines(flag)
  private <- file.path(tmp, "provenance", ".pending", id)
  stopifnot(status != 0L, file.exists(file.path(private, ".preparing")))
  for (target in c(tmp, workspace, file.path(workspace, "stage"))) {
    if (isTRUE(wb_bundle_writer_lock_info(target, stale_after_seconds = 0)$locked))
      wb_recover_bundle_writer_lock(target, "RECOVER STALE SCWORKBENCH WRITER LOCK",
        stale_after_seconds = 0, allow_unknown_owner = TRUE)
  }
  err <- tryCatch(wb_open_bundle(tmp, read_only = TRUE, immutable = FALSE), error = identity)
  stopifnot(inherits(err, "error"), grepl("open writable", conditionMessage(err)), dir.exists(private))
  b <- wb_open_bundle(tmp)
  stopifnot(!dir.exists(private), dir.exists(file.path(tmp, "provenance", paste0(".interrupted-", id))),
    !nrow(DBI::dbGetQuery(b$con, "SELECT 1 FROM prov_commits WHERE commit_id=?", params = list(id))))
  resumed <- wb_session_resume(b, workspace)
  stopifnot(identical(names(resumed$runs), prior$run$run_id))
  saved <- wb_session_promote_current(b, resumed, outputs = "vector", created_by = "retry")
  stopifnot(identical(as.character(saved$promoted$status[1]), "ok"))
  wb_session_discard(saved$session)
  wb_close_bundle(b)
  b <- wb_open_bundle(tmp, read_only = TRUE, immutable = FALSE)
  TRUE
}

test_unsealed_preparation_preservation_contract <- function() {
  path <- tempfile()
  b <- wb_init_bundle(path)
  on.exit({wb_close_bundle(b); unlink(path, recursive = TRUE)})
  id <- scworkbench:::.wb_promotion_commit_id(b$con)
  w <- scworkbench:::.wb_promotion_workspace_new(b, id)
  payload <- scworkbench:::.wb_promotion_workspace_path(w, "artifact_models/test/model.bin")
  writeLines("partial", payload)
  marker <- file.path(w$pending_root, ".preparing")
  aside <- file.path(path, "provenance", paste0(".interrupted-", id))
  recover <- function() scworkbench:::.wb_operation_pack_v2_recover(b)
  refuse <- function() {
    stopifnot(inherits(tryCatch(recover(), error = identity), "error"),
      identical(readLines(payload), "partial"))
  }
  writeLines("wrong id", marker)
  refuse()
  writeLines(id, marker)
  link <- paste0(payload, ".link")
  stopifnot(file.symlink(payload, link))
  refuse()
  stopifnot(file.remove(link), dir.create(aside))
  refuse()
  stopifnot(unlink(aside, recursive = TRUE) == 0L)
  recover()
  stopifnot(!dir.exists(w$pending_root),
    identical(readLines(file.path(aside, "artifact_models/test/model.bin")), "partial"))
  recover()
  TRUE
}
