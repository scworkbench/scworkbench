# Documentation regressions: real public calls on tiny owned fixtures, no new op.
test_public_session_lifecycle_examples_contract <- function() {
  library(scworkbench)
  root <- tempfile('public-lifecycle-examples-'); dir.create(root)
  source_root <- Sys.getenv('SCWORKBENCH_SOURCE_ROOT', unset = getwd())
  e <- new.env(parent = globalenv())
  sys.source(file.path(source_root, 'inst/examples/public_session_lifecycles.R'), e)
  for (mode in c('memory', 'durable')) {
    path <- file.path(root, paste0(mode, '.bundle'))
    ws <- file.path(root, paste0(mode, '-workspaces'))
    result <- if (mode == 'memory') e$public_memory_session_lifecycle(path) else
      e$public_durable_session_lifecycle(path, ws)
    stopifnot(identical(result$members, paste0('c', 7:12)),
      length(result$vector_artifact_id) == 1L)
    if (mode == 'durable') stopifnot(!is.null(result$terminal_receipt),
      length(list.dirs(ws, recursive = FALSE)) == 0L)
    b <- wb_open_bundle(path, read_only = TRUE)
    values <- wb_read_cell_vector(b, paste0('artifact:', result$vector_artifact_id), paste0('c', 1:12))
    stopifnot(identical(as.numeric(values), as.numeric(1:12)),
      identical(wb_cells(b, 'set:high_score'), paste0('c', 7:12)))
    wb_close_bundle(b)
  }
  TRUE
}

test_public_session_return_and_terminal_contract <- function() {
  library(scworkbench)
  root <- tempfile('public-session-returns-'); dir.create(root)
  expect <- function(expr, text) {
    error <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(error, 'error'), grepl(text, conditionMessage(error), fixed = TRUE))
  }
  for (mode in c('memory', 'durable')) {
    b <- wb_init_bundle(file.path(root, paste0(mode, '.bundle')))
    cells <- paste0('c', 1:12)
    wb_define_cells(b, cells, metadata = data.frame(cell_id = cells, score = 1:12))
    s <- if (mode == 'memory') wb_session_new() else
      wb_session_create(b, workspace_root = file.path(root, paste0(mode, '-workspaces')))
    before <- wb_art_list(b)
    run <- wb_session_run_op(s, b, 'metadata_cell_vector', inputs = list(
      source_column = 'score', vector_name = 'score', value_type = 'continuous', min_cells = 1L))
    stopifnot(wb_is_session(run$session), inherits(run$run, 'wb_run'),
      identical(wb_art_list(b), before))
    if (mode == 'durable') expect(wb_session_cleanup(s), 'DURABLE_SESSION_STALE_GENERATION')
    saved <- wb_session_promote_current(b, run$session, outputs = 'vector')
    if (mode == 'memory') {
      stopifnot(is.null(saved$session))
      expect(wb_session_discard(saved$session), 'session must be wb_session')
      current <- run$session
    } else {
      stopifnot(saved$session$durable$state == 'promoted')
      expect(wb_session_discard(run$session), 'DURABLE_SESSION_STALE_GENERATION')
      expect(wb_session_promote_current(b, saved$session, outputs = 'vector'), 'DURABLE_SESSION_PROMOTED')
      expect(wb_session_resume(b, saved$session$durable$workspace), 'DURABLE_SESSION_PROMOTED')
      stopifnot(identical(wb_session_finalize(saved$session), saved$session))
      current <- wb_session_cleanup(saved$session)
      stopifnot(dir.exists(current$durable$workspace))
    }
    current <- wb_session_discard(current)
    expect(wb_session_view(current), 'no active staged bundle view')
    id <- saved$promoted$artifact_id[saved$promoted$output == 'vector']
    stopifnot(identical(as.numeric(wb_read_cell_vector(b, paste0('artifact:', id), cells)), as.numeric(1:12)),
      wb_finalize_recipient_bundle(b)$ready)
    wb_close_bundle(b)
  }
  TRUE
}

test_public_durable_process_resume_example_contract <- function() {
  library(scworkbench)
  root <- tempfile('public-process-resume-'); dir.create(root)
  script <- file.path(root, 'process.R')
  writeLines(c(
    'library(scworkbench)',
    'args <- commandArgs(TRUE); root <- args[2L]',
    'bundle <- file.path(root, "source.bundle"); workspaces <- file.path(root, "workspaces")',
    'if (args[1L] == "create") {',
    ' b <- wb_init_bundle(bundle); cells <- paste0("c",1:12)',
    ' wb_define_cells(b,cells,metadata=data.frame(cell_id=cells,score=1:12))',
    ' s <- wb_session_create(b,workspace_root=workspaces,session_id="resume_example")',
    ' r <- wb_session_run_op(s,b,"metadata_cell_vector",inputs=list(source_column="score",vector_name="score",value_type="continuous",min_cells=1L))',
    ' writeLines(r$session$durable$workspace,file.path(root,"workspace.txt"))',
    ' wb_close_bundle(wb_session_view(r$session)); wb_close_bundle(b)',
    '} else {',
    ' b <- wb_open_bundle(bundle); workspace <- readLines(file.path(root,"workspace.txt"))',
    ' s <- wb_session_resume(b,workspace); stopifnot(s$durable$state=="active",length(s$runs)==1L)',
    ' saved <- wb_session_promote_current(b,s,outputs="vector"); s <- saved$session',
    ' id <- saved$promoted$artifact_id[saved$promoted$output=="vector"]',
    ' stopifnot(identical(as.numeric(wb_read_cell_vector(b,paste0("artifact:",id),paste0("c",1:12))),as.numeric(1:12)))',
    ' s <- wb_session_discard(s); stopifnot(!dir.exists(workspace),wb_finalize_recipient_bundle(b)$ready)',
    ' wb_close_bundle(b)',
    '}'), script)
  for (phase in c('create', 'resume')) {
    status <- system2(file.path(R.home('bin'), 'Rscript'),
      c('--vanilla', shQuote(script), phase, shQuote(root)),
      stdout = file.path(root, paste0(phase, '.log')), stderr = file.path(root, paste0(phase, '.log')))
    writeLines(as.character(status), file.path(root, paste0(phase, '.exit')))
    stopifnot(status == 0L)
  }
  TRUE
}
