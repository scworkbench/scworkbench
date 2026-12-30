.engine_epoch_fixture <- function() {
  root <- tempfile("engine_epoch_")
  b <- wb_init_bundle(root)
  cells <- paste0("cell_", seq_len(12L))
  wb_define_cells(b, cells, metadata = data.frame(cell_id = cells,
    group = rep(c("a", "b"), 6L)))
  list(bundle = b, root = root, cells = cells)
}

# Observation only: durable workspaces legitimately link immutable source
# payloads. Do not confuse this filesystem inventory with the contained model
# tree validator (which correctly rejects links escaping its payload root).
.engine_epoch_fingerprint <- function(root) {
  paths <- sort(list.files(root, recursive = TRUE, full.names = TRUE,
    all.files = TRUE, no.. = TRUE, include.dirs = TRUE))
  info <- file.info(paths)
  data.frame(path = substring(paths, nchar(root) + 2L), directory = info$isdir,
    link = Sys.readlink(paths), bytes = info$size,
    sha256 = vapply(seq_along(paths), function(i) if (info$isdir[[i]]) "" else
      digest::digest(file = paths[[i]], algo = "sha256"), ""), row.names = NULL)
}

test_engine_source_registry_continuity_contract <- function() {
  fixture <- .engine_epoch_fixture(); b <- fixture$bundle
  other <- NULL
  on.exit({if (!is.null(other)) try(DBI::dbDisconnect(other), silent = TRUE)
    try(wb_close_bundle(b), silent = TRUE); unlink(fixture$root, recursive = TRUE)},
    add = TRUE)
  calls <- new.env(parent = emptyenv()); calls$n <- 0L
  old <- getOption("engine.epoch.test.calls")
  options(engine.epoch.test.calls = calls)
  trace(".wb_manifest_registry_snapshot", where = asNamespace("scworkbench"),
    print = FALSE, tracer = quote({
      counter <- getOption("engine.epoch.test.calls"); counter$n <- counter$n + 1L
    }))
  on.exit({untrace(".wb_manifest_registry_snapshot", where = asNamespace("scworkbench"))
    options(engine.epoch.test.calls = old)}, add = TRUE)
  scworkbench:::.wb_session_source_forget(b$con)
  original <- scworkbench:::.wb_session_source_identity(b)
  for (i in 1:5) stopifnot(identical(original,
    scworkbench:::.wb_session_source_identity(b)))
  stopifnot(calls$n == 1L)
  DBI::dbExecute(b$con, "UPDATE cells SET dataset_id='own' WHERE cell_id=?;",
    params = list(fixture$cells[1]))
  own <- scworkbench:::.wb_session_source_identity(b)
  stopifnot(calls$n == 2L, !identical(original$scientific_state_fingerprint,
    own$scientific_state_fingerprint))
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con, "UPDATE cells SET dataset_id='rolled_back' WHERE cell_id=?;",
    params = list(fixture$cells[1]))
  failure <- try(scworkbench:::.wb_session_source_identity(b), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("SOURCE_TRANSACTION", failure))
  DBI::dbRollback(b$con)
  stopifnot(identical(own$scientific_state_fingerprint,
    scworkbench:::.wb_session_source_identity(b)$scientific_state_fingerprint),
    calls$n == 3L)
  DBI::dbExecute(b$con, "CREATE TABLE engine_epoch_probe(value INTEGER);")
  scworkbench:::.wb_session_source_identity(b)
  stopifnot(calls$n == 4L)
  DBI::dbExecute(b$con, "PRAGMA journal_mode=WAL;")
  other <- DBI::dbConnect(RSQLite::SQLite(), file.path(fixture$root, "db", "app.sqlite"))
  DBI::dbBegin(b$con)
  DBI::dbGetQuery(b$con, "SELECT count(*) FROM cells;")
  DBI::dbExecute(other, "UPDATE cells SET dataset_id='wal' WHERE cell_id=?;",
    params = list(fixture$cells[2]))
  failure <- try(scworkbench:::.wb_session_source_identity(b), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("SOURCE_TRANSACTION", failure))
  DBI::dbRollback(b$con)
  wal <- scworkbench:::.wb_session_source_identity(b)
  stopifnot(calls$n == 5L, !identical(own$scientific_state_fingerprint,
    wal$scientific_state_fingerprint))
  scworkbench:::.wb_session_sqlite_backup(b$con,
    file.path(fixture$root, "epoch-copy.sqlite"))
  stopifnot(identical(wal$scientific_state_fingerprint,
    scworkbench:::.wb_session_source_identity(b)$scientific_state_fingerprint),
    # Intentional frequency-policy change: an eligible source-only backup
    # retains the ORIGINAL actual source observation, not a new authority.
    calls$n == 5L)
  scworkbench:::.wb_session_source_forget(b$con)
  scworkbench:::.wb_session_source_identity(b)
  stopifnot(calls$n == 6L)
  # A committed refresh already scanned the new state under exclusion. A
  # later observation must reuse it only while the SQL epoch stays current.
  DBI::dbExecute(b$con, "UPDATE cells SET dataset_id='freshly_committed';")
  wb_refresh_manifest(b)
  published <- scworkbench:::.wb_session_source_identity(b)
  stopifnot(calls$n == 7L, identical(published$scientific_state_fingerprint,
    jsonlite::read_json(file.path(b$dir, "manifest.json"))$current_state$fingerprint))
  DBI::dbExecute(other, "UPDATE cells SET dataset_id='later_commit';")
  stopifnot(!identical(published, scworkbench:::.wb_session_source_identity(b)),
    calls$n == 8L)
  TRUE
}

test_engine_invocation_registry_observation_contract <- function() {
  fixture <- .engine_epoch_fixture(); b <- fixture$bundle
  stage <- scworkbench:::.wb_session_stage_bundle(b, wb_session_new())
  on.exit({wb_session_discard(stage$session); wb_close_bundle(b)
    unlink(fixture$root, recursive = TRUE)}, add = TRUE)
  work <- stage$bundle
  published <- 0L
  old <- options(scworkbench.manifest_test_hook = function(event, ...) {
    if (event == "published") published <<- published + 1L
  })
  on.exit(options(old), add = TRUE)
  scworkbench:::.wb_with_mutation_context(work, route = "session_execution",
    code = DBI::dbGetQuery(work$con, "SELECT COUNT(*) FROM cells;"))
  stopifnot(published == 0L)
  scworkbench:::.wb_with_mutation_context(work, route = "session_execution",
    code = {
      a <- scworkbench:::.wb_operation_pack_registry_snapshot(work)
      context <- scworkbench:::.wb_current_mutation_context(work$con)
      stopifnot(identical(a, context$observations$registry$value))
      token <- context$observations$registry
      for (i in 1:5) stopifnot(identical(a,
        scworkbench:::.wb_operation_pack_registry_snapshot(work)))
      DBI::dbExecute(work$con, "UPDATE cells SET dataset_id='changed' WHERE cell_id=?;",
        params = list(fixture$cells[1]))
      changed <- scworkbench:::.wb_operation_pack_registry_snapshot(work)
      stopifnot(!identical(a$fingerprint, changed$fingerprint),
        !identical(token$epoch, context$observations$registry$epoch))
    })
  stopifnot(is.null(scworkbench:::.wb_current_mutation_context(work$con)))
  stopifnot(published == 1L, is.null(work$con@ref$wb_stage_copy_observation),
    identical(jsonlite::read_json(file.path(work$dir, "manifest.json"))$current_state$fingerprint,
      scworkbench:::.wb_manifest_registry_snapshot(work$con)$fingerprint))
  scworkbench:::.wb_with_mutation_context(work, route = "session_execution",
    code = stopifnot(is.null(scworkbench:::.wb_current_mutation_context(work$con)$
      observations$registry)))
  TRUE
}

test_engine_promotion_locked_source_contract <- function() {
  fixture <- .engine_epoch_fixture(); b <- fixture$bundle
  workspace <- tempfile("engine_locked_promotion_")
  on.exit({options(scworkbench.durable_session_fault_hook = NULL)
    try(wb_close_bundle(b), silent = TRUE)
    unlink(c(fixture$root, workspace), recursive = TRUE)}, add = TRUE)
  result <- wb_session_run_op(wb_session_create(b, workspace, "locked"), b,
    "metadata_cell_vector", inputs = list(source_column = "group",
      vector_name = "group", value_type = "categorical", cell_set = "all",
      min_cells = 1L))
  before <- nrow(wb_art_list(b)); injected <- FALSE
  options(scworkbench.durable_session_fault_hook = function(where) {
    if (identical(where, "before_promotion_source_lock")) {
      injected <<- TRUE
      DBI::dbExecute(b$con, "UPDATE cells SET dataset_id='raced' WHERE cell_id=?;",
        params = list(fixture$cells[1]))
    }
  })
  failure <- try(wb_session_promote_current(b, result$session, outputs = "vector"),
    silent = TRUE)
  options(scworkbench.durable_session_fault_hook = NULL)
  stopifnot(injected, inherits(failure, "try-error"),
    grepl("DURABLE_SESSION_SOURCE_CHANGED", failure), nrow(wb_art_list(b)) == before)
  wb_session_discard(result$session)
  TRUE
}

test_engine_selected_dependency_corruption_contract <- function() {
  source("tests/fixtures/matrix_model_support.R", local = TRUE)
  wb_operation_pack_load("scwbMatrixModelTest", lib.loc = .matrix_model_fixture_library())
  wb_operation_pack_load("scwbEngineSpaceFixture",
    lib.loc = .current_pack_library("engine-typed-space", "scwbEngineSpaceFixture"))
  fixture <- .engine_epoch_fixture(); b <- fixture$bundle
  workspace <- tempfile("engine_selected_dependency_")
  session <- NULL
  on.exit({if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    try(wb_close_bundle(b), silent = TRUE)
    unlink(c(fixture$root, workspace), recursive = TRUE)}, add = TRUE)
  wb_attach_matrix(b, "source", matrix(seq_len(24L), 2L,
    dimnames = list(c("f1", "f2"), fixture$cells)))
  fit <- wb_session_run_op(wb_session_create(b, workspace, "dependencies"), b,
    "matrixmodeltest::fit_basis", inputs = list(matrix = "source",
      n_latent = 2L, chunk_size = 2L, min_cells = 1L))
  session <- fit$session
  path <- fit$run$outputs$model$model_path
  if (!scworkbench:::.wb_path_is_absolute(path))
    path <- file.path(session$staging_bundle$dir, path)
  victim <- if (dir.exists(path)) list.files(path, recursive = TRUE,
    full.names = TRUE)[1L] else path
  stopifnot(file.exists(victim))
  original_bytes <- readBin(victim, "raw", n = file.info(victim)$size)
  connection <- file(victim, "ab")
  tryCatch(writeBin(charToRaw("changed retained bytes"), connection),
    finally = close(connection))
  # An intact paired space can still be selected independently of the model.
  source_before <- .engine_epoch_fingerprint(b$dir)
  clean <- wb_session_run_op(session, b, "enginespacefixture::row_sum",
    inputs = list(source = wb_ref_run(fit$run$run_id, "space"),
      chunk_size = 3L, min_cells = 1L))
  session <- clean$session
  stopifnot(identical(clean$run$outputs$sums$cell_id, fixture$cells),
    identical(as.numeric(clean$run$outputs$sums$value), seq(3, 47, by = 4)),
    identical(clean$run$inputs$parents, fit$run$run_id),
    identical(source_before, .engine_epoch_fingerprint(b$dir)))
  # Unrelated metadata execution is not a whole-history verification boundary.
  unrelated <- wb_session_run_op(session, b, "metadata_cell_vector",
    inputs = list(source_column = "group", vector_name = "independent",
      value_type = "categorical", cell_set = "all", min_cells = 1L))
  session <- unrelated$session
  stopifnot(length(session$runs) == 3L)
  before <- nrow(wb_art_list(b))
  calls <- new.env(parent = emptyenv()); calls$n <- 0L
  options(scwb.test.dependency_dispatch = calls)
  trace(".wb_operation_pack_execute", where = asNamespace("scworkbench"),
    print = FALSE, tracer = quote({
      counter <- getOption("scwb.test.dependency_dispatch"); counter$n <- counter$n + 1L
    }))
  on.exit({untrace(".wb_operation_pack_execute", where = asNamespace("scworkbench"))
    options(scwb.test.dependency_dispatch = NULL)}, add = TRUE)
  for (input in list(wb_ref_run(fit$run$run_id, "model"), fit$run$outputs$model)) {
    stage_before <- .engine_epoch_fingerprint(session$staging_bundle$dir)
    checkpoint_before <- digest::digest(file = scworkbench:::.wb_session_checkpoint_file(session), algo = "sha256")
    failure <- try(wb_session_run_op(session, b,
      "matrixmodeltest::inspect_basis", inputs = list(model = input, query = "source", chunk_size = 2L,
        cell_set = "all", min_cells = 1L)), silent = TRUE)
    stopifnot(inherits(failure, "try-error"),
      grepl("DURABLE_SESSION_PAYLOAD_CORRUPT", failure), nrow(wb_art_list(b)) == before,
      identical(stage_before, .engine_epoch_fingerprint(session$staging_bundle$dir)),
      identical(checkpoint_before, digest::digest(file = scworkbench:::.wb_session_checkpoint_file(session), algo = "sha256")))
  }
  failure <- try(wb_session_run_op(session, b,
    "matrixmodeltest::inspect_basis", inputs = list(query = "source", chunk_size = 2L,
      cell_set = "all", min_cells = 1L)), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_PAYLOAD_CORRUPT", failure))
  edited <- session
  edited$runs[[fit$run$run_id]]$outputs$space$space_id <- "foreign"
  failure <- try(wb_session_run_op(edited, b, "enginespacefixture::row_sum",
    inputs = list(source = wb_ref_run(fit$run$run_id, "space"),
      chunk_size = 3L, min_cells = 1L)), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_UNCHECKPOINTED_STATE", failure))
  failure <- try(wb_session_promote_current(b, session,
    outputs = list(wb_ref_run(fit$run$run_id, "model"))), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_PAYLOAD_CORRUPT", failure),
    nrow(wb_art_list(b)) == before)
  stopifnot(calls$n == 0L)
  # Restore actual bytes, not a recorded hash: full validation and retry work.
  connection <- file(victim, "wb")
  tryCatch(writeBin(original_bytes, connection), finally = close(connection))
  scworkbench:::.wb_session_validate_payloads(session)
  retry <- wb_session_run_op(session, b, "enginespacefixture::row_sum",
    inputs = list(source = wb_ref_run(fit$run$run_id, "space"),
      chunk_size = 3L, min_cells = 1L))
  session <- retry$session
  stopifnot(calls$n == 1L,
    identical(retry$run$outputs$sums, clean$run$outputs$sums))
  # Close the original writer before attempting recovery. The recovery
  # process can remove the invalid transition, so retain a clean fixture
  # snapshot for the independent-branch check below.
  wb_close_bundle(wb_session_view(session))
  backup <- tempfile("healthy-stage-")
  on.exit(unlink(backup, recursive = TRUE), add = TRUE)
  fs::dir_copy(session$staging_dir, backup)
  corrupt <- function() {
    connection <- file(victim, "ab")
    tryCatch(writeBin(charToRaw("changed retained bytes"), connection),
      finally = close(connection))
  }
  corrupt()
  failure <- try(wb_session_resume(b, session$durable$workspace), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_PAYLOAD_CORRUPT", failure))
  unlink(session$staging_dir, recursive = TRUE)
  fs::dir_copy(backup, session$staging_dir)
  session <- wb_session_resume(b, session$durable$workspace)
  corrupt()
  # Selecting only the independent branch does not silently promote the model.
  promoted <- wb_session_promote_current(b, session,
    outputs = list(wb_ref_run(unrelated$run$run_id, "vector")))
  stopifnot(nrow(promoted$promoted) == 1L,
    all(promoted$promoted$status == "ok"), nrow(wb_art_list(b)) == before + 1L)
  session <- promoted$session
  TRUE
}

test_engine_consumed_output_binding_fallback_contract <- function() {
  state <- new.env(parent = asNamespace("scworkbench"))
  state$selected <- NULL; state$outputs <- NULL
  state$.wb_session_validate_payloads <- function(session, run_ids = NULL, .outputs = NULL) {
    state$selected <- run_ids; state$outputs <- .outputs; invisible(TRUE)
  }
  check <- scworkbench:::.wb_session_validate_dependencies
  environment(check) <- state
  vector <- wb_prim_cell_vector(c(c2 = 1, c1 = 2), value_type = "continuous")
  session <- list(durable = list(), runs = list(a = list(outputs = list(
    left = vector, right = vector)), b = list(outputs = list(vector = vector))))
  binding <- list(source = list(run_id = "a", output = "right"))
  check(session, list(source = vector), "a", .bindings = binding)
  stopifnot(identical(state$selected, "a"), identical(state$outputs, list(a = "right")))
  # Equal values cannot select the first sibling or explain another parent.
  check(session, list(source = vector), c("a", "b"), .bindings = binding)
  stopifnot(identical(state$selected, c("a", "b")), identical(state$outputs, list(a = "right")))
  for (bad in list(NULL, list(), list(other = binding$source),
      list(source = list(run_id = "a", output = "missing")),
      list(source = list(run_id = "b", output = "vector")),
      list(source = list(run_id = "a", output = "right", extra = TRUE)))) {
    check(session, list(source = vector), "a", .bindings = bad)
    stopifnot(identical(state$selected, "a"), is.null(state$outputs))
  }
  check(session, list(), "a")
  stopifnot(identical(state$selected, "a"), is.null(state$outputs))
  # Unnamed direct helper input retains original matrix ownership checking.
  session$runs$m <- list(outputs = list(matrix = wb_prim_matrix("stage")))
  check(session, list(wb_prim_matrix("stage")), character())
  stopifnot(identical(state$selected, "m"), is.null(state$outputs))
  TRUE
}

test_engine_consumed_output_actual_identity_filter_contract <- function() {
  fixture <- .engine_epoch_fixture(); b <- fixture$bundle
  on.exit({wb_close_bundle(b); unlink(fixture$root, recursive = TRUE)}, add = TRUE)
  left <- wb_prim_feature_table(data.frame(feature_id = c("f2", "f1"),
    score = c(2, 1)), table_type = "generic")
  right <- wb_prim_cell_vector(c(cell_2 = 2, cell_1 = 1), value_type = "continuous")
  claims <- lapply(list(left = left, right = right), function(prim)
    scworkbench:::.wb_prov_payload_identity(b, prim))
  session <- list(staging_bundle = b, runs = list(a = list(outputs = list(
    left = left, right = right))), durable = list(payload_identities = list(a = claims)))
  # This intentionally contradictory private-helper fixture is NOT a valid
  # public checkpoint. It isolates semantic checks from the separate mandatory
  # whole-checkpoint state gate exercised by the public lifecycle regression.
  session$durable$payload_identities$a$left$content_sha256 <- paste(rep("0", 64), collapse = "")
  scworkbench:::.wb_session_validate_dependencies(session, list(source = right), "a",
    .bindings = list(source = list(run_id = "a", output = "right")))
  for (check in list(
      function() scworkbench:::.wb_session_validate_payloads(session),
      function() scworkbench:::.wb_session_validate_dependencies(session, list(source = right), "a"),
      function() scworkbench:::.wb_session_validate_dependencies(session, list(source = left), "a",
        .bindings = list(source = list(run_id = "a", output = "left"))))) {
    failure <- try(check(), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_PAYLOAD_CORRUPT", failure))
  }
  session$runs$a$outputs$right$value[[1L]] <- 999
  failure <- try(scworkbench:::.wb_session_validate_dependencies(session,
    list(source = session$runs$a$outputs$right), "a",
    .bindings = list(source = list(run_id = "a", output = "right"))), silent = TRUE)
  stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_PAYLOAD_CORRUPT", failure))
  TRUE
}

test_engine_consumed_output_resolver_binding_contract <- function() {
  fixture <- .engine_epoch_fixture(); b <- fixture$bundle
  on.exit({wb_close_bundle(b); unlink(fixture$root, recursive = TRUE)}, add = TRUE)
  vector <- wb_prim_cell_vector(c(cell_2 = 2, cell_1 = 1), value_type = "continuous")
  session <- wb_session_new()
  session$runs$a <- list(run_id = "a", outputs = list(left = vector,
    right = vector, space = wb_prim_space("fitted")))
  ref <- wb_ref_run("a", "right")
  for (input in list(list(source = ref), list(source_ref = ref), list())) {
    session$active$source <- ref
    rr <- scworkbench:::.wb_resolve_input(b, session, "source", "cell_vector", input)
    stopifnot(identical(rr$value, vector), identical(rr$parents, "a"),
      identical(rr$prov_refs, list()),
      identical(rr$dependency, list(run_id = "a", output = "right")))
  }
  for (name in c("space", "in_space", "model_space")) {
    alias <- if (name == "space") "space_id" else paste0(name, "_id")
    rr <- scworkbench:::.wb_resolve_input(b, session, name, "space",
      setNames(list("fitted"), alias))
    stopifnot(identical(rr$parents, "a"),
      identical(rr$dependency, list(run_id = "a", output = "space")))
  }
  rr <- scworkbench:::.wb_resolve_input(b, session, "source", "cell_vector",
    list(source = vector))
  stopifnot(identical(rr$dependency, list()), identical(rr$parents, character()))
  TRUE
}

test_engine_direct_axis_dependency_selection_contract <- function() {
  state <- new.env(parent = asNamespace("scworkbench"))
  state$selected <- NULL
  state$.wb_session_validate_payloads <- function(session, run_ids = NULL) {
    state$selected <- run_ids; invisible(TRUE)
  }
  check <- scworkbench:::.wb_session_validate_dependencies
  environment(check) <- state
  matrix <- wb_prim_matrix("derived")
  space <- wb_prim_space("fitted")
  session <- list(durable = list(), runs = list(a = list(outputs = list(matrix = matrix)),
    b = list(outputs = list(space = space))))
  check(session, list(matrix = wb_prim_matrix("derived")), character())
  stopifnot(identical(state$selected, "a"))
  check(session, list(space = wb_prim_space("fitted")), character())
  stopifnot(identical(state$selected, "b"))
  check(session, list(matrix = wb_prim_matrix("committed")), character())
  stopifnot(identical(state$selected, character()))
  check(session, list(), "a")
  stopifnot(identical(state$selected, "a"))
  session$runs$c <- list(outputs = list(matrix = matrix))
  stopifnot(inherits(try(check(session, list(matrix = matrix), character()),
    silent = TRUE), "try-error"))
  TRUE
}
