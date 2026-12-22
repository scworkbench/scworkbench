source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_pack_support.R" else
  "fixtures/current_pack_support.R", local = TRUE)

.engine_native_boundary_fixture <- function() {
  root <- tempfile("engine_native_boundary_"); dir.create(root)
  state <- new.env(parent = emptyenv())
  state$root <- root; state$b <- NULL; state$sessions <- list()
  state$close <- function() {
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    for (s in state$sessions) try(wb_session_discard(s), silent = TRUE)
    if (!is.null(state$b)) try(wb_close_bundle(state$b), silent = TRUE)
  }
  ok <- FALSE; on.exit(if (!ok) state$close(), add = TRUE)
  wb_operation_pack_load("scwbEngineSpaceFixture",
    lib.loc = .current_pack_library("engine-typed-space", "scwbEngineSpaceFixture"))
  state$b <- wb_init_bundle(file.path(root, "bundle"))
  state$cells <- paste0("c", seq_len(65L)); wb_define_cells(state$b, state$cells)
  state$values <- matrix(as.double(seq_len(65L * 5L)), 65L,
    dimnames = list(state$cells, paste0("d", 1:5)))
  wb_add_space(state$b, "source", state$values, source = "contract")
  row <- scworkbench:::.wb_space_payload_registry_row(state$b, "source")
  state$path <- scworkbench:::.wb_space_payload_path(state$b, row, must_exist = TRUE)
  workspace <- file.path(root, "sessions"); dir.create(workspace)
  state$new <- function(id) {
    s <- wb_session_create(state$b, workspace_root = workspace, session_id = id)
    state$sessions[[length(state$sessions) + 1L]] <- s
    s
  }
  state$run <- function(s, chunk = 8L) {
    result <- wb_session_run_op(s, state$b, "enginespacefixture::row_sum",
      inputs = list(source = "source", chunk_size = as.integer(chunk)))
    state$sessions[[length(state$sessions) + 1L]] <- result$session
    result
  }
  ok <- TRUE; state
}

.engine_native_boundary_plan_fixture <- function() {
  root <- tempfile("engine_native_plan_"); b <- wb_init_bundle(root)
  ok <- FALSE
  on.exit(if (!ok) {try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
  cells <- paste0("c", 1:5); wb_define_cells(b, cells)
  wb_add_space(b, "source", matrix(as.double(1:15), 5L,
    dimnames = list(cells, c("a", "b", "c"))))
  plan <- scworkbench:::.wb_space_payload_reader(b, "source")
  ok <- TRUE
  list(root = root, b = b, plan = plan,
    close = function() {plan$close(); try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)})
}

test_engine_native_input_executor_two_hash_boundaries_contract <- function() {
  if (!requireNamespace("rhdf5", quietly = TRUE)) return(contract_test_skip("rhdf5 unavailable"))
  f <- .engine_native_boundary_fixture(); on.exit(f$close(), add = TRUE)
  observed <- new.env(parent = emptyenv()); observed$count <- 0L; observed$path <- normalizePath(f$path)
  saved <- options(scworkbench.native_boundary_hashes = observed)
  on.exit(options(saved), add = TRUE)
  trace(".wb_prov_sha256_file", where = asNamespace("scworkbench"), print = FALSE,
    tracer = quote({.o <- getOption("scworkbench.native_boundary_hashes")
      if (identical(normalizePath(path, mustWork = FALSE), .o$path)) .o$count <- .o$count + 1L}))
  on.exit(untrace(".wb_prov_sha256_file", where = asNamespace("scworkbench")), add = TRUE, after = FALSE)
  outputs <- list()
  for (chunk in c(8L, 2L)) {
    s <- f$new(paste0("boundary_", chunk)); observed$count <- 0L
    result <- f$run(s, chunk)
    stopifnot(observed$count == 2L,
      identical(result$run$outputs$sums$cell_id, f$cells),
      identical(as.numeric(result$run$outputs$sums$value), as.numeric(rowSums(f$values))))
    outputs[[length(outputs) + 1L]] <- result$run$outputs$sums
    wb_close_bundle(wb_session_view(result$session))
  }
  stopifnot(identical(outputs[[1L]], outputs[[2L]]))
  TRUE
}

test_engine_native_input_private_binding_and_full_default_contract <- function() {
  f <- .engine_native_boundary_plan_fixture(); on.exit(f$close(), add = TRUE)
  stopifnot(isTRUE(f$plan$guard(f$b)), isTRUE(f$plan$authenticate(f$b)))
  foreign <- f$b
  foreign$dir <- dirname(f$b$dir)
  stopifnot(inherits(try(f$plan$guard(foreign), silent = TRUE), "try-error"))
  second <- f$b
  second$con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(second$con), add = TRUE, after = FALSE)
  stopifnot(inherits(try(f$plan$guard(second), silent = TRUE), "try-error"),
    inherits(try(f$plan$authenticate(second), silent = TRUE), "try-error"))
  # The default native plan must independently check a stale primitive identity.
  value <- wb_prim_space("source")
  attr(value, "native_space_content_identity") <- list(sha256 = strrep("0", 64L))
  failure <- tryCatch(.wb_operation_pack_v7_bind_space(f$b, value), error = identity)
  stopifnot(identical(failure$code, "PRIMITIVE_SOURCE_STALE"))
  TRUE
}

test_engine_native_input_initial_authentication_window_contract <- function() {
  f <- .engine_native_boundary_plan_fixture(); on.exit(f$close(), add = TRUE)
  observed <- new.env(parent = emptyenv()); observed$done <- FALSE; observed$b <- f$b
  saved <- options(scworkbench.native_boundary_initial_window = observed)
  on.exit(options(saved), add = TRUE)
  # Real SHA completes, then actual SQL changes before reader construction
  # returns. The old post-hash baseline would adopt this changed metadata.
  trace(".wb_prov_sha256_file", where = asNamespace("scworkbench"), print = FALSE,
    exit = quote({.o <- getOption("scworkbench.native_boundary_initial_window")
      if (!.o$done) {.o$done <- TRUE
        DBI::dbExecute(.o$b$con, "UPDATE spaces SET description='during-initial-sha'")}}))
  on.exit(untrace(".wb_prov_sha256_file", where = asNamespace("scworkbench")), add = TRUE, after = FALSE)
  budget <- scworkbench:::.wb_operation_pack_v3_broker_projection_budget(f$b)
  held <- budget$used
  bad <- try(scworkbench:::.wb_space_payload_reader(f$b, "source", .budget = budget), silent = TRUE)
  stopifnot(observed$done, inherits(bad, "try-error"), budget$used == held)
  TRUE
}

test_engine_native_input_final_actual_bytes_with_hidden_observation_contract <- function() {
  f <- .engine_native_boundary_plan_fixture(); on.exit(f$close(), add = TRUE)
  # Explicit fault model: hide file-stat changes ONLY in an isolated copy of
  # the reader's environment. Actual file SHA/HDF and original helper are not
  # replaced. This proves final bytes remain authority, not OS spoofability.
  reader <- scworkbench:::.wb_space_payload_reader
  env <- new.env(parent = environment(reader))
  env$file.info <- local({ original <- base::file.info; frozen <- NULL
    function(...) {if (is.null(frozen)) frozen <<- original(...); frozen} })
  environment(reader) <- env
  plan <- reader(f$b, "source"); on.exit(plan$close(), add = TRUE, after = FALSE)
  row <- scworkbench:::.wb_space_payload_registry_row(f$b, "source")
  path <- scworkbench:::.wb_space_payload_path(f$b, row, must_exist = TRUE)
  rhdf5::h5write(12345, path, "coordinates", index = list(1L, 1L))
  stopifnot(isTRUE(plan$guard(f$b)),
    inherits(try(plan$authenticate(f$b), silent = TRUE), "try-error"))
  TRUE
}

test_engine_native_input_executor_rollback_receipt_retry_contract <- function() {
  f <- .engine_native_boundary_fixture(); on.exit(f$close(), add = TRUE)
  s <- f$new("rollback")
  s <- scworkbench:::.wb_session_stage_bundle(f$b, s)$session
  f$sessions[[length(f$sessions) + 1L]] <- s
  stage_before <- function(b) {
    paths <- sort(list.files(b$dir, recursive = TRUE, all.files = TRUE,
      no.. = TRUE, full.names = TRUE))
    main <- DBI::dbGetQuery(b$con, "PRAGMA database_list;")
    main <- main$file[main$name == "main"][[1L]]
    payloads <- paths[!paths %in% c(main, paste0(main, c("-shm", "-wal")))]
    list(sql = scworkbench:::.wb_manifest_registry_snapshot(b$con),
      files = substring(paths, nchar(b$dir) + 2L),
      payload_sha = stats::setNames(vapply(payloads, scworkbench:::.wb_prov_sha256_file,
        character(1)), substring(payloads, nchar(b$dir) + 2L)))
  }
  registry <- scworkbench:::.wb_manifest_registry_snapshot(f$b$con)
  transition_files <- function() sort(list.files(file.path(f$b$dir, "operation_calls"),
    recursive = TRUE, all.files = TRUE, no.. = TRUE))
  before <- transition_files()
  for (event in c("staged", "receipt_received")) {
    saved <- options(scworkbench.operation_pack_v2_test_hook = local({target <- event
      function(event, ...) if (identical(event, target)) stop("native boundary rollback fault") }))
    failure <- try(f$run(s), silent = TRUE); options(saved)
    stopifnot(inherits(failure, "try-error"), length(s$runs) == 0L,
      identical(before, transition_files()),
      identical(registry, scworkbench:::.wb_manifest_registry_snapshot(f$b$con)))
  }
  observed <- new.env(parent = emptyenv()); observed$bundle <- NULL
  observed$before_dispatch <- FALSE; observed$middle_calls <- 0L; observed$substitute <- NULL
  saved_observed <- options(scworkbench.native_boundary_executor = observed)
  on.exit(options(saved_observed), add = TRUE)
  trace(".wb_operation_pack_execute", where = asNamespace("scworkbench"),
    print = FALSE, tracer = quote({.o <- getOption("scworkbench.native_boundary_executor")
      .o$bundle <- bundle}))
  on.exit(untrace(".wb_operation_pack_execute", where = asNamespace("scworkbench")),
    add = TRUE, after = FALSE)
  trace(".wb_pack_assert_space_reads", where = asNamespace("scworkbench"),
    print = FALSE, tracer = quote({.o <- getOption("scworkbench.native_boundary_executor")
      if (!final) {
        .o$middle_calls <- .o$middle_calls + 1L
        if (identical(.o$substitute, "input")) request$inputs[[1L]]$descriptor$kind <- "changed"
        if (identical(.o$substitute, "grant")) attr(request, "space_reads")[[1L]]$input_name <- "changed"
        if (identical(.o$substitute, "drop")) attr(request, "space_reads") <- list()
      }}))
  on.exit(untrace(".wb_pack_assert_space_reads",
    where = asNamespace("scworkbench")), add = TRUE, after = FALSE)
  original_stage <- stage_before(s$staging_bundle)
  saved <- options(scworkbench.operation_pack_v2_test_hook = function(event, ...) {
    if (identical(event, "before_dispatch")) observed$before_dispatch <- TRUE
    if (identical(event, "staged")) {
      stopifnot(!is.null(observed$bundle),
        !identical(observed$bundle$con@ref, f$b$con@ref))
      observed$description <- DBI::dbGetQuery(observed$bundle$con,
        "SELECT description FROM spaces WHERE space_id='source'")$description[[1L]]
      DBI::dbExecute(observed$bundle$con,
        "UPDATE spaces SET description='changed-before-dispatch'")
    }
  })
  failed <- try(f$run(s), silent = TRUE); options(saved)
  # Source mutation is deliberate test-owned work; restore it explicitly.
  DBI::dbExecute(observed$bundle$con, "UPDATE spaces SET description=? WHERE space_id='source'",
    params = list(observed$description))
  stopifnot(inherits(failed, "try-error"), observed$middle_calls == 1L,
    !observed$before_dispatch, length(s$runs) == 0L,
    identical(before, transition_files()), identical(original_stage, stage_before(observed$bundle)))
  for (field in c("input", "grant", "drop")) {
    observed$substitute <- field; observed$middle_calls <- 0L; observed$before_dispatch <- FALSE
    saved <- options(scworkbench.operation_pack_v2_test_hook = function(event, ...) {
      if (identical(event, "before_dispatch")) observed$before_dispatch <- TRUE
    })
    failed <- try(f$run(s), silent = TRUE); options(saved)
    stopifnot(inherits(failed, "try-error"), observed$middle_calls == 1L,
      !observed$before_dispatch, length(s$runs) == 0L,
      identical(original_stage, stage_before(observed$bundle)))
  }
  observed$substitute <- NULL
  backup <- file.path(f$root, "source-before-mutation.h5")
  stopifnot(file.copy(f$path, backup))
  saved <- options(scworkbench.operation_pack_v2_test_hook = function(event, ...) {
    if (identical(event, "receipt_received"))
      rhdf5::h5write(9999, f$path, "coordinates", index = list(1L, 1L))
  })
  failed <- try(f$run(s), silent = TRUE); options(saved)
  stopifnot(inherits(failed, "try-error"), length(s$runs) == 0L,
    identical(before, transition_files()),
    identical(registry, scworkbench:::.wb_manifest_registry_snapshot(f$b$con)),
    file.copy(backup, f$path, overwrite = TRUE))
  # Restoring bytes changes the committed payload stamp. The old snapshot remains stale.
  stale <- try(f$run(s), silent = TRUE)
  stopifnot(inherits(stale, "try-error"), grepl("STAGE_SOURCE_CHANGED", stale))
  invisible(wb_session_discard(s))
  s <- f$new("retry")
  result <- f$run(s)
  stopifnot(identical(as.numeric(result$run$outputs$sums$value), as.numeric(rowSums(f$values))))
  TRUE
}

test_engine_native_input_matrix_private_and_full_fallback_contract <- function() {
  fixtures <- new.env(parent = asNamespace("scworkbench"))
  sys.source("tests/test_engine_broker_streaming_contract.R", fixtures)
  f <- fixtures$.engine_broker_fixture()
  on.exit(fixtures$.engine_broker_close(f), add = TRUE)
  b <- f$staged$bundle
  guard <- scworkbench:::.wb_operation_pack_matrix_light_guard(b, "counts")
  input <- .wb_operation_pack_v5_bind_matrix(b, wb_prim_matrix("counts"), f$cells, f$features)
  record <- .wb_operation_pack_v5_matrix_input_descriptor(b, "counts", input, list(), f$stage)
  request <- list(inputs = list(record))
  check <- function(x) .wb_operation_pack_v5_sources_assert_current(b, x, list(counts = input))
  stopifnot(isTRUE(check(request)), isTRUE(check(unserialize(serialize(request, NULL)))))
  for (field in c("reference", "state_identity", "content_identity")) {
    bad <- request
    bad$inputs[[1L]]$descriptor$source_reference[[field]] <- "changed"
    error <- tryCatch(check(bad), error = identity)
    stopifnot(identical(error$code, "PRIMITIVE_SOURCE_STALE"))
  }
  guard()
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con, "UPDATE matrices SET description='changed'")
  rejected <- tryCatch(check(request), error = identity)
  DBI::dbRollback(b$con)
  stopifnot(identical(rejected$code, "PRIMITIVE_SOURCE_STALE"), isTRUE(check(request)))
  TRUE
}

test_engine_native_input_matrix_executor_two_boundaries_contract <- function() {
  source("tests/fixtures/matrix_model_support.R", local = TRUE)
  count <- new.env(parent = emptyenv())
  count$n <- 0L
  saved <- options(scworkbench.native_matrix_executor_count = count)
  on.exit(options(saved), add = TRUE)
  trace(".wb_operation_pack_v5_sources_assert_current", where = asNamespace("scworkbench"),
    print = FALSE, tracer = quote({
      .o <- getOption("scworkbench.native_matrix_executor_count")
      if (identical(inputs$matrix$matrix_id, "source")) .o$n <- .o$n + 1L
    }))
  on.exit(untrace(".wb_operation_pack_v5_sources_assert_current", where = asNamespace("scworkbench")),
    add = TRUE, after = FALSE)
  f <- .matrix_model_case("attached")
  on.exit({
    wb_session_discard(f$fit$session)
    wb_close_bundle(f$bundle)
    unlink(f$root, recursive = TRUE)
  }, add = TRUE)
  stopifnot(count$n == 2L,
    identical(sort(names(f$fit$run$outputs)), c("fit_summary", "model", "space")))
  TRUE
}
