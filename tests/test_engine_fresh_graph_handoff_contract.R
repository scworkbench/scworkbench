.engine_fresh_graph_inventory <- function(root) {
  paths <- sort(list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE, full.names = TRUE))
  paths <- paths[!file.info(paths)$isdir]
  data.frame(path = substring(paths, nchar(root) + 2L), bytes = unname(file.info(paths)$size),
    sha256 = unname(vapply(paths, function(p) digest::digest(file = p, algo = "sha256"), "")))
}

.engine_fresh_graph_owned_fixture <- function(code) {
  root <- tempfile("fresh_graph_handoff_"); dir.create(root)
  ns <- asNamespace("scworkbench")
  old_hooks <- options(scworkbench.graph_storage_test_hook = NULL,
    scworkbench.operation_pack_v2_test_hook = NULL)
  x <- new.env(parent = emptyenv()); x$bundle <- NULL; x$sessions <- list()
  x$undos <- list(); x$stages <- list()
  x$restore <- function() {
    for (item in rev(x$undos)) {
      unlockBinding(item$name, ns); assign(item$name, item$original, ns); lockBinding(item$name, ns)
    }
    x$undos <- list()
  }
  on.exit({
    # Restore hooks and namespace before any lifecycle cleanup. Always unlink
    # owned fixture trees even if an independent close/discard reports error.
    tryCatch({
      options(old_hooks); x$restore()
      for (stage in x$stages) try(scworkbench:::.wb_graph_stage_discard(stage), silent = TRUE)
      for (session in x$sessions) if (DBI::dbIsValid(session$staging_bundle$con))
        try(wb_session_discard(session), silent = TRUE)
      if (!is.null(x$bundle) && DBI::dbIsValid(x$bundle$con)) try(wb_close_bundle(x$bundle), silent = TRUE)
    }, finally = unlink(root, recursive = TRUE))
  }, add = TRUE)
  wb_operation_pack_load("scwbOrdinaryOpenGraphFixture")
  x$root <- root
  x$bundle <- wb_init_bundle(file.path(root, "source.bundle"))
  wb_define_cells(x$bundle, c("c2", "c1"))
  wb_attach_matrix(x$bundle, "RNA", Matrix::Matrix(matrix(c(1, 2, 3, 4), 2L,
    dimnames = list(c("g2", "g1"), c("c2", "c1"))), sparse = TRUE))
  x$swap <- function(name, value) {
    original <- get(name, ns)
    x$undos[[length(x$undos) + 1L]] <- list(name = name, original = original)
    unlockBinding(name, ns); assign(name, value, ns); lockBinding(name, ns)
  }
  x$run <- function(op = "graph", inputs = list(matrix = "RNA", cell_set = "all", min_cells = 1L)) {
    answer <- wb_session_run_op(wb_session_new(), x$bundle,
      paste0("ordinaryopenfixture::", op), inputs = inputs)
    x$sessions[[length(x$sessions) + 1L]] <- answer$session
    answer
  }
  x$record <- function(run) .wb_pack_call_path(wb_session_view(run$session), run$run$run_id)
  x$policy <- function() list(cache = DBI::dbGetQuery(x$bundle$con, "PRAGMA cache_size;"),
    temp = DBI::dbGetQuery(x$bundle$con, "PRAGMA temp_store;"),
    graph = x$bundle$con@ref$wb_graph_policy, graph_cache = x$bundle$con@ref$wb_graph_cache_kib)
  x$capture <- function(event, state) {
    if (identical(event, "connected")) x$stages[[length(x$stages) + 1L]] <- state
  }
  code(x)
}

.engine_fresh_graph_fixture <- function(code) {
  root <- NULL
  result <- .engine_fresh_graph_owned_fixture(function(x) {
    root <<- x$root
    code(x)
  })
  # Assert cleanup before the test returns, not merely at process exit.
  stopifnot(!is.null(root), !dir.exists(root))
  result
}

test_engine_fresh_graph_single_import_and_default_revalidation_contract <- function() {
  .engine_fresh_graph_fixture(function(x) {
    original <- scworkbench:::.wb_graph_import_parts; calls <- 0L
    x$swap(".wb_graph_import_parts", function(...) {calls <<- calls + 1L; original(...)})
    options(scworkbench.graph_storage_test_hook = x$capture)
    before <- .engine_fresh_graph_inventory(x$bundle$dir)
    run <- x$run()
    stopifnot(calls == 1L, identical(before, .engine_fresh_graph_inventory(x$bundle$dir)))
    value <- run$run$outputs$result; stage <- attr(value, "graph_stage", exact = TRUE)
    stopifnot(is.environment(stage), DBI::dbIsValid(stage$con), isTRUE(stage$finished))
    expected <- wb_graph_identity(wb_prim_graph(list(list(node_id = "c2"), list(node_id = "c1")),
      list(), list(), direction_mode = "undirected"))
    stopifnot(identical(value$content_identity, expected$content_identity))
    calls <- 0L
    checked <- scworkbench:::.wb_operation_pack_record_validate(x$record(run), load_payloads = TRUE)
    other <- attr(checked$retained_payloads$result, "graph_stage")
    x$stages[[length(x$stages) + 1L]] <- other
    stopifnot(isTRUE(checked$ok), !identical(stage, other), calls == 1L,
      identical(other$seal, stage$seal))
    x$restore()
    promoted <- wb_session_promote_current(x$bundle, run$session, outputs = "result")
    id <- promoted$promoted$artifact_id[promoted$promoted$output == "result"][[1L]]
    stopifnot(identical(vapply(wb_art_graph_slice(x$bundle, id, "nodes"), `[[`, "", "node_id"), c("c2", "c1")),
      identical(wb_art_graph_info(x$bundle, id)$content_identity, expected$content_identity))
    TRUE
  })
}

test_engine_fresh_graph_record_and_seal_tamper_contract <- function() {
  .engine_fresh_graph_fixture(function(x) {
    run <- x$run()
    record <- x$record(run)
    check <- function() .wb_operation_pack_record_validate(record)
    original <- check()
    stopifnot(isTRUE(original$ok))
    for (target in c("invocation.json", file.path("outputs/result",
        c("payload.rds", "payload.json", "graph.parts.ndjson")))) {
      path <- file.path(record, target)
      bytes <- readBin(path, "raw", file.size(path))
      writeBin(c(bytes, charToRaw("broken")), path)
      stopifnot(!isTRUE(check()$ok))
      writeBin(bytes, path)
      stopifnot(isTRUE(check()$ok))
    }
    changed <- original$ledger
    changed$outputs[[1L]]$graph$complete <- FALSE
    .wb_pack_write_ledger(changed, record)
    stopifnot(identical(check()$code, "invalid_graph_output"))
    .wb_pack_write_ledger(original$ledger, record)
    stopifnot(isTRUE(check()$ok))
    TRUE
  })
}

test_engine_fresh_graph_hook_failure_cleanup_retry_contract <- function() {
  .engine_fresh_graph_fixture(function(x) {
    options(scworkbench.graph_storage_test_hook = x$capture)
    before <- .engine_fresh_graph_inventory(x$bundle$dir)
    policy <- x$policy()
    for (scenario in c("fault_before", "fault_after", "parts_before", "ledger_after")) {
      target <- if (endsWith(scenario, "before")) "before_reopened" else "reopened"
      baseline <- list.dirs(scworkbench:::.wb_session_stage_root(), recursive = FALSE)
      start <- length(x$stages)
      options(scworkbench.operation_pack_v2_test_hook = function(event, transition_id = NULL, ...) {
        if (!identical(event, target)) return(invisible(NULL))
        if (startsWith(scenario, "fault")) stop(paste0("FRESH_GRAPH_ABORT_", target))
        roots <- setdiff(list.dirs(scworkbench:::.wb_session_stage_root(), recursive = FALSE), baseline)
        files <- unlist(lapply(roots, function(root) list.files(root,
          pattern = "invocation[.]json$", recursive = TRUE, full.names = TRUE)), use.names = FALSE)
        ledger_path <- files[endsWith(files, paste0("/", transition_id, "/invocation.json"))]
        stopifnot(length(ledger_path) == 1L)
        if (identical(scenario, "parts_before")) {
          cat("not-json", file = file.path(dirname(ledger_path), "outputs/result/graph.parts.ndjson"), append = TRUE)
        } else {
          ledger <- jsonlite::read_json(ledger_path)
          ledger$run_id <- paste0(ledger$run_id, "_foreign")
          .wb_pack_write_ledger(ledger, dirname(ledger_path))
        }
      })
      failure <- tryCatch(x$run(), error = identity)
      options(scworkbench.operation_pack_v2_test_hook = NULL)
      stopifnot(inherits(failure, "error"),
        if (startsWith(scenario, "fault")) grepl(paste0("FRESH_GRAPH_ABORT_", target), conditionMessage(failure), fixed = TRUE) else
          grepl("GRAPH_PAYLOAD_INVALID", conditionMessage(failure), fixed = TRUE),
        identical(before, .engine_fresh_graph_inventory(x$bundle$dir)),
        identical(policy, x$policy()),
        identical(baseline, list.dirs(scworkbench:::.wb_session_stage_root(), recursive = FALSE)),
        !any(vapply(x$stages[seq.int(start + 1L, length(x$stages))],
          function(stage) file.exists(stage$path), logical(1))))
      retry <- x$run(); stopifnot(retry$run$outputs$result$kind == "graph")
      wb_session_discard(retry$session)
      stopifnot(identical(before, .engine_fresh_graph_inventory(x$bundle$dir)), identical(policy, x$policy()))
    }
    TRUE
  })
}

test_engine_fresh_graph_private_stage_mutation_rejects_contract <- function() {
  .engine_fresh_graph_fixture(function(x) {
    options(scworkbench.graph_storage_test_hook = x$capture)
    before <- .engine_fresh_graph_inventory(x$bundle$dir)
    for (mode in c("bytes", "seal", "budgets", "observations", "finished", "bytes_rebased")) {
      mutated <- FALSE
      options(scworkbench.operation_pack_v2_test_hook = function(event, ...) {
        if (identical(event, "reopened")) {
          candidates <- Filter(function(stage) !isTRUE(stage$closed) && isTRUE(stage$finished) && isTRUE(.wb_sqlite_aux_read_target(stage$con)$immutable), x$stages)
          stopifnot(length(candidates) == 1L)
          stage <- candidates[[1L]]
          if (mode %in% c("bytes", "bytes_rebased")) {
            con <- file(stage$path, open = "ab")
            tryCatch(writeBin(as.raw(88L), con), finally = close(con))
            if (mode == "bytes_rebased")
              stage$handoff_bytes <- scworkbench:::.wb_operation_pack_v4_graph_stage_guard(stage)
          } else if (mode == "seal") stage$seal$content_identity$sha256 <- strrep("0", 64L)
          else if (mode == "budgets") stage$budgets$partition_rows <- 1L
          else if (mode == "observations") stage$observations$header$rows <- "0"
          else stage$finished <- FALSE
          mutated <<- TRUE
        }
      })
      failure <- tryCatch(x$run(), error = identity)
      options(scworkbench.operation_pack_v2_test_hook = NULL)
      stopifnot(mutated, inherits(failure, "error"),
        identical(before, .engine_fresh_graph_inventory(x$bundle$dir)),
        !any(vapply(x$stages, function(stage) file.exists(stage$path), logical(1))))
      retry <- x$run()
      stopifnot(retry$run$outputs$result$kind == "graph")
      wb_session_discard(retry$session)
    }
    TRUE
  })
}

test_engine_fresh_graph_eligibility_fallback_contract <- function() {
  .engine_fresh_graph_fixture(function(x) {
    run <- x$run(); record <- x$record(run)
    checked <- .wb_operation_pack_record_validate(record)
    stopifnot(isTRUE(checked$ok))
    output <- checked$ledger$outputs[[1L]]
    grant <- output$graph_policy
    # Resource and link admission must happen before any part is imported.
    calls <- 0L
    original <- .wb_graph_import_parts
    x$swap(".wb_graph_import_parts", function(...) {
      calls <<- calls + 1L
      original(...)
    })
    read <- function() .wb_operation_pack_v4_graph_payload(record, "result", output$graph, grant)
    grant$resource_budgets$max_staged_bytes <- "1"
    error <- tryCatch(read(), error = identity)
    stopifnot(inherits(error, "wb_graph_error"), calls == 0L,
      grepl("GRAPH_RESOURCE_EXCEEDED", conditionMessage(error), fixed = TRUE))
    grant <- output$graph_policy
    path <- file.path(record, "outputs/result/graph.parts.ndjson")
    moved <- file.path(x$root, "outside")
    stopifnot(file.rename(path, moved), file.symlink(moved, path))
    error <- tryCatch(read(), error = identity)
    stopifnot(inherits(error, "wb_graph_error"), calls == 0L,
      grepl("GRAPH_PAYLOAD_INVALID", conditionMessage(error), fixed = TRUE))
    unlink(path)
    stopifnot(file.rename(moved, path))
    stage <- read()
    x$stages[[length(x$stages) + 1L]] <- stage
    stopifnot(calls == 1L, identical(stage$seal, attr(run$run$outputs$result, "graph_stage")$seal))
    TRUE
  })
}

test_engine_fresh_graph_mixed_closure_late_failure_contract <- function() {
  .engine_fresh_graph_fixture(function(x) {
    seed <- x$run()
    graph_promotion <- wb_session_promote_current(x$bundle, seed$session, outputs = "result")
    graph_id <- graph_promotion$promoted$artifact_id[graph_promotion$promoted$output == "result"][[1L]]
    vector <- wb_prim_cell_vector(stats::setNames(c("B", "A"), c("c2", "c1")))
    run <- wb_new_run("metadata_cell_vector", inputs = list(cell_set = "all"), params = list(),
      outputs = list(vector = vector))
    promotion <- wb_promote_analysis(x$bundle, stats::setNames(list(run), run$run_id),
      run$run_id, outputs = "vector")
    vector_id <- promotion$promoted$artifact_id[[1L]]
    inputs <- list(source = wb_ref_artifact(graph_id, "result"),
      metadata = wb_ref_artifact(vector_id, "vector"), min_cells = 1L)
    before <- .engine_fresh_graph_inventory(x$bundle$dir)
    baseline <- list.dirs(scworkbench:::.wb_session_stage_root(), recursive = FALSE)
    options(scworkbench.graph_storage_test_hook = x$capture)
    # The hook is core-owned test instrumentation, never a path/capability made
    # available to the pack. Locate only the newly owned execution record.
    options(scworkbench.operation_pack_v2_test_hook = function(event, transition_id = NULL, ...) {
      if (identical(event, "reopened")) {
        roots <- setdiff(list.dirs(scworkbench:::.wb_session_stage_root(), recursive = FALSE), baseline)
        files <- unlist(lapply(roots, function(root) list.files(root,
          pattern = "payload[.]rds$", recursive = TRUE, full.names = TRUE)), use.names = FALSE)
        target <- files[endsWith(files, paste0("/", transition_id, "/outputs/summary/payload.rds"))]
        stopifnot(length(target) == 1L)
        writeBin(charToRaw("not-an-RDS"), target[[1L]])
      }
    })
    failed <- tryCatch(x$run("graph_and_cell_metadata", inputs), error = identity)
    options(scworkbench.operation_pack_v2_test_hook = NULL)
    stopifnot(inherits(failed, "error"), identical(before, .engine_fresh_graph_inventory(x$bundle$dir)),
      identical(baseline, list.dirs(scworkbench:::.wb_session_stage_root(), recursive = FALSE)),
      !any(vapply(x$stages, function(stage) file.exists(stage$path), logical(1))))
    retry <- x$run("graph_and_cell_metadata", inputs)
    stopifnot(identical(sort(names(retry$run$outputs)), c("result", "summary")),
      retry$run$outputs$summary$table$value == 2L)
    TRUE
  })
}
