args <- commandArgs(TRUE)
stopifnot(length(args) == 4L)
mode <- args[[1L]]; root <- args[[2L]]; library <- args[[3L]]; expected_dll <- args[[4L]]
.libPaths(c(file.path(root, "packs"), library, .libPaths()))
suppressPackageStartupMessages(library(scworkbench, lib.loc = library))
stopifnot(identical(normalizePath(find.package("scworkbench")), normalizePath(file.path(library, "scworkbench"))),
  identical(digest::digest(file = getLoadedDLLs()[["scworkbench"]][["path"]], algo = "sha256"), expected_dll),
  as.numeric(getOption("scworkbench.max_dense_materialize_mb", 256)) == 256)
cat("ACTUAL_GRAPH_RECOVERY_CHILD", mode, expected_dll, "\n")
if (mode != "loader") {
  wb_operation_pack_load("scwbOrdinaryOpenGraphFixture", lib.loc = file.path(root, "packs"))
} else {
  stopifnot(nrow(wb_operation_packs()) == 0L)
}
literal <- paste0('{"attributes":{"edge":[],"graph":[],"incidence":[],"node":[]},',
  '"direction_mode":"undirected","edges":[],"incidences":[],"nodes":[{"node_id":"c2"},{"node_id":"c1"}],',
  '"schema":"scworkbench.graph.content.v1"}')
expected <- list(scheme = "scworkbench.graph.content.canonical-json.v1",
  sha256 = digest::digest(charToRaw(literal), algo = "sha256", serialize = FALSE))
checkpoint_files <- function(workspace) {
  pointer <- file.path(workspace, "CURRENT.json")
  generation <- jsonlite::read_json(pointer, simplifyVector = FALSE)$generation
  c(pointer, file.path(workspace, "checkpoints", generation, c("session.json", "session.rds")))
}
checkpoint_hashes <- function(workspace) {
  files <- checkpoint_files(workspace)
  stats::setNames(vapply(files, function(path) digest::digest(file = path, algo = "sha256"), ""), files)
}
tree <- function(path) {
  paths <- sort(c(path, as.character(fs::dir_ls(path, recurse = TRUE, all = TRUE))))
  links <- Sys.readlink(paths)
  type <- ifelse(nzchar(links), "symlink", ifelse(dir.exists(paths), "directory", "file"))
  info <- file.info(paths)
  data.frame(path = substring(paths, nchar(path) + 1L), type = type,
    bytes = unname(info$size), mode = as.character(info$mode), link = links,
    sha256 = vapply(seq_along(paths), function(i) if (type[[i]] == "file")
      digest::digest(file = paths[[i]], algo = "sha256") else if (type[[i]] == "symlink")
        digest::digest(charToRaw(links[[i]]), algo = "sha256", serialize = FALSE) else NA_character_, ""))
}
literal_graph_identity <- wb_graph_identity(wb_prim_graph(
  list(list(node_id = "c2"), list(node_id = "c1")), list(), list(),
  direction_mode = "undirected"))
stopifnot(identical(literal_graph_identity$content_identity, expected))
assert_unpromoted_read_rejected <- function(session, bundle, run_id) {
  scratch <- function() sort(list.files(tempdir(), pattern = "^scwb_graph_stage_", full.names = TRUE))
  logical_session <- function(s) {
    runs <- lapply(s$runs, function(run) {
      run$outputs <- lapply(run$outputs, function(value) {
        attr(value, "graph_stage") <- NULL
        value
      })
      run
    })
    list(runs = runs, head = s$head_run_id, active = s$active)
  }
  stage <- wb_session_view(session)
  before <- list(checkpoint = checkpoint_hashes(session$durable$workspace),
    session = logical_session(session), scratch = scratch(),
    source_registry = scworkbench:::.wb_manifest_registry_snapshot(bundle$con),
    stage_registry = scworkbench:::.wb_manifest_registry_snapshot(stage$con))
  failure <- tryCatch(wb_session_run_op(session, bundle, "ordinaryopenfixture::retained_summary",
    inputs = list(source = wb_ref_run(run_id, "result"), cell_set = "all", min_cells = 1L)),
    error = identity)
  stopifnot(inherits(failure, "error"), identical(failure$code, "GRAPH_SOURCE_AUTHORITY_REQUIRED"),
    startsWith(conditionMessage(failure), "GRAPH_SOURCE_AUTHORITY_REQUIRED:"),
    identical(before$checkpoint, checkpoint_hashes(session$durable$workspace)),
    identical(before$session, logical_session(session)), identical(before$scratch, scratch()),
    identical(before$source_registry, scworkbench:::.wb_manifest_registry_snapshot(bundle$con)),
    identical(before$stage_registry, scworkbench:::.wb_manifest_registry_snapshot(stage$con)))
  cat("UNCHANGED_UNPROMOTED_GRAPH_READ_REJECTION", conditionMessage(failure), "\n")
}
if (mode %in% c("writer", "writer_two")) {
  b <- wb_init_bundle(file.path(root, "source.bundle"))
  wb_define_cells(b, c("c2", "c1"))
  wb_attach_matrix(b, "RNA", Matrix::Matrix(matrix(c(1, 2, 3, 4), 2L,
    dimnames = list(c("g2", "g1"), c("c2", "c1"))), sparse = TRUE))
  s <- wb_session_create(b, file.path(root, "sessions"), "replacement")
  answer <- wb_session_run_op(s, b, "ordinaryopenfixture::graph",
    inputs = list(matrix = "RNA", cell_set = "all", min_cells = 1L))
  assert_unpromoted_read_rejected(answer$session, b, answer$run$run_id)
  if (mode == "writer_two") answer <- wb_session_run_op(answer$session, b,
    "ordinaryopenfixture::graph", inputs = list(matrix = "RNA", cell_set = "all", min_cells = 1L))
  stopifnot(identical(answer$run$outputs$result$content_identity, expected))
  stage <- wb_session_view(answer$session)
  jsonlite::write_json(list(source = normalizePath(b$dir), workspace = answer$session$durable$workspace,
    stage = normalizePath(stage$dir), run_id = answer$run$run_id,
    transition_id = basename(scworkbench:::.wb_pack_call_path(stage, answer$run$run_id))),
    file.path(root, "paths.json"), auto_unbox = TRUE)
  wb_close_bundle(stage); wb_close_bundle(b)
} else {
  p <- jsonlite::read_json(file.path(root, "paths.json"), simplifyVector = FALSE)
  if (mode == "loader") {
    stage_before <- tree(p$stage); source_before <- tree(p$source)
    record <- scworkbench:::.wb_operation_pack_record_validate(
      file.path(p$stage, "operation_calls", p$transition_id), load_payloads = TRUE)
    stopifnot(record$ok, identical(names(record$retained_payloads), "result"))
    value <- record$retained_payloads$result
    stopifnot(identical(value$kind,"graph"), identical(value$content_identity, expected))
    scworkbench:::.wb_graph_stage_discard(attr(value,"graph_stage"))
    stopifnot(identical(stage_before, tree(p$stage)), identical(source_before, tree(p$source)))
  } else if (mode == "resume") {
    b <- wb_open_bundle(p$source)
    checkpoint_before <- checkpoint_hashes(p$workspace)
    scans <- hits <- builds <- 0L
    options(scworkbench.graph_storage_test_hook = function(event, state) {
      if (event == "snapshot_restored") hits <<- hits + 1L
      if (event == "connected") builds <<- builds + 1L
      if (event == "identity_budget" && identical(state$artifact_id, "staged"))
        scans <<- scans + 1L
    })
    first <- wb_session_resume(b, p$workspace)
    stopifnot(scans == 1L)
    second <- wb_session_resume(b, p$workspace)
    first_stage <- attr(first$runs[[p$run_id]]$outputs$result, "graph_stage")
    second_stage <- attr(second$runs[[p$run_id]]$outputs$result, "graph_stage")
    stopifnot(scans == 2L, hits == 2L, builds == 0L,
      !identical(first_stage$path, second_stage$path),
      identical(first_stage$seal, second_stage$seal))
    # Missing acceleration file must leave the portable checkpoint usable.
    snapshot <- scworkbench:::.wb_graph_snapshot_path(p$workspace, first_stage$snapshot)
    stopifnot(file.rename(snapshot, paste0(snapshot, ".saved")))
    fallback <- wb_session_resume(b, p$workspace)
    stopifnot(hits == 2L, builds == 1L, scans == 3L,
      identical(fallback$runs[[p$run_id]]$outputs$result$content_identity, expected),
      file.rename(paste0(snapshot, ".saved"), snapshot))
    scworkbench:::.wb_graph_stage_discard(attr(fallback$runs[[p$run_id]]$outputs$result, "graph_stage"))
    wb_close_bundle(fallback$staging_bundle)
    # A later payload check must still compute a fresh graph identity.
    scworkbench:::.wb_session_validate_payloads(second)
    stopifnot(scans == 4L)
    options(scworkbench.graph_storage_test_hook = NULL)
    stopifnot(identical(first$durable$checkpoint_generation, second$durable$checkpoint_generation),
      identical(first$runs[[p$run_id]]$outputs$result$content_identity, expected),
      identical(checkpoint_before, checkpoint_hashes(p$workspace)))
    for (mutation in c("run", "head", "active")) {
      bad <- first
      if (mutation == "run") bad$runs[[p$run_id]]$params <- list(forged = TRUE)
      if (mutation == "head") bad$head_run_id <- "forged"
      if (mutation == "active") bad$active <- list(forged = list(kind = "run", run_id = p$run_id))
      failure <- try(wb_session_promote_current(b, bad, outputs = "result"), silent = TRUE)
      stopifnot(inherits(failure, "try-error"), grepl("UNCHECKPOINTED_STATE", as.character(failure), fixed = TRUE))
    }
    assert_unpromoted_read_rejected(first, b, p$run_id)
    promoted <- wb_session_promote_current(b, first,
      outputs = list(wb_ref_run(p$run_id, "result")))
    artifact <- promoted$promoted$artifact_id[promoted$promoted$output == "result"][[1L]]
    info <- wb_art_graph_info(b, artifact)
    stopifnot(identical(info$content_identity, expected),
      identical(info$binding_identity, literal_graph_identity$binding_identity),
      identical(info$descriptor_identity, literal_graph_identity$descriptor_identity),
      identical(vapply(wb_art_graph_slice(b, artifact, "nodes"), `[[`, "", "node_id"), c("c2", "c1")))
    # Reject the stale owner before the new session adds unrelated source runs.
    stale <- try(wb_session_promote_current(b, second, outputs = "result"), silent = TRUE)
    stopifnot(inherits(stale, "try-error"), grepl("STALE_GENERATION", as.character(stale), fixed = TRUE))
    continued <- wb_session_create(b, file.path(root, "sessions"), "retained_graph_continuation")
    generation <- continued$durable$checkpoint_generation
    consumed <- wb_session_run_op(continued, b, "ordinaryopenfixture::retained_summary",
      inputs = list(source = wb_ref_artifact(artifact, "result"), cell_set = "all", min_cells = 1L))
    stopifnot(identical(consumed$run$outputs$summary$table$nodes, "2"),
      !identical(consumed$session$durable$checkpoint_generation, generation))
    summary_promotion <- wb_session_promote_current(b, consumed$session, outputs = "summary")
    summary_artifact <- summary_promotion$promoted$artifact_id[
      summary_promotion$promoted$output == "summary"][[1L]]
    wb_finalize_recipient_bundle(b); wb_close_bundle(b)
    b <- wb_open_bundle(p$source, read_only = TRUE)
    info <- wb_art_graph_info(b, artifact)
    stopifnot(identical(info$content_identity, expected),
      identical(info$binding_identity, literal_graph_identity$binding_identity),
      identical(info$descriptor_identity, literal_graph_identity$descriptor_identity),
      identical(vapply(wb_art_graph_slice(b, artifact, "nodes"), `[[`, "", "node_id"), c("c2", "c1")),
      identical(wb_art_load(b, summary_artifact)$table$nodes, "2"))
    wb_close_bundle(b)
  } else if (mode == "multi_failure") {
    b <- wb_open_bundle(p$source)
    checkpoint_before <- checkpoint_hashes(p$workspace)
    # Change an imported private stage after checkpoint comparison. The
    # original connection may still have the untampered pages in its cache.
    observations <- new.env(parent = emptyenv())
    probe <- scworkbench:::.wb_session_open(p$workspace, b, observations)
    stage <- attr(probe$runs[[p$run_id]]$outputs$result, "graph_stage")
    stopifnot(is.null(stage$handoff_bytes), !is.null(observations$graphs[[p$run_id]]$result))
    cat("changed", file = stage$path, append = TRUE)
    failure <- try(scworkbench:::.wb_session_validate_payloads(probe,
      .recovered = observations), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), grepl("PAYLOAD_CORRUPT", failure))
    for (run in probe$runs) for (value in run$outputs) {
      owned <- attr(value, "graph_stage", exact = TRUE)
      if (is.environment(owned)) scworkbench:::.wb_graph_stage_discard(owned)
    }
    wb_close_bundle(probe$staging_bundle)
    parts <- file.path(p$stage, "operation_calls", p$transition_id, "outputs", "result", "graph.parts.ndjson")
    original <- readBin(parts, "raw", n = file.info(parts)$size)
    scratch <- function() sort(list.files(tempdir(), pattern = "^scwb_graph_stage_", full.names = TRUE))
    before <- scratch()
    writeBin(c(original, charToRaw("malformed")), parts)
    failure <- try(wb_session_resume(b, p$workspace), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), identical(before, scratch()), dir.exists(p$workspace),
      identical(checkpoint_before, checkpoint_hashes(p$workspace)))
    writeBin(original, parts)
    restored <- wb_session_resume(b, p$workspace)
    stopifnot(length(restored$runs) == 2L,
      all(vapply(restored$runs, function(run) identical(run$outputs$result$content_identity, expected), logical(1))))
    wb_close_bundle(b)
  } else if (mode == "source_failure") {
    b <- wb_open_bundle(p$source)
    checkpoint_before <- checkpoint_hashes(p$workspace)
    writer <- DBI::dbConnect(RSQLite::SQLite(), file.path(p$source, "db", "app.sqlite"))
    scratch <- function() sort(list.files(tempdir(), pattern = "^scwb_graph_stage_", full.names = TRUE))
    before <- scratch()
    old_cell <- DBI::dbGetQuery(writer, "SELECT cell_id FROM cells ORDER BY rowid LIMIT 1;")$cell_id[[1L]]
    DBI::dbExecute(writer, "UPDATE cells SET cell_id='foreign_recovery_cell' WHERE rowid=(SELECT MIN(rowid) FROM cells);")
    failure <- try(wb_session_resume(b, p$workspace), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), grepl("DURABLE_SESSION_SOURCE_CHANGED", as.character(failure), fixed = TRUE),
      identical(before, scratch()), identical(checkpoint_before, checkpoint_hashes(p$workspace)))
    DBI::dbExecute(writer, "UPDATE cells SET cell_id=? WHERE cell_id='foreign_recovery_cell';", params = list(old_cell))
    DBI::dbDisconnect(writer)
    resumed <- wb_session_resume(b, p$workspace)
    stopifnot(identical(resumed$runs[[p$run_id]]$outputs$result$content_identity, expected),
      identical(checkpoint_before, checkpoint_hashes(p$workspace)))
    wb_close_bundle(b)
  } else {
    stopifnot(mode == "attacks")
    b <- wb_open_bundle(p$source)
    pointer_path <- file.path(p$workspace, "current.json")
    # Use actual public checkpoint pointer filename, not an assumed API layout.
    candidates <- list.files(p$workspace, pattern = "\\.json$", full.names = TRUE)
    pointers <- Filter(function(path) {
      x <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) NULL)
      identical(x$schema, "scworkbench.durable_session.pointer.v2")
    }, candidates)
    stopifnot(length(pointers) == 1L); pointer_path <- pointers[[1L]]
    pointer <- jsonlite::read_json(pointer_path, simplifyVector = FALSE)
    directory <- file.path(p$workspace, "checkpoints", pointer$generation)
    files <- c(pointer_path, file.path(directory, "session.json"), file.path(directory, "session.rds"))
    stopifnot(all(file.info(files)$size <= 8 * 1024^2))
    saved <- lapply(files, function(path) readBin(path, "raw", n = file.info(path)$size))
    checkpoint_before <- checkpoint_hashes(p$workspace)
    restore <- function() for (i in seq_along(files)) writeBin(saved[[i]], files[[i]])
    scratch <- function() sort(list.files(tempdir(), pattern = "^scwb_graph_stage_", full.names = TRUE))
    before <- scratch()
    session <- readRDS(files[[3L]])
    session$runs[[p$run_id]]$outputs$result$content_identity$sha256 <- strrep("0", 64L)
    # Deliberately self-rehash the checkpoint's byte/state/metadata bindings.
    # The retained actual graph/receipt and original payload ledger MUST reject it.
    session$durable$checkpoint_state_sha <- scworkbench:::.wb_session_checkpoint_state_sha(session)
    saveRDS(session, files[[3L]], version = 3)
    meta <- jsonlite::read_json(files[[2L]], simplifyVector = FALSE)
    meta$checkpoint_sha256 <- digest::digest(file = files[[3L]], algo = "sha256")
    meta$checkpoint_state_sha256 <- session$durable$checkpoint_state_sha
    jsonlite::write_json(meta, files[[2L]], auto_unbox = TRUE, null = "null")
    pointer$metadata_sha256 <- digest::digest(file = files[[2L]], algo = "sha256")
    jsonlite::write_json(pointer, files[[1L]], auto_unbox = TRUE, null = "null")
    failure <- try(wb_session_resume(b, p$workspace), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), grepl("PAYLOAD_CORRUPT", as.character(failure), fixed = TRUE), identical(before, scratch()))
    restore()
    stopifnot(identical(checkpoint_before, checkpoint_hashes(p$workspace)))
    snapshot <- list.files(p$workspace, "^graph-.*[.]sqlite$", full.names = TRUE)
    stopifnot(length(snapshot) == 1L)
    raw <- readBin(snapshot, "raw", n = file.info(snapshot)$size)
    changed <- raw
    changed[[length(raw)]] <- as.raw(bitwXor(as.integer(tail(raw, 1)), 1L))
    writeBin(changed, snapshot)
    failure <- try(wb_session_resume(b, p$workspace), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), identical(before, scratch()))
    writeBin(raw, snapshot)
    if (.Platform$OS.type == "unix") {
      saved_copy <- paste0(snapshot, ".saved")
      stopifnot(file.rename(snapshot, saved_copy), file.symlink(saved_copy, snapshot))
      failure <- try(wb_session_resume(b, p$workspace), silent = TRUE)
      stopifnot(inherits(failure, "try-error"), identical(before, scratch()),
        unlink(snapshot) == 0L, file.rename(saved_copy, snapshot))
    }
    # Even a valid cache cannot consume unreserved spill or exceed the
    # producer's staged-byte allowance.
    probe <- readRDS(files[[3L]])
    probe_stage <- attr(probe$runs[[p$run_id]]$outputs$result, "graph_stage")
    recovery <- new.env(parent = emptyenv())
    recovery$workspace <- p$workspace
    recovery$snapshot <- probe_stage$snapshot
    budgets <- probe_stage$budgets
    budgets$token_bytes <- as.character(recovery$snapshot$size - 1)
    failure <- try(scworkbench:::.wb_graph_snapshot_restore(recovery, budgets,
      1L, recovery$snapshot$binding), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), grepl("GRAPH_RESOURCE_EXCEEDED", failure),
      identical(before, scratch()))
    recovery$snapshot$binding$available <- recovery$snapshot$size - 1
    failure <- try(scworkbench:::.wb_graph_snapshot_restore(recovery, probe_stage$budgets,
      1L, recovery$snapshot$binding), silent = TRUE)
    stopifnot(inherits(failure, "try-error"), grepl("GRAPH_RESOURCE_EXCEEDED", failure),
      identical(before, scratch()))
    parts <- file.path(p$stage, "operation_calls", p$transition_id, "outputs", "result", "graph.parts.ndjson")
    original <- readBin(parts, "raw", n = file.info(parts)$size)
    writeBin(c(original, charToRaw("malformed")), parts)
    failed_load <- scworkbench:::.wb_operation_pack_record_validate(
      file.path(p$stage, "operation_calls", p$transition_id), load_payloads = TRUE)
    stopifnot(!failed_load$ok, identical(before, scratch()))
    writeBin(original, parts)
    resumed <- wb_session_resume(b, p$workspace)
    stopifnot(identical(resumed$runs[[p$run_id]]$outputs$result$content_identity, expected),
      identical(checkpoint_before, checkpoint_hashes(p$workspace)))
    wb_close_bundle(b)
  }
}
cat(paste("GRAPH_DURABLE_PROCESS_OK", mode), "\n", sep = "")
