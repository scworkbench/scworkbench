# Verify real executor boundaries with the synthetic annotation reader.
.engine_registry_runner_install <- function() {
  root <- tempfile("registry_runner_")
  dir.create(root)
  old <- .libPaths()
  contract_test_activate_core_conformance_pack()
  list(root = root, old = old)
}

.engine_registry_runner_cleanup <- function(installed, bundle = NULL, session = NULL, root = NULL) {
  if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
  if (!is.null(bundle) && DBI::dbIsValid(bundle$con)) wb_close_bundle(bundle)
  unlink(installed$root, recursive = TRUE, force = TRUE)
  if (!is.null(root)) unlink(root, recursive = TRUE, force = TRUE)
}

.engine_registry_runner_pack_free_recipient <- function(installed, root, artifact,
    transition, scores, staged_reads) {
  core_library <- dirname(find.package("scworkbench"))
  dll <- system.file("libs", paste0("scworkbench", .Platform$dynlib.ext), package = "scworkbench")
  expected <- file.path(installed$root, "recipient_expected.rds")
  saveRDS(list(libraries = unique(c(core_library, installed$old)), bundle = root,
    artifact = artifact, transition = transition, table = scores$table, reads = staged_reads,
    core_library = normalizePath(core_library, mustWork = TRUE),
    core_dll_sha256 = digest::digest(dll, algo = "sha256", file = TRUE)), expected)
  script <- file.path(installed$root, "recipient_fresh_process.R")
  writeLines(c(
    "args <- commandArgs(TRUE); stopifnot(length(args)==1L)",
    "expected <- readRDS(args[[1L]])",
    ".libPaths(expected$libraries)",
    "suppressPackageStartupMessages(library(scworkbench))",
    "stopifnot(nrow(wb_operation_packs())==0L, !'scwbV2Reference' %in% loadedNamespaces(),",
    "  identical(normalizePath(dirname(find.package('scworkbench'))), expected$core_library))",
    "dll <- system.file('libs',paste0('scworkbench',.Platform$dynlib.ext),package='scworkbench')",
    "stopifnot(identical(digest::digest(dll,algo='sha256',file=TRUE),expected$core_dll_sha256))",
    "inventory <- function() {",
    "  paths <- sort(list.files(expected$bundle,recursive=TRUE,full.names=TRUE,all.files=TRUE,no..=TRUE))",
    "  paths <- paths[!file.info(paths)$isdir]",
    "  data.frame(path=substring(paths,nchar(expected$bundle)+2L),bytes=file.info(paths)$size,",
    "    sha256=vapply(paths,digest::digest,'',algo='sha256',file=TRUE))",
    "}",
    "before <- inventory()",
    "b <- wb_open_bundle(expected$bundle,validate=FALSE,read_only=TRUE)",
    "tryCatch({",
    "  stopifnot(isTRUE(b$read_only), nrow(wb_operation_packs())==0L)",
    "  loaded <- wb_art_load(b,expected$artifact,expected_kind='feature_table')",
    "  call_path <- scworkbench:::.wb_pack_call_path(b, expected$transition)",
    "  reads <- jsonlite::read_json(file.path(call_path,'invocation.json'))$dependencies",
    "  report <- wb_bundle_validation_report(expected$bundle,level='recipient')",
    "  stopifnot(identical(loaded$table,expected$table), identical(reads,expected$reads),",
    "    isTRUE(report$ok), nrow(wb_operation_packs())==0L)",
    "},finally=wb_close_bundle(b))",
    "stopifnot(identical(before,inventory()))",
    "cat('FRESH_CORE_ONLY_PACK_FREE_REGISTRY_RECIPIENT_FILESYSTEM_PURE\\n')"
  ), script)
  log <- file.path(installed$root, "recipient_fresh_process.log")
  status <- system2(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script), shQuote(expected)), stdout = log, stderr = log)
  if (!identical(as.integer(status), 0L)) stop(paste(readLines(log, warn = FALSE), collapse = "\n"))
  stopifnot(any(grepl("FRESH_CORE_ONLY_PACK_FREE_REGISTRY_RECIPIENT_FILESYSTEM_PURE",
    readLines(log, warn = FALSE), fixed = TRUE)))
  invisible(TRUE)
}

.engine_registry_runner_inventory <- function(bundle) {
  files <- sort(list.files(bundle$dir, recursive = TRUE, full.names = TRUE,
    all.files = TRUE, no.. = TRUE))
  files <- files[!file.info(files)$isdir]
  tables <- intersect(c("prov_runs", "prov_run_outputs", "prov_commits", "prov_materializations",
    "artifacts", "artifact_tables", "artifact_object_payload_meta", "entity_lifecycle",
    "matrices", "matrix_fragments", "spaces", "space_payloads"), DBI::dbListTables(bundle$con))
  list(logical = scworkbench:::.wb_manifest_registry_snapshot(bundle$con),
    counts = setNames(vapply(tables, function(table) as.numeric(DBI::dbGetQuery(bundle$con,
      paste0("SELECT COUNT(*) n FROM ", DBI::dbQuoteIdentifier(bundle$con, table)))$n[[1]]), numeric(1)), tables),
    files = data.frame(path = substring(files, nchar(bundle$dir) + 2L),
      bytes = file.info(files)$size,
      sha256 = vapply(files, digest::digest, "", algo = "sha256", file = TRUE)))
}

.engine_registry_runner_spy <- function(target = NULL) {
  ns <- asNamespace("scworkbench")
  name <- ".wb_pack_sources_current"
  original <- get(name, ns); state <- new.env(parent = emptyenv())
  state$calls <- 0L; state$stages <- character(); state$injected <- FALSE; state$restored <- FALSE
  replacement <- function(bundle, request, final_publication = FALSE) {
    state$calls <- state$calls + 1L
    state$stages <- unique(c(state$stages, bundle$dir))
    # Prove this is the real issued request at the executor's actual boundary,
    # not a hand-assembled unit-test observation passed directly to the helper.
    snapshot <- attr(request, "registry_values")$annotations
    stopifnot(identical(snapshot$matrix_id, "RNA"), length(snapshot$rows) == 4L)
    if (!is.null(target) && identical(state$calls, as.integer(target))) {
      changed <- DBI::dbExecute(bundle$con,
        "UPDATE features SET feature_type=? WHERE matrix_id=? AND feature_id=?;",
        params = list("changed_after_issuance", "RNA", "g2"))
      stopifnot(changed == 1L); state$injected <- TRUE
    }
    original(bundle, request, final_publication = final_publication)
  }
  locked <- bindingIsLocked(name, ns)
  if (locked) unlockBinding(name, ns)
  assign(name, replacement, ns); if (locked) lockBinding(name, ns)
  restore <- function() {
    if (state$restored) return(invisible(NULL))
    if (bindingIsLocked(name, ns)) unlockBinding(name, ns)
    assign(name, original, ns); if (locked) lockBinding(name, ns)
    state$restored <- TRUE
  }
  list(state = state, restore = restore)
}

.engine_registry_runner_failure_and_retry <- function(target = NULL, publication_fault = FALSE) {
  installed <- .engine_registry_runner_install()
  bundle <- NULL; session <- NULL; root <- tempfile("registry_runner_source_")
  on.exit(.engine_registry_runner_cleanup(installed, bundle, session, root), add = TRUE)
  bundle <- wb_init_bundle(root)
  cells <- c("c2", "c1", "c3"); features <- c("g2", "g1", "g3", "g4")
  wb_define_cells(bundle, cells)
  wb_attach_matrix(bundle, "RNA", Matrix::Matrix(matrix(seq_len(12L), 4L,
    dimnames = list(features, cells)), sparse = TRUE), feature_type = "gene")
  wb_finalize_recipient_bundle(bundle)
  before <- .engine_registry_runner_inventory(bundle)
  run <- function() wb_session_run_op(wb_session_new(), bundle,
    "scwbv2reference::annotation_table", inputs = list(matrix = "RNA", min_cells = 1L))
  spy <- .engine_registry_runner_spy(target)
  # Register restore ahead of cleanup and also restore before any assertions or
  # successful retry. Test spies must never escape into cleanup/publication.
  on.exit(spy$restore(), add = TRUE, after = FALSE)
  old_hook <- getOption("scworkbench.operation_pack_v2_test_hook")
  hook_fired <- FALSE
  on.exit(options(scworkbench.operation_pack_v2_test_hook = old_hook), add = TRUE, after = FALSE)
  if (publication_fault) options(scworkbench.operation_pack_v2_test_hook = function(event, ...) {
    if (identical(event, "before_publication")) {
      hook_fired <<- TRUE; stop("registry runner injected publication failure")
    }
  })
  failure <- tryCatch(run(), error = identity, finally = {
    spy$restore(); options(scworkbench.operation_pack_v2_test_hook = old_hook)
  })
  stopifnot(inherits(failure, "error"), isTRUE(spy$state$restored),
    identical(before, .engine_registry_runner_inventory(bundle)),
    length(spy$state$stages) == 1L, !identical(spy$state$stages[[1]], bundle$dir),
    !dir.exists(spy$state$stages[[1]]))
  if (publication_fault) stopifnot(hook_fired, spy$state$calls == 2L,
    identical(failure$code, "PYBENCH_PUBLICATION_FAILED")) else stopifnot(
    spy$state$injected, spy$state$calls == as.integer(target),
    identical(failure$code, "PRIMITIVE_SOURCE_STALE"))
  stopifnot(identical(as.character(wb_features(bundle, "RNA")$feature_type), rep("gene", 4L)))

  retry <- run(); session <- retry$session
  scores <- retry$run$outputs$result
  stopifnot(identical(scores$table$feature_id, features),
    identical(scores$table$feature_type, rep("gene", 4L)))
  transition <- retry$run$run_id
  path <- .wb_pack_call_path(wb_session_view(session), transition)
  staged_reads <- jsonlite::read_json(file.path(path, "invocation.json"))$dependencies
  stopifnot(length(staged_reads) == 1L, staged_reads[[1L]]$name == "annotations",
    staged_reads[[1L]]$count == 4L,
    staged_reads[[1L]]$reference == "matrix:RNA/feature_annotations",
    grepl("^[0-9a-f]{64}$", staged_reads[[1L]]$content_identity$sha256))
  promotion <- wb_session_promote_current(bundle, session, outputs = "result",
    created_by = "registry-runner-contract")
  stopifnot(nrow(promotion$promoted) == 1L)
  artifact <- as.character(promotion$promoted$artifact_id[[1L]])
  wb_session_discard(session); session <- NULL
  wb_finalize_recipient_bundle(bundle); wb_close_bundle(bundle); bundle <- NULL
  .engine_registry_runner_pack_free_recipient(installed, root, artifact,
    transition, scores, staged_reads)
  TRUE
}

test_engine_registry_runner_predispatch_change_contract <- function() {
  stopifnot(isTRUE(.engine_registry_runner_failure_and_retry(target = 1L)))
  TRUE
}

test_engine_registry_runner_prepublication_change_contract <- function() {
  stopifnot(isTRUE(.engine_registry_runner_failure_and_retry(target = 2L)))
  TRUE
}

test_engine_registry_runner_publication_rollback_contract <- function() {
  stopifnot(isTRUE(.engine_registry_runner_failure_and_retry(publication_fault = TRUE)))
  TRUE
}
