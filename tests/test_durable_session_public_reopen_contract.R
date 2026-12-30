# Public checkpoint contracts use only the existing registered metadata fixture.
.reopen_checkpoint_files <- function(root) {
  files <- sort(list.files(root, recursive = TRUE, all.files = TRUE,
    no.. = TRUE, full.names = TRUE))
  files <- files[!file.info(files)$isdir]
  setNames(vapply(files, function(file) digest::digest(file = file,
    algo = "sha256", serialize = FALSE), character(1)), substring(files, nchar(root) + 2L))
}
.reopen_checkpoint_fixture <- function() {
  root <- tempfile("public-reopen-"); dir.create(root)
  b <- wb_init_bundle(file.path(root, "source"))
  cells <- c("c3", "c1", "c2")
  wb_define_cells(b, cells, metadata = data.frame(cell_id = cells,
    tag = c("a", "b", "a"), stringsAsFactors = FALSE))
  r <- wb_session_run_op(wb_session_create(b, file.path(root, "sessions"), "active"),
    b, "metadata_cell_vector", inputs = list(source_column = "tag",
      vector_name = "first", value_type = "categorical", missing_policy = "error",
      cell_set = "all", min_cells = 1L))
  wb_close_bundle(r$session$staging_bundle); wb_close_bundle(b)
  list(root = root, source = b$dir, workspace = r$session$durable$workspace,
    run = r$run, cells = cells)
}

test_durable_session_public_open_resume_terminal_contract <- function() {
  f <- .reopen_checkpoint_fixture(); b <- NULL; stages <- list()
  on.exit({for (stage in stages) try(wb_close_bundle(stage), silent = TRUE)
    if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)
    unlink(f$root, recursive = TRUE)}, add = TRUE)
  before <- .reopen_checkpoint_files(f$workspace)
  inspected <- wb_session_open(f$workspace); stages[[1L]] <- inspected$staging_bundle
  stopifnot(identical(inspected$runs[[f$run$run_id]], f$run),
    identical(inspected$staging_bundle$staging_source_dir, f$source),
    is.null(inspected$staging_bundle$staging_source_bundle))
  wb_close_bundle(inspected$staging_bundle); stages <- list()
  stopifnot(identical(before, .reopen_checkpoint_files(f$workspace)))
  b <- wb_open_bundle(f$source)
  resumed <- wb_session_resume(b, f$workspace); stages[[1L]] <- resumed$staging_bundle
  stopifnot(identical(resumed$staging_bundle$staging_source_bundle$con, b$con),
    identical(resumed$runs[[f$run$run_id]], f$run))
  next_run <- wb_session_run_op(resumed, b, "metadata_cell_vector", inputs = list(
    source_column = "tag", vector_name = "continued", value_type = "categorical",
    missing_policy = "error", cell_set = "all", min_cells = 1L))
  promoted <- wb_session_promote_current(b, next_run$session, outputs = "vector")
  stopifnot(all(promoted$promoted$status == "ok"))
  wb_close_bundle(next_run$session$staging_bundle); stages <- list()
  terminal <- wb_session_open(f$workspace); stages[[1L]] <- terminal$staging_bundle
  stopifnot(identical(terminal$durable$state, "promoted"),
    dir.exists(file.path(f$workspace, "stage")), !is.null(terminal$staging_bundle))
  wb_close_bundle(terminal$staging_bundle); stages <- list()
  before <- .reopen_checkpoint_files(f$workspace)
  rejected <- tryCatch(wb_session_resume(b, f$workspace), error = identity)
  repeated <- tryCatch(wb_session_promote_current(b, terminal, outputs = "vector"), error = identity)
  stopifnot(inherits(rejected, "error"), inherits(repeated, "error"),
    grepl("DURABLE_SESSION_PROMOTED", conditionMessage(rejected), fixed = TRUE),
    grepl("DURABLE_SESSION_PROMOTED", conditionMessage(repeated), fixed = TRUE),
    identical(before, .reopen_checkpoint_files(f$workspace)))
  finalized <- wb_session_finalize(wb_session_create(b, file.path(f$root, "sessions"), "finalized"))
  wb_close_bundle(finalized$staging_bundle)
  view <- wb_session_open(finalized$durable$workspace); stages[[1L]] <- view$staging_bundle
  stopifnot(identical(view$durable$state, "finalized"))
  wb_close_bundle(view$staging_bundle); stages <- list()
  rejected <- tryCatch(wb_session_resume(b, finalized$durable$workspace), error = identity)
  stopifnot(inherits(rejected, "error"), grepl("DURABLE_SESSION_FINALIZED", conditionMessage(rejected), fixed = TRUE))
  TRUE
}

test_durable_session_public_missing_source_and_stage_contract <- function() {
  f <- .reopen_checkpoint_fixture(); b <- NULL; wrong <- NULL
  on.exit({if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)
    if (!is.null(wrong)) try(wb_close_bundle(wrong), silent = TRUE)
    unlink(f$root, recursive = TRUE)}, add = TRUE)
  missing <- file.path(f$root, "absent-workspace")
  rejected <- tryCatch(wb_session_open(missing), error = identity)
  stopifnot(inherits(rejected, "error"), !dir.exists(missing))
  stage <- file.path(f$workspace, "stage"); held <- paste0(stage, ".held")
  stopifnot(file.rename(stage, held))
  before <- .reopen_checkpoint_files(f$workspace)
  rejected <- tryCatch(wb_session_open(f$workspace), error = identity)
  stopifnot(inherits(rejected, "error"),
    grepl("DURABLE_SESSION_STAGE_UNAVAILABLE", conditionMessage(rejected), fixed = TRUE),
    !dir.exists(stage), identical(before, .reopen_checkpoint_files(f$workspace)))
  b <- wb_open_bundle(f$source)
  wrong <- wb_init_bundle(file.path(f$root, "wrong-source")); wb_define_cells(wrong, f$cells)
  # A source mismatch must win before the missing-stage check/import/recovery.
  rejected <- tryCatch(wb_session_resume(wrong, f$workspace), error = identity)
  stopifnot(inherits(rejected, "error"), grepl("DURABLE_SESSION_SOURCE_CHANGED", conditionMessage(rejected), fixed = TRUE),
    identical(before, .reopen_checkpoint_files(f$workspace)))
  wb_attach_metadata(b, data.frame(cell_id = f$cells, tag = c("changed", "b", "a"), stringsAsFactors = FALSE))
  rejected <- tryCatch(wb_session_resume(b, f$workspace), error = identity)
  stopifnot(inherits(rejected, "error"), grepl("DURABLE_SESSION_SOURCE_CHANGED", conditionMessage(rejected), fixed = TRUE),
    identical(before, .reopen_checkpoint_files(f$workspace)))
  stopifnot(file.rename(held, stage))
  wb_close_bundle(b); b <- NULL
  source_held <- paste0(f$source, ".held"); stopifnot(file.rename(f$source, source_held))
  before <- .reopen_checkpoint_files(f$workspace)
  rejected <- tryCatch(wb_session_open(f$workspace), error = identity)
  stopifnot(inherits(rejected, "error"), grepl("DURABLE_SESSION_SOURCE_UNAVAILABLE", conditionMessage(rejected), fixed = TRUE),
    !dir.exists(f$source), identical(before, .reopen_checkpoint_files(f$workspace)))
  # Restore only the exact owned directory moved by this negative control.
  stopifnot(file.rename(source_held, f$source))
  TRUE
}

test_durable_session_receipt_only_contract <- function() {
  f <- .reopen_checkpoint_fixture()
  b <- wb_open_bundle(f$source)
  on.exit({wb_close_bundle(b); unlink(f$root, recursive = TRUE)}, add = TRUE)
  s <- wb_session_resume(b, f$workspace)
  stage <- file.path(f$workspace, "stage")
  stopifnot(dir.exists(stage))
  p <- wb_session_promote_current(b, s, outputs = "vector")
  saved <- wb_session_open(f$workspace)
  id <- p$promoted$artifact_id[[1L]]
  stopifnot(!dir.exists(stage), is.null(p$session$staging_bundle),
    is.null(saved$staging_bundle), identical(saved$durable$state, "promoted"),
    identical(saved$durable$promotion_receipt$view, "receipt_only"),
    id %in% saved$durable$promotion_receipt$artifact_ids,
    identical(saved$runs[[f$run$run_id]], f$run),
    inherits(wb_art_load(b, id), "wb_primitive"),
    inherits(try(wb_session_resume(b, f$workspace), silent = TRUE), "try-error"),
    !dir.exists(stage))
  wb_session_discard(saved)
  TRUE
}
