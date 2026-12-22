.engine_broker_get <- function(name) {
  value <- get0(name, environment(.engine_broker_get), inherits = TRUE)
  if (is.null(value)) value <- get(name, asNamespace("scworkbench"))
  value
}

.engine_broker_fixture <- function() {
  root <- tempfile("engine_broker_")
  b <- wb_init_bundle(file.path(root, "source.bundle"))
  cells <- paste0("cell_", c(2L, 10L, 1L, setdiff(seq_len(64L), c(1L, 2L, 10L))))
  features <- paste0("feature_", c(2L, 10L, 1L, setdiff(seq_len(16L), c(1L, 2L, 10L))))
  values <- matrix(as.double(seq_len(16L * 64L) %% 7L), 16L,
    dimnames = list(features, cells))
  values[, 3L] <- 0
  wb_define_cells(b, cells)
  wb_attach_matrix(b, "counts", values, layer = "counts", feature_type = "gene")
  staged <- scworkbench:::.wb_session_stage_bundle(b, wb_session_new())
  stage <- file.path(root, "transport")
  dir.create(stage)
  list(root = root, bundle = b, staged = staged, stage = stage,
    features = features, cells = cells, values = values)
}

.engine_broker_close <- function(fixture) {
  try(wb_session_discard(fixture$staged$session), silent = TRUE)
  try(wb_close_bundle(fixture$bundle), silent = TRUE)
  unlink(fixture$root, recursive = TRUE)
}

# The current R adapter owns a single physical reader for each backed input.
.engine_check_reader <- function(fixture, matrix_id, expected, parts, private = FALSE) {
  source("tests/fixtures/current_reader_support.R", local = TRUE)
  stage <- fixture$staged$bundle
  value <- .wb_operation_pack_v5_bind_matrix(stage, wb_prim_matrix(matrix_id),
    fixture$cells, fixture$features)
  if (private) value$values <- expected
  width <- as.integer(length(fixture$cells) / parts)
  reader <- .current_matrix_reader(value, width, "ordered_cells", stage)
  plan <- reader$state$matrix_reader_plans$counts
  if (!private) on.exit(plan$close(), add = TRUE)
  stopifnot(is.null(plan) == private)
  for (cells in wb_partition_axis(fixture$cells, width)) {
    block <- reader$readers$counts(cells = cells)
    actual <- as.matrix(block$values)
    wanted <- expected[, cells, drop = FALSE]
    stopifnot(identical(actual, wanted),
      identical(.wb_operation_pack_v3_matrix_slice_content(actual, fixture$features, cells),
        .wb_operation_pack_v3_matrix_slice_content(wanted, fixture$features, cells)),
      identical(reader$state$matrix_reader_plans$counts, plan))
  }
  stopifnot(reader$state$native_readers$counts$completion()$call_count == parts,
    inherits(try(reader$readers$counts(), silent = TRUE), "try-error"))
  if (!private) {
    stopifnot(dir.exists(plan$root))
    plan$close()
    stopifnot(!dir.exists(plan$root))
  }
}

test_engine_broker_constant_scan_and_stage_source_contract <- function() {
  fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  wb_attach_matrix(fixture$staged$bundle, "stage_only", fixture$values + 7,
    layer = "counts", feature_type = "gene")
  for (parts in c(8L, 32L)) {
    .engine_check_reader(fixture, "counts", fixture$values, parts)
    .engine_check_reader(fixture, "stage_only", fixture$values + 7, parts)
  }
  TRUE
}

test_engine_broker_mutation_and_fresh_oneoff_contract <- function() {
  # Each committed payload edit invalidates its snapshot, including after a
  # byte-for-byte restore. Exercise the next edit with a fresh session.
  for (kind in c("registry", "added", "removed", "retargeted", "same_size")) local({
    fixture <- .engine_broker_fixture()
    on.exit(.engine_broker_close(fixture), add = TRUE)
    stage <- fixture$staged$bundle
    guard <- .wb_operation_pack_matrix_light_guard(stage, "counts")
    reader <- .wb_matrix_stream_reader(stage, "counts", "cells")
    on.exit(reader$close(), add = TRUE)
    stopifnot(isTRUE(guard()), identical(as.matrix(reader$read(fixture$features,
      fixture$cells[1:8])), fixture$values[, 1:8, drop = FALSE]))
    fragment <- wb_matrix_fragments(stage, "counts")$path[[1L]]
    directory <- .wb_read_owner(stage, fragment)$absolute
    if (kind == "registry") {
      old <- DBI::dbGetQuery(stage$con, "SELECT description FROM matrices WHERE matrix_id='counts';")$description
      DBI::dbExecute(stage$con, "UPDATE matrices SET description='changed' WHERE matrix_id='counts';")
      restore <- function() DBI::dbExecute(stage$con,
        "UPDATE matrices SET description=? WHERE matrix_id='counts';", params = list(old))
    } else if (kind == "added") {
      path <- file.path(directory, "unexpected_payload")
      writeBin(charToRaw("new file"), path)
      restore <- function() unlink(path)
    } else {
      candidates <- list.files(directory, full.names = TRUE)
      path <- candidates[[1L]]
      held <- file.path(fixture$root, "original")
      stopifnot(file.rename(path, held))
      if (kind == "retargeted") stopifnot(file.symlink(candidates[[2L]], path))
      if (kind == "same_size") {
        bytes <- readBin(held, "raw", n = file.info(held)$size)
        stopifnot(length(bytes) > 0L)
        bytes[[1L]] <- as.raw(bitwXor(as.integer(bytes[[1L]]), 1L))
        writeBin(bytes, path)
      }
      restore <- function() { unlink(path); stopifnot(file.rename(held, path)) }
    }
    rejection <- tryCatch(guard(), error = identity)
    reader$close()
    stopifnot(identical(rejection$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"),
      !dir.exists(reader$root), inherits(try(guard(), silent = TRUE), "try-error"))
    restore()
    invisible(wb_session_discard(fixture$staged$session))
    fixture$staged <- .wb_session_stage_bundle(fixture$bundle, wb_session_new())
    stage <- fixture$staged$bundle
    fresh <- .wb_operation_pack_matrix_light_guard(stage, "counts")
    stopifnot(isTRUE(fresh()), identical(as.matrix(wb_slice(stage, "counts",
      cells = fixture$cells[1:8])), fixture$values[, 1:8, drop = FALSE]))
  })
  TRUE
}

test_engine_broker_unrelated_registry_boundary_contract <- function() {
  fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  stage <- fixture$staged$bundle
  guard <- .wb_operation_pack_matrix_light_guard(stage, "counts")
  before <- .wb_session_source_identity(stage)$scientific_state_fingerprint
  reader <- .wb_matrix_stream_reader(stage, "counts", "cells")
  on.exit(reader$close(), add = TRUE, after = FALSE)
  stopifnot(isTRUE(guard()), identical(as.matrix(reader$read(fixture$features,
    fixture$cells[1:8])), fixture$values[, 1:8, drop = FALSE]))
  DBI::dbExecute(stage$con, "UPDATE cells SET dataset_id='unrelated_change' WHERE cell_id=?;",
    params = list(fixture$cells[[1L]]))
  stopifnot(isTRUE(guard()), identical(as.matrix(reader$read(fixture$features,
    fixture$cells[9:16])), fixture$values[, 9:16, drop = FALSE]),
    !identical(before, .wb_session_source_identity(stage)$scientific_state_fingerprint))
  TRUE
}

test_engine_broker_physical_plan_preadmission_contract <- function() {
  fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  bundle <- fixture$staged$bundle
  budget <- .wb_operation_pack_v3_broker_projection_budget(bundle)
  # The native reader takes admission callbacks. Use a lower bound of one
  # integer per physical index entry, even for a one-cell projection.
  plan <- function(fragments) {
    bytes <- 4 * sum(fragments$n_features + fragments$n_cells)
    .wb_operation_pack_memory_check(budget, bytes, "physical index maps")
    budget$used <- budget$used + bytes
    list(close = function() budget$used <- budget$used - bytes)
  }
  fragments <- wb_matrix_fragments(bundle, "counts")
  budget$limit <- 4 * sum(fragments$n_features + fragments$n_cells) - 1
  # Invalid JSON makes the ordering observable without tracing jsonlite.
  fragments$feature_ids_json <- "undecodable"
  for (axis in c("cells", "features")) {
    error <- tryCatch(.wb_matrix_stream_reader(bundle, "counts", axis,
      features = fixture$features[1L], cells = fixture$cells[1L],
      .fragments = fragments, plan_admit = plan), error = identity)
    stopifnot(inherits(error, "error"),
      grepl("physical index maps", conditionMessage(error), fixed = TRUE),
      budget$used == 0, budget$disk == 0)
  }

  budget$limit <- 1048576
  roots <- function() list.files(tempdir(), "^scwb_matrix_reader_", full.names = TRUE)
  before <- roots()
  verified <- FALSE
  index <- function(matrix, features, cells) {
    stopifnot(budget$used > 0, identical(features, fixture$features),
      identical(cells, fixture$cells))
    budget$disk <- budget$disk + 1
    list(load_bytes = 4194304L, sort_bytes = 67108864L,
      close = function() budget$disk <- budget$disk - 1,
      verify = function(path) {
        stopifnot(dir.exists(path))
        verified <<- TRUE
        stop("injected selected index verification failure")
      })
  }
  error <- tryCatch(.wb_matrix_stream_reader(bundle, "counts", "features",
    features = fixture$features, cells = fixture$cells, plan_admit = plan,
    index_admit = index), error = identity)
  stopifnot(verified, inherits(error, "error"),
    grepl("injected selected index verification failure", conditionMessage(error), fixed = TRUE),
    budget$used == 0, budget$disk == 0, identical(roots(), before))
  TRUE
}

test_engine_broker_mixed_feature_index_contract <- function() {
  fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  for (parts in c(4L, 8L)) {
    indexes <- 0L
    held <- 0L
    admit <- function(matrix, features, cells) {
      indexes <<- indexes + 1L
      held <<- held + 1L
      list(load_bytes = 4194304L, sort_bytes = 67108864L,
        close = function() held <<- held - 1L,
        verify = function(path) stopifnot(identical(
          BPCells::storage_order(.wb_bp_open_matrix_dir(path)), "row")))
    }
    reader <- .wb_matrix_stream_reader(fixture$staged$bundle, "counts", "features",
      features = fixture$features, cells = fixture$cells, index_admit = admit)
    tryCatch({
      for (features in wb_partition_axis(fixture$features, 16L / parts)) {
        actual <- as.matrix(reader$read(features, fixture$cells))
        stopifnot(identical(actual, fixture$values[features, , drop = FALSE]))
      }
      stopifnot(indexes == 1L, held == 1L)
    }, finally = reader$close())
    reader$close()
    stopifnot(held == 0L, !dir.exists(reader$root))
  }
  TRUE
}

test_engine_broker_mixed_constant_scan_contract <- function() {
  fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  for (private in c(FALSE, TRUE)) for (parts in c(8L, 32L))
    .engine_check_reader(fixture, "counts", fixture$values, parts, private)
  TRUE
}
