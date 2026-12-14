.engine_registry_issued_fixture <- function() {
  root <- tempfile("registry_issued_"); bundle <- wb_init_bundle(root)
  cells <- c("c2", "c1"); features <- c("g2", "g1", "g3")
  wb_define_cells(bundle, cells)
  wb_attach_matrix(bundle, "RNA", Matrix::Matrix(matrix(1:6, 3L,
    dimnames = list(features, cells)), sparse = TRUE), feature_type = "gene")
  input <- wb_prim_matrix("RNA"); input$cell_id <- cells
  input$feature_id <- features; input$dimensions <- c(3L, 2L)
  inputs <- list(matrix = input)
  operation <- list(outputs = list(), registry_reads = list(list(name = "annotations",
    category = "authenticated_core_registry_snapshot", kind = "matrix_feature_annotations",
    reader = "read_matrix_feature_annotations", matrix_input = "matrix",
    fields = list("feature_type"), row_order = "matrix_feature_order_v1",
    missing_annotation_policy = "preserve_null", call_discipline = "single_use")))
  stage <- file.path(root, "private_stage"); dir.create(stage)
  request <- list(inputs = list(), outputs = list(), params = list())
  attr(request, "registry_inputs") <- inputs
  attr(request, "current_operation") <- operation
  attr(request, "effective_cells") <- cells
  attr(request, "registry_values") <- .wb_pack_registry_values(bundle, operation, inputs, cells)
  list(root = root, bundle = bundle, cells = cells, operation = operation,
    inputs = inputs, request = request, stage = stage)
}
.engine_registry_issued_close <- function(f) {
  try(wb_close_bundle(f$bundle), silent = TRUE)
  unlink(f$root, recursive = TRUE, force = TRUE)
}
.engine_registry_issued_check <- function(f, request = f$request, operation = f$operation) {
  attr(request, "current_operation") <- operation
  .wb_pack_sources_current(f$bundle, request)
}
.engine_registry_issued_spy <- function() {
  ns <- asNamespace("scworkbench"); counts <- new.env(parent = emptyenv())
  names <- ".wb_operation_pack_v3_feature_annotation_snapshot"
  originals <- setNames(lapply(names, get, envir = ns), names)
  for (name in names) local({
    key <- name; original <- originals[[key]]; counts[[key]] <- 0L
    wrapper <- function(...) { counts[[key]] <- counts[[key]] + 1L; original(...) }
    unlockBinding(key, ns); assign(key, wrapper, ns); lockBinding(key, ns)
  })
  restore <- function() for (name in names) {
    unlockBinding(name, ns); assign(name, originals[[name]], ns); lockBinding(name, ns)
  }
  list(counts = counts, restore = restore)
}

test_engine_registry_issued_fresh_reads_and_recovery_contract <- function() {
  f <- .engine_registry_issued_fixture(); on.exit(.engine_registry_issued_close(f), add = TRUE)
  spy <- .engine_registry_issued_spy(); on.exit(spy$restore(), add = TRUE, after = FALSE)
  for (i in 1:2) stopifnot(isTRUE(.engine_registry_issued_check(f)))
  stopifnot(spy$counts[[".wb_operation_pack_v3_feature_annotation_snapshot"]] == 2L)
  recovered <- unserialize(serialize(f$request, NULL))
  for (i in 1:2) stopifnot(isTRUE(.engine_registry_issued_check(f, recovered)))
  stopifnot(spy$counts[[".wb_operation_pack_v3_feature_annotation_snapshot"]] == 4L)
  TRUE
}

test_engine_registry_issued_changes_reject_and_retry_contract <- function() {
  f <- .engine_registry_issued_fixture(); on.exit(.engine_registry_issued_close(f), add = TRUE)
  counts <- function() c(runs = DBI::dbGetQuery(f$bundle$con,
    "SELECT COUNT(*) n FROM prov_runs;")$n, artifacts = DBI::dbGetQuery(f$bundle$con,
    "SELECT COUNT(*) n FROM artifacts;")$n)
  inherited <- counts()
  reject <- function(request = f$request, operation = f$operation) {
    error <- tryCatch(.engine_registry_issued_check(f, request, operation), error = identity)
    stopifnot(inherits(error, "wb_operation_pack_error"),
      identical(error$code, "PRIMITIVE_SOURCE_STALE"))
  }
  changed <- f$request
  attr(changed, "registry_values")$annotations$matrix_id <- "wrong"
  reject(changed)
  changed <- f$request
  attr(changed, "registry_inputs")$matrix$feature_id <- rev(f$inputs$matrix$feature_id)
  reject(changed)
  changed <- f$request
  attr(changed, "registry_values") <- NULL
  reject(changed)
  # A real SQL mutation cannot hide behind an unchanged private observation.
  DBI::dbBegin(f$bundle$con)
  DBI::dbExecute(f$bundle$con, "UPDATE features SET feature_type='peak' WHERE feature_id='g2';")
  reject()
  DBI::dbRollback(f$bundle$con)
  stopifnot(isTRUE(.engine_registry_issued_check(f)))
  changed <- f$request
  attr(changed, "registry_values")$annotations$rows <-
    rev(attr(f$request, "registry_values")$annotations$rows)
  reject(changed)
  stopifnot(isTRUE(.engine_registry_issued_check(f)),
    identical(counts(), inherited))
  TRUE
}

test_engine_registry_issued_callback_isolation_contract <- function() {
  f <- .engine_registry_issued_fixture(); on.exit(.engine_registry_issued_close(f), add = TRUE)
  adapter <- .wb_pack_adapter(f$request, f$operation, f$inputs, f$stage, f$bundle)
  delivered <- adapter$readers$annotations()
  delivered$rows[[1L]]$values$feature_type <- "mutated_by_pack"
  stopifnot(identical(attr(f$request, "registry_values")$annotations$rows[[1L]]$values$feature_type, "gene"),
    isTRUE(.engine_registry_issued_check(f)))
  duplicate <- try(adapter$readers$annotations(), silent = TRUE)
  stopifnot(inherits(duplicate, "try-error"))
  TRUE
}
