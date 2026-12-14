source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_pack_support.R" else
  "fixtures/current_pack_support.R", local = TRUE)

.matrix_model_fixture_library <- function() {
  .current_pack_library("current-matrix-model", "scwbMatrixModelTest")
}

.matrix_model_case <- function(mode = "staged") {
  wb_operation_pack_load("scwbMatrixModelTest", lib.loc = .matrix_model_fixture_library())
  root <- tempfile("matrix-model-case-"); dir.create(root)
  bundle <- wb_init_bundle(file.path(root, "source.bundle"))
  cells <- c("c3", "c1", "c4", "c2"); features <- c("f2", "f1")
  values <- matrix(c(.125, 2.5, .75, 4, 1.25, 3, 2.125, 5), 2L,
    dimnames = list(features, cells))
  wb_define_cells(bundle, cells)
  wb_attach_matrix(bundle, "source", values)
  session <- wb_session_new(); scaled <- NULL; source <- "source"
  expected <- values
  if (mode != "attached") {
    scaled <- wb_session_run_op(session, bundle, "matrixmodeltest::scale_matrix",
      inputs = list(matrix = "source", features = features, cell_ids = cells,
        output_matrix_id = "scaled", factor = 2, offset = .125,
        output_mode = "stream", chunk_size = 2L, min_cells = 1L))
    session <- scaled$session; source <- "scaled"; expected <- values * 2 + .125
    if (mode == "retained") {
      kept <- wb_session_promote_current(bundle, session, outputs = "matrix")
      stopifnot(all(kept$promoted$status == "ok"))
      wb_session_discard(session); session <- wb_session_new()
    }
  }
  fit <- wb_session_run_op(session, bundle, "matrixmodeltest::fit_basis",
    inputs = list(matrix = source, n_latent = 2L, chunk_size = 2L, min_cells = 1L))
  list(root = root, bundle = bundle, fit = fit, scaled = scaled, source = source,
    expected = expected, cells = cells, features = features)
}

.matrix_model_flip <- function(path, last = TRUE) {
  original <- readBin(path, "raw", file.info(path)$size)
  stopifnot(length(original) > 0L)
  mode <- as.character(file.info(path)$mode)
  changed <- original; index <- if (last) length(changed) else 1L
  changed[[index]] <- as.raw(bitwXor(as.integer(changed[[index]]), 1L))
  Sys.chmod(path, "0644"); writeBin(changed, path)
  function() {writeBin(original, path); Sys.chmod(path, mode)}
}
