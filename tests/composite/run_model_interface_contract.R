# Run from the core checkout with scworkbench and scwbRepresentation installed.
library(scworkbench)

test_model_interface <- function() {
  lib <- tempfile("probe-library-")
  dir.create(lib)
  .libPaths(c(lib, .libPaths()))
  stopifnot(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
    "-l", lib, "tests/fixtures/interface-collision", "tests/fixtures/current-model-pilot")) == 0L)
  other <- "interfaceprobe::umap_transform"
  preview <- wb_operation_pack_validate("interfaceProbe", manifest_only = TRUE)
  wb_operation_pack_load("interfaceProbe")
  wb_operation_pack_load("scwbRepresentation")
  wb_operation_pack_load("scwbGraphPilot")
  op <- "scwbrepresentation::umap_transform"
  b <- wb_init_bundle(tempfile())
  on.exit(wb_close_bundle(b))
  cells <- paste0("c", 1:32)
  set.seed(100)
  wb_define_cells(b, cells)
  wb_add_space(b, "basis", matrix(rnorm(128), 32,
    dimnames = list(cells, paste0("d", 1:4))), source = "test")
  check_other <- function(spec) {
    stopifnot(identical(spec$inputs$in_space_id$label, "Reading"),
      !"model" %in% names(spec$inputs),
      identical(spec$params[[1]]$name, "model_space"))
  }
  check_other(preview$interfaces[[other]])
  check_other(wb_op_interface(other))
  check_other(wb_op_interface(other, b))

  model <- function() wb_op_interface(op, b)$inputs$model
  stopifnot(!length(model()$choices), is.null(model()$default),
    identical(model()$help, wb_op_interface(op)$inputs$model$help),
    "in_space" %in% names(wb_op_interface(op, b)$inputs))
  foreign <- wb_session_run_op(wb_session_new(), b, "graphpilot::fit_numeric_model",
    inputs = list(source = wb_prim_space("basis"), dims = c(3L, 1L),
      cell_ids = cells, min_cells = 1L))
  on.exit(wb_session_discard(foreign$session), add = TRUE)
  wb_session_promote_current(b, foreign$session, outputs = c("model", "embedding"))
  other_model <- function() wb_op_interface("graphpilot::transform_numeric_model", b)$inputs$model
  numeric_fit <- other_model()$choices
  stopifnot(length(numeric_fit) == 1L, !length(model()$choices))
  fit <- function(id, seed) {
    res <- wb_session_run_op(wb_session_new(), b, "scwbrepresentation::umap_fit",
      inputs = list(space = "basis", cell_set = "all", min_cells = 1L, dims = 1:4,
        space_id_out = id, n_neighbors = 5L, min_dist = .1, metric = "euclidean",
        nn_method = "annoy", seed = seed))
    on.exit(wb_session_discard(res$session))
    wb_session_promote_current(b, res$session, outputs = "model")
  }
  fit("first", 1L)
  first <- model()$choices
  stopifnot(length(first) == 1L, identical(first[[1]], wb_ref_artifact(names(first), "model")))
  fit("second", 2L)
  both <- model()$choices
  stopifnot(identical(other_model()$choices, numeric_fit), length(both) == 2L, is.null(model()$default),
    identical(wb_client_compatibility(b, op, "model", both)$status, "ambiguous"))
  check_other(wb_op_interface(other, b))
  query <- list(in_space = "basis", cell_set = "all", min_cells = 1L,
    dims = 1:4, space_id_out = "projection")
  stopifnot(inherits(try(wb_session_run_op(wb_session_new(), b, op,
    inputs = query), silent = TRUE), "try-error"))
  query$model <- both[[names(first)]]
  projected <- wb_session_run_op(wb_session_new(), b, op, inputs = query)
  on.exit(wb_session_discard(projected$session), add = TRUE)
  stopifnot("space_2d" %in% names(projected$run$outputs))
}

test_model_interface()
message("Model interface contract passed")
