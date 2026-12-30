test_matrix_reader_progress_contract <- function() {
  build <- getFromNamespace(".wb_operation_pack_v5_native_adapter", "scworkbench")
  modes <- c(a = "ordered_features", b = "ordered_cells",
             c = "indexed_selection", d = "indexed_multipass")
  declarations <- lapply(names(modes), function(key)
    list(name = key, read_mode = modes[[key]], block_size_parameter = "width"))
  operation <- structure(list(), primitive_contract = list(inputs = declarations))
  request <- list(input_contracts = declarations, params = list(width = 2L),
    inputs = lapply(names(modes), function(key) list(name = key, descriptor = list(kind = "matrix"))))
  inputs <- lapply(modes, function(mode)
    list(values = matrix(1:12, 3, 4), feature_id = letters[1:3], cell_id = LETTERS[1:4]))
  adapter <- build(list(state = new.env(), readers = list()), request,
                   operation, inputs, NULL, NULL)
  r <- adapter$readers
  observed <- character()
  withCallingHandlers({
    stopifnot(inherits(try(r$a(features = "b"), silent = TRUE), "try-error"))
    r$a()
    r$b()
    r$a()
    r$c(cells = "B")
    r$b()
    r$d(cells = "A")
    r$d(cells = "A")
  }, scwb_progress_units = function(e) {
    observed <<- c(observed, paste(e$phase, e$completed, e$total, e$unit))
  }, scwb_matrix_progress_clear = function(e) observed <<- c(observed, "clear"))
  stopifnot(identical(observed, c("reader a delivered 2 3 features",
    "reader b delivered 2 4 cells", "reader a delivered 3 3 features",
    "clear", "reader b delivered 4 4 cells", "clear")))
  TRUE
}

test_matrix_reader_feature_index_contract <- function() {
  root <- tempfile("matrix-reader-index-")
  b <- wb_init_bundle(root)
  on.exit({wb_close_bundle(b); unlink(root, recursive = TRUE)}, add = TRUE)
  cells <- paste0("c", 1:6)
  x <- matrix(seq_len(42), 7, dimnames = list(letters[1:7], cells))
  wb_define_cells(b, cells)
  wb_attach_matrix(b, "counts", x)
  build <- getFromNamespace(".wb_operation_pack_v5_native_adapter", "scworkbench")
  for (width in c(2L, 7L)) {
    declaration <- list(list(name = "m", read_mode = "ordered_features",
      block_size_parameter = "width"))
    operation <- structure(list(), primitive_contract = list(inputs = declaration))
    request <- list(input_contracts = declaration, params = list(width = width),
      inputs = list(list(name = "m", descriptor = list(kind = "matrix"))))
    projected <- cells[c(6, 2, 4)]
    adapter <- build(list(state = new.env(), readers = list()), request,
      operation, list(m = list(matrix_id = "counts", feature_id = rownames(x),
        cell_id = projected)), b, NULL)
    plan <- adapter$state$matrix_reader_plans$m
    stopifnot(identical(length(list.files(plan$root)) > 0L, width < nrow(x)))
    for (ids in wb_partition_axis(rownames(x), width)) {
      result <- adapter$readers$m(features = ids, cells = projected)
      stopifnot(identical(dimnames(result$values), list(ids, projected)),
        all(as.matrix(result$values) == x[ids, projected, drop = FALSE]))
    }
    plan$close()
    stopifnot(!dir.exists(plan$root))
  }
  TRUE
}
