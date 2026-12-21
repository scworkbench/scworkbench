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
