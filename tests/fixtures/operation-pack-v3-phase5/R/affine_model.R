.affine_model_source <- function(readers, params) {
  source <- readers$source()
  values <- as.matrix(source$values)[, as.integer(params$dims), drop = FALSE]
  stopifnot(is.numeric(values), all(is.finite(values)),
    identical(rownames(values), as.character(source$cell_id)),
    !is.null(colnames(values)), !anyDuplicated(colnames(values)))
  values
}

.affine_model_write <- function(writers, params, context, values,
    coefficients, intercept, generation) {
  prediction <- rowSums(sweep(values, 2L, coefficients, `*`)) + intercept
  writers$write_terminal_primitive("embedding",
    scworkbench::wb_prim_cell_vector(stats::setNames(prediction,
      rownames(values)), value_type = "continuous",
      meta = list(fixture = "affine_model", generation = generation,
        dimensions = unname(as.list(colnames(values))))))
  tree <- writers$open_model_tree("model")
  attack <- as.character(params$attack)
  if (identical(attack, "foreign_entry")) tree$path("../escaped.bin")
  format <- c("scwb.fixture.affine.v1", "little-endian-f64",
    as.character(generation), colnames(values))
  writeBin(charToRaw(paste(format, collapse = "\n")),
    tree$path("support/format.txt"))
  if (!identical(attack, "partial_tree"))
    writeBin(as.double(c(intercept, coefficients)),
      tree$path(tree$primary_path), size = 8L, endian = "little")
  model <- scworkbench::wb_prim_model_ref(
    paste0("fixture.affine.", as.character(context$run_id)[1L]),
    as.character(context$input_ids$source)[1L], engine = "fixture")
  model$model_type <- "affine_fixture_model"
  if (identical(attack, "foreign_model_source"))
    model$in_space_id <- "foreign-source"
  if (!identical(attack, "omit_finish")) tree$finish(model,
    semantic_metadata = list(fixture = "affine_model",
      generation = generation, format = "scwb.fixture.affine.v1"))
  invisible(list(status = "ok"))
}

.fit_numeric_model <- function(readers, writers, params, context) {
  values <- .affine_model_source(readers, params)
  .affine_model_write(writers, params, context, values,
    colMeans(values) / 8, 1.5, 0L)
}

.transform_numeric_model <- function(readers, writers, params, context) {
  model <- readers$fitted_model()
  if (identical(as.character(params$attack), "unauthenticated_read"))
    model$read_bytes("not-issued.bin")
  format <- strsplit(rawToChar(model$read_bytes("support/format.txt")),
    "\n", fixed = TRUE)[[1L]]
  values <- .affine_model_source(readers, params)
  stopifnot(identical(format[1:2],
    c("scwb.fixture.affine.v1", "little-endian-f64")),
    length(format) == ncol(values) + 3L,
    identical(format[-(1:3)], colnames(values)),
    identical(model$source_space_id,
      as.character(context$input_ids$source)[1L]))
  generation <- as.integer(format[[3L]])
  bytes <- model$read_bytes(model$primary_path)
  stopifnot(!is.na(generation), generation >= 0L,
    length(bytes) == 8L * (ncol(values) + 1L))
  state <- readBin(bytes, "double", n = ncol(values) + 1L,
    size = 8L, endian = "little")
  stopifnot(all(is.finite(state)))
  .affine_model_write(writers, params, context, values,
    state[-1L] * as.double(params$gain),
    state[[1L]] + as.double(params$offset), generation + 1L)
}

.inspect_numeric_model <- function(readers, writers, params, context) {
  model <- readers$fitted_model()
  source <- readers$coordinates()
  format <- strsplit(rawToChar(model$read_bytes("support/format.txt")),
    "\n", fixed = TRUE)[[1L]]
  bytes <- model$read_bytes(model$primary_path)
  stopifnot(identical(format[1:2],
      c("scwb.fixture.affine.v1", "little-endian-f64")),
    identical(model$source_space_id, context$input_ids$coordinates),
    all(format[-(1:3)] %in% colnames(source$values)),
    identical(rownames(source$values), source$cell_id),
    length(bytes) == 8L * (length(format) - 2L))
  state <- readBin(bytes, "double", n = length(bytes) / 8L,
    size = 8L, endian = "little")
  stopifnot(all(is.finite(state)))
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(coefficient = c("intercept", format[-(1:3)]), value = state,
      fitted_n = length(source$cell_id), stringsAsFactors = FALSE),
    table_type = "affine_coefficient_summary", entity_kind = "model_coefficient"))
  invisible(list(status = "ok"))
}
