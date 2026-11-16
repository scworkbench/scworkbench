.collect <- function(reader, input, size) {
  blocks <- lapply(scworkbench::wb_partition_axis(input$cells, size), function(cells) {
    block <- reader(features = input$features, cells = cells)
    stopifnot(identical(block$cell_id, cells), identical(block$feature_id, input$features))
    values <- as.matrix(block$values)
    stopifnot(identical(dim(values), c(length(block$feature_id), length(block$cell_id))))
    dimnames(values) <- list(block$feature_id, block$cell_id)
    values
  })
  do.call(cbind, blocks)
}
.table <- function(writers, name, value) writers$write_terminal_primitive(name,
  scworkbench::wb_prim_obs_table(value, paste0("matrix_model_", name), "generic"))
.fit_basis <- function(readers, writers, params, context) {
  values <- .collect(readers$chunks, context$inputs$matrix, params$chunk_size)
  stopifnot(nrow(values) == params$n_latent)
  coordinates <- t(values)
  colnames(coordinates) <- paste0("basis_", seq_len(ncol(coordinates)))
  space <- writers$write_space("space", scworkbench::wb_prim_space_values(coordinates))
  .table(writers, "fit_summary", data.frame(engine = "matrixmodeltest",
    n_features = nrow(values), n_cells = ncol(values), stringsAsFactors = FALSE))
  tree <- writers$open_model_tree("model")
  jsonlite::write_json(list(features = as.list(rownames(values)),
    basis = diag(nrow(values))), tree$path("state.json"), auto_unbox = TRUE)
  model <- scworkbench::wb_prim_model_ref(space$allocated_id,
    space$allocated_id, engine = "matrixmodeltest")
  model$model_type <- "identity_basis"
  tree$finish(model)
  invisible(NULL)
}
.inspect_basis <- function(readers, writers, params, context) {
  model <- readers$fitted_model()
  state <- jsonlite::fromJSON(rawToChar(model$read_bytes("state.json")))
  values <- .collect(readers$query_chunks, context$inputs$query, params$chunk_size)
  stopifnot(identical(as.character(state$features), rownames(values)))
  .table(writers, "projection", data.frame(cell_id = colnames(values),
    basis_sum = as.numeric(colSums(values)), stringsAsFactors = FALSE))
  invisible(NULL)
}

.fit_reference_impl <- function(readers, writers, params, context, emit_summary) {
  values <- .collect(readers$chunks, context$inputs$matrix, params$chunk_size)
  if (emit_summary) .table(writers, "fit_summary", data.frame(engine = "matrixmodeltest",
    n_features = nrow(values), n_cells = ncol(values), stringsAsFactors = FALSE))
  tree <- writers$open_model_tree("model")
  jsonlite::write_json(list(features = as.list(rownames(values)),
    totals = as.list(rowSums(values))), tree$path("state.json"), auto_unbox = TRUE)
  model <- scworkbench::wb_prim_model_ref(params$model_id_out, "", engine = "matrixmodeltest")
  model$model_type <- "reference_totals"
  tree$finish(model)
  invisible(NULL)
}

.fit_reference <- function(readers, writers, params, context)
  .fit_reference_impl(readers, writers, params, context, TRUE)
.fit_reference_only <- function(readers, writers, params, context)
  .fit_reference_impl(readers, writers, params, context, FALSE)
