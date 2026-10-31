.scale_matrix <- function(readers, writers, params, context) {
  input <- context$inputs$matrix
  parts <- scworkbench::wb_partition_axis(input$cells, params$chunk_size)
  handle <- if (params$output_mode == "stream") writers$open_matrix("matrix") else NULL
  collected <- list()
  for (i in seq_along(parts)) {
    block <- readers$matrix(features = input$features, cells = parts[[i]])
    values <- as.matrix(block$values) * params$factor + params$offset
    if (is.null(handle)) collected[[i]] <- values else
      handle$write_block(values, block$feature_id, block$cell_id)
  }
  if (is.null(handle)) writers$write_matrix("matrix",
    scworkbench::wb_prim_matrix_values(do.call(cbind, collected))) else handle$finish()
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(feature_count = input$feature_count, cell_count = input$cell_count),
    table_type = "matrix_scaling", entity_kind = "matrix"))
  invisible(NULL)
}
