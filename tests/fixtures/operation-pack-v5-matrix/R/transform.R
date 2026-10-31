.transform <- function(readers,writers,params,context) {
  input <- context$inputs$matrix
  parts <- scworkbench::wb_partition_axis(input$cells,params$chunk_size)
  handle <- if (params$output_mode == "stream") writers$open_matrix("matrix") else NULL
  collected <- list()
  for (i in seq_along(parts)) {
    block <- readers$matrix(features=input$features,cells=parts[[i]])
    x <- as.matrix(block$values)
    y <- if (params$transform == "relative") sweep(x,2,colSums(x),"/") else x*.25-.5
    if (is.null(handle)) collected[[i]] <- y else handle$write_block(y,block$feature_id,block$cell_id)
  }
  if (is.null(handle)) writers$write_matrix("matrix",scworkbench::wb_prim_matrix_values(do.call(cbind,collected))) else handle$finish()
  writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(
    data.frame(feature_count=input$feature_count,cell_count=input$cell_count,
      block_count=length(parts)),table_type="native_matrix_fixture",entity_kind="matrix"))
  invisible(NULL)
}
