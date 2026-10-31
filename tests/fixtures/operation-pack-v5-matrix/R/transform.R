.transform_impl <- function(readers,writers,params,context,.emit_summary=TRUE) {
  input <- context$inputs$matrix
  parts <- scworkbench::wb_partition_axis(input$cells,params$chunk_size)
  handle <- if (params$output_mode == "stream") writers$open_matrix("matrix") else NULL
  collected <- list()
  fault <- if (is.null(params$test_fault)) "none" else params$test_fault
  for (i in seq_along(parts)) {
    if (fault == "overread") readers$matrix(features=input$features,cells=input$cells)
    if (fault == "reverse_read") readers$matrix(features=rev(input$features),cells=parts[[i]])
    block <- if (fault == "skip_read" && i == length(parts)) list(
      values=matrix(0,length(input$features),length(parts[[i]])),
      feature_id=input$features,cell_id=parts[[i]]) else
      readers$matrix(features=input$features,cells=parts[[i]])
    if (fault == "repeat_read") readers$matrix(features=input$features,cells=parts[[i]])
    x <- as.matrix(block$values)
    y <- if (params$transform == "relative") sweep(x,2,colSums(x),"/") else x*.25-.5
    features <- block$feature_id; cells <- block$cell_id
    if (fault == "reverse_features") {y<-y[nrow(y):1,,drop=FALSE];features<-rev(features)}
    if (fault == "reverse_cells") {y<-y[,ncol(y):1,drop=FALSE];cells<-rev(cells)}
    if (fault == "foreign_cells") cells[[1]] <- "foreign_cell"
    if (fault == "wrong_shape") y <- y[-1,,drop=FALSE]
    if (fault == "na") y[[1]] <- NA_real_
    if (fault == "nan") y[[1]] <- NaN
    if (fault == "inf") y[[1]] <- Inf
    if (!(fault == "incomplete" && i == length(parts))) {
      if (is.null(handle)) collected[[i]] <- y else handle$write_block(y,features,cells)
      if (fault == "repeat_block") handle$write_block(y,features,cells)
    }
    if (fault == "after_first_block") stop("Fixture failure after a real matrix block write.")
  }
  if (is.null(handle)) writers$write_matrix("matrix",scworkbench::wb_prim_matrix_values(do.call(cbind,collected))) else if (fault == "wrong_layer")
    handle$finish(list(matrix_layer_semantics_v1=scworkbench::wb_matrix_layer_semantics("wrong"))) else handle$finish()
  if (.emit_summary) writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(
    data.frame(feature_count=input$feature_count,cell_count=input$cell_count,
      block_count=length(parts)),table_type="native_matrix_fixture",entity_kind="matrix"))
  invisible(NULL)
}

.matrix_only <- function(readers,writers,params,context)
  .transform_impl(readers,writers,params,context,.emit_summary=FALSE)

.transform <- function(readers,writers,params,context)
  .transform_impl(readers,writers,params,context,.emit_summary=TRUE)
