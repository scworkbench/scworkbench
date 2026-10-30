.run <- function(readers,writers,params,context) {
  cap<-context$typed_slice_reads$matrix_chunks
  features<-as.character(cap$features);cells<-as.character(cap$cells)
  if (isTRUE(params$ordinary)) {
    piece<-readers$matrix_chunks(features=features,cells=cells)
    values<-as.matrix(piece$values)*.25-.5
    writers$write_matrix("matrix",structure(list(kind="matrix",values=values,
      dimensions=as.integer(dim(values)),feature_id=features,cell_id=cells,
      storage_profile="matrix_ordinary_v1"),class="wb_primitive"))
  } else {
    h<-writers$open_matrix_fragments("matrix")
    for(parent in h$source_fragments) {
      ids<-cells[seq.int(parent$cell_start,length.out=parent$cell_count)]
      for(part in scworkbench::wb_partition_axis(ids,params$chunk_size)) {
        piece<-readers$matrix_chunks(features=features,cells=part)
        values<-as.matrix(piece$values)
        values<-switch(params$transform,signed=values*.25-.5,
          relative=sweep(values,2,colSums(values),"/"),
          normalize=log1p(sweep(values,2,colSums(values),"/")*params$scale_factor))
        if(isTRUE(params$wrong_axes))piece$feature_id<-rev(piece$feature_id)
        if (!isTRUE(params$incomplete) || !identical(tail(part,1),tail(cells,1)))
          h$write_fragment(parent$ordinal,values,piece$feature_id,piece$cell_id)
      }
    }
    meta<-list(source="generic_sdk_fixture",description="Generic computed matrix")
    if(isTRUE(params$declared))meta$matrix_layer_semantics_v1<-
      scworkbench::wb_matrix_layer_semantics(params$layer)
    h$finish(semantic_metadata=meta)
  }
  writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(
    data.frame(cells=length(cells),features=length(features)),table_type="computed_matrix_fixture"))
  invisible(list(status="ok"))
}
register_operation_pack <- function() {
  path<-system.file("scworkbench","operation-pack.json",package="scwbComputedMatrixFixture")
  manifest<-jsonlite::read_json(path)
  names<-vapply(manifest$operations,`[[`,"","qualified_name")
  scworkbench::wb_operation_pack_register(path,setNames(rep(list(.run),length(names)),names))
}
