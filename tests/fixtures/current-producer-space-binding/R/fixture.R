.emit <- function(readers,writers,params,context) {
 x<-readers$reference_space()
 for(name in c("artifact","sibling")) writers$write_terminal_primitive(name,
   scworkbench::wb_prim_obs_table(data.frame(rows=nrow(x$values),dims=ncol(x$values),total=sum(x$values)),"producer_space_evidence","generic"))
}
.inspect <- function(readers,writers,params,context) {
 a<-readers$artifact();f<-readers$reference_space();binding<-readers$binding()
 stopifnot(identical(binding$reference_space$status,"current_exact_match"),
   identical(binding$reference_space$dimension_labels,colnames(f$values)),
   identical(binding$consumed_input$content_identity,binding$reference_space$content_identity))
 writers$write_terminal_primitive("observation",scworkbench::wb_prim_obs_table(a$table,"producer_space_binding","generic",meta=list(binding=binding)))
}
.compact <- function(readers,writers,params,context) {
 x<-readers$space();cells<-as.character(context$effective_cells);keys<-c('a','b')
 values<-matrix(as.double(seq_len(2L*length(cells))),2L,dimnames=list(keys,cells))
 if(params$fault=='keys'){keys<-c('a','wrong');rownames(values)<-keys}
 if(params$fault=='cell_order'){cells<-rev(cells);values<-values[,rev(seq_len(ncol(values))),drop=FALSE]}
 if(params$fault=='coverage'){cells<-cells[-1L];values<-values[,-1L,drop=FALSE]}
 if(params$fault=='dimension')values<-values[-1L,,drop=FALSE]
 if(params$fault=='missing')values[1L,1L]<-NA_real_
 writers$write_terminal_primitive('scores',scworkbench::wb_prim_cell_vector_family(keys,cells,values,row_order='key_major'))
 writers$write_terminal_primitive('summary',scworkbench::wb_prim_obs_table(data.frame(n=length(cells)),'computed_family_evidence','generic'))
}
register_operation_pack <- function() scworkbench::wb_operation_pack_register(
 system.file("scworkbench","operation-pack.json",package="scwbProducerSpaceTest"),
 list(`producerspacetest::emit`=.emit,`producerspacetest::inspect`=.inspect,`producerspacetest::wrong_slot`=.inspect,`producerspacetest::compact`=.compact))
