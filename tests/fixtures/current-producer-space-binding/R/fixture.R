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
register_operation_pack <- function() scworkbench::wb_operation_pack_register(
 system.file("scworkbench","operation-pack.json",package="scwbProducerSpaceTest"),
 list(`producerspacetest::emit`=.emit,`producerspacetest::inspect`=.inspect,`producerspacetest::wrong_slot`=.inspect))
