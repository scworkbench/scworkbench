.scale_relation <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(all(is.finite(x$value)))
 writers$write_terminal_primitive('result',scworkbench::wb_prim_relation_family(x$key,x$cell_id,weight=x$weight,value=x$value*params$delta,distance=x$distance))
}
