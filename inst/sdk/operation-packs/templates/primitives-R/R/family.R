.shift_family <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(!any(is.nan(x$value)),all(is.na(x$value)|is.finite(x$value)))
 writers$write_terminal_primitive('result',scworkbench::wb_prim_cell_vector_family(x$key,x$cell_id,x$value+params$delta))
}
