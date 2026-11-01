.shift_vector <- function(readers,writers,params,context) {
 x<-readers$x();v<-as.numeric(x$value);stopifnot(all(is.finite(v)))
 writers$write_terminal_primitive('result',scworkbench::wb_prim_cell_vector(setNames(v+params$delta,x$cell_id),'continuous'))
}
