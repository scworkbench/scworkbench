.shift_path <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(all(is.finite(x$x)),all(is.finite(x$y)))
 writers$write_path_2d_family('result',scworkbench::wb_prim_path_2d_family(x$key,x$point,x$x+params$delta,x$y-params$delta))
}
