.shift_space_path <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(all(is.finite(x$value)))
 writers$write_space_path_family('result',scworkbench::wb_prim_space_path_family(x$space_id,x$path_id,x$point,x$dim,x$value+params$delta))
}
