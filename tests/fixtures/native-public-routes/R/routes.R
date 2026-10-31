.shift_vector <- function(readers,writers,params,context) {
 x<-readers$x();v<-as.numeric(x$value);stopifnot(all(is.finite(v)))
 writers$write_terminal_primitive('result',scworkbench::wb_prim_cell_vector(setNames(v+params$delta,x$cell_id),'continuous'))
}
.shift_family <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(!any(is.nan(x$value)),all(is.na(x$value)|is.finite(x$value)))
 writers$write_terminal_primitive('result',scworkbench::wb_prim_cell_vector_family(x$key,x$cell_id,x$value+params$delta))
}
.scale_relation <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(all(is.finite(x$value)))
 writers$write_terminal_primitive('result',scworkbench::wb_prim_relation_family(x$key,x$cell_id,weight=x$weight,value=x$value*params$delta,distance=x$distance))
}
.shift_2d <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(is.matrix(x$values),all(is.finite(x$values)))
 x$space_id<-NULL
 x$values<-x$values+params$delta
 writers$write_space_2d('result',x)
}
.shift_path <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(all(is.finite(x$x)),all(is.finite(x$y)))
 writers$write_path_2d_family('result',scworkbench::wb_prim_path_2d_family(x$key,x$point,x$x+params$delta,x$y-params$delta))
}
.shift_space_path <- function(readers,writers,params,context) {
 x<-readers$x();stopifnot(all(is.finite(x$value)))
 writers$write_space_path_family('result',scworkbench::wb_prim_space_path_family(x$space_id,x$path_id,x$point,x$dim,x$value+params$delta))
}
register_operation_pack <- function() {
 scworkbench::wb_operation_pack_register(system.file('scworkbench','operation-pack.json',package='scwbPublicPrimitiveRoutes'),list(
  `publicroutesfixture::shift_vector`=.shift_vector,
  `publicroutesfixture::shift_family`=.shift_family,
  `publicroutesfixture::scale_relation`=.scale_relation,
  `publicroutesfixture::shift_2d`=.shift_2d,
  `publicroutesfixture::shift_path`=.shift_path,
  `publicroutesfixture::shift_space_path`=.shift_space_path))
}
