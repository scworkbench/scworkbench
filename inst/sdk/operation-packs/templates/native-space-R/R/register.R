.shift_space <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space('result',scworkbench::wb_prim_space_values(x$values+params$delta,x$cell_id))
}
.project_2d <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space_2d('result',scworkbench::wb_prim_space_2d_values(x$values[,1:2,drop=FALSE]+params$delta,x$cell_id))
}
.shift_2d <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space_2d('result',scworkbench::wb_prim_space_2d_values(x$values+params$delta,x$cell_id))
}
.produce_table <- function(readers,writers,params,context) {
  x <- readers$x();x$table$value <- x$table$value+params$delta
  writers$write_terminal_primitive('result',scworkbench::wb_prim_obs_table(x$table,'native_public','group'))
}
.staged_table <- function(readers,writers,params,context) {
  reference <- context$inputs$x$reference
  stopifnot(reference$status %in% c('verified','verified_staged'))
  if(reference$status=='verified_staged') stopifnot(
    is.null(reference$producer_occurrence$source_snapshot_id),
    nzchar(reference$producer_occurrence$source_session_id),
    nzchar(reference$producer_occurrence$source_run_id),
    nzchar(reference$producer_occurrence$transition_id))
  x <- readers$x();x$table$value <- x$table$value+params$delta
  writers$write_terminal_primitive('result',scworkbench::wb_prim_obs_table(x$table,'native_public','group'))
}
.strict_table <- .produce_table
register_operation_pack <- function() {
 scworkbench::wb_operation_pack_register(system.file('scworkbench','operation-pack.json',package='@PACKAGE@'),list(
  `@NAMESPACE@::shift_space`=.shift_space,`@NAMESPACE@::project_2d`=.project_2d,
  `@NAMESPACE@::shift_2d`=.shift_2d,`@NAMESPACE@::produce_table`=.produce_table,
  `@NAMESPACE@::staged_table`=.staged_table,`@NAMESPACE@::strict_table`=.strict_table))
}
