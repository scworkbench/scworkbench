# Test-only adversarial values exercise core axis/publication admission.
.space_result <- function(x,params,two=FALSE) {
  values<-x$values
  if(two) {
    values <- values[,1:2,drop=FALSE]
    colnames(values) <- c("x", "y")
  }
  values<-values+params$delta
  if(params$attack=='nonfinite')values[1,1]<-Inf
  if(params$attack=='wrong_cells')values<-values[rev(seq_len(nrow(values))),,drop=FALSE]
  if(params$attack=='wrong_dims')values<-values[,rev(seq_len(ncol(values))),drop=FALSE]
  out<-if(two)scworkbench::wb_prim_space_2d_values(values) else scworkbench::wb_prim_space_values(values)
  if(params$attack=='source_id')out$space_id<-x$space_id
  out
}
.shift_space <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space('result',.space_result(x,params))
}
.project_2d <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space_2d('result',.space_result(x,params,TRUE))
}
.shift_2d <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space_2d('result',.space_result(x,params,TRUE))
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
.produce_features <- function(readers,writers,params,context) {
 x<-readers$x();x$table$value<-x$table$value+params$delta
 writers$write_terminal_primitive('features',scworkbench::wb_prim_feature_table(x$table,'native_features'))
 writers$write_terminal_primitive('summary',scworkbench::wb_prim_obs_table(data.frame(value=sum(x$table$value)),'native_summary'))
}
.combine_features <- function(readers,writers,params,context) {
 left<-context$inputs$features$reference;right<-context$inputs$summary$reference
 stopifnot(left$status %in% c('verified','verified_staged'),identical(left$status,right$status),
   identical(left$producer_occurrence,right$producer_occurrence),
   identical(left$source_scope_identity,right$source_scope_identity),
   identical(left$output_role,'features'),identical(right$output_role,'summary'))
 x<-readers$features();summary<-readers$summary()
 stopifnot(identical(sum(x$table$value),summary$table$value[[1]]))
 x$table$value<-x$table$value+params$delta*summary$table$value[[1]]
 writers$write_terminal_primitive('result',scworkbench::wb_prim_feature_table(x$table,'native_features'))
}
register_operation_pack <- function() {
 scworkbench::wb_operation_pack_register(system.file('scworkbench','operation-pack.json',package='scwbNativeSpaceStaged'),list(
  `nativespacefixture::query_reference`=.query_reference,`nativespacefixture::query_reference_2d`=.query_reference_2d,
  `nativespacefixture::reference_summary`=.reference_summary,`nativespacefixture::reference_summary_2d`=.reference_summary,
  `nativespacefixture::produce_features`=.produce_features,`nativespacefixture::combine_features`=.combine_features,
  `nativespacefixture::shift_space`=.shift_space,`nativespacefixture::project_2d`=.project_2d,
  `nativespacefixture::shift_2d`=.shift_2d,`nativespacefixture::produce_table`=.produce_table,
  `nativespacefixture::staged_table`=.staged_table,`nativespacefixture::strict_table`=.strict_table))
}
