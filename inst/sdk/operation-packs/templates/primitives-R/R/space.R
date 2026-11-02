# Test-only adversarial values exercise core axis/publication admission.
.space_result <- function(x,params,two=FALSE) {
  values<-x$values
  if(two)values<-values[,1:2,drop=FALSE]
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
.shift_2d <- function(readers,writers,params,context) {
  x <- readers$x()
  writers$write_space_2d('result',.space_result(x,params,TRUE))
}
