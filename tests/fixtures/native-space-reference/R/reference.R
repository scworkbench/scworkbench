.query_reference <- function(readers,writers,params,context) {
 query<-readers$query()
 if(params$attack=='override')readers$fit(cells=query$cell_id)
 fit<-readers$fit()
 stopifnot(context$inputs$fit$participation=='reference',context$inputs$query$participation=='cell_filter',
   nrow(fit$values)==context$inputs$fit$cell_count,nrow(query$values)==context$inputs$query$cell_count,
   !length(intersect(fit$cell_id,query$cell_id)))
 values<-query$values+params$delta*mean(fit$values)
 writers$write_space('result',scworkbench::wb_prim_space_values(values))
}
.query_reference_2d <- function(readers,writers,params,context) {
 query<-readers$query()
 if(params$attack=='override')readers$fit(cells=query$cell_id)
 fit<-readers$fit()
 stopifnot(context$inputs$fit$participation=='reference',!length(intersect(fit$cell_id,query$cell_id)),
   ncol(fit$values)==2L,ncol(query$values)==2L)
 colnames(query$values) <- c("x", "y")
 writers$write_space_2d('result',scworkbench::wb_prim_space_2d_values(query$values+params$delta*mean(fit$values)))
}
.reference_summary <- function(readers,writers,params,context) {
 .reference_probe$reader<-readers$fit
 fit<-readers$fit()
 stopifnot(context$inputs$fit$participation=='reference',nrow(fit$values)==context$inputs$fit$cell_count)
 writers$write_terminal_primitive('result',scworkbench::wb_prim_obs_table(data.frame(
   rows=nrow(fit$values),dimensions=ncol(fit$values),value=sum(fit$values),average=mean(fit$values),
   first_cell=fit$cell_id[[1L]],dimension_order=paste(colnames(fit$values),collapse=','),stringsAsFactors=FALSE),
   'reference_summary','fit_reference'))
}
# Test-only public fixture probe: the author-held callback must expire.
.reference_probe <- new.env(parent=emptyenv())
probe_expired_reference_reader <- function() .reference_probe$reader()
