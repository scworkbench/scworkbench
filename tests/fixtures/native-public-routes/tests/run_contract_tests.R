args<-commandArgs(TRUE)
if(length(args)).libPaths(c(args[[1]],.libPaths()))
library(scworkbench)
package<-'scwbPublicPrimitiveRoutes';before<-wb_list_ops();loadNamespace(package)
stopifnot(identical(before,wb_list_ops()));wb_operation_pack_load(package)
evidence<-Sys.getenv('SCWB_PUBLIC_ROUTE_EVIDENCE',unset='')
if(nzchar(evidence))dir.create(evidence,recursive=TRUE,showWarnings=FALSE)
cells<-c('c3','c1','c2');mat<-matrix(as.double(1:9),3,dimnames=list(cells,c('d3','d1','d2')))
inputs<-list(shift_vector=wb_prim_cell_vector(setNames(c(1,2,3),cells),'continuous'),shift_family=wb_prim_cell_vector_family(rep('k|1',3),cells,c(1,NA_real_,3)),scale_relation=wb_prim_relation_family(rep('k:1',3),cells[c(2,1,3)],weight=c(.3,.2,.5),value=c(4,2,8),distance=c(6,7,8)),shift_2d=wb_prim_space_2d('plot'),shift_path=wb_prim_path_2d_family(c('p|2','p|2','p:1'),c(1L,2L,1L),c(0,2,3),c(3,1,0)),shift_space_path=wb_prim_space_path_family(rep('pca',6),rep('p1',6),rep(1:2,each=3),rep(1:3,2),as.double(0:5)))
assert_output<-function(name,x){
 if(name=='shift_vector')stopifnot(identical(x$cell_id,cells),identical(as.numeric(x$value),c(2,3,4)))
 if(name=='shift_family')stopifnot(identical(x$key,rep('k|1',3)),identical(x$cell_id,cells),identical(x$value,c(2,NA_real_,4)))
 if(name=='scale_relation')stopifnot(identical(x$key,rep('k:1',3)),identical(x$cell_id,cells),identical(x$value,c(2,4,8)),identical(x$weight,c(.2,.3,.5)),identical(x$distance,c(7,6,8)))
 if(name=='shift_2d')stopifnot(identical(unname(x$values),unname(mat[,1:2]+1)),identical(x$cell_id,cells))
 if(name=='shift_path')stopifnot(identical(x$key,c('p|2','p|2','p:1')),identical(x$point,c(1L,2L,1L)),identical(x$x,c(1,3,4)),identical(x$y,c(2,0,-1)))
 if(name=='shift_space_path')stopifnot(identical(x$space_id,rep('pca',6)),identical(x$dim,rep(1L:3L,2)),identical(x$value,as.double(1:6)))
}
cases<-setNames(lapply(names(inputs),function(name)function(){
 root<-if(nzchar(evidence))file.path(evidence,name) else tempfile(paste0('public_',name))
 b<-wb_init_bundle(root);on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
 if(name!='shift_path'){wb_define_cells(b,cells);wb_add_space(b,'pca',mat);wb_add_space(b,'plot',mat[,1:2])}
  r<-wb_operation_pack_sdk_run(b,paste0('publicroutesfixture::',name),list(x=inputs[[name]],delta=1,min_cells=1L));wb_operation_pack_sdk_assert(r)
  assert_output(name,r$result$run$outputs$result)
  child<-wb_session_run_op(r$result$session,b,paste0('publicroutesfixture::',name),inputs=list(x=wb_ref_run(r$result$run$run_id,'result'),delta=if(name=='scale_relation')1 else 0,min_cells=1L))
  assert_output(name,child$run$outputs$result)
  dag<-wb_session_dag(child$session);stopifnot(any(dag$edges$from==paste0('run:',r$result$run$run_id) & dag$edges$to==paste0('run:',child$run$run_id) & dag$edges$edge_type=='input_run_ref'))
  p<-wb_session_promote_current(b,child$session,outputs='result');id<-p$promoted$artifact_id[p$promoted$output=='result'];wb_session_discard(child$session)
  fresh<-wb_operation_pack_sdk_run(b,paste0('publicroutesfixture::',name),list(x=wb_ref_artifact(id,'result'),delta=if(name=='scale_relation')1 else 0,min_cells=1L));wb_operation_pack_sdk_assert(fresh);assert_output(name,fresh$result$run$outputs$result);wb_session_discard(fresh$result$session)
  bad<-inputs[[name]]
  if(name=='shift_vector')bad$cell_id[[2]]<-bad$cell_id[[1]]
  if(name=='shift_family')bad$cell_id[[2]]<-bad$cell_id[[1]]
  if(name=='scale_relation')bad$cell_id[[1]]<-'foreign'
  if(name=='shift_2d')bad<-wb_prim_space_2d('missing')
  if(name=='shift_path')bad$point[[2]]<-bad$point[[1]]
  if(name=='shift_space_path')bad$dim[[1]]<-4L
  rejected<-wb_operation_pack_sdk_run(b,paste0('publicroutesfixture::',name),list(x=bad,delta=1,min_cells=1L));stopifnot(!rejected$ok,rejected$unchanged)
  for(fault in c('before_publication','published')){
   negative<-wb_operation_pack_sdk_run(b,paste0('publicroutesfixture::',name),list(x=inputs[[name]],delta=1,min_cells=1L),fault=fault);stopifnot(!negative$ok,negative$unchanged)
  }
  recipient<-wb_operation_pack_sdk_recipient(b,if(nzchar(evidence))file.path(evidence,paste0('recipient_',name)) else tempfile(paste0('public_recipient_',name)),paste0('publicroutesfixture::',name))
  cat(paste(recipient$evidence,collapse='\n'),'\n')
  TRUE

}),names(inputs))
report<-wb_operation_pack_sdk_cases(cases)
if(length(args)>=2)saveRDS(report,args[[2]])
quit(status=if(report$qualified)0L else 1L)
