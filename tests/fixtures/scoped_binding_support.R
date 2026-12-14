source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_pack_support.R" else
  "fixtures/current_pack_support.R", local = TRUE)

.scoped_binding_fixture_library <- function() {
  .current_pack_library("current-producer-space-binding", "scwbProducerSpaceTest")
}

.scoped_binding_case <- function(){
 wb_operation_pack_load('scwbProducerSpaceTest',lib.loc=.scoped_binding_fixture_library())
 root<-tempfile('scoped-input-binding-');b<-wb_init_bundle(root)
 cells<-c('c4','c2','c1','c3');wb_define_cells(b,cells)
 x<-matrix(as.double(1:12),4L,dimnames=list(cells,c('axis3','axis1','axis2')))
 wb_add_space(b,'F',x);wb_add_space(b,'other',x)
 h<-wb_session_run_op(wb_session_new(),b,'producerspacetest::emit',inputs=list(reference_space='F',min_cells=1L))
 list(root=root,bundle=b,h=h,values=x)
}
.scoped_binding_inspect <- function(f,model=wb_ref_run(f$h$run$run_id,'artifact'),
 session=f$h$session,space='F',operation='inspect')
 wb_session_run_op(session,f$bundle,paste0('producerspacetest::',operation),
 inputs=list(artifact=model,reference_space=space,min_cells=1L))
.scoped_binding_close <- function(f,session=f$h$session){
 try(wb_session_discard(session),silent=TRUE);try(wb_close_bundle(f$bundle),silent=TRUE)
 unlink(f$root,recursive=TRUE)
}
