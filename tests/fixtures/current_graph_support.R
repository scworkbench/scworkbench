.pg_fixture <- function(code) {
  wb_operation_pack_load('scwbOrdinaryOpenGraphFixture')
  root<-tempfile('promotion_fault_');b<-wb_init_bundle(root);session<-NULL
  old<-options(scworkbench.promotion_transaction_test_hook=NULL)
  on.exit({options(old);if(!is.null(session))try(wb_session_discard(session),silent=TRUE)
    if(DBI::dbIsValid(b$con))try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)},add=TRUE)
  wb_define_cells(b,c('c2','c1'))
  wb_attach_matrix(b,'counts',Matrix::Matrix(matrix(c(1,2,3,4),2L,
    dimnames=list(c('g2','g1'),c('c2','c1'))),sparse=TRUE))
  x<-wb_session_run_op(wb_session_new(),b,'ordinaryopenfixture::graph',
    inputs=list(matrix='counts',cell_set='all',min_cells=1L));session<-x$session
  stage<-attr(x$run$outputs$result,'graph_stage',exact=TRUE)
  .wb_operation_pack_v8_stage_readonly(stage)
  x$bundle<-b;x$stage<-stage;x$root<-root
  code(x)
  TRUE
}
