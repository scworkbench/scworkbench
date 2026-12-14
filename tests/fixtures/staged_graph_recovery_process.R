args <- commandArgs(TRUE);stopifnot(length(args)==4L)
mode<-args[[1L]];root<-args[[2L]];lib<-args[[3L]];dll<-args[[4L]]
.libPaths(c(file.path(root,'packs'),lib,.libPaths()));library(scworkbench,lib.loc=lib)
stopifnot(identical(normalizePath(find.package('scworkbench')),normalizePath(file.path(lib,'scworkbench'))),
 identical(digest::digest(file=getLoadedDLLs()[['scworkbench']][['path']],algo='sha256'),dll))
if(mode!='loader')wb_operation_pack_load('scwbOrdinaryOpenGraphFixture') else stopifnot(nrow(wb_operation_packs())==0L)
expected <- wb_graph_identity(wb_prim_graph(list(list(node_id='c2'),list(node_id='c1')),list(),list(),
 node_attributes=list(list(name='rank',type='utf8',nullable=FALSE,values=list('rank1','rank2'))),direction_mode='undirected'))$content_identity
if(mode=='writer') {
 b<-wb_init_bundle(file.path(root,'source.bundle'));wb_define_cells(b,c('c2','c1'))
 wb_attach_matrix(b,'RNA',Matrix::Matrix(matrix(as.double(1:4),2L,dimnames=list(c('g2','g1'),c('c2','c1'))),sparse=TRUE))
 s<-wb_session_create(b,file.path(root,'sessions'),'staged_graph')
 p<-wb_session_run_op(s,b,'ordinaryopenfixture::graph',inputs=list(matrix='RNA',min_cells=1L))
 q<-wb_session_run_op(p$session,b,'ordinaryopenfixture::transform',inputs=list(source=wb_ref_run(p$run$run_id,'result')))
 r<-wb_session_run_op(q$session,b,'ordinaryopenfixture::summary',inputs=list(source=wb_ref_run(q$run$run_id,'result')))
 stopifnot(identical(q$run$outputs$result$content_identity,expected),r$run$outputs$summary$table$nodes=='2')
 stage<-wb_session_view(r$session)
 jsonlite::write_json(list(source=normalizePath(b$dir),stage=normalizePath(stage$dir),
   workspace=r$session$durable$workspace,graph_run=q$run$run_id,
   graph_call=basename(scworkbench:::.wb_pack_call_path(stage,q$run$run_id))),file.path(root,'paths.json'),auto_unbox=TRUE)
 wb_close_bundle(stage);wb_close_bundle(b)
} else {
 p<-jsonlite::read_json(file.path(root,'paths.json'),simplifyVector=FALSE)
 if(mode=='loader') {
   session<-wb_session_open(p$workspace)
   value<-session$runs[[p$graph_run]]$outputs$result
   stopifnot(identical(value$content_identity,expected), nrow(wb_operation_packs())==0L)
   wb_close_bundle(wb_session_view(session))
 } else if(mode=='attacks') {
   b<-wb_open_bundle(p$source)
   parts<-file.path(p$stage,'operation_calls',p$graph_call,'outputs','result','graph.parts.ndjson')
   original<-readBin(parts,'raw',n=file.info(parts)$size)
   pointer<-file.path(p$workspace,'CURRENT.json')
   before<-digest::digest(file=pointer,algo='sha256')
   tryCatch({
     writeBin(charToRaw('{corrupt original staged graph\n'),parts)
     error<-try(wb_session_resume(b,p$workspace),silent=TRUE)
     stopifnot(inherits(error,'try-error'),identical(digest::digest(file=pointer,algo='sha256'),before))
   },finally=writeBin(original,parts))
   restored<-wb_session_resume(b,p$workspace)
   stopifnot(identical(restored$runs[[p$graph_run]]$outputs$result$content_identity,expected))
   wb_close_bundle(wb_session_view(restored));wb_close_bundle(b)
 } else if(mode=='resume') {
   b<-wb_open_bundle(p$source);s<-wb_session_resume(b,p$workspace)
   stopifnot(identical(s$runs[[p$graph_run]]$outputs$result$content_identity,expected))
   r<-wb_session_run_op(s,b,'ordinaryopenfixture::summary',inputs=list(source=wb_ref_run(p$graph_run,'result')))
   stopifnot(r$run$outputs$summary$table$nodes=='2')
   promoted<-wb_session_promote_current(b,r$session,
     outputs=list(wb_ref_run(p$graph_run,'result'),wb_ref_run(r$run$run_id,'summary')))
   id<-promoted$promoted$artifact_id[promoted$promoted$run_id==p$graph_run & promoted$promoted$output=='result']
   stopifnot(identical(vapply(wb_art_graph_slice(b,id,'nodes'),`[[`,character(1),'node_id'),c('c2','c1')))
   wb_session_discard(promoted$session);wb_finalize_recipient_bundle(b);wb_close_bundle(b)
   b<-wb_open_bundle(p$source,read_only=TRUE)
   stopifnot(identical(wb_art_graph_info(b,id)$content_identity,expected));wb_close_bundle(b)
 } else stop('unknown mode')
}
cat('STAGED_GRAPH_PROCESS_OK',mode,'\n')
