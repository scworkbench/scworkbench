a<-commandArgs(TRUE);library(scworkbench)
packages<-c('scwbReplacementTest','scwbNativeMatrixFixture','scwbComputedMatrixFixture','scwbNativeSpaceStaged','scwbFitAssociationFixture')
stopifnot(!any(packages %in% loadedNamespaces()),!any(vapply(packages,requireNamespace,logical(1),quietly=TRUE)))
root<-a[[1L]];expected<-readRDS(a[[2L]])
fingerprint<-function(){paths<-sort(list.files(root,recursive=TRUE,all.files=TRUE,no..=TRUE,include.dirs=FALSE))
 list(paths=paths,hashes=unname(vapply(file.path(root,paths),function(f)digest::digest(file=f,algo='sha256'),character(1))))}
before<-fingerprint();b<-wb_open_bundle(root,read_only=TRUE)
for(id in names(expected$values)){
 wanted<-expected$values[[id]]
 if(expected$kind=='matrix')actual<-as.matrix(wb_slice(b,id))else{
  z<-wb_space(b,id);actual<-if(is.data.frame(z))as.matrix(z[,c('x','y'),drop=FALSE])else z
  attr(actual,'scworkbench_payload_read')<-NULL
  intrinsic<-do.call(cbind,lapply(seq_len(ncol(wanted)),function(d)wb_space(b,id,dims=d)))
  attr(intrinsic,'scworkbench_payload_read')<-NULL
  exact<-wanted;colnames(exact)<-expected$labels[[id]]
  stopifnot(identical(intrinsic,exact))
 }
 stopifnot(identical(actual,wanted))
 certificate<-wb_entity_certificate(b,expected$kind,id)
 if(!is.null(expected$lifecycle[[id]]))stopifnot(certificate$lifecycle$state==expected$lifecycle[[id]])
}
validation<-wb_bundle_validation_report(root,'recipient')
wb_close_bundle(b);unchanged<-identical(before,fingerprint());stopifnot(unchanged)
jsonlite::write_json(list(ok=isTRUE(validation$ok),inspection_ok=TRUE,validation_ok=isTRUE(validation$ok),
 pack_unavailable=TRUE,values_axes_exact=TRUE,read_only_fingerprint_unchanged=TRUE,
 validation=validation),a[[3L]],auto_unbox=TRUE,pretty=TRUE,null='null')
if(!isTRUE(validation$ok))print(validation$diagnostics)
stopifnot(validation$ok)
cat('REPLACEMENT_RELOCATED_PACK_UNAVAILABLE_VALUES_AXES_READ_ONLY_PASS\n')
