args<-commandArgs(TRUE)
library(scworkbench)
stopifnot(!requireNamespace('scwbNativeMatrixFixture',quietly=TRUE),
 !'scwbNativeMatrixFixture' %in% loadedNamespaces(),
 !'nativematrixfixture::transform' %in% wb_list_ops())
root<-args[[1]];expected<-readRDS(args[[2]])
fingerprint<-function() {
 paths<-sort(list.files(root,recursive=TRUE,all.files=TRUE,no..=TRUE,include.dirs=FALSE))
 list(paths=paths,sha256=unname(vapply(file.path(root,paths),function(path)
  digest::digest(file=path,algo='sha256'),character(1))))
}
before<-fingerprint()
b<-wb_open_bundle(root,read_only=TRUE)
stopifnot(isTRUE(wb_validate_bundle(root,read_only=TRUE)))
for(id in names(expected)) stopifnot(identical(as.matrix(wb_slice(b,id)),expected[[id]]))
wb_close_bundle(b)
stopifnot(identical(before,fingerprint()))
cat('NATIVE_MATRIX_RECIPIENT_VALUES_AXES_PACK_FREE_READ_ONLY_PASS\n')
