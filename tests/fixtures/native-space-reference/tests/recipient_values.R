args<-commandArgs(TRUE);library(scworkbench)
stopifnot(!args[[3L]]%in%wb_list_ops(),!'scwbNativeSpaceStaged'%in%loadedNamespaces())
b<-wb_open_bundle(args[[1L]],read_only=TRUE)
expected<-readRDS(args[[2L]])
for(id in names(expected)){
 wanted<-expected[[id]]
 # Individual public dimension reads retain intrinsic2D labels, whereas the
 # plotting-compatible whole2D getter intentionally presents x/y columns.
 actual<-do.call(cbind,lapply(seq_len(ncol(wanted)),function(d)wb_space(b,id,dims=d)))
 stopifnot(identical(as.numeric(actual),as.numeric(wanted)),identical(dim(actual),dim(wanted)),
  identical(dimnames(actual),dimnames(wanted)))
}
wb_close_bundle(b)
cat('PACK_FREE_RELOCATED_SPACE_VALUES_AND_INTRINSIC_AXES_EXACT\n')
