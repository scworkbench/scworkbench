# Optional cross-pack regression. Run stage PATH and read PATH in fresh processes.
# Requires scwbClient, scwbRNA, scwbStatistics and scwbRepresentation.
library(scworkbench)
library(scwbClient)
args <- commandArgs(TRUE)
stopifnot(length(args)==2L, args[1] %in% c("stage","read"))
path <- args[2]
stage <- args[1]=="stage"
if (stage) {
  b <- wb_init_bundle(path)
  ids <- paste0("cell",1:32)
  invisible(wb_define_cells(b,ids))
  set.seed(37)
  m <- matrix(rpois(40*32,4),40,dimnames=list(paste0("G",1:40),ids))
  invisible(wb_attach_matrix(b,"rna",m,feature_type="gene"))
  wb_close_bundle(b)
}
wb <- scwb_open(path,packs=c("scwbRNA","scwbRepresentation","scwbStatistics"),progress=FALSE)
if (stage) {
  hv <- wb$ops$scwbrna$hvg_select(matrix="rna",method="variance",n_features=12L)
} else {
  keys <- readRDS(paste0(path,".rds"))
  hv <- wb$reopen(keys)
}
pca <- function(x,id) wb$ops$scwbrepresentation$pca_fit(matrix="rna",features=x,
  n_components=4L,seed=13L,space_id_out=paste0(args[1],id))
binding <- function(x) wb$history(x$space)$run$inputs$user_inputs$features
auto <- pca(hv,"inferred")
explicit <- pca(hv$selected_features,"explicit")
stopifnot(!is.null(binding(auto)),identical(binding(auto),binding(explicit)))
if (stage) {
  saved <- wb$keep(selected_features=hv$selected_features,summary=hv$fit_summary,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
}
wb$close()
cat("PASS HVG -> PCA", args[1],"\n")
