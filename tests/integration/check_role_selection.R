library(scwbClient)
args <- commandArgs(TRUE)
fresh <- args[1]=="read"
path <- args[2]
ids <- paste0("cell", 1:32,"-",rep(1:2,16))
if (!fresh) {
  b <- scworkbench::wb_init_bundle(path)
  invisible(scworkbench::wb_define_cells(b, ids))
  set.seed(12)
  z <- matrix(rnorm(32*4), 32, dimnames=list(ids, NULL))
  invisible(scworkbench::wb_add_space(b, "latent", z))
  invisible(scworkbench::wb_attach_matrix(b, "rna", matrix(rpois(40*32,3),40,dimnames=list(paste0("g",1:40),ids)),feature_type="gene"))
  scworkbench::wb_close_bundle(b)
}
open <- function() scwb_open(path, packs=c("scwbRepresentation","scwbNetworks","scwbStatistics","scwbTrajectory","scwbReferenceMap","scwbLatent","scwbRNA","scwbGenePrograms","scwbATAC"), progress=FALSE)
wb <- open()
nets <- wb$ops$scwbnetworks
graph <- nets$graph_from_neighbors
stopifnot(identical(scworkbench::wb_op_interface("scwbnetworks::graph_communities")$inputs$source$graph_contract,
                    "ordinary_undirected_auto_v1"))
if (!fresh) {
  nn <- wb$ops$scwbrepresentation$knn_neighbors(space="latent",query_cells=ids,
    candidate_cells=ids,k=6L,include_query=TRUE,backend="rann_exact")
  g <- graph(neighbors=nn,k=5L,symmetrize="union",weighting="inverse_distance")
  groups <- nets$graph_communities(source=g,weight_attribute="weight",resolution=1.2,iterations=2L,seed=4L)
  labels <- nets$communities_to_cells(memberships=groups,space="latent")
  samples <- wb$ops$scwbrna$cell_suffix_label(sep="-")
  norm <- wb$ops$scwbrna$matrix_log_normalize(matrix="rna",output_matrix_id="logrna")
} else {
  keys <- readRDS(paste0(path,".rds"))
  labels <- wb$reopen(keys["clusters"])
  samples <- wb$reopen(keys["labels"])
  norm <- wb$reopen(keys["matrix"])
}
mark <- function(x) wb$ops$scwbstatistics$markers_wilcox_seurat(matrix=norm,clusters=x,min_pct=0,min_log2fc=0)
input <- function(x) wb$history(x$markers)$run$inputs$user_inputs$clusters
bad <- tryCatch(mark(samples),error=identity)
stopifnot(inherits(bad,"scwb_selection_error"), bad$status=="unknown",!wb$summary()$paused)
auto <- mark(labels)
direct <- mark(labels$clusters)
stopifnot(!is.null(input(auto)),identical(input(auto),input(direct)))
if (!fresh) {
  saved <- wb$keep(clusters=labels$clusters,labels=samples$labels,matrix=norm$matrix,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
} else {
  duplicate <- wb$reopen(c(first=keys[["clusters"]],second=keys[["clusters"]]))
  bad <- tryCatch(mark(duplicate),error=identity)
  stopifnot(inherits(bad,"scwb_selection_error"),bad$status=="ambiguous")
  unclear <- wb$reopen(keys[c("clusters","labels")])
  bad <- tryCatch(mark(unclear),error=identity)
  stopifnot(inherits(bad,"scwb_selection_error"),bad$status=="unknown",!wb$summary()$paused)
}
wb$close()
cat("PASS vector roles",args[1],"\n")
