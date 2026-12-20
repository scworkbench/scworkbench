# Optional cross-pack regression. Run stage PATH and read PATH in fresh processes.
# Requires scwbClient, scwbRNA and scwbRepresentation.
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
wb <- scwb_open(path,packs=c("scwbRNA","scwbRepresentation"),progress=FALSE)
op <- "scwbrepresentation::pca_fit"
stopifnot(identical(wb_op_interface(op)$inputs$matrix$matrix_contract$layers,"any"))
if (stage) {
  norm <- wb$ops$scwbrna$matrix_log_normalize(matrix="rna",output_matrix_id="logrna")
} else {
  keys <- readRDS(paste0(path,".rds"))
  norm <- wb$reopen(keys)
  twin <- wb$reopen(c(first=keys[["matrix"]],second=keys[["matrix"]]))
  e <- tryCatch(wb$ops$scwbrepresentation$pca_fit(matrix=twin),error=identity)
  stopifnot(inherits(e,"scwb_selection_error"),e$status=="ambiguous")
}
pca <- function(x,id) wb$ops$scwbrepresentation$pca_fit(matrix=x,
  n_components=4L,seed=13L,space_id_out=id)
binding <- function(x) wb$history(x$space)$run$inputs$user_inputs$matrix
inferred <- pca(norm,"inferred")
explicit <- pca(norm$matrix,"explicit")
stopifnot(!is.null(binding(inferred)),identical(binding(inferred),binding(explicit)))
if (stage) {
  saved <- wb$keep(matrix=norm$matrix,summary=norm$summary,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
}
wb$close()
if (!stage) {
  b <- wb_open_bundle(path)
  ref <- wb_ref_entity("matrix","logrna")
  check <- function() wb_client_compatibility(b,op,"matrix",list(m=ref))$status
  stopifnot(check()=="unique",
    wb_client_compatibility(b,"scwbrna::matrix_log_normalize","matrix",list(m=ref))$status=="unknown",
    wb_client_compatibility(b,op,"matrix",list(m=ref,missing=NULL))$status=="unknown")
  for (sql in c("UPDATE matrices SET layer='counts' WHERE matrix_id='logrna'",
    "UPDATE entity_lifecycle SET lifecycle_state='retracted' WHERE entity_kind='matrix' AND entity_id='logrna'",
    "UPDATE prov_run_entity_bindings SET content_hash='different' WHERE entity_kind='matrix' AND entity_id='logrna' AND direction='output'")) {
    DBI::dbBegin(b$con)
    n <- DBI::dbExecute(b$con,sql)
    stopifnot(n==1L,check()=="unknown")
    DBI::dbRollback(b$con)
    stopifnot(check()=="unique")
  }
  wb_close_bundle(b)
}
cat("PASS matrix preflight",args[1],"\n")
