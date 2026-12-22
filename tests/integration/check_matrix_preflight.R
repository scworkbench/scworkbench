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
op <- "scwbrepresentation::pca_fit"
stopifnot(identical(wb_op_interface(op)$inputs$matrix$matrix_contract$layers,"any"))
if (stage) {
  norm <- wb$ops$scwbrna$matrix_log_normalize(matrix="rna",output_matrix_id="logrna")
} else {
  keys <- readRDS(paste0(path,".rds"))
  norm <- wb$reopen(keys[c("matrix","summary")])
  twin <- wb$reopen(c(first=keys[["matrix"]],second=keys[["matrix"]]))
  e <- tryCatch(wb$ops$scwbrepresentation$pca_fit(matrix=twin),error=identity)
  stopifnot(inherits(e,"scwb_selection_error"),e$status=="ambiguous")
}
# A valid measurement cannot determine the population it should represent.
pair <- norm$matrix$next_ops("membership_contrast_summary", scope = "active")
i <- match("scwbstatistics::membership_contrast_summary", pair$operation)
stopifnot(!is.na(i), pair$compatibility[i] == "unknown",
          grepl("reference_", pair$accepts[i]), grepl("query_", pair$accepts[i]))
ids <- paste0("cell",1:32)
de <- function(x) wb$ops$scwbstatistics$de_wilcox_seurat(matrix=x,
  group_a=ids[1:16],group_b=ids[17:32])
de_binding <- function(x) wb$history(x$de_table)$run$inputs$user_inputs$matrix
declared <- wb_op_interface("scwbrna::matrix_log_normalize")$produces$matrix
stopifnot(identical(declared$measurement,"log1p_relative_counts"))
d <- de_binding(de(norm))
stopifnot(!is.null(d),identical(d,de_binding(de(norm$matrix))))
cat("PASS scientific measurement",args[1],"\n")
pca <- function(x,id) wb$ops$scwbrepresentation$pca_fit(matrix=x,
  n_components=4L,seed=13L,space_id_out=id)
binding <- function(x) wb$history(x$space)$run$inputs$user_inputs$matrix
inferred <- pca(norm,"inferred")
explicit <- pca(norm$matrix,"explicit")
stopifnot(!is.null(binding(inferred)),identical(binding(inferred),binding(explicit)))
if (stage) {
  alias <- wb$ops$scwbrna$matrix_scale_transform(matrix=norm,
    output_matrix_id="alias",output_layer="counts")
  reject <- tryCatch(wb$ops$scwbrna$matrix_log_normalize(matrix=alias,
    output_matrix_id="illegal"),error=identity)
  stopifnot(inherits(reject,"scwb_selection_error"), reject$status=="unknown")
  saved <- wb$keep(matrix=norm$matrix,summary=norm$summary,alias=alias$matrix,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
}
wb$close()
if (!stage) {
  b <- wb_open_bundle(path)
  ref <- wb_ref_entity("matrix","logrna")
  check <- function() wb_client_compatibility(b,op,"matrix",list(m=ref))$status
  stopifnot(check()=="unique",
    wb_client_compatibility(b,"scwbrna::matrix_log_normalize","matrix",list(m=ref))$status=="incompatible",
    wb_client_compatibility(b,op,"matrix",list(m=ref,missing=NULL))$status=="unknown")
  require_measurement <- getFromNamespace(".wb_require_matrix_measurement","scworkbench")
  counts <- list(measurement="counts",feature_types=list("gene"))
  error <- function(id, contract) tryCatch(require_measurement(b,id,contract),error=identity)
  stopifnot(!inherits(error("rna",counts),"error"),
    inherits(error("alias",counts),"error"),inherits(error("logrna",counts),"error"),
    inherits(error("rna",list(measurement="counts",feature_types=list("peak"))),"error"))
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
