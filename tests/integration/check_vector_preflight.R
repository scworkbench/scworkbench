# Optional cross-pack regression, run stage then read PATH in separate processes.
library(scworkbench)
library(scwbClient)
args <- commandArgs(TRUE)
path <- args[2]
stage <- args[1]=="stage"
ids <- paste0("c",1:32,"-",rep(1:2,16))
if (stage) {
  b <- wb_init_bundle(path)
  invisible(wb_define_cells(b,ids))
  set.seed(8)
  m <- matrix(rpois(40*32,3),40,dimnames=list(paste0("g",1:40),ids))
  invisible(wb_attach_matrix(b,"rna",m,feature_type="gene"))
  wb_close_bundle(b)
}
wb <- scwb_open(path,packs=c("scwbStatistics","scwbTrajectory","scwbGenePrograms","scwbRNA"),progress=FALSE)
member <- wb$ops$scwbtrajectory$cell_vector_family_member
assoc <- wb$ops$scwbstatistics$cell_vector_assoc
if (stage) {
  f <- wb$ops$scwbgeneprograms$fixed_feature_mean(matrix="rna",
    features=list(A=paste0("g",1:8),B=paste0("g",11:20)))
  g <- wb$ops$scwbrna$cell_suffix_label(sep="-")
} else {
  keys <- readRDS(paste0(path,".rds"))
  f <- wb$reopen(keys[c("scores","membership")])
  g <- wb$reopen(keys[c("labels","label_table")])
}
# A valid measurement cannot determine the population it should represent.
pair <- f$scores$next_ops("membership_contrast_summary", scope = "active")
i <- match("scwbstatistics::membership_contrast_summary", pair$operation)
stopifnot(!is.na(i), pair$compatibility[i] == "unknown",
          grepl("reference_", pair$accepts[i]), grepl("query_", pair$accepts[i]))
cat("family\n")
chosen <- member(family=f,key="A")
manual <- member(family=f$scores,key="A")
stopifnot(identical(wb$data(chosen$vector),wb$data(manual$vector)))
v <- if(stage) chosen else wb$reopen(keys["vector"])
if (!stage) {
  dup <- wb$reopen(c(a=keys[["vector"]],b=keys[["vector"]]))
  bad <- tryCatch(assoc(vector_cont=dup,vector_group=g),error=identity)
  stopifnot(inherits(bad,"scwb_selection_error"),bad$status=="ambiguous")
}
bad <- tryCatch(assoc(vector_cont=g,vector_group=v),error=identity)
stopifnot(inherits(bad,"scwb_selection_error"), bad$status=="incompatible",!wb$summary()$paused)
cat("association\n")
a <- assoc(vector_cont=v,vector_group=g)
e <- assoc(vector_cont=v$vector,vector_group=g$labels)
input <- function(x) wb$history(x)$run$inputs$user_inputs
stopifnot(identical(input(a$assoc_summary),input(e$assoc_summary)),
          identical(input(chosen$vector),input(manual$vector)))
if (stage) {
  saved <- wb$keep(scores=f$scores,membership=f$membership,labels=g$labels,
                    label_table=g$label_table,vector=v$vector,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
}
wb$close()
cat("PASS vector preflight",args[1],"\n")
