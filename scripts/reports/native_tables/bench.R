library(scworkbench)
library(DBI)
internal <- function(s)getFromNamespace(paste0(".wb_",s),"scworkbench")
trial <- function(x,kind,native,replicate){
  root <- tempfile()
  b <- wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)})
  options(scworkbench.native_tables=native)
  pages <- function() dbGetQuery(b$con,"PRAGMA page_count")[[1L]]*dbGetQuery(b$con,"PRAGMA page_size")[[1L]]
  before <- pages()
  p <- if (kind=="obs_table") wb_prim_obs_table(x) else wb_prim_feature_table(x)
  stopifnot(identical(internal("sql_table_native")(p),native))
  digest <- system.time(hash <- internal("prov_table_content_sha256")(p))
  run <- wb_new_run("metadata_cell_vector",outputs=list(vector=p))
  write <- system.time(result <- wb_promote_analysis(b,setNames(list(run),run$run_id),
    head_run_id=run$run_id,outputs="vector"))
  id <- result$promoted$artifact_id[1L]
  size <- pages()-before
  wb_close_bundle(b)
  b <- wb_open_bundle(root)
  read <- system.time(y <- wb_art_load(b,id)$table)
  stopifnot(isTRUE(all.equal(x,y,tolerance=1e-14)))
  verify <- system.time(observed <- internal("prov_stored_table_content_sha256")(b$con,id))
  stopifnot(identical(hash,observed))
  slice <- system.time(z <- wb_art_table_slice(b,id,filters=list(group_id=x$group_id[1]),limit=10L))
  stopifnot(nrow(z)==10L)
  cat(replicate,kind,if(native)"sql" else "json",nrow(x),size,
      digest[3],write[3],read[3],verify[3],slice[3],sep="\t")
  cat("\n")
}
cat("replicate\tkind\tstorage\trows\tpage_growth\tidentity_s\tpublish_s\tload_s\tverify_s\tslice_s\n")
set.seed(35)
for(kind in c("obs_table","feature_table")){
 n <- if(kind=="obs_table")26723L else 11633L
 x <- data.frame(group_id=sprintf("community.%06d",sample.int(21L,n,TRUE)),value=rnorm(n))
 if(kind=="obs_table"){
   x$cell_id <- sprintf("barcode.%012d-%d",seq_len(n),sample.int(4L,n,TRUE))
   x$depth <- sample.int(50000L,n,TRUE)
   x$flag <- sample(c(NA,TRUE,FALSE),n,TRUE)
 } else {
   x$feature_id <- sprintf("feature.%06d",sample.int(32285L,n,TRUE))
   x$pct_a <- runif(n);x$pct_b <- runif(n);x$p <- runif(n)^8;x$p_adj <- pmin(1,x$p*32285)
 }
 for(i in 1:3) for(native in c(i%%2==0,i%%2!=0))trial(x,kind,native,i)
}
