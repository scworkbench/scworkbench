test_typed_table_metadata_contract <- function() {
  old <- options(scworkbench.native_tables=TRUE)
  root <- tempfile("typed_meta_")
  b <- wb_init_bundle(root)
  on.exit({ options(old); wb_close_bundle(b); unlink(root,recursive=TRUE) })
  meta <- list(whole=2, exact=pi, named=c(A="a",B="b"), empty=double(),
    nested=list(one=list(1L), na=NA_real_, flag=FALSE, absent=NULL))
  table <- data.frame(feature_id=c("a","b"), count=1:2)
  hash <- function(p) scworkbench:::.wb_prov_table_content_sha256(p)
  stored <- function(id) scworkbench:::.wb_prov_stored_table_content_sha256(b$con,id)
  for (native in c(TRUE,FALSE)) for (make in list(wb_prim_obs_table,wb_prim_feature_table)) {
    options(scworkbench.native_tables=native)
    p <- make(table,meta=meta)
    h <- hash(p)
    for (change in list(list(whole=2L),list(exact=pi+2*.Machine$double.eps),
                        list(named=unname(meta$named)),list(empty=integer()))) {
      altered <- p
      altered$meta[names(change)] <- change
      stopifnot(!identical(h,hash(altered)))
    }
    run <- wb_new_run("metadata_cell_vector", outputs=list(vector=p))
    out <- wb_promote_analysis(b,setNames(list(run),run$run_id),run$run_id,
      outputs="vector",fail_fast=TRUE)
    id <- out$promoted$artifact_id[[1L]]
    wb_close_bundle(b)
    b <- wb_open_bundle(root)
    loaded <- wb_art_load(b,id)
    stopifnot(identical(meta,loaded$meta),identical(h,hash(loaded)),identical(h,stored(id)))
    DBI::dbExecute(b$con,
      "UPDATE artifact_tables SET meta_json=json_set(meta_json,'$.meta_r_v1',?) WHERE artifact_id=?",
      params=list(scworkbench:::.scwb_metadata_encode(altered$meta),id))
    observed <- try(stored(id),silent=TRUE)
    stopifnot(if (native) inherits(observed,"try-error") else !identical(h,observed))
  }
  TRUE
}
