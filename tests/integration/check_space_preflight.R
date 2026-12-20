# Optional cross-pack check. Install scwbRepresentation and scwbTrajectory first.
library(scworkbench)
for(pkg in c("scwbRepresentation","scwbTrajectory")) invisible(wb_operation_pack_load(pkg))
main <- function() {
  path <- tempfile()
  on.exit(unlink(path,recursive=TRUE))
  b <- wb_init_bundle(path)
  on.exit(wb_close_bundle(b),add=TRUE,after=FALSE)
  set.seed(37)
  ids <- paste0("cell",1:48)
  wb_define_cells(b,ids)
  wb_attach_matrix(b,"rna",matrix(rpois(40*48,4),40,dimnames=list(paste0("G",1:40),ids)),feature_type="gene")
  s <- wb_session_new()
  run <- function(op, ...) {
    ans <- wb_session_run_op(s,b,paste0("scwbrepresentation::",op),inputs=list(...))
    s <<- ans$session
    n <- names(ans$run$outputs)
    setNames(lapply(n,function(k) wb_ref_run(ans$run$run_id,k)),n)
  }
  check <- function(items,expected,op="scwbrepresentation::knn_neighbors",input="space",session=s) {
    z <- wb_client_compatibility(b,op,input,items,session)
    if (!identical(z$status,expected)) print(z)
    stopifnot(identical(z$status,expected),z$runtime_validation_required)
    z$selected
  }
  fit <- run("pca_fit",matrix="rna",n_components=2L,seed=1L)
  stopifnot(check(fit,"unique")=="space",check(fit,"unique","scwbrepresentation::umap_fit")=="space")
  map <- run("umap_fit",space=fit$space,dims=1:2,n_neighbors=10L,seed=41L)
  inspect <- function(pair) {
    stopifnot(check(pair,"unique")=="latent",
      check(pair,"unique","scwbtrajectory::slingshot","space_2d")=="display")
    check(pair["display"],"incompatible")
    check(c(pair,list(other=NULL)),"unknown")
    check(c(pair,list(other=pair$latent)),"ambiguous")
    check(pair,"unknown","scwbtrajectory::space_path_apply","reference_space")
  }
  pair <- list(latent=fit$space,display=map$space_2d)
  inspect(pair)
  wrong <- s
  wrong$runs[[fit$space$run_id]]$outputs$space$kind <- "space_2d"
  check(pair,"unknown",session=wrong)
  wb_session_promote_current(b,s,outputs=unname(pair))
  wb_close_bundle(b)
  b <- wb_open_bundle(path)
  s <- NULL
  h <- DBI::dbGetQuery(b$con,"SELECT entity_id,binding_name FROM prov_run_entity_bindings WHERE entity_kind='space' AND direction='output'")
  pair <- lapply(c(latent="space",display="space_2d"),function(k) wb_ref_entity("space",h$entity_id[h$binding_name==k]))
  inspect(pair)
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET lifecycle_state='retracted' WHERE entity_kind='space' AND entity_id=?",params=list(pair$latent$entity_id))
  check(pair,"unknown")
  DBI::dbRollback(b$con)
  inspect(pair)
  cat("PASS staged and retained two-dimensional PCA vs display, lineage, ambiguity and lifecycle\n")
}
main()
