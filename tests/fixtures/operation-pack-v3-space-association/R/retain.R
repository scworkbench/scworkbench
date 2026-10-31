.retain_fit <- function(readers,writers,params,context) {
  invisible(readers$matrix())
  space <- readers$space()
  stopifnot(space$kind=="space",ncol(space$values)==2L)
  writers$write_space("space",structure(list(kind="space",space_id=params$fitted_space_id,values=space$values+params$offset,
    dimensions=space$dimensions,cell_id=space$cell_id,storage_profile="space_dense_v1",
    meta=list()),class="wb_primitive"))
  writers$write_terminal_primitive("loadings",scworkbench::wb_prim_feature_table(
    readers$seed_loadings()$table,table_type="pca_fixture_loadings"))
  writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(
    readers$seed_summary()$table,table_type="pca_fixture_summary",entity_kind="fit"))
  invisible(NULL)
}
