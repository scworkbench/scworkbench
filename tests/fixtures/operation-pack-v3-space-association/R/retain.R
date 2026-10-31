.retain_fit <- function(readers,writers,params,context) {
  space <- readers$space()
  stopifnot(space$kind=="space",ncol(space$values)==2L)
  writers$write_terminal_primitive("loadings",scworkbench::wb_prim_feature_table(
    readers$seed_loadings()$table,table_type="pca_fixture_loadings"))
  writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(
    readers$seed_summary()$table,table_type="pca_fixture_summary",entity_kind="fit"))
  invisible(NULL)
}
