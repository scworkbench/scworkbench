.retain_tables <- function(readers, writers, params, context) {
  stopifnot(context$inputs$seed_summary$cell_count == 0L,
    context$inputs$seed_loadings$cell_count == 0L,
    context$inputs$seed_loadings$feature_count == 3L)
  writers$write_terminal_primitive("loadings", scworkbench::wb_prim_feature_table(
    readers$seed_loadings()$table, table_type = "pca_fixture_loadings"))
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    readers$seed_summary()$table, table_type = "pca_fixture_summary", entity_kind = "fit"))
  invisible(NULL)
}
.reconstruct <- function(readers, writers, params, context) {
  a <- context$inputs$loadings$reference
  b <- context$inputs$summary$reference
  stopifnot(a$status == "verified", b$status == "verified",
    identical(a$producer_occurrence, b$producer_occurrence),
    identical(a$source_scope_identity, b$source_scope_identity),
    a$output_role == "loadings", b$output_role == "summary")
  if (!is.null(params$current_space_id)) {
    associations <- a$source_associations
    stopifnot(identical(associations,b$source_associations),length(associations)>0L)
    selected <- Filter(function(x) identical(x$source_id,params$current_space_id),associations)
    stopifnot(length(selected)==1L,selected[[1]]$status=="current",
      identical(selected[[1]]$source_content_identity,selected[[1]]$current_content_identity))
  }
  summary <- readers$summary()$table
  stopifnot(nrow(summary) == 1L, summary$fit_schema == "pca_fixture.v1",
    isTRUE(summary$centered), identical(summary$scaled, FALSE),
    summary$n_features == 3L, summary$n_components == 2L,
    summary$reconstruction_mode == "contrast",
    summary$feature_metric == "unweighted_euclidean",
    summary$loading_orientation == "features_by_components")
  loadings <- readers$loadings()$table
  delta <- readers$delta()$table
  features <- setdiff(names(delta), "comparison_id")
  stopifnot(identical(features, loadings$feature_id),
    !anyDuplicated(features), nrow(loadings) == 3L)
  w <- as.matrix(loadings[, setdiff(names(loadings), "feature_id"), drop = FALSE])
  x <- as.matrix(delta[, features, drop = FALSE])
  stopifnot(all(is.finite(w)), all(is.finite(x)))
  value <- x %*% w %*% t(w)
  out <- data.frame(comparison_id = delta$comparison_id, value, check.names = FALSE)
  names(out) <- c("comparison_id", features)
  writers$write_terminal_primitive("reconstructed", scworkbench::wb_prim_obs_table(
    out, table_type = "pca_fixture_reconstructed", entity_kind = "comparison"))
  invisible(NULL)
}
