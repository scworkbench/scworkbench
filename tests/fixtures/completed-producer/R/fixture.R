.emit <- function(readers, writers, params, context) {
  x <- readers$chunks(cells = context$effective_cells)
  values <- t(as.matrix(x$values));values <- values[, seq_len(2L), drop = FALSE]
  colnames(values) <- c("PC1", "PC2")
  space <- writers$write_space("space", scworkbench::wb_prim_space_values(values))
  features <- as.character(x$feature_id)
  stopifnot(length(features) == 2L)
  W <- diag(2L)
  loadings <- data.frame(feature_id = rep(features, 2L), PC = rep(c("PC1", "PC2"), each = 2L),
    component = rep(1:2, each = 2L), loading = as.numeric(W),
    matrix_id = context$input_ids$matrix, space_id = space$allocated_id)
  meta <- list(matrix_id = context$input_ids$matrix, space_id = space$allocated_id)
  writers$write_terminal_primitive("loadings", scworkbench::wb_prim_feature_table(loadings, "pca_loadings", meta = meta))
  writers$write_terminal_primitive("fit_summary", scworkbench::wb_prim_obs_table(
    data.frame(matrix_id = context$input_ids$matrix, space_id = space$allocated_id,
      n_features_input = 2L, n_components = 2L, center = TRUE, scale = FALSE),
    "pca_fit_summary", "generic", meta = meta))
  tree <- writers$open_model_tree("model")
  writeBin(as.raw(1:8), tree$path("model.pt"))
  model <- scworkbench::wb_prim_model_ref(space$allocated_id, space$allocated_id, engine = "scvi")
  model$model_type <- "scvi_train"
  tree$finish(model)
}
.project <- function(readers, writers, params, context) {
  model <- readers$fitted_model()
  x <- readers$chunks(cells = context$effective_cells)
  values <- t(as.matrix(x$values));values <- values[, 1:2, drop = FALSE]
  colnames(values) <- c("PC1", "PC2")
  space <- writers$write_space("space", scworkbench::wb_prim_space_values(values))
  writers$write_terminal_primitive("projection_summary", scworkbench::wb_prim_obs_table(
    data.frame(engine = "scvi", projection_mode = "transform_without_refit", n_latent = 2L,
      output_space_id = space$allocated_id, model_space_id = model$model_source_linkage$paired_fitted_space_id),
    "scvi_project_summary", "generic"))
}
.siblings <- function(readers, writers, params, context) {
  left <- context$inputs$loadings$reference;right <- context$inputs$fit_summary$reference
  stopifnot(left$status %in% c("verified", "verified_staged"), identical(left$status, right$status),
    identical(left$producer_occurrence, right$producer_occurrence),
    identical(left$source_scope_identity, right$source_scope_identity),
    identical(left$output_role, "loadings"), identical(right$output_role, "fit_summary"))
  w <- readers$loadings();s <- readers$fit_summary()
  stopifnot(nrow(w$table) == 4L, s$table$n_components[[1L]] == 2L)
  writers$write_terminal_primitive("result", scworkbench::wb_prim_obs_table(data.frame(value = sum(w$table$loading)), "fixture_result", "generic"))
}
.retained_only <- function(readers, writers, params, context) {
  x <- readers$loadings()
  writers$write_terminal_primitive("result", scworkbench::wb_prim_obs_table(data.frame(value = sum(x$table$loading)), "fixture_result", "generic"))
}
.matrix_copy <- function(readers, writers, params, context) {
  x <- readers$chunks(cells = context$effective_cells)
  writers$write_matrix("matrix", scworkbench::wb_prim_matrix_values(x$values, x$feature_id, x$cell_id))
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(n_cells = length(x$cell_id), n_features = length(x$feature_id)), "fixture_matrix_summary", "generic"))
}
register_operation_pack <- function() scworkbench::wb_operation_pack_register(
  system.file("scworkbench", "operation-pack.json", package = "scwbCompletedProducerFixture"),
  list(`completedfixture::emit` = .emit, `completedfixture::project` = .project,
    `completedfixture::siblings` = .siblings, `completedfixture::retained_only` = .retained_only,
    `completedfixture::matrix_copy` = .matrix_copy))
