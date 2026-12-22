test_operation_pack_mixed_fitted_axes_contract <- function() {
  core <- function(name) getFromNamespace(name, "scworkbench")
  score <- list(name = "score", kind = "cell_vector",
    coverage_policy = "exact_fitted_axis_v1")
  weights <- list(name = "weights", kind = "cell_vector_family",
    coverage_policy = "per_key_source_relative_subset_v1")
  closure <- list("path", "score", "summary", "weights")
  validate <- function(required, terminals = closure) {
    model <- list(name = "model", kind = "model_ref",
      contained_model_sibling_closure_policy = list(source_space_input = "source",
        required_sibling_terminals = terminals, maximum_file_count = 8L,
        maximum_total_bytes = 1024L),
      derived_fitted_axis_policy = list(mode = "source_relative_subset_v1",
        source_space_input = "source", model_output = "model",
        required_siblings = required, maximum_selected_cells = 100L,
        maximum_combined_id_bytes = 1024L, maximum_id_bytes = 64L,
        maximum_family_keys = 4L,
        declaration_discipline = "exactly_once_before_cell_indexed_writes"))
    op <- core(".wb_pack_scientific_roles")(list(qualified_name = "test::fit",
      inputs = list(list(name = "source", kind = "space")),
      outputs = list(model, list(name = "path", kind = "path_2d_family"),
        list(name = "score", kind = "cell_vector"),
        list(name = "summary", kind = "obs_table"),
        list(name = "weights", kind = "cell_vector_family"))))
    inputs <- list(source = op$inputs[[1L]])
    outputs <- stats::setNames(op$outputs, c("model", unlist(closure)))
    core(".wb_operation_pack_v3_phase5_semantic_validate")(op, inputs, outputs, list())
    core(".wb_operation_pack_v3_dfa_semantic_validate")(op, inputs, outputs, "R")
    op
  }
  op <- validate(list(score, weights))
  stopifnot(identical(core(".wb_pack_computed_outputs")(op), c("score", "weights")))
  reject <- function(expr, code = "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID") {
    error <- tryCatch({force(expr); NULL}, error = identity)
    stopifnot(inherits(error, "error"), identical(error$code, code))
  }
  reject(validate(list(score)))
  reject(validate(list(weights, score)))
  reject(validate(list(score, weights, weights)))
  reject(validate(list(score, weights), c(closure, "missing")))
  reject(validate(list(score, weights), closure[-2L]))
  # A non-cell sibling cannot opt into coverage even with its true kind.
  path <- list(name = "path", kind = "path_2d_family", coverage_policy = "exact_fitted_axis_v1")
  reject(validate(list(path, score, weights)))
  reject(validate(list(utils::modifyList(score, list(kind = "cell_vector_family")), weights)))
  reject(validate(list(utils::modifyList(score, list(coverage_policy =
    weights$coverage_policy)), weights)))
  for (name in c("path", "summary")) {
    reject(validate(list(score, weights, utils::modifyList(score, list(name = name)))))
    writes <- stats::setNames(op$outputs, c("model", unlist(closure)))
    writes[[name]] <- NULL
    reject(core(".wb_pack_completion")(NULL, NULL, op, writes, NULL),
      "PRIMITIVE_OUTPUT_INCOMPLETE")
  }
  observe <- core(".wb_operation_pack_v3_dfa_observe_sibling")
  seal <- list(fitted_cell_ids = list("a", "b"))
  reject(observe(core("wb_prim_cell_vector")(c(a = "yes")), score, seal, 4L),
    "PYBENCH_OUTPUT_INVALID")
  reject(observe(list(key = c("k", "k"), cell_id = c("b", "a")), weights,
    seal, 4L), "PYBENCH_OUTPUT_INVALID")
  TRUE
}
