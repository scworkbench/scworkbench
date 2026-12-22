# Synthetic storage fixtures use precomputed outputs and never run a method.
# Source in the individual test scope and restore its registration on exit.
registry <- getFromNamespace(".wb_operation_pack_registry", "scworkbench")
stopifnot(is.null(registry$operations$fixture_terminal))
slots <- list(model = "model_ref", curves = "path_2d_family",
  pseudotime = "cell_vector_family", lineage_weights = "cell_vector_family",
  adoption_summary = "obs_table")
registry$operations$fixture_terminal <- list(definition = list(
  op_name = "fixture_terminal", produces = slots, promotable = names(slots),
  inputs = list(), params = list(), requires = list()))
