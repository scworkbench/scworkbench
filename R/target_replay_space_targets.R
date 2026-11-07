# Reissue a recorded logical model-paired space name, not an old execution id.
.wb_target_replay_space_targets <- function(plan) {
  result <- list()
  for (i in seq_along(plan$run_order)) {
    rid <- as.character(plan$run_order[[i]])
    operation <- .wb_operation_pack_registry$operations[[as.character(plan$runs$op_name[[i]])]]$definition$current_definition
    if (is.null(operation)) next
    targets <- list()
    for (output in operation$outputs) if (output$kind == "space" && is.null(output$space_id_parameter)) {
      models <- Filter(function(x) identical(x$matrix_trained_contained_model_closure_policy$paired_space_output,
        output$name), operation$outputs)
      .wb_assert(length(models) == 1L && "binding_name" %in% names(plan$durable_outputs),
        "Replay model-paired space requires its recorded output binding.")
      rows <- plan$durable_outputs
      rows <- rows[rows$run_id == rid & rows$entity_kind == "space" & rows$binding_name == output$name, , drop = FALSE]
      ids <- unique(as.character(rows$entity_id))
      .wb_assert(length(ids) == 1L && !is.na(ids) && nzchar(ids),
        "Replay model-paired space target is missing or ambiguous.")
      model_rows <- plan$durable_outputs
      model_rows <- model_rows[model_rows$run_id == rid & model_rows$entity_kind == "model_ref" &
        model_rows$binding_name == models[[1L]]$name, , drop = FALSE]
      model_ids <- unique(as.character(model_rows$entity_id))
      .wb_assert(length(model_ids) == 1L, "Replay model-paired output lacks its exact model binding.")
      parts <- strsplit(model_ids, "|", fixed = TRUE)[[1L]]
      .wb_assert(length(parts) >= 3L && identical(parts[[2L]], ids[[1L]]) &&
        identical(parts[[1L]], models[[1L]]$matrix_trained_contained_model_closure_policy$engine),
        "Replay model and fitted-space logical target bindings disagree.")
      targets[[output$name]] <- ids[[1L]]
    }
    if (length(targets)) result[[rid]] <- list(operation = operation$qualified_name, targets = targets)
  }
  all_targets <- unlist(lapply(result, `[[`, "targets"), use.names = FALSE)
  .wb_assert(!anyDuplicated(all_targets), "Replay internally allocated logical space target has multiple producers.")
  for (id in all_targets) {
    rows <- plan$durable_outputs
    owners <- unique(rows[rows$entity_kind == "space" & rows$entity_id == id,
      c("run_id", "binding_name"), drop = FALSE])
    .wb_assert(nrow(owners) == 1L,
      "Replay internally allocated logical space target conflicts with another output producer.")
  }
  result
}

.wb_target_replay_space_allocate <- function(bundle, operation, output) {
  intent <- bundle$con@ref$wb_target_replay_space_targets
  if (is.null(intent)) return(NULL)
  .wb_assert(identical(intent$operation, operation$qualified_name) &&
    is.null(output$space_id_parameter) && !is.null(intent$targets[[output$name]]),
    "Replay logical space allocation is outside its exact dispatch/output scope.")
  id <- intent$targets[[output$name]]
  .wb_assert(is.character(id) && length(id) == 1L && !is.na(id) && nzchar(id),
    "Replay logical space target is invalid.")
  .wb_operation_pack_assert(!nrow(DBI::dbGetQuery(bundle$con,
    "SELECT 1 FROM spaces WHERE space_id=?;", params = list(id))),
    "PRIMITIVE_OUTPUT_CONFLICT", "Recorded replay logical paired-space target already exists.")
  intent$targets[[output$name]] <- NULL
  bundle$con@ref$wb_target_replay_space_targets <- intent
  id
}
