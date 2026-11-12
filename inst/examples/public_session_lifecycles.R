# Core-only examples. Every supplied directory must be new and task-owned.
# Each function closes its bundle and discards only its own staging workspaces.
public_memory_session_lifecycle <- function(bundle_dir) {
  library(scworkbench)
  b <- wb_init_bundle(bundle_dir); session <- NULL
  on.exit({
    if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    wb_close_bundle(b)
  }, add = TRUE)
  cells <- paste0("c", seq_len(12L))
  wb_define_cells(b, cells, metadata = data.frame(cell_id = cells, score = seq_len(12L)))
  session <- wb_session_new()
  set <- wb_session_run_op(session, b, "cell_set_derive", inputs = list(
    cell_ids = cells, target_cell_set = "set:staged_all", min_cells = 1L))
  session <- set$session
  vector <- wb_session_run_op(session, b, "metadata_cell_vector", inputs = list(
    source_column = "score", vector_name = "score_vector", value_type = "continuous",
    cell_set = "set:staged_all", min_cells = 1L))
  session <- vector$session
  saved <- wb_session_promote_current(b, session, outputs = list(
    wb_ref_run(set$run$run_id, "manifest"), wb_ref_run(vector$run$run_id, "vector")))
  stopifnot(is.null(saved$session)) # In-memory promotion does not return a session.
  id <- saved$promoted$artifact_id[saved$promoted$run_id == vector$run$run_id &
    saved$promoted$output == "vector"]
  session <- wb_session_discard(session); session <- NULL

  # Start a new chain from the retained artifact, not from discarded run refs.
  selected <- wb_sel_vector(wb_sel_all(b), vector_id = paste0("artifact:", id), min = 7)
  session <- wb_session_new()
  next_run <- wb_session_run_op(session, b, "cell_set_derive", inputs = list(
    cell_ids = as.character(selected), target_cell_set = "set:high_score",
    recipe = wb_recipe(selected), min_cells = 1L))
  session <- next_run$session
  continued <- wb_session_promote_current(b, session, outputs = c("manifest", "rule_table"))
  session <- wb_session_discard(session); session <- NULL
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  list(bundle_dir = bundle_dir, vector_artifact_id = id,
    members = wb_cells(b, "set:high_score"), promoted = saved$promoted,
    continued = continued$promoted)
}

public_durable_session_lifecycle <- function(bundle_dir, workspace_root) {
  library(scworkbench)
  b <- wb_init_bundle(bundle_dir); session <- NULL
  on.exit({
    if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    wb_close_bundle(b)
  }, add = TRUE)
  cells <- paste0("c", seq_len(12L))
  wb_define_cells(b, cells, metadata = data.frame(cell_id = cells, score = seq_len(12L)))
  session <- wb_session_create(b, workspace_root = workspace_root)
  set <- wb_session_run_op(session, b, "cell_set_derive", inputs = list(
    cell_ids = cells, target_cell_set = "set:staged_all", min_cells = 1L))
  session <- set$session
  vector <- wb_session_run_op(session, b, "metadata_cell_vector", inputs = list(
    source_column = "score", vector_name = "score_vector", value_type = "continuous",
    cell_set = "set:staged_all", min_cells = 1L))
  session <- vector$session
  saved <- wb_session_promote_current(b, session, outputs = list(
    wb_ref_run(set$run$run_id, "manifest"), wb_ref_run(vector$run$run_id, "vector")))
  session <- saved$session # REQUIRED for durable promotion: prior handle is stale.
  stopifnot(session$durable$state == "promoted")
  id <- saved$promoted$artifact_id[saved$promoted$run_id == vector$run$run_id &
    saved$promoted$output == "vector"]
  terminal_receipt <- session$durable$promotion_receipt
  # finalize is already a no-op here; cleanup retains complete checkpoints.
  session <- wb_session_finalize(session)
  session <- wb_session_cleanup(session)
  session <- wb_session_discard(session); session <- NULL

  # Promotion is terminal. A fresh durable session sees the committed bundle.
  selected <- wb_sel_vector(wb_sel_all(b), vector_id = paste0("artifact:", id), min = 7)
  session <- wb_session_create(b, workspace_root = workspace_root)
  next_run <- wb_session_run_op(session, b, "cell_set_derive", inputs = list(
    cell_ids = as.character(selected), target_cell_set = "set:high_score",
    recipe = wb_recipe(selected), min_cells = 1L))
  session <- next_run$session
  continued <- wb_session_promote_current(b, session, outputs = c("manifest", "rule_table"))
  session <- continued$session
  session <- wb_session_discard(session); session <- NULL
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  list(bundle_dir = bundle_dir, vector_artifact_id = id,
    members = wb_cells(b, "set:high_score"), terminal_receipt = terminal_receipt,
    promoted = saved$promoted, continued = continued$promoted)
}
