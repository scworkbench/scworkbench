# Install the public primitives scaffold as scwbGraphPilot/graphpilot first.
# Rscript current_graph_tutorial.R <new-output-root> <private-pack-library>
.run_current_graph_tutorial <- function(root, lib.loc = NULL) {
  library(scworkbench)
  wb_operation_pack_load("scwbGraphPilot", lib.loc = lib.loc)
  stopifnot(!file.exists(root)); dir.create(root, recursive = TRUE)
  fixture <- wb_operation_pack_sdk_fixture(file.path(root, "bundle"))
  b <- fixture$bundle; session <- NULL
  on.exit({if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)}, add = TRUE)
  source_frame <- wb_entity_certificate(b, "matrix", "counts")
  seed <- wb_session_run_op(wb_session_new(), b, "graphpilot::matrix_to_topology",
    inputs = list(matrix = "counts", cell_set = "set:sdk_subset", min_cells = 1L))
  session <- seed$session
  transformed <- wb_session_run_op(session, b, "graphpilot::transform_graph",
    inputs = list(source = wb_ref_run(seed$run$run_id, "result")))
  session <- transformed$session
  summary <- wb_session_run_op(session, b, "graphpilot::staged_graph_to_table",
    inputs = list(source = wb_ref_run(transformed$run$run_id, "result")))
  session <- summary$session
  expected_table <- wb_prim_obs_table(data.frame(nodes = "5", stringsAsFactors = FALSE),
    table_type = "graph_summary")
  stopifnot(identical(summary$run$outputs$summary, expected_table),
    nrow(wb_art_list(b)) == 0L,
    identical(fixture$selected, c("cell_2", "cell_1", "cell_3", "cell_7", "cell_4")))
  staged_dag <- wb_session_dag(session)
  kept <- wb_session_promote_current(b, session, outputs = list(
    wb_ref_run(seed$run$run_id, "result"), wb_ref_run(transformed$run$run_id, "result"),
    wb_ref_run(summary$run$run_id, "summary")))
  stopifnot(nrow(kept$promoted) == 3L, all(kept$promoted$status == "ok"))
  runs <- c(seed = seed$run$run_id, transformed = transformed$run$run_id, summary = summary$run$run_id)
  ids <- vapply(runs, function(run) kept$promoted$artifact_id[kept$promoted$run_id == run], character(1))
  wb_session_discard(session); session <- NULL
  components <- c("nodes", "edges", "incidences", "attribute_fields", "attribute_values", "bindings", "binding_mappings")
  records <- lapply(ids[1:2], function(id) stats::setNames(
    lapply(components, function(component) wb_art_graph_slice(b, id, component)), components))
  for (graph in records) stopifnot(
    identical(vapply(graph$nodes, `[[`, character(1), "node_id"), fixture$selected),
    length(graph$edges) == 1L, graph$edges[[1L]]$direction == "undirected",
    graph$edges[[1L]]$kind == "ordinary", length(graph$incidences) == 2L,
    identical(vapply(graph$incidences, `[[`, character(1), "node_id"), fixture$selected[1:2]))
  stopifnot(identical(vapply(records[[2L]]$attribute_values, `[[`, character(1), "value"), paste0("rank", 1:5)),
    identical(wb_art_load(b, ids[[3L]]), expected_table))
  fresh <- wb_session_run_op(wb_session_new(), b, "graphpilot::staged_graph_to_table",
    inputs = list(source = wb_ref_artifact(ids[[2L]], "result")))
  session <- fresh$session
  stopifnot(identical(fresh$run$outputs$summary, expected_table))
  fresh_kept <- wb_session_promote_current(b, session, outputs = "summary")
  fresh_id <- fresh_kept$promoted$artifact_id[fresh_kept$promoted$run_id == fresh$run$run_id]
  wb_session_discard(session); session <- NULL
  stopifnot(nrow(wb_art_list(b)) == 4L, identical(wb_art_load(b, fresh_id), expected_table),
    identical(wb_entity_certificate(b, "matrix", "counts")$identity, source_frame$identity))
  info <- lapply(ids[1:2], function(id) wb_art_graph_info(b, id))
  certificates <- lapply(c(ids, fresh_id), function(id) wb_entity_certificate(b, "artifact", id))
  dag <- wb_prov_bundle_dag(b)
  wb_finalize_recipient_bundle(b); wb_close_bundle(b); b <- NULL
  list(bundle = file.path(root, "bundle"), cells = fixture$selected,
    source_frame = source_frame, graph_ids = ids[1:2], summary_ids = c(ids[[3L]], fresh_id),
    expected_table = expected_table, graph_records = records, graph_info = info,
    runs = c(runs, fresh = fresh$run$run_id), staged_dag = staged_dag,
    certificates = certificates, dag = dag)
}
args <- commandArgs(TRUE)
current_graph_tutorial_result <- .run_current_graph_tutorial(
  if (length(args)) args[[1L]] else tempfile("current-graph-tutorial-"),
  if (length(args) > 1L) args[[2L]] else NULL)
cat("CURRENT_GRAPH_ORIGINAL_TOPOLOGY_STAGED_TRANSFORM_REAL_TABLE_FRESH_RETAINED_PASS\n")
