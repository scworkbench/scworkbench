.engine_owned_closure_fixture <- function(code) {
  root <- tempfile("owned_graph_closure_")
  bundle <- NULL; stages <- list(); undos <- list(); ns <- asNamespace("scworkbench")
  hooks <- options(scworkbench.graph_storage_test_hook = NULL,
    scworkbench.promotion_transaction_test_hook = NULL)
  on.exit(tryCatch({
    for (undo in rev(undos)) {
      unlockBinding(undo$name, ns); assign(undo$name, undo$original, ns); lockBinding(undo$name, ns)
    }
    options(hooks)
    for (stage in stages) try(scworkbench:::.wb_graph_stage_discard(stage), silent = TRUE)
    if (!is.null(bundle)) try(wb_close_bundle(bundle), silent = TRUE)
  }, finally = unlink(root, recursive = TRUE)), add = TRUE)
  bundle <- wb_init_bundle(root)
  wb_define_cells(bundle, c("c2", "c1"))
  x <- new.env(parent = emptyenv()); x$bundle <- bundle
  x$graph <- wb_prim_graph(c("c2","c1"), character(), integer(), integer(), direction_mode = "undirected")
  x$replace <- function(name, replacement) {
    original <- get(name, ns)
    undos[[length(undos)+1L]] <<- list(name = name, original = original)
    unlockBinding(name, ns); assign(name, replacement(original), ns); lockBinding(name, ns)
  }
  x$stage <- function(graph = x$graph) {
    stage <- scworkbench:::.wb_graph_stage_small(graph)
    stages[[length(stages)+1L]] <<- stage
    stage
  }
  x$run <- function(graph = x$graph) wb_new_run("metadata_cell_vector",
    inputs = list(), params = list(), outputs = list(vector = graph))
  x$promote <- function(run) wb_promote_analysis(bundle, setNames(list(run), run$run_id),
    head_run_id = run$run_id, outputs = "vector")
  x$artifact_rows <- function() lapply(c("artifacts", "artifact_graph_meta"),
    function(table) DBI::dbGetQuery(bundle$con, paste0("SELECT * FROM ", table, " ORDER BY rowid;")))
  x$logical_rows <- function() list(artifacts = x$artifact_rows(),
    registry = scworkbench:::.wb_manifest_registry_snapshot(bundle$con))
  x$pending <- function() list(
    bundle_files = sort(list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE)),
    pending_files = sort(list.files(file.path(root, "provenance", ".pending"),
      recursive = TRUE, all.files = TRUE, no.. = TRUE)),
    graph_scratch = sort(list.files(tempdir(),
      pattern = "^scwb_graph_(stage_|tokens_|identity_)", full.names = TRUE)))
  x$policy <- function() list(policy = bundle$con@ref$wb_graph_policy,
    cap = bundle$con@ref$wb_graph_cache_kib,
    cache = DBI::dbGetQuery(bundle$con, "PRAGMA cache_size;")[[1L]][[1L]],
    temp = DBI::dbGetQuery(bundle$con, "PRAGMA temp_store;")[[1L]][[1L]])
  code(x)
  TRUE
}

test_engine_graph_owned_closure_bound_source_freshness_contract <- function() {
  .engine_owned_closure_fixture(function(x) {
    value <- wb_prim_cell_vector(setNames(c("a", "b"), c("c2", "c1")))
    source_run <- x$run(value); source <- x$promote(source_run)$promoted$artifact_id[[1L]]
    snapshot <- DBI::dbGetQuery(x$bundle$con,
      "SELECT h.* FROM prov_heads h JOIN artifacts a ON a.provenance_snapshot_id=h.snapshot_id WHERE a.artifact_id=?;",
      params = list(source))
    snapshot_identity <- scworkbench:::.wb_operation_pack_v3_head_snapshot(snapshot)$source_snapshot_identity
    snapshot_identity$scope <- NULL
    ref <- list(kind = "retained_cell_axis", source_id = source)
    axis <- scworkbench:::.wb_graph_source_axis_hash(x$bundle, ref, "cell", scworkbench:::.wb_graph_budgets())
    binding <- list(binding_id = "bound_cells", axis_kind = "cell", source_ref = ref,
      source_snapshot_identity = snapshot_identity, axis_content_identity = axis$axis_content_identity,
      axis_order_identity = axis$axis_order_identity,
      mapping = list(list(node_id = "c2", axis_id = "c2"), list(node_id = "c1", axis_id = "c1")))
    graph <- wb_prim_graph(x$graph$content$nodes, character(), integer(), integer(), associations = list(binding), direction_mode = "undirected")
    run <- x$run(graph)
    source_rows <- DBI::dbGetQuery(x$bundle$con,
      "SELECT * FROM artifact_labels WHERE artifact_id=? ORDER BY payload_ordinal;", params = list(source))
    original <- source_rows$label[[1L]]
    DBI::dbExecute(x$bundle$con,
      "UPDATE artifact_labels SET label='changed_source' WHERE artifact_id=? AND payload_ordinal=0;", params = list(source))
    before <- x$logical_rows(); pending <- x$pending()
    failure <- tryCatch(x$promote(run), error = identity)
    stopifnot(inherits(failure, "error"), grepl("GRAPH_", conditionMessage(failure), fixed = TRUE),
      identical(before, x$logical_rows()), identical(pending, x$pending()))
    DBI::dbExecute(x$bundle$con,
      "UPDATE artifact_labels SET label=? WHERE artifact_id=? AND payload_ordinal=0;", params = list(original, source))
    stopifnot(identical(source_rows, DBI::dbGetQuery(x$bundle$con,
      "SELECT * FROM artifact_labels WHERE artifact_id=? ORDER BY payload_ordinal;", params = list(source))))
    promoted <- x$promote(run); info <- wb_art_graph_info(x$bundle, promoted$promoted$artifact_id[[1L]])
    expected <- wb_graph_identity(graph)
    stopifnot(identical(info$content_identity, expected$content_identity),
      identical(info$binding_identity, expected$binding_identity),
      identical(info$descriptor_identity, expected$descriptor_identity))
  })
}
