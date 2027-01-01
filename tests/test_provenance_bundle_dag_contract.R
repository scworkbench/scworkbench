test_provenance_bundle_dag_contract <- function(bundle_dir) {
  contract_test_activate_core_conformance_pack()
  b <- wb_open_bundle(bundle_dir)
  on.exit(wb_close_bundle(b), add = TRUE)

  r1 <- wb_new_run(
    op_name = "scwbv2reference::feature_table_from_matrix",
    inputs = list(
      cell_set = "all",
      effective_n = 12L,
      parents = character(0),
      user_inputs = list(group_a = "set:a", group_b = "set:b")
    ),
    params = list(min_pct = 0, p_adjust_method = "BH"),
    outputs = list(
      result = wb_prim_feature_table(
        table = data.frame(feature_id = c("g1", "g2"), score = c(1.2, 0.4), stringsAsFactors = FALSE),
        table_type = "synthetic_dag_stage"
      )
    ),
    notes = "synthetic bundle dag stage 1"
  )
  runs1 <- list()
  runs1[[r1$run_id]] <- r1
  p1 <- wb_promote_analysis(
    bundle = b,
    runs = runs1,
    head_run_id = r1$run_id,
    name_prefix = "bundle_dag_stage1",
    created_by = "test",
    fail_fast = TRUE
  )
  a1 <- p1$promoted$artifact_id[as.character(p1$promoted$output) == "result"][1]
  a1 <- as.character(a1)
  stopifnot(nzchar(a1))

  r2 <- wb_new_run(
    op_name = "scwbv2reference::feature_table_from_matrix",
    inputs = list(
      cell_set = "all",
      effective_n = 12L,
      parents = character(0),
      provenance_refs = list(feature_table = wb_ref_artifact(a1, "result")),
      user_inputs = list(feature_table = wb_ref_artifact(a1, "result")),
      symbolic_inputs = list(
        cell_set = "all",
        feature_table = wb_ref_artifact(a1, "result")
      )
    ),
    params = list(top_n = 2L),
    outputs = list(
      result = wb_prim_feature_table(
        table = data.frame(feature_id = c("g1", "g2"), score = c(2.1, 1.4), stringsAsFactors = FALSE),
        table_type = "synthetic_dag_stage"
      )
    ),
    notes = "synthetic bundle dag stage 2"
  )
  runs2 <- list()
  runs2[[r2$run_id]] <- r2
  p2 <- wb_promote_analysis(
    bundle = b,
    runs = runs2,
    head_run_id = r2$run_id,
    name_prefix = "bundle_dag_stage2",
    created_by = "test",
    fail_fast = TRUE
  )
  a2 <- p2$promoted$artifact_id[as.character(p2$promoted$output) == "result"][1]
  a2 <- as.character(a2)
  stopifnot(nzchar(a2))

  dag <- wb_prov_bundle_dag(b)
  stopifnot(is.list(dag), identical(as.character(dag$schema), "scworkbench.provenance.bundle_dag.v2"))
  stopifnot(is.data.frame(dag$nodes), is.data.frame(dag$edges))
  expected_node_cols <- c(
    "id", "node_type", "label", "title", "artifact_id", "run_id", "snapshot_id", "snapshot_ids",
    "artifact_type", "primitive_kind", "op_name", "created_at", "status",
    "lineage_status", "canonical", "superseded"
  )
  expected_edge_cols <- c("from", "to", "edge_type", "label", "binding", "run_id", "snapshot_id", "snapshot_ids", "artifact_id", "semantic_key")
  stopifnot(all(expected_node_cols %in% colnames(dag$nodes)))
  stopifnot(all(expected_edge_cols %in% colnames(dag$edges)))
  stopifnot(any(dag$nodes$id == paste0("artifact:", a1)))
  stopifnot(any(dag$nodes$id == paste0("artifact:", a2)))
  stopifnot(any(dag$nodes$id == paste0("run:", r1$run_id)))
  stopifnot(any(dag$nodes$id == paste0("run:", r2$run_id)))
  stopifnot(any(dag$nodes$node_type == "snapshot"))
  stopifnot(!anyDuplicated(dag$nodes$id), !anyDuplicated(dag$edges$semantic_key))

  edge_key <- paste(dag$edges$from, dag$edges$to, dag$edges$edge_type, sep = "|")
  stopifnot(any(edge_key == paste(paste0("run:", r1$run_id), paste0("artifact:", a1), "PRODUCES", sep = "|")))
  stopifnot(any(edge_key == paste(paste0("artifact:", a1), paste0("run:", r2$run_id), "CONSUMES", sep = "|")))
  stopifnot(any(edge_key == paste(paste0("run:", r2$run_id), paste0("artifact:", a2), "PRODUCES", sep = "|")))
  stopifnot(any(edge_key == paste(paste0("artifact:", a1), paste0("artifact:", a2), "DERIVED_FROM", sep = "|")))

  lin <- wb_prov_artifact_lineage(b, artifact_id = a2, direction = "upstream")
  stopifnot(is.list(lin), is.data.frame(lin$nodes), is.data.frame(lin$edges))
  stopifnot(any(lin$nodes$id == paste0("artifact:", a1)))
  stopifnot(any(lin$nodes$id == paste0("run:", r2$run_id)))
  stopifnot(any(lin$nodes$id == paste0("artifact:", a2)))

  snap <- wb_prov_bundle_dag(b, snapshot_id = p2$provenance_snapshot_id)
  stopifnot(any(snap$nodes$id == paste0("run:", r2$run_id)))
  stopifnot(!any(snap$nodes$id == paste0("run:", r1$run_id)))

  centered <- wb_prov_bundle_dag(b, artifact_id = a1, direction = "downstream", max_depth = 2L)
  stopifnot(any(centered$nodes$id == paste0("artifact:", a1)))
  stopifnot(any(centered$nodes$id == paste0("run:", r2$run_id)))
  stopifnot(any(centered$nodes$id == paste0("artifact:", a2)))

  TRUE
}

test_provenance_staged_named_consumption_contract <- function() {
  path <- tempfile("staged_named_consumption_")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  b <- wb_init_bundle(path)
  ids <- c("a", "b")
  wb_define_cells(b, ids)
  make <- function(x, inputs = list()) wb_new_run(
    op_name = "metadata_cell_vector", inputs = inputs, params = list(),
    outputs = list(vector = wb_prim_cell_vector(
      setNames(x, ids), value_type = "continuous")))
  first <- make(c(1, 2))
  second <- make(c(3, 4))
  ref <- wb_ref_run(first$run_id, "vector")
  other <- wb_ref_run(second$run_id, "vector")
  child <- make(c(4, 6), list(parents = c(first$run_id, second$run_id),
    user_inputs = list(left = ref, repeated = ref, right = other, unused = "vector")))
  runs <- list(first, second, child)
  names(runs) <- vapply(runs, function(x) x$run_id, character(1))
  kept <- wb_promote_analysis(b, runs, names(runs), outputs = "vector",
    selected_by_run = setNames(rep(list("vector"), 3L), names(runs)))
  wb_close_bundle(b)

  b <- wb_open_bundle(path, read_only = TRUE)
  on.exit(wb_close_bundle(b), add = TRUE, after = FALSE)
  dag <- wb_prov_bundle_dag(b, snapshot_id = kept$provenance_snapshot_id)
  labels <- function(parent) {
    id <- kept$promoted$artifact_id[kept$promoted$run_id == parent$run_id]
    stopifnot(length(id) == 1L)
    edges <- dag$edges
    edges$label[edges$from == paste0("artifact:", id) &
      edges$to == paste0("run:", child$run_id) & edges$edge_type == "CONSUMES"]
  }
  stopifnot(setequal(labels(first), c("vector", "inputs$provenance_refs$left",
                                      "inputs$provenance_refs$repeated")),
            setequal(labels(second), c("vector", "inputs$provenance_refs$right")),
            !anyDuplicated(dag$edges$semantic_key))
  TRUE
}

test_provenance_batch_evidence_contract <- function() {
  node <- .wb_prov_bundle_node
  edge <- .wb_prov_bundle_edge
  a <- node("a", "run", label = "run", snapshot_id = "s2", canonical = TRUE)
  b <- node("b", "artifact", snapshot_id = "s1")
  b$snapshot_ids <- "broken"
  c1 <- node("c", "artifact")
  a2 <- node("a", "run", status = "retained", snapshot_id = "s1")
  original <- rbind(c1, a, b, a2)
  stopifnot(identical(.wb_prov_stack(list(c1, a, b, a2)), original))
  # Sorted keys get fresh row numbers before the final node type ordering.
  merged <- a
  merged$status <- "retained"
  merged$snapshot_id <- b$snapshot_id <- NA_character_
  merged$snapshot_ids <- '["s1","s2"]'
  b$snapshot_ids <- '["broken","s1"]'
  expected <- rbind(merged, b, c1)[c(2, 3, 1), ]
  stopifnot(identical(.wb_prov_canonicalize_nodes(original), expected))

  original$label[4] <- "other"
  err <- tryCatch(.wb_prov_canonicalize_nodes(original), error = identity)
  stopifnot(inherits(err, "scworkbench_provenance_composition_error"),
            identical(err$code, "PROVENANCE_NODE_CONFLICT"), identical(err$entity_id, "a"),
            identical(err$field, "label"), identical(err$values, c("run", "other")))
  e <- edge("a", "b", "PRODUCES", run_id = "r1")
  e2 <- e
  e2$run_id <- "r2"
  err <- tryCatch(.wb_prov_canonicalize_edges(rbind(e, e2)), error = identity)
  stopifnot(identical(err$code, "PROVENANCE_EDGE_CONFLICT"),
            identical(err$field, "run_id"), identical(err$values, c("r1", "r2")),
            identical(err$semantic_key, .wb_prov_edge_semantic_key("a", "b", "PRODUCES", NA, NA)))

  # A projected producer appears once, but each binding keeps its own
  # evidence. An ordinary reference inherits the first producer's details.
  bindings <- data.frame(entity_kind = c("matrix", "run", "matrix"),
    entity_id = c("x", "p", "x"), snapshot_id = c("s1", "s2", "s3"),
    relationship_type = "CONSUMES", binding_name = c("one", "two", "three"), run_id = "r")
  source <- list(node = node("materialization:x", "materialization"),
    producer = node("run:p", "run", label = "producer", snapshot_id = "s1"),
    producer_edge = edge("run:p", "materialization:x", "MATERIALIZES"))
  batch <- .wb_prov_binding_batch(.wb_prov_bundle_empty_nodes(), .wb_prov_bundle_empty_edges(),
                                  bindings, list(source, NULL, source))
  inherited <- node("run:p", "run", label = "producer", snapshot_id = "s2")
  expected <- rbind(source$node, source$producer, inherited, source$node)
  stopifnot(identical(batch$nodes, expected),
            identical(batch$edges$label, c(NA, "one", "two", NA, "three")),
            identical(batch$edges$binding, c(NA, "one", NA, NA, "three")))
  invisible(TRUE)
}
