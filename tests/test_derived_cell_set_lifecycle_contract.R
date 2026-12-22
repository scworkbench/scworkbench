test_derived_cell_set_lifecycle_contract <- function() {
  tmp <- tempfile("scwb_derived_cell_set_")
  b <- wb_init_bundle(tmp, overwrite = TRUE)
  on.exit({
    options(scworkbench.registry_replay_hook = NULL)
    try(wb_close_bundle(b), silent = TRUE)
    unlink(tmp, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  cells <- paste0("c", seq_len(8))
  meta <- data.frame(
    cell_id = cells,
    dataset_id = "dataset_1",
    lineage = c("B", "B", "B", "T", "B", "B", "M", "B"),
    phase_score = c(0.1, 0.8, 0.3, 0.7, 0.9, 0.2, 0.5, 0.95),
    stringsAsFactors = FALSE
  )
  wb_define_cells(b, cells, metadata = meta, dataset_id = meta$dataset_id)

  wb_cell_set_replace(
    bundle = b,
    cell_set = "set:exclude_doublets",
    cell_ids = c("c2", "c7"),
    source = "test",
    created_by = "test",
    description = "Synthetic exclusion set"
  )

  score <- c(0.05, 0.40, 0.82, 0.91, 0.76, 0.15, 0.88, 0.93)
  names(score) <- cells
  score_run <- wb_new_run(
    op_name = "metadata_cell_vector",
    inputs = list(cell_set = "all", parents = character(0), provenance_refs = list(), user_inputs = list()),
    params = list(),
    outputs = list(vector = wb_prim_cell_vector(score, value_type = "continuous")),
    notes = "Synthetic derived cell-set numeric vector threshold fixture; no method execution."
  )
  # Issue the retained source certificate through the public promotion boundary.
  # This is a generic storage fixture, not execution of a scientific method.
  score_promotion <- wb_promote_analysis(
    bundle = b,
    runs = stats::setNames(list(score_run), score_run$run_id),
    head_run_id = score_run$run_id,
    outputs = "vector",
    created_by = "test",
    fail_fast = TRUE
  )
  stopifnot(nrow(score_promotion$promoted) == 1L,
    identical(score_promotion$promoted$status, "ok"))
  score_artifact_id <- score_promotion$promoted$artifact_id[[1L]]
  stopifnot(DBI::dbGetQuery(b$con,
    "SELECT COUNT(*) AS n FROM prov_run_outputs WHERE artifact_id = ?;",
    params = list(score_artifact_id))$n[[1L]] == 1L)
  score_ref <- paste0("artifact:", as.character(score_artifact_id))

  b_cells <- wb_sel_meta(b, col = "lineage", values = "B")
  high_score <- wb_sel_vector(b_cells, vector_id = score_ref, min = 0.75)
  excluded_in_high_score <- wb_sel_set(high_score, sets = "set:exclude_doublets")
  derived_cells <- wb_sel_not(excluded_in_high_score, universe = high_score)

  stopifnot(identical(as.character(derived_cells), c("c3", "c5", "c8")))
  stopifnot(!is.null(wb_sel_recipe(derived_cells)))

  res <- wb_cell_set_derive(
    bundle = b,
    cell_set = "set:test_claim_universe",
    cells = derived_cells,
    role = "analysis_universe",
    status = "candidate",
    created_by = "test",
    description = "B lineage high-score universe excluding synthetic doublets"
  )
  stopifnot(is.list(res), is.list(res$outputs))
  declared <- wb_op_interface("cell_set_derive")$produces
  for (output in c("manifest", "rule_table")) {
    types <- vapply(declared[[output]]$columns, `[[`, "", "type")
    stopifnot(identical(types, vapply(res$outputs[[output]]$table, typeof, "")))
  }
  stopifnot(identical(as.character(res$outputs$manifest$table_type), "derived_cell_set_manifest"))
  stopifnot(identical(as.character(res$outputs$rule_table$table_type), "derived_cell_set_rules"))
  stopifnot(identical(as.character(wb_cells(b, cell_set = "set:test_claim_universe")), c("c3", "c5", "c8")))

  recipe_row <- wb_get_cell_set_recipe(b, "set:test_claim_universe")
  stopifnot(nrow(recipe_row) == 1L)
  stopifnot(identical(as.character(recipe_row$role[1]), "analysis_universe"))
  stopifnot(identical(as.character(recipe_row$status[1]), "candidate"))

  manifest <- res$outputs$manifest$table
  stopifnot(nrow(manifest) == 1L)
  stopifnot(identical(as.character(manifest$cell_set[1]), "set:test_claim_universe"))
  stopifnot(identical(as.character(manifest$role[1]), "analysis_universe"))
  stopifnot(identical(as.character(manifest$status[1]), "candidate"))
  stopifnot(identical(as.integer(manifest$n_cells[1]), 3L))
  stopifnot(isTRUE(manifest$recipe_available[1]))
  stopifnot(nzchar(as.character(manifest$recipe_json[1])))

  rules <- res$outputs$rule_table$table
  stopifnot(nrow(rules) >= 4L)
  stopifnot(any(as.character(rules$rule_type) == "wb_sel_meta"))
  stopifnot(any(as.character(rules$rule_type) == "wb_sel_vector"))
  stopifnot(any(as.character(rules$rule_type) == "wb_sel_set"))
  stopifnot(any(as.character(rules$rule_type) == "wb_sel_not"))
  not_rule <- rules[as.character(rules$rule_type) == "wb_sel_not", , drop = FALSE][1, , drop = FALSE]
  stopifnot(identical(as.integer(not_rule$output_n[1]), 3L))
  vec_rule <- rules[as.character(rules$rule_type) == "wb_sel_vector", , drop = FALSE][1, , drop = FALSE]
  stopifnot(identical(as.character(vec_rule$operator[1]), "range"))
  stopifnot(grepl("0.75", as.character(vec_rule$value[1]), fixed = TRUE))

  s <- wb_session_new()
  r_label <- wb_session_run_op(
    session = s,
    bundle = b,
    op_name = "metadata_cell_vector",
    inputs = list(
      source_column = "lineage",
      vector_name = "derived_lineage",
      value_type = "categorical",
      missing_policy = "error",
      cell_set = "set:test_claim_universe",
      min_cells = 1L
    ),
    notes = "downstream op consuming derived set"
  )
  labels <- r_label$run$outputs$vector
  stopifnot(length(labels$cell_id) == 3L)
  stopifnot(setequal(as.character(labels$cell_id), c("c3", "c5", "c8")))

  wb_session_discard(r_label$session)
  r_derive <- wb_session_run_op(
    session = wb_session_new(),
    bundle = b,
    op_name = "cell_set_derive",
    inputs = list(
      cell_set = "set:test_claim_universe",
      min_cells = 1L,
      target_cell_set = "set:test_claim_universe_session",
      role = "analysis_universe",
      status = "candidate",
      created_by = "test",
      description = "Session-level derived cell-set contract fixture"
    ),
    notes = "session-derived cell-set fixture"
  )
  stopifnot(identical(as.character(r_derive$run$outputs$manifest$table_type), "derived_cell_set_manifest"))
  stopifnot(identical(
    as.character(wb_cells(wb_session_view(r_derive$session), cell_set = "set:test_claim_universe_session")),
    c("c3", "c5", "c8")
  ))

  prom <- wb_session_promote_current(
    bundle = b,
    session = r_derive$session,
    name_prefix = "Derived Cell Set Contract",
    created_by = "test",
    fail_fast = TRUE,
    outputs = "manifest"
  )
  manifest_artifact_id <- as.character(prom$promoted$artifact_id[
    as.character(prom$promoted$output) == "manifest"
  ][1])
  stopifnot(nzchar(manifest_artifact_id))
  loaded_manifest <- wb_art_load(b, manifest_artifact_id, expected_kind = "obs_table")
  stopifnot(identical(as.character(loaded_manifest$table_type), "derived_cell_set_manifest"))
  wb_close_bundle(b); b <- wb_open_bundle(tmp)
  stopifnot(identical(
    as.character(wb_cells(b, cell_set = "set:test_claim_universe_session")),
    c("c3", "c5", "c8")
  ))
  promoted_recipe <- wb_get_cell_set_recipe(b, "set:test_claim_universe_session")
  stopifnot(nrow(promoted_recipe) == 1L)
  stopifnot(identical(as.character(promoted_recipe$role[1]), "analysis_universe"))
  stopifnot(identical(as.character(promoted_recipe$status[1]), "candidate"))

  dag <- wb_prov_bundle_dag(b)
  stopifnot(any(
    as.character(dag$edges$artifact_id) == manifest_artifact_id &
      as.character(dag$edges$edge_type) == "MUTATES_REGISTRY" &
      as.character(dag$edges$to) == "cell_set:set:test_claim_universe_session"
  ))

  replay_events <- DBI::dbGetQuery(
    b$con,
    "SELECT registry_type, action FROM prov_registry_mutations WHERE run_id = ? ORDER BY registry_type;",
    params = list(r_derive$run$run_id)
  )
  stopifnot(setequal(as.character(replay_events$registry_type), c("cell_set", "cell_set_recipe")))

  failed_derive <- wb_session_run_op(
    wb_session_new(), b, "cell_set_derive",
    inputs = list(
      cell_set = "set:test_claim_universe",
      min_cells = 1L,
      target_cell_set = "set:test_claim_universe_rollback",
      role = "analysis_universe",
      status = "candidate",
      created_by = "test"
    )
  )
  artifact_n_before <- nrow(wb_art_list(b))
  commit_n_before <- DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_commits;")$n[1]
  replay_calls <- 0L
  options(scworkbench.registry_replay_hook = function(event) {
    replay_calls <<- replay_calls + 1L
    if (replay_calls == 2L) stop("forced cell-set recipe replay failure", call. = FALSE)
  })
  failed_promotion <- try(
    wb_session_promote_current(
      b, failed_derive$session, outputs = "manifest", created_by = "test"
    ),
    silent = TRUE
  )
  options(scworkbench.registry_replay_hook = NULL)
  stopifnot(inherits(failed_promotion, "try-error"), replay_calls == 2L)
  stopifnot(!nrow(DBI::dbGetQuery(
    b$con,
    "SELECT 1 FROM cell_set_membership WHERE cell_set = 'set:test_claim_universe_rollback' LIMIT 1;"
  )))
  stopifnot(!nrow(wb_get_cell_set_recipe(b, "set:test_claim_universe_rollback")))
  stopifnot(nrow(wb_art_list(b)) == artifact_n_before)
  stopifnot(DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_commits;")$n[1] == commit_n_before)

  # A retained score must not become trusted merely because its selector is
  # readable: changing the scientific payload must reject before selection.
  original_score <- wb_art_load(b, score_artifact_id)
  DBI::dbBegin(b$con)
  corrupted_selection <- tryCatch({
    DBI::dbExecute(b$con,
      "UPDATE artifact_labels SET value_num = value_num + 9 WHERE artifact_id = ? AND cell_id = 'c3';",
      params = list(score_artifact_id))
    try(wb_sel_vector(b_cells, vector_id = score_ref, min = 0.75, bundle = b), silent = TRUE)
  }, finally = DBI::dbRollback(b$con))
  stopifnot(inherits(corrupted_selection, "try-error"),
    grepl("GRAPH_SOURCE_PAYLOAD_INVALID", as.character(corrupted_selection), fixed = TRUE),
    identical(wb_art_load(b, score_artifact_id), original_score))

  TRUE
}
