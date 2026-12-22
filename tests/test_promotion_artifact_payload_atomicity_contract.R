test_promotion_artifact_payload_atomicity_contract <- function() {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  root <- tempfile("scwb_promotion_artifact_payload_")
  b <- wb_init_bundle(root, overwrite = TRUE)
  on.exit({
    options(scworkbench.promotion_workspace_publish_hook = NULL)
    try(wb_close_bundle(b), silent = TRUE)
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  cells <- paste0("c", seq_len(3L))
  wb_define_cells(b, cells, metadata = data.frame(
    cell_id = cells, cluster = c("A", "B", "A"), stringsAsFactors = FALSE
  ))
  before_heads <- DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_heads;")$n[1]
  before_commits <- DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_commits;")$n[1]

  make_model_run <- function(tag) {
    model <- wb_prim_model_ref(model_space_id = paste0("synthetic_", tag), in_space_id = "synthetic", engine = "monocle3")
    model$model_obj <- list(tag = tag, payload = seq_len(3L))
    wb_new_run(
      op_name = "fixture_terminal",
      inputs = list(cell_set = "all", parents = character(0), user_inputs = list()),
      params = list(fit_space_id = "synthetic"), outputs = list(model = model)
    )
  }
  model_a <- make_model_run("a")
  model_b <- make_model_run("b")
  vector_result <- wb_session_run_op(
    wb_session_new(), b, "metadata_cell_vector",
    inputs = list(source_column = "cluster", vector_name = "atomicity_labels",
      value_type = "categorical", missing_policy = "error", cell_set = "all",
      min_cells = 1L)
  )
  vector_run <- vector_result$run
  # Direct publication is independent of the session that created this in-memory run.
  invisible(wb_session_discard(vector_result$session))
  runs <- setNames(list(model_a, model_b, vector_run), c(model_a$run_id, model_b$run_id, vector_run$run_id))

  calls <- 0L
  options(scworkbench.promotion_workspace_publish_hook = function(workspace, final_rel) {
    calls <<- calls + 1L
    if (calls == 2L) stop("forced artifact payload publication failure", call. = FALSE)
  })
  failed <- try(wb_promote_analysis(
    b, runs, head_run_id = c(model_a$run_id, model_b$run_id, vector_run$run_id),
    outputs = c("model", "vector")
  ), silent = TRUE)
  stopifnot(inherits(failed, "try-error"), calls == 2L,
    grepl("forced artifact payload publication failure", failed, fixed = TRUE))
  stopifnot(DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM artifacts;")$n[1] == 0L)
  stopifnot(DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM artifact_model_ref;")$n[1] == 0L)
  stopifnot(DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_heads;")$n[1] == before_heads)
  stopifnot(DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_commits;")$n[1] == before_commits)
  artifact_dir <- file.path(root, "artifact_models")
  stopifnot(!dir.exists(artifact_dir) || !length(list.files(artifact_dir, all.files = FALSE, no.. = TRUE)))
  pending_root <- file.path(root, "provenance", ".pending")
  stopifnot(!dir.exists(pending_root) || !length(list.files(pending_root, all.files = FALSE, no.. = TRUE)))

  options(scworkbench.promotion_workspace_publish_hook = NULL)
  success <- wb_promote_analysis(
    b, setNames(list(model_a, vector_run), c(model_a$run_id, vector_run$run_id)),
    head_run_id = c(model_a$run_id, vector_run$run_id), outputs = c("model", "vector")
  )
  model_artifact <- success$promoted[
    as.character(success$promoted$output) == "model" & as.character(success$promoted$status) == "ok",
    "artifact_id"
  ][1]
  row <- DBI::dbGetQuery(b$con, "SELECT model_path FROM artifact_model_ref WHERE artifact_id = ?;", params = list(model_artifact))
  stopifnot(nrow(row) == 1L, startsWith(as.character(row$model_path[1]), "artifact_models/"))
  stopifnot(file.exists(file.path(root, as.character(row$model_path[1]))))
  wb_close_bundle(b)
  b <- wb_open_bundle(root)
  loaded <- wb_art_load(b, as.character(model_artifact), expected_kind = "model_ref")
  stopifnot(identical(as.character(loaded$model_obj$tag), "a"))
  TRUE
}

test_promotion_staged_model_payload_contract <- function() {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  root <- tempfile("scwb_promotion_staged_model_")
  b <- wb_init_bundle(root, overwrite = TRUE)
  stage_session <- NULL
  on.exit({
    options(scworkbench.promotion_workspace_publish_hook = NULL)
    if (!is.null(stage_session)) try(wb_session_discard(stage_session), silent = TRUE)
    try(wb_close_bundle(b), silent = TRUE)
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  cells <- paste0("c", seq_len(3L))
  wb_define_cells(b, cells)

  make_staged_model <- function(tag) {
    staged <- .wb_session_stage_bundle(b, wb_session_new())
    stage_session <<- staged$session
    model_rel <- file.path("artifact_models", paste0("synthetic_", tag, "_scvi"))
    model_dir <- file.path(staged$bundle$dir, model_rel)
    dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(paste0("model=", tag), file.path(model_dir, "model.txt"), useBytes = TRUE)
    model <- wb_prim_model_ref(
      model_space_id = paste0("synthetic_", tag),
      in_space_id = paste0("synthetic_", tag),
      engine = "scvi"
    )
    model$model_type <- "scvi_train"
    model$model_path <- normalizePath(model_dir, winslash = "/", mustWork = TRUE)
    run <- wb_new_run(
      op_name = "fixture_terminal",
      inputs = list(cell_set = "all", parents = character(0), user_inputs = list()),
      params = list(output_space_id = paste0("synthetic_", tag)),
      outputs = list(model = model)
    )
    list(session = staged$session, bundle = staged$bundle, run = run, model_rel = model_rel)
  }

  success_case <- make_staged_model("success")
  promoted <- wb_promote_analysis(
    b,
    setNames(list(success_case$run), success_case$run$run_id),
    head_run_id = success_case$run$run_id,
    outputs = "model",
    staging_bundle = success_case$bundle
  )
  # Publication releases the source even with the private stage still open.
  peer <- wb_session_create(b, tempfile("post-model-promotion-"))
  blocked <- tryCatch(wb_promote_analysis(b, list(success_case$run),
    success_case$run$run_id, staging_bundle = success_case$bundle), error = identity)
  stopifnot(inherits(blocked, "scwb_session_reserved"))
  wb_session_discard(peer)
  model_artifact <- as.character(promoted$promoted$artifact_id[
    as.character(promoted$promoted$output) == "model" &
      as.character(promoted$promoted$status) == "ok"
  ][1])
  stopifnot(nzchar(model_artifact))
  model_row <- DBI::dbGetQuery(
    b$con,
    "SELECT model_path FROM artifact_model_ref WHERE artifact_id = ?;",
    params = list(model_artifact)
  )
  stopifnot(nrow(model_row) == 1L)
  stopifnot(identical(as.character(model_row$model_path[1]), success_case$model_rel))
  stopifnot(file.exists(file.path(root, success_case$model_rel, "model.txt")))
  published_model <- function(snapshot) {
    row <- DBI::dbGetQuery(b$con, paste(
      "SELECT o.artifact_id, o.output_hash, o.content_sha256, m.model_path",
      "FROM prov_run_outputs o JOIN artifact_model_ref m USING (artifact_id)",
      "WHERE o.snapshot_id=? AND o.run_id=? AND o.output_name='model'",
      "AND o.materialization_class='public_artifact' AND o.materialization_path IS NULL"),
      params = list(snapshot, success_case$run$run_id))
    stopifnot(nrow(row) == 1L, identical(row$artifact_id, model_artifact),
      identical(row$model_path, success_case$model_rel), nchar(row$content_sha256) == 64L)
    row
  }
  original <- published_model(promoted$provenance_snapshot_id)

  # Continuing the same session after promoting the model must use the prior
  # durable materialization, not the primitive's now-stale staging path.
  continuation <- wb_new_run(
    op_name = "fixture_terminal",
    inputs = list(
      cell_set = "all",
      parents = success_case$run$run_id,
      user_inputs = list(model = wb_ref_run(success_case$run$run_id, "model"))
    ),
    params = list(output_space_id = "synthetic_success"),
    outputs = list(adoption_summary = wb_prim_obs_table(
      data.frame(status = "continued", stringsAsFactors = FALSE),
      table_type = "fixture_summary"
    ))
  )
  continued <- wb_promote_analysis(
    b,
    setNames(
      list(success_case$run, continuation),
      c(success_case$run$run_id, continuation$run_id)
    ),
    head_run_id = continuation$run_id,
    outputs = "adoption_summary",
    staging_bundle = success_case$bundle
  )
  stopifnot(identical(published_model(continued$provenance_snapshot_id), original))
  stage_session <- wb_session_discard(stage_session)

  wb_close_bundle(b)
  b <- wb_open_bundle(root)
  loaded <- wb_art_load(b, model_artifact, expected_kind = "model_ref")
  stopifnot(dir.exists(loaded$model_path))

  failure_case <- make_staged_model("rollback")
  artifact_n_before <- nrow(wb_art_list(b))
  commit_n_before <- DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_commits;")$n[1]
  options(scworkbench.promotion_workspace_publish_hook = function(workspace, final_rel) {
    stop("forced staged-model publication failure", call. = FALSE)
  })
  failed <- try(wb_promote_analysis(
    b,
    setNames(list(failure_case$run), failure_case$run$run_id),
    head_run_id = failure_case$run$run_id,
    outputs = "model",
    staging_bundle = failure_case$bundle
  ), silent = TRUE)
  options(scworkbench.promotion_workspace_publish_hook = NULL)
  stopifnot(inherits(failed, "try-error"),
    grepl("forced staged-model publication failure", failed, fixed = TRUE))
  stopifnot(nrow(wb_art_list(b)) == artifact_n_before)
  stopifnot(DBI::dbGetQuery(b$con, "SELECT COUNT(*) AS n FROM prov_commits;")$n[1] == commit_n_before)
  stopifnot(!file.exists(file.path(root, failure_case$model_rel)))

  TRUE
}
