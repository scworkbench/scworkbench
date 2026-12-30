test_durable_resumable_sessions_contract <- function() {
  tmp <- tempfile("scwb_durable_session_bundle_")
  root <- tempfile("scwb_durable_session_workspace_")
  b <- wb_init_bundle(tmp, overwrite = TRUE)
  on.exit({ try(wb_close_bundle(b), silent = TRUE); unlink(tmp, recursive = TRUE, force = TRUE); unlink(root, recursive = TRUE, force = TRUE) }, add = TRUE)
  cells <- paste0("c", 1:3)
  wb_define_cells(b, cells)
  wb_attach_metadata(b, data.frame(cell_id = cells, group = c("a", "b", "a"), stringsAsFactors = FALSE))

  s <- wb_session_create(b, root, session_id = "resume_case")
  stopifnot(nrow(wb_session_list(root)) == 1L, dir.exists(s$staging_dir))
  rr <- wb_session_run_op(s, b, "metadata_cell_vector", inputs = list(
    source_column = "group", vector_name = "durable_group", value_type = "categorical",
    missing_policy = "error", overwrite = TRUE, cell_set = "all", min_cells = 1L
  ))
  # Direct publication cannot borrow a durable reservation.
  direct <- tryCatch(wb_promote_analysis(b, rr$session$runs, rr$run$run_id,
    outputs = "vector", staging_bundle = wb_session_view(rr$session)), error = identity)
  stopifnot(inherits(direct, "scwb_session_reserved"))
  # A process replacement has no in-memory connection or run graph; resume
  # reconstructs both from the atomic checkpoint and private stage.
  wb_close_bundle(b); b <- wb_open_bundle(tmp)
  resumed <- wb_session_resume(b, file.path(root, "resume_case"))
  stopifnot(identical(names(resumed$runs), rr$run$run_id), identical(resumed$head_run_id, rr$run$run_id))
  promoted <- wb_session_promote_current(b, resumed, outputs = "vector", created_by = "durable-session-test")
  stopifnot(identical(as.character(promoted$promoted$status[1]), "ok"))

  # A source mutation after a checkpoint is an incompatibility, not a new
  # completed provenance branch.
  changed <- wb_session_create(b, root, session_id = "changed_source")
  wb_close_bundle(wb_session_view(changed))
  other <- wb_session_run_op(wb_session_new(), b, "metadata_cell_vector", inputs = list(
    source_column = "group", vector_name = "source_changed_group", value_type = "categorical",
    missing_policy = "error", overwrite = TRUE, cell_set = "all", min_cells = 1L
  ))
  wb_session_promote_current(b, other$session, outputs = "vector", created_by = "durable-session-test")
  bad <- try(wb_session_resume(b, changed$durable$workspace), silent = TRUE)
  stopifnot(inherits(bad, "try-error"), grepl("DURABLE_SESSION_SOURCE_CHANGED", as.character(bad), fixed = TRUE))
  wb_session_discard(promoted$session)
  wb_session_discard(changed)
  unsafe <- try(wb_session_create(b, root, session_id = "../escaped_session"), silent = TRUE)
  absolute <- try(wb_session_create(b, root, session_id = "/escaped_session"), silent = TRUE)
  stopifnot(inherits(unsafe, "try-error"), inherits(absolute, "try-error"),
            grepl("DURABLE_SESSION_UNSAFE_ID", as.character(unsafe), fixed = TRUE))
  finalized <- wb_session_create(b, root, session_id = "finalized_case")
  finalized <- wb_session_finalize(finalized)
  blocked <- try(wb_session_resume(b, finalized$durable$workspace), silent = TRUE)
  stopifnot(inherits(blocked, "try-error"), grepl("DURABLE_SESSION_FINALIZED", as.character(blocked), fixed = TRUE))
  wb_session_discard(finalized)
  owned <- wb_session_create(b, root, session_id = "ownership_case")
  impostor <- owned; impostor$durable$ownership_token <- "not-the-owner"
  refused <- try(wb_session_discard(impostor), silent = TRUE)
  stopifnot(inherits(refused, "try-error"), grepl("DURABLE_SESSION_OWNERSHIP", as.character(refused), fixed = TRUE), dir.exists(owned$durable$workspace))
  wb_session_discard(owned)
  .test_capsule_append(b, root, promoted$promoted$artifact_id[[1L]])
  TRUE
}

.test_capsule_append <- function(b, root, artifact_id) {
  stopifnot(isTRUE(wb_client_discover(b, include_op_interfaces = FALSE, include_vectors = FALSE,
    include_feature_sets = FALSE)$mutation_capabilities$session_capsule_append))
  script <- file.path(root, "review.R")
  report <- file.path(root, "review.md")
  writeLines("writeLines('Review retained labels.', report)", script)
  source(script, local = TRUE)
  register <- function(name, family = NULL, relationships = list(), session = NULL) wb_capsule_register(
    b, name, inputs = list(group = wb_ref_entity("artifact", artifact_id)), script = script,
    outputs = list(report = list(path = report, role = "report", media_type = "text/markdown")),
    purpose = "dataset_specific_reporting", rationale = "Review retained labels.",
    catalog_review = list(catalog_identity = "scworkbench.operation_catalog",
      catalog_version = "1", reviewed_at = "2026-01-01T12:00:00Z", decision = "retain_as_capsule"),
    family_hint = family, relationships = relationships, session = session)
  run <- function(session, name) wb_session_run_op(session, b, "metadata_cell_vector",
    inputs = list(source_column = "group", vector_name = name, value_type = "categorical",
      missing_policy = "error", overwrite = TRUE, cell_set = "all", min_cells = 1L))$session
  changed <- function(expr) {
    err <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(err, "scworkbench_durable_session_source_changed"))
  }

  # An older decision is part of the checkpoint. A later supersession must
  # preserve its exact binding, just like an unrelated terminal report.
  first <- register("Original", "decision_note")
  s <- run(wb_session_create(b, root), "before_report")
  original <- s$durable$source_identity
  stopifnot(inherits(tryCatch(register("Denied"), error = identity), "scwb_session_reserved"))
  brief <- register("Report", session = s)
  stopifnot(inherits(tryCatch(register("Still denied"), error = identity), "scwb_session_reserved"))
  s <- run(s, "after_report")
  wb_close_bundle(wb_session_view(s))
  revision <- register("Revised", "decision_note",
    list(list(type = "supersedes", capsule_id = first$capsule_id)))
  notices <- capture.output(s <- wb_session_resume(b, s$durable$workspace), type = "message")
  stopifnot(identical(s$durable$source_identity, original),
    any(grepl(first$capsule_id, notices, fixed = TRUE)),
    identical(wb_capsule_inputs(b, first$capsule_id), first$inputs))
  s <- run(s, "after_revision")
  receipt <- wb_session_promote_current(b, s, outputs = "vector")
  registry <- wb_capsules(b)
  stopifnot(all(receipt$promoted$status == "ok"),
    identical(registry$superseded_by[registry$capsule_id == first$capsule_id], revision$capsule_id),
    file.exists(wb_capsule_output_path(b, brief$capsule_id, "report")))
  wb_session_discard(receipt$session)

  # Reject a broken new capsule and an edit to a pre-checkpoint record even
  # if the same table has also gained legitimate new rows.
  s <- wb_session_create(b, root)
  bad <- register("Broken", session = s)
  path <- wb_capsule_output_path(b, bad$capsule_id, "report")
  writeLines("different", path)
  changed(run(s, "invalid_report"))
  stopifnot(file.copy(report, path, overwrite = TRUE))
  DBI::dbExecute(b$con, "UPDATE analysis_capsules SET rationale='altered' WHERE capsule_id=?",
                 params = list(first$capsule_id))
  changed(run(s, "edited_decision"))
  wb_session_discard(s)
  TRUE
}
