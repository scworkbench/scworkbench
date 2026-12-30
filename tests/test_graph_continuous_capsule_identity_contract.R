test_graph_continuous_capsule_identity_contract <- function() {
  root <- tempfile("continuous_capsule_")
  bundle <- wb_init_bundle(root)
  on.exit({wb_close_bundle(bundle); unlink(root, recursive = TRUE)}, add = TRUE)
  cells <- paste0("c", 1:66)
  wb_define_cells(bundle, cells)
  # Cross a streaming batch boundary with adjacent doubles, missing and signed zero.
  values <- c(pi, NA_real_, -0, seq_len(60), 1, 1 + .Machine$double.eps, NA_real_)
  prim <- wb_prim_cell_vector(setNames(values, cells), value_type = "continuous")
  run <- wb_new_run("metadata_cell_vector", list(), list(), list(vector = prim))
  promoted <- wb_promote_analysis(bundle, setNames(list(run), run$run_id),
    head_run_id = run$run_id, outputs = "vector")
  id <- promoted$promoted$artifact_id[[1L]]
  ref <- wb_ref_entity("artifact", id)
  baseline <- wb_entity_certificate(bundle, "artifact", id)
  expected <- scworkbench:::.wb_prov_payload_identity(bundle, prim)$content_sha256
  stopifnot(identical(wb_art_load(bundle, id)$value, prim$value),
    identical(baseline$identity$observed$content_sha256, expected))
  # Exercise the connection policy used for graph-bearing bundles.
  restore <- scworkbench:::.wb_graph_scoped_connection_budget(bundle$con,
    scworkbench:::.wb_graph_effective_budgets(bundle$con))
  on.exit(restore(), add = TRUE, after = FALSE)
  observe <- function() scworkbench:::.wb_capsule_inputs_prepare(bundle, list(pseudotime = ref))
  stopifnot(identical(observe()[[1L]]$content_sha256, expected),
    identical(wb_entity_certificate(bundle, "artifact", id), baseline))
  for (mutation in c("label = '1'", "value_num = 1", "label = '1', value_num = 1",
                     "label = NULL, value_num = NULL")) {
    DBI::dbBegin(bundle$con)
    stopifnot(DBI::dbExecute(bundle$con, paste("UPDATE artifact_labels SET", mutation,
      "WHERE artifact_id = ? AND cell_id = 'c65'"), params = list(id)) == 1L)
    err <- tryCatch(observe(), error = identity)
    DBI::dbRollback(bundle$con)
    stopifnot(inherits(err, "error"), grepl("CAPSULE_INPUT_CORRUPT", conditionMessage(err)))
  }
  script <- tempfile(fileext = ".R")
  report <- tempfile(fileext = ".md")
  on.exit(unlink(c(script, report)), add = TRUE)
  writeLines('writeLines("Synthetic ordering", "report.md")', script)
  writeLines("Synthetic ordering", report)
  capsule <- wb_capsule_register(bundle, "Synthetic ordering",
    inputs = list(pseudotime = ref), script = script,
    outputs = list(report = list(path = report, role = "report", media_type = "text/markdown")),
    purpose = "dataset_specific_reporting", family_hint = "trajectory-review",
    rationale = "Bind the retained scalar ordering for review",
    catalog_review = list(catalog_identity = "scworkbench.operation_catalog",
      catalog_version = as.character(utils::packageVersion("scworkbench")),
      reviewed_at = "2026-12-23T12:00:00Z", decision = "retain_as_capsule"))
  stopifnot(identical(capsule$inputs$entity_id, id), identical(capsule$inputs$content_sha256, expected))
  TRUE
}
