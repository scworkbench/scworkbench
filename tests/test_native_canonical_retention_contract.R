# Shared publication owns scientific retention; generic provenance must not keep
# another complete primitive, and native SQL must distinguish NA from NaN.
test_native_relation_canonical_retention_contract <- function() {
  root <- tempfile("native-canonical-retention-")
  b <- wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
  wb_define_cells(b, c("c3", "c1", "c2"))
  keys <- c("branch|a", "branch:b", "branch|a")
  cells <- c("c3", "c1", "c1")
  for (aux in list(NULL, rep(NA_real_, 3), c(NaN, NA_real_, Inf))) {
    value <- wb_prim_relation_family(keys, cells, weight = aux,
      value = c(pi, 2^-40, -2), distance = aux)
    run <- wb_new_run("metadata_cell_vector", outputs = list(vector = value))
    promoted <- wb_promote_analysis(b, setNames(list(run), run$run_id),
      run$run_id, outputs = "vector", fail_fast = TRUE)
    id <- promoted$promoted$artifact_id[[1L]]
    stopifnot(identical(wb_art_load(b, id), value))
    owner <- DBI::dbGetQuery(b$con,
      "SELECT provenance_json FROM artifacts WHERE artifact_id=?;", params = list(id))
    fact <- jsonlite::fromJSON(owner$provenance_json[[1L]], simplifyVector = FALSE)
    stopifnot(identical(fact$run_id, run$run_id), identical(fact$output_name, "vector"))
  }
  stopifnot(nrow(DBI::dbReadTable(b$con, "prov_materializations")) == 0L,
    length(list.files(file.path(root, "provenance", "materializations"), recursive = TRUE)) == 0L,
    all(is.na(DBI::dbReadTable(b$con, "prov_run_outputs")$materialization_path)))
  # The missingness flag cannot contradict a finite native value.
  DBI::dbExecute(b$con, paste0("UPDATE artifact_relation_rows SET value_is_nan=1 ",
    "WHERE artifact_id=? AND cell_id='c3';"), params = list(id))
  failed <- tryCatch(wb_art_load(b, id), error = identity)
  stopifnot(inherits(failed, "error"), grepl("contradictory relation missingness", conditionMessage(failed), fixed = TRUE))
  wb_close_bundle(b); b <- NULL
  report <- wb_bundle_validation_report(root, level = "recipient")
  stopifnot(!report$ok, "CANONICAL_OUTPUT_PAYLOAD_UNAVAILABLE" %in% report$diagnostics$code)
  TRUE
}
