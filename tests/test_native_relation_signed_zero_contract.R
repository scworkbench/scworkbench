# R's ordinary numeric equality treats +0 and -0 as equal. This regression uses
# binary64 bytes/reciprocals and native content identity as independent oracles.
test_native_relation_signed_zero_contract <- function() {
  root <- tempfile("native-relation-signed-zero-")
  b <- wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
  wb_define_cells(b, c("c1", "c2"))
  zeros <- readBin(as.raw(c(rep(0L, 7L), 128L, rep(0L, 8L))), "double",
    n = 2L, size = 8L, endian = "little")
  stopifnot(identical(1/zeros, c(-Inf, Inf)))
  value <- wb_prim_relation_family(c("negative", "positive"), c("c1", "c2"),
    weight = zeros, value = zeros, distance = zeros)
  run <- wb_new_run("metadata_cell_vector", outputs = list(vector = value))
  promoted <- wb_promote_analysis(b, setNames(list(run), run$run_id),
    run$run_id, outputs = "vector", fail_fast = TRUE)
  id <- promoted$promoted$artifact_id[[1L]]
  loaded <- wb_art_load(b, id)
  stopifnot(identical(loaded, value, num.eq = FALSE))
  for (field in c("weight", "value", "distance"))
    stopifnot(identical(1/loaded[[field]], c(-Inf, Inf)))
  native_identity <- getFromNamespace(".wb_prov_payload_identity", "scworkbench")(b, loaded)
  recorded <- DBI::dbGetQuery(b$con,
    "SELECT content_sha256,content_identity_scheme FROM prov_run_outputs WHERE artifact_id=?;", params = list(id))
  stopifnot(identical(recorded$content_sha256[[1L]], native_identity$content_sha256),
    identical(recorded$content_identity_scheme[[1L]], native_identity$content_identity_scheme))
  DBI::dbExecute(b$con,
    "UPDATE artifact_relation_rows SET value=1 WHERE artifact_id=? AND relation_key='negative';", params = list(id))
  failed <- tryCatch(wb_art_load(b, id), error = identity)
  stopifnot(inherits(failed, "error"),
    grepl("contradictory relation missingness", conditionMessage(failed), fixed = TRUE))
  TRUE
}
