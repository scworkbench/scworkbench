# Path coordinates use native SQL rows. Byte-sensitive equality and content
# identity must preserve zero signs without changing the scientific value.
test_native_path_signed_zero_contract <- function() {
  root <- tempfile("native-path-signed-zero-")
  b <- wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
  zeros <- readBin(as.raw(c(rep(0L, 7L), 128L, rep(0L, 8L))), "double",
    n = 2L, size = 8L, endian = "little")
  stopifnot(identical(1/zeros, c(-Inf, Inf)))
  value <- wb_prim_path_2d_family(c("b|opaque", "a"), c(8L, 1L), zeros, rev(zeros),
    meta = list(domain = "unscoped", count = 2L))
  run <- wb_new_run("metadata_cell_vector", outputs = list(vector = value))
  promoted <- wb_promote_analysis(b, setNames(list(run), run$run_id),
    run$run_id, outputs = "vector", fail_fast = TRUE)
  id <- promoted$promoted$artifact_id[[1L]]
  loaded <- wb_art_load(b, id)
  stopifnot(identical(loaded, value, num.eq = FALSE),
    identical(1/loaded$x, c(-Inf, Inf)), identical(1/loaded$y, c(Inf, -Inf)))
  native_identity <- getFromNamespace(".wb_prov_payload_identity", "scworkbench")(b, loaded)
  recorded <- DBI::dbGetQuery(b$con,
    "SELECT content_sha256 FROM prov_run_outputs WHERE artifact_id=?;", params = list(id))
  stopifnot(identical(recorded$content_sha256[[1L]], native_identity$content_sha256))
  for (field in c("x", "y")) {
    DBI::dbBegin(b$con)
    DBI::dbExecute(b$con, paste0("UPDATE artifact_curves_2d SET ", field,
      "=1 WHERE artifact_id=? AND ", field, "_is_negative_zero=1;"), params = list(id))
    failed <- tryCatch(wb_art_load(b, id), error = identity)
    DBI::dbRollback(b$con)
    stopifnot(inherits(failed, "error"),
      grepl("contradictory path coordinate flag", conditionMessage(failed), fixed = TRUE),
      identical(wb_art_load(b, id), value, num.eq = FALSE))
  }
  TRUE
}
