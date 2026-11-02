# The analytical path scalar SQL codec preserves signed zero, including beside
# ordinary Inf output. Its flag never changes scientific arithmetic or identity.
test_native_space_path_signed_zero_contract <- function() {
  root <- tempfile("native-space-path-signed-zero-")
  b <- wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b), silent = TRUE); unlink(root, recursive = TRUE)}, add = TRUE)
  wb_define_cells(b, c("c2", "c1"))
  wb_add_space(b, "latent", matrix(as.double(1:6), 2L, 3L,
    dimnames = list(c("c2", "c1"), c("axis3", "axis1", "axis2"))))
  zeros <- readBin(as.raw(c(rep(0L, 7L), 128L, rep(0L, 8L))), "double",
    n = 2L, size = 8L, endian = "little")
  stopifnot(identical(1/zeros, c(-Inf, Inf)))
  value <- wb_prim_space_path_family(rep("latent", 4L), c("b|p", "a", "b|p", "a"),
    c(8L, 3L, 1L, 9L), c(3L, 1L, 2L, 1L), c(zeros, Inf, pi),
    meta = list(domain = "analytical", count = 4L))
  run <- wb_new_run("metadata_cell_vector", outputs = list(vector = value))
  promoted <- wb_promote_analysis(b, setNames(list(run), run$run_id),
    run$run_id, outputs = "vector", fail_fast = TRUE)
  id <- promoted$promoted$artifact_id[[1L]]
  loaded <- wb_art_load(b, id)
  stopifnot(identical(loaded, value, num.eq = FALSE),
    identical(1/loaded$value[1:2], c(-Inf, Inf)), identical(loaded$value[[3L]], Inf))
  native_identity <- getFromNamespace(".wb_prov_payload_identity", "scworkbench")(b, loaded)
  recorded <- DBI::dbGetQuery(b$con,
    "SELECT content_sha256 FROM prov_run_outputs WHERE artifact_id=?;", params = list(id))
  stopifnot(identical(recorded$content_sha256[[1L]], native_identity$content_sha256))
  for (contradiction in c(1, Inf)) {
    DBI::dbBegin(b$con)
    DBI::dbExecute(b$con, "UPDATE artifact_space_path_rows SET value=? WHERE artifact_id=? AND value_is_negative_zero=1;",
      params = list(contradiction, id))
    failed <- tryCatch(wb_art_load(b, id), error = identity)
    DBI::dbRollback(b$con)
    stopifnot(inherits(failed, "error"),
      grepl("contradictory analytical path coordinate flag", conditionMessage(failed), fixed = TRUE),
      identical(wb_art_load(b, id), value, num.eq = FALSE))
  }
  TRUE
}
