# Install the public primitives scaffold as scwbPathPilot/pathpilot first.
# Rscript path_2d_tutorial.R <new-output-root> <private-pack-library>
.run_path_2d_tutorial <- function(root, lib.loc = NULL) {
  library(scworkbench)
  wb_operation_pack_load("scwbPathPilot", lib.loc = lib.loc)
  stopifnot(!file.exists(root)); dir.create(root, recursive = TRUE)
  b <- wb_init_bundle(file.path(root, "bundle")); session <- NULL
  on.exit({if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)}, add = TRUE)
  # Owned display paths have no cell universe or inferred space/frame.
  negative_zero <- readBin(as.raw(c(rep(0L, 7L), 128L)), "double", n = 1L,
    size = 8L, endian = "little")
  source <- wb_prim_path_2d_family(c("lineage|b", "a", "lineage|b", "a", "z"),
    c(8L, 3L, 1L, 9L, 0L), c(pi, 2^-40, 0, 1 + 2^-52, -2^-45),
    c(2^-50, negative_zero, -pi, 1 - 2^-52, .75),
    meta = list(domain = "owned unscoped path", labels = c("b", "a"), count = 5L))
  first <- wb_session_run_op(wb_session_new(), b, "pathpilot::shift_path",
    inputs = list(x = source, delta = 0))
  session <- first$session
  second <- wb_session_run_op(session, b, "pathpilot::shift_path",
    inputs = list(x = wb_ref_run(first$run$run_id, "result"), delta = 2^-40))
  session <- second$session
  e1 <- wb_prim_path_2d_family(source$key, source$point,
    c(pi, 2^-40, 0, 1 + 2^-52, -2^-45),
    c(2^-50, negative_zero, -pi, 1 - 2^-52, .75))
  e2 <- wb_prim_path_2d_family(source$key, source$point,
    c(pi + 2^-40, 2^-39, 2^-40, 1 + 2^-52 + 2^-40, -2^-45 + 2^-40),
    c(2^-50 - 2^-40, -2^-40, -pi - 2^-40, 1 - 2^-52 - 2^-40, .75 - 2^-40))
  stopifnot(identical(first$run$outputs$result, e1, num.eq = FALSE),
    identical(second$run$outputs$result, e2, num.eq = FALSE))
  kept <- wb_session_promote_current(b, session, outputs = list(
    wb_ref_run(first$run$run_id, "result"), wb_ref_run(second$run$run_id, "result")))
  stopifnot(all(kept$promoted$status == "ok"))
  id1 <- kept$promoted$artifact_id[kept$promoted$run_id == first$run$run_id]
  id2 <- kept$promoted$artifact_id[kept$promoted$run_id == second$run$run_id]
  stopifnot(identical(wb_art_load(b, id1), e1, num.eq = FALSE),
    identical(wb_art_load(b, id2), e2, num.eq = FALSE))
  wb_session_discard(session); session <- NULL
  fresh <- wb_session_run_op(wb_session_new(), b, "pathpilot::shift_path",
    inputs = list(x = wb_ref_artifact(id1, "result"), delta = 2^-20))
  session <- fresh$session
  e3 <- wb_prim_path_2d_family(source$key, source$point,
    c(pi + 2^-20, 2^-40 + 2^-20, 2^-20, 1 + 2^-52 + 2^-20, -2^-45 + 2^-20),
    c(2^-50 - 2^-20, -2^-20, -pi - 2^-20, 1 - 2^-52 - 2^-20, .75 - 2^-20))
  stopifnot(identical(fresh$run$outputs$result, e3, num.eq = FALSE))
  retained <- wb_session_promote_current(b, session, outputs = "result")
  id3 <- retained$promoted$artifact_id[retained$promoted$run_id == fresh$run$run_id]
  wb_session_discard(session); session <- NULL
  stopifnot(identical(wb_art_load(b, id3), e3, num.eq = FALSE))
  certificates <- lapply(c(id1, id2, id3), function(id) wb_entity_certificate(b, "artifact", id))
  dag <- wb_prov_bundle_dag(b)
  wb_finalize_recipient_bundle(b); wb_close_bundle(b); b <- NULL
  list(bundle = file.path(root, "bundle"), source = source,
    expected = setNames(list(e1, e2, e3), c(id1, id2, id3)),
    runs = c(first = first$run$run_id, second = second$run$run_id, fresh = fresh$run$run_id),
    certificates = certificates, dag = dag)
}
args <- commandArgs(TRUE)
path_2d_tutorial_result <- .run_path_2d_tutorial(
  if (length(args)) args[[1L]] else tempfile("path-2d-tutorial-"),
  if (length(args) > 1L) args[[2L]] else NULL)
cat("PATH_2D_CURRENT_PUBLIC_ORDERED_STAGED_FRESH_RETAINED_TUTORIAL_PASS\n")
