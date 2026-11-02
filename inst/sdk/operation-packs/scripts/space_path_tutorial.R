# Install the public primitives scaffold as scwbSpacePathPilot/spacepathpilot first.
# Rscript space_path_tutorial.R <new-output-root> <private-pack-library>
.run_space_path_tutorial <- function(root, lib.loc = NULL) {
  library(scworkbench)
  wb_operation_pack_load("scwbSpacePathPilot", lib.loc = lib.loc)
  stopifnot(!file.exists(root)); dir.create(root, recursive = TRUE)
  b <- wb_init_bundle(file.path(root, "bundle")); session <- NULL
  on.exit({if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)}, add = TRUE)
  cells <- c("c4", "c1", "c3", "c2", "c5")
  wb_define_cells(b, cells)
  coordinates <- matrix(as.double(1:12)/8, 4L, 3L,
    dimnames = list(cells[1:4], c("axis3", "axis1", "axis2")))
  wb_add_space(b, "latent", coordinates)
  frame <- wb_entity_certificate(b, "space", "latent")
  negative_zero <- readBin(as.raw(c(rep(0L, 7L), 128L)), "double", n = 1L,
    size = 8L, endian = "little")
  source <- wb_prim_space_path_family(rep("latent", 6L),
    c("b|p", "a", "b|p", "a", "b|p", "a"), c(8L, 3L, 1L, 9L, 8L, 3L),
    c(3L, 1L, 2L, 3L, 1L, 2L), c(negative_zero, 0, pi, 2^-40, 1 + 2^-52, -2^-45),
    meta = list(domain = "registered analytical frame", labels = c("axis3", "axis1", "axis2"), count = 6L))
  first <- wb_session_run_op(wb_session_new(), b, "spacepathpilot::shift_space_path",
    inputs = list(x = source, delta = 2^-40, cell_ids = c("c3", "c4"), min_cells = 1L))
  session <- first$session
  second <- wb_session_run_op(session, b, "spacepathpilot::shift_space_path",
    inputs = list(x = wb_ref_run(first$run$run_id, "result"), delta = -.5,
      cell_ids = c("c4", "c3"), min_cells = 1L))
  session <- second$session
  expected <- function(value) wb_prim_space_path_family(source$space_id, source$path_id,
    source$point, source$dim, value)
  e1 <- expected(c(2^-40, 2^-40, pi + 2^-40, 2^-39, 1 + 2^-52 + 2^-40, 2^-40 - 2^-45))
  e2 <- expected(c(2^-40 - .5, 2^-40 - .5, pi + 2^-40 - .5, 2^-39 - .5,
    .5 + 2^-52 + 2^-40, 2^-40 - 2^-45 - .5))
  stopifnot(identical(first$run$outputs$result, e1, num.eq = FALSE),
    identical(second$run$outputs$result, e2, num.eq = FALSE),
    first$run$inputs$effective_n == 2L, second$run$inputs$effective_n == 2L)
  kept <- wb_session_promote_current(b, session, outputs = list(
    wb_ref_run(first$run$run_id, "result"), wb_ref_run(second$run$run_id, "result")))
  stopifnot(all(kept$promoted$status == "ok"))
  id1 <- kept$promoted$artifact_id[kept$promoted$run_id == first$run$run_id]
  id2 <- kept$promoted$artifact_id[kept$promoted$run_id == second$run$run_id]
  stopifnot(identical(wb_art_load(b, id1), e1, num.eq = FALSE),
    identical(wb_art_load(b, id2), e2, num.eq = FALSE))
  wb_session_discard(session); session <- NULL
  fresh <- wb_session_run_op(wb_session_new(), b, "spacepathpilot::shift_space_path",
    inputs = list(x = wb_ref_artifact(id1, "result"), delta = 2^-20,
      cell_ids = "c1", min_cells = 1L))
  session <- fresh$session
  e3 <- expected(c(2^-40 + 2^-20, 2^-40 + 2^-20, pi + 2^-40 + 2^-20,
    2^-39 + 2^-20, 1 + 2^-52 + 2^-40 + 2^-20, 2^-40 - 2^-45 + 2^-20))
  stopifnot(identical(fresh$run$outputs$result, e3, num.eq = FALSE),
    fresh$run$inputs$effective_n == 1L)
  retained <- wb_session_promote_current(b, session, outputs = "result")
  id3 <- retained$promoted$artifact_id[retained$promoted$run_id == fresh$run$run_id]
  wb_session_discard(session); session <- NULL
  stopifnot(identical(wb_art_load(b, id3), e3, num.eq = FALSE),
    identical(wb_entity_certificate(b, "space", "latent")$identity, frame$identity))
  certificates <- lapply(c(id1, id2, id3), function(id) wb_entity_certificate(b, "artifact", id))
  dag <- wb_prov_bundle_dag(b)
  wb_finalize_recipient_bundle(b); wb_close_bundle(b); b <- NULL
  list(bundle = file.path(root, "bundle"), source = source, coordinates = coordinates, frame = frame,
    expected = setNames(list(e1, e2, e3), c(id1, id2, id3)),
    runs = c(first = first$run$run_id, second = second$run$run_id, fresh = fresh$run$run_id),
    certificates = certificates, dag = dag)
}
args <- commandArgs(TRUE)
space_path_tutorial_result <- .run_space_path_tutorial(
  if (length(args)) args[[1L]] else tempfile("space-path-tutorial-"),
  if (length(args) > 1L) args[[2L]] else NULL)
cat("SPACE_PATH_CURRENT_PUBLIC_REGISTERED_FRAME_STAGED_FRESH_TUTORIAL_PASS\n")
