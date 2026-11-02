# Install the public primitives scaffold as scwbRelationPilot/relationpilot first.
# Rscript relation_tutorial.R <new-output-root> <private-pack-library>
.run_relation_tutorial <- function(root, lib.loc = NULL) {
  library(scworkbench)
  wb_operation_pack_load("scwbRelationPilot", lib.loc = lib.loc)
  stopifnot(!file.exists(root)); dir.create(root, recursive = TRUE)
  b <- wb_init_bundle(file.path(root, "bundle")); session <- NULL
  on.exit({if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)}, add = TRUE)
  cells <- c("c4", "c1", "c3", "c2", "c5")
  wb_define_cells(b, cells)
  source <- wb_prim_relation_family(
    c("c3", "c4", "c2", "c1", "c5", "c4", "c3"),
    c("c4", "c1", "c3", "c4", "c2", "c3", "c1"),
    weight = c(NaN, NA_real_, Inf, -Inf, .25, pi, 2^-50),
    value = c(pi, 2^-40, -2, 0, 7, 1 + 2^-52, -.5),
    distance = c(NA_real_, NaN, 2^-40, Inf, -Inf, .75, -2),
    meta = list(domain = "opaque keys and selected cell endpoints"))
  selected <- c("c3", "c4", "c1"); rows <- c(1L, 2L, 3L, 4L, 6L, 7L)
  first <- wb_session_run_op(wb_session_new(), b, "relationpilot::scale_relation",
    inputs = list(x = source, delta = 2, cell_ids = selected, min_cells = 1L))
  session <- first$session
  second <- wb_session_run_op(session, b, "relationpilot::scale_relation",
    inputs = list(x = wb_ref_run(first$run$run_id, "result"), delta = -.5,
      cell_ids = selected, min_cells = 1L))
  session <- second$session
  expected <- function(values) wb_prim_relation_family(source$key[rows], source$cell_id[rows],
    weight = source$weight[rows], value = values, distance = source$distance[rows])
  e1 <- expected(c(2*pi, 2^-39, -4, 0, 2 + 2^-51, -1))
  e2 <- expected(c(-pi, -2^-40, 2, 0, -1 - 2^-52, .5))
  e2$value[[4L]] <- -abs(e2$value[[4L]])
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
  fresh <- wb_session_run_op(wb_session_new(), b, "relationpilot::scale_relation",
    inputs = list(x = wb_ref_artifact(id1, "result"), delta = 2^-20,
      cell_ids = c("c1", "c3"), min_cells = 1L))
  session <- fresh$session
  index <- c(2L, 3L, 5L, 6L)
  e3 <- wb_prim_relation_family(e1$key[index], e1$cell_id[index],
    weight = e1$weight[index], value = c(2^-59, -2^-18, 2^-19 + 2^-71, -2^-20),
    distance = e1$distance[index])
  stopifnot(identical(fresh$run$outputs$result, e3, num.eq = FALSE))
  retained <- wb_session_promote_current(b, session, outputs = "result")
  id3 <- retained$promoted$artifact_id[retained$promoted$run_id == fresh$run$run_id]
  wb_session_discard(session); session <- NULL
  stopifnot(identical(wb_art_load(b, id3), e3, num.eq = FALSE))
  certificates <- lapply(c(id1, id2, id3), function(id) wb_entity_certificate(b, "artifact", id))
  dag <- wb_prov_bundle_dag(b)
  wb_finalize_recipient_bundle(b); wb_close_bundle(b); b <- NULL
  list(bundle = file.path(root, "bundle"), source = source, selected = selected,
    expected = setNames(list(e1, e2, e3), c(id1, id2, id3)),
    runs = c(first = first$run$run_id, second = second$run$run_id, fresh = fresh$run$run_id),
    certificates = certificates, dag = dag)
}
args <- commandArgs(TRUE)
relation_tutorial_result <- .run_relation_tutorial(
  if (length(args)) args[[1L]] else tempfile("relation-tutorial-"),
  if (length(args) > 1L) args[[2L]] else NULL)
cat("RELATION_CURRENT_PUBLIC_SPARSE_STAGED_FRESH_RETAINED_TUTORIAL_PASS\n")
