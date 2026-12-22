test_trajectory_family_helpers_contract <- function(bundle_dir) {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  b <- wb_open_bundle(bundle_dir)
  on.exit(wb_close_bundle(b), add = TRUE)

  cells <- tryCatch(wb_cells(b, cell_set = "set:usecase1_btraj_early"), error = function(e) character(0))
  if (length(cells) < 200) cells <- wb_cells(b, cell_set = "core")
  stopifnot(length(cells) >= 100)
  cell_ids <- as.character(head(cells, 500))

  # Generic run/artifact family inspection must not depend on a method pack.
  pt <- wb_prim_cell_vector_family(rep("L1", length(cell_ids)), cell_ids,
    seq(0, 1, length.out = length(cell_ids)), value_type = "continuous")
  curve <- wb_prim_path_2d_family(rep("L1", 3L), 1:3,
    c(0, 1, 2), c(0, .5, 1))
  fit_run <- wb_new_run("fixture_terminal",
    inputs = list(cell_set = "all", effective_n = length(cell_ids),
      parents = character(), user_inputs = list()),
    params = list(trajectory_fit_id = "family_helper_fixture"),
    outputs = list(pseudotime = pt))
  project_run <- wb_new_run("palantir_project",
    inputs = list(cell_set = "all", effective_n = length(cell_ids),
      parents = fit_run$run_id,
      user_inputs = list(plot_space = "umap.peakvi_space")),
    params = list(plot_space_id = "umap.peakvi_space"),
    outputs = list(curves = curve))
  s <- wb_session_add_run(wb_session_new(), fit_run)
  s <- wb_session_add_run(s, project_run)
  r2 <- list(run = fit_run)
  r3 <- list(run = project_run)

  pt_ref <- wb_ref_run(r2$run$run_id, "pseudotime")
  cv_ref <- wb_ref_run(r3$run$run_id, "curves")

  pt_keys <- wb_family_keys(b, pt_ref, runs = s$runs)
  cv_keys <- wb_family_keys(b, cv_ref, runs = s$runs)
  tk <- wb_trajectory_keys(b, pt_ref, cv_ref, runs = s$runs)

  stopifnot(is.data.frame(pt_keys), is.data.frame(cv_keys))
  stopifnot(all(c("key", "n", "kind") %in% names(pt_keys)))
  stopifnot(all(c("key", "n", "kind") %in% names(cv_keys)))
  stopifnot(nrow(pt_keys) >= 1, nrow(cv_keys) >= 1)
  stopifnot(all(pt_keys$kind == "cell_vector_family"))
  stopifnot(all(cv_keys$kind == "path_2d_family"))
  stopifnot(is.data.frame(tk))
  stopifnot(all(c("lineage_id", "shared", "n_pseudotime_cells", "n_curve_points") %in% names(tk)))
  stopifnot(any(tk$shared))
  stopifnot(setequal(tk$lineage_id[tk$shared], intersect(pt_keys$key, cv_keys$key)))

  # Primitive pass-through should also work (same summaries).
  tk2 <- wb_trajectory_keys(b, r2$run$outputs$pseudotime, r3$run$outputs$curves)
  stopifnot(setequal(tk2$lineage_id[tk2$shared], tk$lineage_id[tk$shared]))

  # Generic family helper should support weighted cell-family primitives too.
  rf <- wb_prim_relation_family(
    key = c("L1", "L2", "L2"),
    cell_id = c(cell_ids[1], cell_ids[1], cell_ids[2]),
    weight = c(0.7, 0.3, 1.0)
  )
  rf_keys <- wb_family_keys(b, rf)
  stopifnot(is.data.frame(rf_keys), nrow(rf_keys) == 2L)
  stopifnot(all(rf_keys$kind == "relation_family"))
  stopifnot(setequal(as.character(rf_keys$key), c("L1", "L2")))

  spf <- wb_prim_space_path_family(
    space_id = c("peakvi_space", "peakvi_space", "peakvi_space", "peakvi_space"),
    path_id = c("P1", "P1", "P2", "P2"),
    point = c(1L, 2L, 1L, 2L),
    dim = c(1L, 1L, 1L, 1L),
    value = c(0, 1, 0, 1)
  )
  spf_keys <- wb_family_keys(b, spf)
  stopifnot(is.data.frame(spf_keys), nrow(spf_keys) == 2L)
  stopifnot(all(spf_keys$kind == "space_path_family"))
  stopifnot(setequal(as.character(spf_keys$key), c("P1", "P2")))

  parsed_demo <- wb_relation_key_parse_lineage(c("root:Y_1::lineage:Y_10", "bad_key"))
  stopifnot(is.data.frame(parsed_demo), nrow(parsed_demo) == 2L)
  stopifnot(isTRUE(parsed_demo$ok[1]), !isTRUE(parsed_demo$ok[2]))
  stopifnot(identical(as.character(parsed_demo$root_id[1]), "Y_1"))
  stopifnot(identical(as.character(parsed_demo$lineage_leaf_id[1]), "Y_10"))

  # Canonical artifact/run-binding plot-space lookup for trajectory curves.
  cv_space_session <- wb_path_2d_family_space_id(b, cv_ref, runs = s$runs)
  stopifnot(identical(as.character(cv_space_session), "umap.peakvi_space"))

  # This is a generic getter fixture for a historical operation name, not a
  # live method dispatch. Materialize its primitive directly to exercise the
  # pack-free artifact lookup without requiring a removed core catalog entry.
  curve_id <- getFromNamespace(".wb_promoters_by_kind", "scworkbench")()[["path_2d_family"]](
    b, project_run, "curves", curve, created_by = "test")
  cv_art <- wb_ref_artifact(curve_id, "curves")
  cv_space_art <- wb_path_2d_family_space_id(b, cv_art, runs = s$runs)
  stopifnot(identical(as.character(cv_space_art), "umap.peakvi_space"))

  TRUE
}

test_historical_family_readback_contract <- function() {
  archive <- "tests/fixtures/trajectory_legacy_96a37.tar.gz"
  expected_path <- "tests/fixtures/trajectory_legacy_96a37_expected.rds"
  stopifnot(digest::digest(file=archive,algo="sha256",serialize=FALSE)==
    "bc5986db0284d0138a12994d6e70500d7fd43520e8aa5426c7db0b8a15470318",
    digest::digest(file=expected_path,algo="sha256",serialize=FALSE)==
    "c6b5b1b3928b18361e59a508eae1797c88d2bfaf47b7f916fc126311e5028ce9")
  legacy_root <- tempfile("authentic_trajectory_legacy_")
  dir.create(legacy_root)
  on.exit(unlink(legacy_root,recursive=TRUE),add=TRUE)
  utils::untar(archive,exdir=legacy_root)
  expected <- readRDS(expected_path)
  legacy_bundle <- wb_open_bundle(file.path(legacy_root,"authentic.bundle"))
  tryCatch({
    legacy_loaded <- wb_art_load(legacy_bundle,expected$id)
    stopifnot(identical(unclass(legacy_loaded),unclass(expected$primitive)),
      identical(legacy_loaded$meta$trajectory_fit_id,"legacy_fit_96a37"),
      identical(legacy_loaded$meta$engine,"slingshot"),
      identical(legacy_loaded$meta$family_kind,"trajectory_pseudotime"),
      wb_entity_certificate(legacy_bundle,"artifact",expected$id)$identity$verification_status=="unverified")
    denied <- tryCatch(scworkbench:::.wb_graph_object_verify(legacy_bundle$con,expected$id),error=identity)
    stopifnot(inherits(denied,"wb_graph_error"),denied$code=="GRAPH_SOURCE_AUTHORITY_REQUIRED")
  },finally=wb_close_bundle(legacy_bundle))

  TRUE
}
