test_object_primitive_family_durable_roundtrip_contract <- function() {
  root <- tempfile("scwb_object_family_roundtrip_")
  b <- wb_init_bundle(root, overwrite = TRUE)
  on.exit({
    try(wb_close_bundle(b), silent = TRUE)
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  cells <- c("c3", "c1", "c4", "c2")
  wb_define_cells(b, cells)
  wb_attach_space(
    b,
    "latent",
    data.frame(cell_id = cells, d1 = seq_along(cells), d2 = rev(seq_along(cells)))
  )

  metadata <- list(
    label = "durable presentation",
    numeric_double = c(1, 2.5),
    exact = c(pi, 1, 1 + .Machine$double.eps, -0, NA_real_),
    nested = list(tag = "SCM1:literal", x = c(key = 2L)),
    integer_order = c(2L, 1L),
    named = c(left = "L", right = "R")
  )
  primitives <- list(
    cell_vector = wb_prim_cell_vector(
      stats::setNames(c(3.5, 1.5, 4.5, 2.5), cells),
      value_type = "continuous",
      meta = metadata
    ),
    cell_vector_family = wb_prim_cell_vector_family(
      key = c("L2", "L1", "L2", "L1"),
      cell_id = c("c4", "c3", "c2", "c1"),
      value = c(0.4, 0.1, 0.3, 0.2),
      value_type = "probability",
      meta = metadata
    ),
    relation_family = wb_prim_relation_family(
      key = c("edge_b", "edge_a", "edge_b", "edge_a"),
      cell_id = c("c4", "c3", "c2", "c1"),
      weight = c(0.4, 0.1, 0.3, 0.2),
      value = rep(NA_real_, 4L),
      distance = NULL,
      meta = metadata
    ),
    path_2d_family = wb_prim_path_2d_family(
      key = c("path_b", "path_a", "path_b", "path_a"),
      point = c(2L, 2L, 1L, 1L),
      x = c(4, 2, 3, 1),
      y = c(40, 20, 30, 10),
      meta = metadata
    ),
    space_path_family = wb_prim_space_path_family(
      space_id = rep("latent", 4L),
      path_id = c("path_b", "path_a", "path_b", "path_a"),
      point = c(2L, 2L, 1L, 1L),
      dim = c(2L, 1L, 1L, 2L),
      value = c(4, 2, 3, 1),
      meta = metadata
    )
  )

  artifact_ids <- character()
  identities_before <- character()
  reused <- character()
  hooks <- options(scworkbench.graph_storage_test_hook = function(event, state) {
    if (event == "source_object_closure_reuse") reused <<- c(reused, state$artifact_id)
  })
  on.exit(options(hooks), add = TRUE)
  for (kind in names(primitives)) {
    primitive <- primitives[[kind]]
    run <- wb_new_run(
      # Generic storage fixture: use a registered terminal, not a scientific
      # operation implementation. Public promotion must issue provenance.
      op_name = "metadata_cell_vector",
      inputs = list(cell_set = "all", parents = character(), user_inputs = list()),
      params = list(kind = kind),
      outputs = list(vector = primitive),
      notes = "Synthetic primitive durability fixture; no method execution."
    )
    promoted <- wb_promote_analysis(b, stats::setNames(list(run), run$run_id),
      run$run_id, outputs = "vector", fail_fast = TRUE,
      created_by = "object-family-roundtrip-contract")
    stopifnot(nrow(promoted$promoted) == 1L,
      identical(promoted$promoted$status, "ok"))
    artifact_ids[[kind]] <- promoted$promoted$artifact_id[[1L]]
    identities_before[[kind]] <- scworkbench:::.wb_prov_payload_identity(
      b, primitive
    )$content_sha256
  }

  stopifnot(all(artifact_ids[c("cell_vector", "cell_vector_family")] %in% reused),
    is.null(b$con@ref$wb_publication_objects))
  reused <- character()
  wb_close_bundle(b)
  b <- wb_open_bundle(root)
  loaded <- lapply(artifact_ids, function(id) wb_art_load(b, id))
  stopifnot(!length(reused))
  options(hooks)
  for (kind in names(primitives)) {
    if (kind %in% c("cell_vector", "cell_vector_family")) {
      verified <- scworkbench:::.wb_getter_legacy_object_identity(b, artifact_ids[[kind]])
      stopifnot(identical(verified$content_sha256, identities_before[[kind]]))
    }
    changed <- loaded[[kind]]
    changed$meta$exact[3] <- 1
    stopifnot(
      !identical(scworkbench:::.wb_prov_payload_identity(b, changed)$content_sha256,
        identities_before[[kind]]),
      identical(loaded[[kind]]$meta, metadata, num.eq = FALSE),
      identical(unclass(loaded[[kind]]), unclass(primitives[[kind]])),
      identical(loaded[[kind]]$meta, metadata),
      identical(
        scworkbench:::.wb_prov_payload_identity(b, loaded[[kind]])$content_sha256,
        identities_before[[kind]]
      )
    )
  }
  stopifnot(
    identical(loaded$cell_vector$value_type, "continuous"),
    identical(loaded$cell_vector_family$value_type, "probability"),
    !is.null(loaded$relation_family$value),
    is.null(loaded$relation_family$distance)
  )

  mutations <- list(
    cell_vector = list(
      sql = "UPDATE artifact_labels SET value_num = value_num + 9 WHERE artifact_id = ? AND cell_id = 'c3';"
    ),
    cell_vector_family = list(
      sql = "UPDATE artifact_pseudotime SET pseudotime = pseudotime + 9 WHERE artifact_id = ? AND lineage_id = 'L2' AND cell_id = 'c4';"
    ),
    relation_family = list(
      sql = "UPDATE artifact_relation_rows SET weight = weight + 9 WHERE artifact_id = ? AND relation_key = 'edge_b' AND cell_id = 'c4';"
    ),
    path_2d_family = list(
      sql = "UPDATE artifact_curves_2d SET x = x + 9 WHERE artifact_id = ? AND lineage_id = 'path_b' AND point = 2;"
    ),
    space_path_family = list(
      sql = "UPDATE artifact_space_path_rows SET value = value + 9 WHERE artifact_id = ? AND path_id = 'path_b' AND point = 2 AND dim = 2;"
    )
  )
  for (kind in names(mutations)) {
    DBI::dbExecute(b$con, mutations[[kind]]$sql, params = list(artifact_ids[[kind]]))
    mutated <- tryCatch(wb_art_load(b, artifact_ids[[kind]]), error = identity)
    if (kind %in% c("cell_vector", "cell_vector_family")) {
      stopifnot(inherits(mutated, "wb_graph_error"),
        identical(mutated$code, "GRAPH_SOURCE_PAYLOAD_INVALID"))
    } else if (inherits(mutated, "error")) {
      stopifnot(identical(kind, "relation_family"),
        grepl("durable relation content differs", conditionMessage(mutated), fixed = TRUE))
    } else stopifnot(scworkbench:::.wb_prov_payload_identity(b, mutated)$content_sha256 !=
      identities_before[[kind]])
  }

  TRUE
}

test_continuous_cell_vector_precision_contract <- function() {
  values <- c(0, -0.0, 1, 1 + .Machine$double.eps, pi, -pi,
              5e-324, .Machine$double.xmin, .Machine$double.xmax,
              0.049999999999999996, 0.05000000000000001, NA_real_)
  cells <- sprintf("cell%02d", seq_along(values))
  bytes <- function(x) writeBin(as.numeric(x), raw(), size = 8L)
  primitive <- wb_prim_cell_vector(stats::setNames(values, cells), "continuous")
  stable <- stats::setNames(c(1.5, 0.1, 0, NA_real_), cells[1:4])
  labels <- c(a = "001", b = "1.00", c = NA_character_, d = "unassigned")
  stopifnot(
    identical(bytes(primitive$value), bytes(values)),
    identical(primitive$cell_id, cells),
    is.na(tail(primitive$value, 1L)),
    identical(wb_prim_cell_vector(stable, "continuous")$value, as.character(stable)),
    identical(wb_prim_cell_vector(labels)$value, as.character(labels)),
    identical(wb_prim_cell_vector(stats::setNames(values, cells))$value,
              as.character(values))
  )

  root <- tempfile("scwb_continuous_vector_")
  b <- wb_init_bundle(root)
  on.exit({
    try(wb_close_bundle(b), silent = TRUE)
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  wb_define_cells(b, cells)
  run <- wb_new_run("metadata_cell_vector",
    inputs = list(cell_set = "all", parents = character(), user_inputs = list()),
    params = list(value_type = "continuous"), outputs = list(vector = primitive))
  result <- wb_promote_analysis(b, stats::setNames(list(run), run$run_id),
    run$run_id, outputs = "vector", fail_fast = TRUE, created_by = "precision-test")
  id <- result$promoted$artifact_id[[1L]]
  wb_close_bundle(b)
  b <- wb_open_bundle(root, read_only = TRUE)
  restored <- wb_art_load(b, id, expected_kind = "cell_vector")
  stopifnot(identical(primitive, restored), identical(bytes(restored$value), bytes(values)))
  TRUE
}
