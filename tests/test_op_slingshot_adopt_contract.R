.slingshot_adopt_payload_fingerprint <- function(root) {
  normalized <- normalizePath(root, winslash = "/", mustWork = TRUE)
  files <- sort(list.files(
    normalized, recursive = TRUE, all.files = TRUE, full.names = TRUE,
    include.dirs = FALSE, no.. = TRUE
  ))
  relative <- substring(files, nchar(normalized) + 2L)
  keep <- !relative %in% "manifest.json" & !startsWith(relative, "db/")
  files <- files[keep]
  relative <- relative[keep]
  data.frame(
    path = relative,
    size = as.numeric(file.info(files)$size),
    sha256 = vapply(files, scworkbench:::.wb_prov_sha256_file, character(1)),
    stringsAsFactors = FALSE
  )
}

.slingshot_adopt_table_counts <- function(bundle) {
  tables <- DBI::dbGetQuery(
    bundle$con,
    "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name;"
  )$name
  counts <- vapply(tables, function(table) {
    sql <- paste0("SELECT COUNT(*) AS n FROM ", DBI::dbQuoteIdentifier(bundle$con, table), ";")
    as.numeric(DBI::dbGetQuery(bundle$con, sql)$n[[1L]])
  }, numeric(1))
  stats::setNames(counts, tables)
}

test_op_slingshot_adopt_reordered_axis_rejection_contract <- function() {
  required <- c("BPCells", "slingshot", "SingleCellExperiment", "S4Vectors")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    return(contract_test_skip(paste("Missing runtime dependencies:", paste(missing, collapse = ", "))))
  }

  root <- tempfile("scwb_slingshot_adopt_reordered_")
  source_path <- tempfile("slingshot_adopt_reordered_source_", fileext = ".rds")
  b <- wb_init_bundle(root, overwrite = TRUE)
  on.exit({
    try(wb_close_bundle(b), silent = TRUE)
    unlink(c(root, source_path), recursive = TRUE, force = TRUE)
  }, add = TRUE)

  n <- 120L
  model_cells <- paste0("cell_", seq_len(n))
  canonical_cells <- rev(model_cells)
  position <- seq(0, 1, length.out = n)
  clusters <- factor(rep(c("early", "middle", "late"), each = n / 3L))
  coordinates <- cbind(
    UMAP_1 = position * 8,
    UMAP_2 = sin(position * pi)
  )
  rownames(coordinates) <- model_cells

  wb_define_cells(b, canonical_cells)
  wb_attach_space(b, "published_umap", data.frame(
    cell_id = model_cells,
    x = coordinates[, 1L],
    y = coordinates[, 2L],
    stringsAsFactors = FALSE
  ), source = "reordered Slingshot fixture", created_by = "contract test")
  fitted <- .slingshot_adopt_fixture_fit(
    X_fit = coordinates,
    cells_fit = model_cells,
    cluster_labels = clusters,
    start.clus = "early",
    end.clus = "late"
  )
  sds <- slingshot::SlingshotDataSet(fitted)
  saveRDS(sds, source_path, version = 3)
  source_sha256 <- wb_source_sha256(source_path)
  source_id <- "reordered_slingshot_source"
  source_input <- wb_source_input(
    path = source_path,
    source_id = source_id,
    accession = "fixture",
    role = "published_fit",
    format = "rds",
    scope = "external_file"
  )
  scworkbench:::.wb_record_declared_ingestion(
    b,
    transaction_name = "reordered_slingshot_source",
    source = "reordered Slingshot fixture",
    source_identity = list(
      source_type = "published_fit",
      inputs = list(source_input)
    )
  )
  model <- wb_slingshot_adoption_model(
    b, sds, "published_umap", source_sha256,
    coordinate_tolerance = 0
  )
  stopifnot(
    setequal(canonical_cells, model$cells),
    !identical(canonical_cells, model$cells),
    identical(model$cells, model_cells),
    identical(model$coordinate_match_max_abs_difference, 0)
  )

  counts_before <- .slingshot_adopt_table_counts(b)
  state_before <- scworkbench:::.wb_session_source_identity(b)$scientific_state_fingerprint
  payload_before <- .slingshot_adopt_payload_fingerprint(root)

  session_error <- try(wb_session_run_op(
    wb_session_new(), b, "slingshot_adopt",
    inputs = list(
      model = model,
      source = wb_ref_entity("external_source", source_id),
      cell_set = "all",
      min_cells = 1L
    )
  ), silent = TRUE)
  stopifnot(
    inherits(session_error, "try-error"),
    grepl("complete fitted cell universe and order must match", as.character(session_error), fixed = TRUE)
  )

  direct_error <- try(wb_op_slingshot_adopt(
    b,
    model_ref = model,
    cells = canonical_cells,
    source = wb_ref_entity("external_source", source_id)
  ), silent = TRUE)
  stopifnot(
    inherits(direct_error, "try-error"),
    grepl("complete fitted cell universe and order must match", as.character(direct_error), fixed = TRUE)
  )

  counts_after <- .slingshot_adopt_table_counts(b)
  state_after <- scworkbench:::.wb_session_source_identity(b)$scientific_state_fingerprint
  payload_after <- .slingshot_adopt_payload_fingerprint(root)
  stopifnot(
    identical(counts_after, counts_before),
    identical(state_after, state_before),
    identical(payload_after, payload_before)
  )

  TRUE
}

test_op_slingshot_adopt_contract <- function() {
  required <- c("BPCells", "slingshot", "SingleCellExperiment", "S4Vectors")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    return(contract_test_skip(paste("Missing runtime dependencies:", paste(missing, collapse = ", "))))
  }

  root <- tempfile("scwb_slingshot_adopt_")
  source_path <- tempfile("published_seurat_fixture_", fileext = ".rds")
  b <- wb_init_bundle(root, overwrite = TRUE)
  on.exit({
    try(wb_close_bundle(b), silent = TRUE)
    unlink(c(root, source_path), recursive = TRUE, force = TRUE)
  }, add = TRUE)

  n <- 120L
  cells <- paste0("bdev_", seq_len(n))
  trajectory_position <- seq(0, 1, length.out = n)
  clusters <- factor(rep(c("early", "middle", "late"), each = n / 3L))
  coordinates <- cbind(
    UMAP_1 = trajectory_position * 8,
    UMAP_2 = sin(trajectory_position * pi)
  )
  rownames(coordinates) <- cells

  wb_define_cells(b, cells, metadata = data.frame(
    cell_id = cells,
    published_cluster = as.character(clusters),
    stringsAsFactors = FALSE
  ))
  wb_attach_space(b, "published_umap", data.frame(
    cell_id = cells,
    x = coordinates[, 1],
    y = coordinates[, 2],
    stringsAsFactors = FALSE
  ), source = "published Seurat fixture", created_by = "contract test")
  expression <- rbind(
    cytokine_a = round(10 * trajectory_position),
    cytokine_b = round(10 * (1 - trajectory_position)),
    background_a = rep(2, n),
    background_b = rep(3, n)
  )
  colnames(expression) <- cells
  wb_attach_matrix(
    b, "published_rna", Matrix::Matrix(expression, sparse = TRUE),
    feature_type = "gene", source = "published Seurat fixture",
    created_by = "contract test"
  )
  feature_set_name <- "published_cytokine_signature"
  wb_feature_set_import_list(
    b, matrix_id = "published_rna",
    sets = stats::setNames(list(c("cytokine_a", "cytokine_b")), feature_set_name),
    namespace = "contract", created_by = "contract test", strict = TRUE,
    origin = "imported", is_readonly = FALSE
  )

  fitted_sce <- .slingshot_adopt_fixture_fit(
    X_fit = coordinates,
    cells_fit = cells,
    cluster_labels = clusters,
    start.clus = "early",
    end.clus = "late"
  )
  sds <- slingshot::SlingshotDataSet(fitted_sce)
  saveRDS(list(misc = list(published_slingshot = sds)), source_path, version = 3)
  source_sha256 <- wb_source_sha256(source_path)
  source_id <- "published_bdev_seurat_fixture"
  source_input <- wb_source_input(
    path = source_path,
    source_id = source_id,
    accession = "fixture",
    role = "published_seurat_object",
    format = "rds",
    scope = "external_file"
  )
  scworkbench:::.wb_record_declared_ingestion(
    b,
    transaction_name = "published_bdev_seurat_fixture_import",
    source = "published Seurat fixture",
    source_identity = list(
      source_type = "published_seurat_object",
      inputs = list(source_input)
    )
  )

  model <- wb_slingshot_adoption_model(
    bundle = b,
    sds = readRDS(source_path)$misc$published_slingshot,
    fit_space_id = "published_umap",
    source_sha256 = source_sha256
  )
  stopifnot(
    identical(model$engine, "slingshot"),
    isTRUE(model$source_derived),
    identical(model$source_sha256, source_sha256),
    identical(model$coordinate_match_max_abs_difference, 0)
  )

  adopted <- wb_session_run_op(
    wb_session_new(), b, "slingshot_adopt",
    inputs = list(
      model = model,
      source = wb_ref_entity("external_source", source_id),
      cell_set = "all",
      min_cells = 1L
    ),
    notes = "Adopt explicitly selected published Slingshot fit without refitting"
  )
  outputs <- adopted$run$outputs
  declared <- wb_op_interface("slingshot_adopt")$produces
  for (output in c("adoption_summary")) {
    types <- vapply(declared[[output]]$columns, `[[`, "", "type")
    stopifnot(identical(types, vapply(outputs[[output]]$table, typeof, "")))
  }
  stopifnot(
    identical(sort(names(outputs)), sort(c("pseudotime", "lineage_weights", "curves", "model", "adoption_summary"))),
    identical(outputs$pseudotime$kind, "cell_vector_family"),
    identical(outputs$lineage_weights$kind, "cell_vector_family"),
    identical(outputs$curves$kind, "path_2d_family"),
    identical(outputs$model$kind, "model_ref"),
    identical(outputs$adoption_summary$kind, "obs_table"),
    identical(outputs$pseudotime$meta$trajectory_fit_id, outputs$model$trajectory_fit_id),
    identical(outputs$lineage_weights$meta$trajectory_fit_id, outputs$model$trajectory_fit_id),
    identical(outputs$curves$meta$trajectory_fit_id, outputs$model$trajectory_fit_id),
    isFALSE(outputs$adoption_summary$table$scworkbench_refit_performed[[1]]),
    identical(outputs$adoption_summary$table$upstream_execution[[1]], "external")
  )

  promoted <- wb_session_promote_current(
    b, adopted$session,
    outputs = names(outputs),
    name_prefix = "published_slingshot",
    created_by = "contract test"
  )
  stopifnot(all(promoted$promoted$status == "ok"))
  artifact_ids <- stats::setNames(
    as.character(promoted$promoted$artifact_id),
    as.character(promoted$promoted$output)
  )
  identities_before <- lapply(
    outputs[c("pseudotime", "lineage_weights", "curves")],
    function(x) scworkbench:::.wb_prov_payload_identity(b, x)$content_sha256
  )

  source_edges <- DBI::dbGetQuery(
    b$con,
    "SELECT entity_kind, entity_id, relationship_type, run_id FROM prov_run_entity_bindings WHERE entity_kind = 'external_source' AND entity_id = ?;",
    params = list(source_id)
  )
  stopifnot(
    nrow(source_edges) >= 1L,
    any(source_edges$relationship_type == "CONSUMES" & source_edges$run_id == adopted$run$run_id)
  )

  wb_close_bundle(b)
  b <- wb_open_bundle(root)
  loaded <- lapply(artifact_ids, function(id) wb_art_load(b, id, allow_untrusted_deserialization = TRUE))
  identities_after <- lapply(
    loaded[c("pseudotime", "lineage_weights", "curves")],
    function(x) scworkbench:::.wb_prov_payload_identity(b, x)$content_sha256
  )
  stopifnot(
    inherits(loaded$model$model_obj, "SlingshotDataSet"),
    identical(loaded$model$trajectory_fit_id, model$trajectory_fit_id),
    identical(unclass(loaded$pseudotime), unclass(outputs$pseudotime)),
    identical(unclass(loaded$lineage_weights), unclass(outputs$lineage_weights)),
    identical(unclass(loaded$curves), unclass(outputs$curves)),
    identical(loaded$pseudotime$meta$trajectory_fit_id, model$trajectory_fit_id),
    identical(loaded$lineage_weights$meta$trajectory_fit_id, model$trajectory_fit_id),
    identical(loaded$curves$meta$trajectory_fit_id, model$trajectory_fit_id),
    identical(identities_after, identities_before)
  )
  stopifnot(isTRUE(wb_validate_bundle(root)))

  coordinate_mismatch <- coordinates
  coordinate_mismatch[1, 1] <- coordinate_mismatch[1, 1] + 0.25
  bad_sce <- .slingshot_adopt_fixture_fit(
    X_fit = coordinate_mismatch,
    cells_fit = cells,
    cluster_labels = clusters,
    start.clus = "early",
    end.clus = "late"
  )
  bad_sds <- slingshot::SlingshotDataSet(bad_sce)
  mismatch_error <- try(wb_slingshot_adoption_model(
    b, bad_sds, "published_umap", source_sha256
  ), silent = TRUE)
  stopifnot(inherits(mismatch_error, "try-error"))

  wrong_source_error <- try(wb_session_run_op(
    wb_session_new(), b, "slingshot_adopt",
    inputs = list(
      model = model,
      source = wb_ref_entity("external_source", "not_the_published_source"),
      cell_set = "all",
      min_cells = 1L
    )
  ), silent = TRUE)
  stopifnot(inherits(wrong_source_error, "try-error"))

  incomplete_error <- try(wb_session_run_op(
    wb_session_new(), b, "slingshot_adopt",
    inputs = list(
      model = model,
      source = wb_ref_entity("external_source", source_id),
      cell_set = "all",
      cell_ids = cells[-1],
      min_cells = 1L
    )
  ), silent = TRUE)
  stopifnot(inherits(incomplete_error, "try-error"))

  # Removing the descriptor from a current attested payload is corruption.
  legacy_provenance <- jsonlite::fromJSON(
    DBI::dbGetQuery(
      b$con, "SELECT provenance_json FROM artifacts WHERE artifact_id = ?;",
      params = list(artifact_ids[["pseudotime"]])
    )$provenance_json[[1L]],
    simplifyVector = FALSE
  )
  legacy_provenance$primitive_payload <- NULL
  DBI::dbExecute(
    b$con, "UPDATE artifacts SET provenance_json = ? WHERE artifact_id = ?;",
    params = list(
      jsonlite::toJSON(legacy_provenance, auto_unbox = TRUE, null = "null"),
      artifact_ids[["pseudotime"]]
    )
  )
  corrupted <- tryCatch(wb_art_load(b, artifact_ids[["pseudotime"]]), error = identity)
  stopifnot(inherits(corrupted, "wb_graph_error"))

  # Public promotion by the exact pre-content-certificate core 96a37bb28593
  # provides the authentic legacy provenance/backfill oracle, without running
  # a scientific algorithm in the historical producer.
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
.slingshot_adopt_fixture_fit <- function(X_fit, cells_fit, cluster_labels,
    start.clus = NULL, end.clus = NULL) {
  sce <- SingleCellExperiment::SingleCellExperiment(assays = list(dummy =
    matrix(0, nrow = 1L, ncol = length(cells_fit))))
  colnames(sce) <- cells_fit
  SingleCellExperiment::reducedDims(sce) <- S4Vectors::SimpleList(
    space = X_fit)
  slingshot::slingshot(sce, clusterLabels = cluster_labels,
    reducedDim = "space", start.clus = start.clus, end.clus = end.clus)
}
