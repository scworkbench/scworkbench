# Install the public primitives scaffold as scwbModelPilot/modelpilot first.
# Rscript model_tutorial.R <new-output-root> <private-pack-library>
.run_model_tutorial <- function(root, lib.loc = NULL) {
  library(scworkbench)
  wb_operation_pack_load("scwbModelPilot", lib.loc = lib.loc)
  stopifnot(!file.exists(root)); dir.create(root, recursive = TRUE)
  b <- wb_init_bundle(file.path(root, "bundle")); session <- NULL
  on.exit({if (!is.null(session)) try(wb_session_discard(session), silent = TRUE)
    if (!is.null(b)) try(wb_close_bundle(b), silent = TRUE)}, add = TRUE)
  cells <- c("c4", "c1", "c6", "c2", "c5", "c3")
  coordinates <- matrix(as.double(1:18), 6L, dimnames = list(cells, c("PC3", "PC1", "PC2")))
  wb_define_cells(b, cells); wb_add_space(b, "pca", coordinates)
  frame <- wb_entity_certificate(b, "space", "pca")
  seed <- wb_session_run_op(wb_session_new(), b, "modelpilot::fit_numeric_model",
    inputs = list(source = wb_prim_space("pca"), dims = c(3L, 1L), min_cells = 1L))
  session <- seed$session
  transformed <- wb_session_run_op(session, b, "modelpilot::transform_numeric_model",
    inputs = list(source = wb_prim_space("pca"), model = wb_ref_run(seed$run$run_id, "model"),
      dims = c(3L, 1L), gain = .5, offset = -.25, min_cells = 1L))
  session <- transformed$session
  states <- list(c(1.5, 1.9375, .4375), c(1.25, .96875, .21875))
  predictions <- list(c(27.125, 29.5, 31.875, 34.25, 36.625, 39),
    c(14.0625, 15.25, 16.4375, 17.625, 18.8125, 20))
  expected <- lapply(1:2, function(i) wb_prim_cell_vector(setNames(predictions[[i]], cells),
    "continuous", meta = list(fixture = "affine_model", generation = i - 1L,
      dimensions = unname(as.list(c("PC2", "PC3"))))))
  stopifnot(identical(seed$run$outputs$embedding, expected[[1L]], num.eq = FALSE),
    identical(transformed$run$outputs$embedding, expected[[2L]], num.eq = FALSE),
    nrow(wb_art_list(b)) == 0L)
  # Selecting one model head retains its required real prediction sibling.
  first <- wb_session_promote_current(b, session,
    outputs = list(wb_ref_run(seed$run$run_id, "model")))
  second <- wb_session_promote_current(b, session,
    outputs = list(wb_ref_run(transformed$run$run_id, "model")))
  promoted <- rbind(first$promoted, second$promoted)
  model_ids <- embedding_ids <- character(2L)
  runs <- c(seed$run$run_id, transformed$run$run_id)
  for (i in 1:2) {
    selected <- promoted[promoted$run_id == runs[[i]], , drop = FALSE]
    stopifnot(all(c("model", "embedding") %in% selected$output))
    model_ids[[i]] <- unique(selected$artifact_id[selected$output == "model"])
    embedding_ids[[i]] <- unique(selected$artifact_id[selected$output == "embedding"])
  }
  wb_session_discard(session); session <- NULL
  for (i in 1:2) {
    model <- wb_art_load(b, model_ids[[i]])
    primary <- readBin(file.path(model$model_tree_root, model$model_primary_path), "raw", n = 24L)
    format <- readBin(file.path(model$model_tree_root, "support/format.txt"), "raw", n = 1000L)
    stopifnot(identical(primary, writeBin(as.double(states[[i]]), raw(), size = 8L, endian = "little")),
      identical(format, charToRaw(paste(c("scwb.fixture.affine.v1", "little-endian-f64",
        as.character(i - 1L), "PC2", "PC3"), collapse = "\n"))),
      identical(model$model_space_id, paste0("fixture.affine.", runs[[i]])),
      identical(model$in_space_id, "pca"), is.null(model$model_obj),
      identical(wb_art_load(b, embedding_ids[[i]]), expected[[i]], num.eq = FALSE))
  }
  fresh <- wb_session_run_op(wb_session_new(), b, "modelpilot::inspect_numeric_model",
    inputs = list(coordinates = wb_prim_space("pca"), model = wb_ref_artifact(model_ids[[2L]], "model"), min_cells = 1L))
  session <- fresh$session
  summary <- data.frame(coefficient = c("intercept", "PC2", "PC3"), value = states[[2L]],
    fitted_n = rep(6L, 3L), stringsAsFactors = FALSE)
  stopifnot(identical(fresh$run$outputs$summary$table, summary, num.eq = FALSE),
    fresh$run$outputs$summary$table_type == "affine_coefficient_summary",
    fresh$run$outputs$summary$entity_kind == "model_coefficient")
  kept <- wb_session_promote_current(b, session, outputs = "summary")
  summary_id <- kept$promoted$artifact_id[kept$promoted$run_id == fresh$run$run_id & kept$promoted$output == "summary"]
  wb_session_discard(session); session <- NULL
  stopifnot(nrow(wb_art_list(b)) == 5L, identical(wb_art_load(b, summary_id)$table, summary, num.eq = FALSE),
    identical(wb_entity_certificate(b, "space", "pca")$identity, frame$identity))
  certificates <- lapply(c(model_ids, embedding_ids, summary_id), function(id) wb_entity_certificate(b, "artifact", id))
  dag <- wb_prov_bundle_dag(b)
  wb_finalize_recipient_bundle(b); wb_close_bundle(b); b <- NULL
  list(bundle = file.path(root, "bundle"), cells = cells, coordinates = coordinates, frame = frame,
    states = states, predictions = expected, summary = summary, model_ids = model_ids,
    embedding_ids = embedding_ids, summary_id = summary_id,
    runs = c(seed = runs[[1L]], transformed = runs[[2L]], fresh = fresh$run$run_id),
    certificates = certificates, dag = dag)
}
args <- commandArgs(TRUE)
model_tutorial_result <- .run_model_tutorial(if (length(args)) args[[1L]] else tempfile("model-tutorial-"),
  if (length(args) > 1L) args[[2L]] else NULL)
cat("CURRENT_MANAGED_MODEL_ORIGINAL_AFFINE_STAGED_FRESH_ATOMIC_TUTORIAL_PASS\n")
