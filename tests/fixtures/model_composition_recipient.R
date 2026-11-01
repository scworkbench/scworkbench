a <- commandArgs(TRUE); root <- a[[1L]]; library(scworkbench)
stopifnot(!requireNamespace("scwbV3Phase5", quietly = TRUE),
  !"scwbv3phase5::transform_numeric_model" %in% wb_list_ops())
expected <- readRDS(file.path(root, "expected.rds"))
bundle <- file.path(root, "bundle")
fingerprint <- function() {
  files <- sort(list.files(bundle, recursive = TRUE, all.files = TRUE,
    no.. = TRUE, include.dirs = FALSE))
  setNames(vapply(file.path(bundle, files), function(p)
    digest::digest(file = p, algo = "sha256"), character(1)), files)
}
before <- fingerprint(); b <- wb_open_bundle(bundle, read_only = TRUE)
source <- do.call(cbind, lapply(1:3, function(d) wb_space(b, "pca", dims = d)))
attr(source, "scworkbench_payload_read") <- NULL
stopifnot(identical(source, if (is.null(expected$source_values))
  expected$values else expected$source_values))
labels <- if (is.null(expected$dimension_labels)) c("PC2", "PC3") else
  expected$dimension_labels
for (i in seq_along(expected$runs)) {
  run <- expected$runs[[i]]
  rows <- expected$outputs[expected$outputs$run_id == run$run_id, , drop = FALSE]
  model_id <- rows$artifact_id[rows$output_name == "model"]
  vector_id <- rows$artifact_id[rows$output_name == "embedding"]
  stopifnot(length(model_id) == 1L, length(vector_id) == 1L)
  model <- wb_art_load(b, model_id, expected_kind = "model_ref")
  state <- readBin(file.path(model$model_tree_root, model$model_primary_path),
    "double", n = length(expected$states[[i]]), size = 8L, endian = "little")
  format <- readChar(file.path(model$model_tree_root, "support/format.txt"),
    nchars = file.info(file.path(model$model_tree_root, "support/format.txt"))$size,
    useBytes = TRUE)
  linkage <- if (!is.null(model$model_source_linkage))
    model$model_source_linkage else model$model_linkage
  original <- expected$model_metadata[[i]]
  file_hashes <- setNames(vapply(model$model_tree_manifest$entries,
    function(entry) digest::digest(file = file.path(model$model_tree_root,
      entry$path), algo = "sha256"), character(1)),
    vapply(model$model_tree_manifest$entries, `[[`, character(1), "path"))
  stopifnot(identical(state, expected$states[[i]]),
    identical(file_hashes, original$file_hashes),
    identical(model$model_payload_manifest_identity, original$payload_identity),
    identical(model$model_tree_manifest, original$tree),
    identical(linkage, original$linkage),
    identical(strsplit(format, "\n", fixed = TRUE)[[1L]],
      c("scwb.fixture.affine.v1", "little-endian-f64", as.character(i - 1L), labels)),
    identical(model$engine, "fixture"), identical(model$model_type, "affine_fixture_model"),
    identical(model$model_space_id, paste0("fixture.affine.", run$run_id)),
    identical(model$in_space_id, "pca"), identical(linkage$source_space_id, "pca"),
    linkage$selected_dimension_count == length(labels),
    model$model_tree_manifest$file_count == 2L)
  prediction <- wb_art_load(b, vector_id, expected_kind = "cell_vector")
  stopifnot(identical(prediction$cell_id, expected$cells),
    identical(as.numeric(prediction$value), expected$predictions[[i]]),
    identical(prediction$meta$generation, i - 1L),
    identical(unname(unlist(prediction$meta$dimensions)), labels))
  certificate <- wb_entity_certificate(b, "artifact", model_id)
  stopifnot(identical(certificate$producer$run_id, run$run_id),
    identical(certificate$producer$output$output_name, "model"),
    any(vapply(certificate$relationships$upstream$items,
      function(z) z$node_id == "space:pca", logical(1))))
  if (i > 1L) stopifnot(any(vapply(certificate$relationships$upstream$items,
    function(z) z$node_id == paste0("run:", expected$runs[[i - 1L]]$run_id), logical(1))))
}
validation <- wb_bundle_validation_report(bundle, "recipient")
wb_close_bundle(b); unchanged <- identical(before, fingerprint())
jsonlite::write_json(list(ok = isTRUE(validation$ok) && unchanged,
  values_metadata_source_DAG_exact = TRUE, pack_unavailable = TRUE,
  readonly_fingerprint_unchanged = unchanged, validation = validation),
  file.path(root, "recipient.json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
stopifnot(validation$ok, unchanged)
cat("MODEL_COMPOSITION_VALUES_METADATA_SOURCE_DAG_PACKFREE_READONLY_RECIPIENT_PASS\n")
