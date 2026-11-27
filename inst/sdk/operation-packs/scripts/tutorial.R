# Rscript --vanilla tutorial.R <new-output-root>
# Requires installed scworkbench and its existing dependencies; no downloads.
args <- commandArgs(TRUE)
library(scworkbench)
root <- if (length(args)) args[[1L]] else tempfile("sdk-tutorial-")
stopifnot(!file.exists(root)); dir.create(root)
project <- wb_operation_pack_scaffold(file.path(root, "Example Pack"),
  "scwbSdkTutorial", "sdktutorial", "Example Author", "author@example.org")
# Extend the scaffold with two explicit scheduling declarations.
.scale_features <- function(readers, writers, params, context) {
  axis <- context$inputs$matrix
  parts <- scworkbench::wb_partition_axis(axis$features, axis$requested_chunk_size)
  blocks <- lapply(parts, function(features) {
    block <- readers$read_block(features, axis$cells)
    block$values * params$factor + params$offset
  })
  writers$write_matrix("matrix", scworkbench::wb_prim_matrix_values(do.call(rbind, blocks)))
}
.index_summary <- function(readers, writers, params, context) {
  axis <- context$inputs$matrix
  block <- readers$read_block(rev(axis$features), axis$cells[1L])
  writers$write_terminal_primitive("summary",
    scworkbench::wb_prim_obs_table(data.frame(feature_id = block$feature_id,
      value = as.numeric(block$values[, 1L]))))
}
manifest <- file.path(project$path, "inst", "scworkbench", "operation-pack.json")
declaration <- jsonlite::read_json(manifest)
base <- declaration$operations[[1L]]
features_op <- base
features_op$name <- "scale_features"
features_op$qualified_name <- "sdktutorial::scale_features"
features_op$runner <- ".scale_features"
features_op$inputs[[1L]]$read_mode <- "ordered_features"
features_op$inputs[[1L]]$reader_name <- "read_block"
indexed_op <- features_op
indexed_op$name <- "index_summary"
indexed_op$qualified_name <- "sdktutorial::index_summary"
indexed_op$runner <- ".index_summary"
indexed_op$inputs[[1L]]$read_mode <- "indexed_selection"
indexed_op$outputs <- list(list(name = "summary", kind = "obs_table",
  table_type = "generic", entity_kind = "generic"))
indexed_op$params_schema$properties[c("output_matrix_id", "output_mode", "factor", "offset")] <- NULL
indexed_op$params_schema$required <- list("features")
declaration$operations <- c(declaration$operations, list(features_op, indexed_op))
jsonlite::write_json(declaration, manifest, auto_unbox = TRUE, null = "null", pretty = TRUE)
writeLines(c(
  "register_operation_pack <- function() {",
  "  scworkbench::wb_operation_pack_register(",
  '    system.file("scworkbench", "operation-pack.json", package = "scwbSdkTutorial"),',
  "    list(`sdktutorial::scale_matrix` = .scale_matrix,",
  "      `sdktutorial::scale_features` = .scale_features,",
  "      `sdktutorial::index_summary` = .index_summary))",
  "}",
  paste(".scale_features <-", paste(deparse(.scale_features), collapse = "\n")),
  paste(".index_summary <-", paste(deparse(.index_summary), collapse = "\n"))
), file.path(project$path, "R", "register.R"))
static <- wb_operation_pack_check(project$path, "static")
stopifnot(static$qualified, static$tests$executed == 0L)
checked <- wb_operation_pack_check(project$path, "contract", trusted = TRUE)
print(checked[c("qualified", "tests", "command_exits", "identity")])
stopifnot(checked$qualified)
.libPaths(c(checked$library, .libPaths()))
before <- wb_list_ops()
loadNamespace(project$package)
stopifnot(identical(before, wb_list_ops()))
wb_operation_pack_validate(project$package)
stopifnot(identical(before, wb_list_ops()))
wb_operation_pack_load(project$package)
operation <- "sdktutorial::scale_matrix"
print(wb_op_interface(operation))
f <- wb_operation_pack_sdk_matrix_fixture(file.path(root, "source.bundle"), "fragmented")
features <- f$features[c(3L, 1L)]
expected <- f$values[features, f$selected, drop = FALSE] * 2 + 1
captured <- wb_operation_pack_sdk_run(f$bundle, operation, list(matrix = f$source,
  features = features, cell_set = f$cell_set, min_cells = 1L,
  output_matrix_id = "sdk_fault", output_mode = "owned", chunk_size = 2L),
  fault = "missing_terminal")
stopifnot(identical(captured$ok, FALSE), is.null(captured$result),
  inherits(captured$error, "wb_operation_pack_error"), captured$staging_unchanged)
wb_operation_pack_sdk_assert(captured, error = "closure", unchanged = TRUE)
for (mode in c("owned", "stream")) {
  target <- paste0("scaled_", mode)
  result <- wb_operation_pack_sdk_run(f$bundle, operation, list(matrix = f$source,
    features = features, cell_set = f$cell_set, min_cells = 1L,
    output_matrix_id = target, output_mode = mode, chunk_size = 2L))
  wb_operation_pack_sdk_assert(result)
  stopifnot(identical(as.matrix(wb_slice(result$result$session$staging_bundle,
    target, features = features, cells = f$selected)), expected))
  promotion <- wb_session_promote_current(f$bundle, result$result$session, outputs = "matrix")
  stopifnot(all(promotion$promoted$status == "ok"))
  invisible(wb_session_discard(result$result$session))
}
by_feature <- wb_operation_pack_sdk_run(f$bundle, "sdktutorial::scale_features",
  list(matrix = f$source, features = features, cell_set = f$cell_set,
    min_cells = 1L, output_matrix_id = "scaled_features", chunk_size = 1L))
wb_operation_pack_sdk_assert(by_feature)
descriptor <- by_feature$result$run$outputs$matrix
stopifnot(is.null(descriptor$values), identical(descriptor$feature_id, features),
  identical(descriptor$cell_id, f$selected),
  identical(as.matrix(wb_slice(by_feature$result$session$staging_bundle,
    descriptor$matrix_id, features = features, cells = f$selected)), expected))
invisible(wb_session_discard(by_feature$result$session))

indexed <- wb_operation_pack_sdk_run(f$bundle, "sdktutorial::index_summary",
  list(matrix = f$source, features = features, cell_set = f$cell_set,
    min_cells = 1L, chunk_size = 1L))
wb_operation_pack_sdk_assert(indexed, outputs = list(summary = list(table =
  data.frame(feature_id = rev(features),
    value = as.numeric(f$values[rev(features), f$selected[1L]])))))
invisible(wb_session_discard(indexed$result$session))

fresh <- wb_operation_pack_sdk_run(f$bundle, operation, list(matrix = "scaled_stream",
  features = features, cell_set = f$cell_set, min_cells = 1L,
  output_matrix_id = "scaled_fresh", factor = 1, offset = 0, chunk_size = 2L))
wb_operation_pack_sdk_assert(fresh)
stopifnot(identical(as.matrix(wb_slice(fresh$result$session$staging_bundle,
  "scaled_fresh", features = features, cells = f$selected)), expected))
promotion <- wb_session_promote_current(f$bundle, fresh$result$session, outputs = "matrix")
stopifnot(nrow(promotion$promoted) == 1L, all(promotion$promoted$status == "ok"))
invisible(wb_session_discard(fresh$result$session))
audit <- wb_operation_pack_sdk_recipient(f$bundle,
  file.path(root, "relocated.bundle"), operation)
print(audit$evidence)
cat("SDK_CURRENT_INSTALLED_TUTORIAL_OK\n")
