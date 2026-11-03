# Rscript --vanilla tutorial.R <new-output-root>
# Requires installed scworkbench and its existing dependencies; no downloads.
args <- commandArgs(TRUE)
library(scworkbench)
root <- if (length(args)) args[[1L]] else tempfile("sdk-tutorial-")
stopifnot(!file.exists(root)); dir.create(root)
project <- wb_operation_pack_scaffold(file.path(root, "Example Pack"),
  "scwbSdkTutorial", "sdktutorial", "Example Author", "author@example.org")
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
for (mode in c("owned", "stream")) {
  target <- paste0("scaled_", mode)
  result <- wb_operation_pack_sdk_run(f$bundle, operation, list(matrix = f$source,
    features = features, cell_set = f$cell_set, min_cells = 1L,
    output_matrix_id = target, output_mode = mode, chunk_size = 2L))
  if (inherits(result$result, "error")) stop(result$result)
  stopifnot(identical(as.matrix(wb_slice(result$result$session$staging_bundle,
    target, features = features, cells = f$selected)), expected))
  promotion <- wb_session_promote_current(f$bundle, result$result$session, outputs = "matrix")
  stopifnot(all(promotion$promoted$status == "ok"))
  wb_session_discard(result$result$session)
}
fresh <- wb_operation_pack_sdk_run(f$bundle, operation, list(matrix = "scaled_stream",
  features = features, cell_set = f$cell_set, min_cells = 1L,
  output_matrix_id = "scaled_fresh", factor = 1, offset = 0, chunk_size = 2L))
if (inherits(fresh$result, "error")) stop(fresh$result)
stopifnot(identical(as.matrix(wb_slice(fresh$result$session$staging_bundle,
  "scaled_fresh", features = features, cells = f$selected)), expected))
wb_session_promote_current(f$bundle, fresh$result$session, outputs = "matrix")
wb_session_discard(fresh$result$session)
audit <- wb_operation_pack_sdk_recipient(f$bundle,
  file.path(root, "relocated.bundle"), operation)
print(audit$evidence)
cat("SDK_CURRENT_INSTALLED_TUTORIAL_OK\n")
