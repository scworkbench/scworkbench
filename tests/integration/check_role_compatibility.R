# Fast independent audit after check_role_selection.R stage PATH.
library(scworkbench)
path <- commandArgs(TRUE)[1]
for (pkg in c("scwbStatistics","scwbTrajectory","scwbRepresentation","scwbReferenceMap"))
  invisible(wb_operation_pack_load(pkg))
b <- wb_open_bundle(path)
m <- list(layer=wb_ref_entity("matrix","logrna"))
for (operation in c("scwbstatistics::matrix_group_reduce","scwbstatistics::grouped_detection_summary",
                    "scwbstatistics::feature_trend_spearman","scwbtrajectory::trajectory_de",
                    "scwbtrajectory::trajectory_smooth","scwbtrajectory::trajectory_route_smooth",
                    "scwbrepresentation::knn_pseudobulk")) {
  answer <- wb_client_compatibility(b,operation,"matrix",m)
  stopifnot(answer$status=="unique")
  cat("PASS verified numeric matrix",operation,"\n")
}
stopifnot(identical(wb_op_interface("scwbstatistics::markers_wilcox_seurat")$inputs$clusters$vector_selection$role,"clustering"))
stopifnot(identical(as.character(unlist(wb_op_interface("scwbstatistics::table_group_reduce")$inputs$table$column_parameters)), c("group_columns","value_columns")))
wb_close_bundle(b)
