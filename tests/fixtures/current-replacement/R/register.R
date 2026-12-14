.summary <- function(writers, target) {
  writers$write_terminal_primitive("summary", scworkbench::wb_prim_obs_table(
    data.frame(target = target), "replacement", "generic"))
}

.add_matrix <- function(readers, writers, params, context) {
  x <- readers$matrix()
  writers$write_matrix("matrix", scworkbench::wb_prim_matrix_values(
    as.matrix(x$values) * .25 - .5, x$feature_id, x$cell_id))
}

.replace_matrix <- function(readers, writers, params, context) {
  x <- readers$matrix()
  values <- as.matrix(x$values)
  writers$write_matrix("matrix", scworkbench::wb_prim_matrix_values(
    sweep(values, 2L, colSums(values), "/"), x$feature_id, x$cell_id))
  .summary(writers, params$target)
}

.add_space <- function(readers, writers, params, context) {
  x <- readers$x()
  writers$write_space("result", scworkbench::wb_prim_space_values(x$values + 1))
}

.replace_space <- function(readers, writers, params, context) {
  x <- readers$x()
  writers$write_space("result", scworkbench::wb_prim_space_values(x$values + 100))
  .summary(writers, params$target)
}

register_operation_pack <- function() scworkbench::wb_operation_pack_register(
  system.file("scworkbench", "operation-pack.json", package = "scwbReplacementTest"),
  list(`replacementtest::add_matrix` = .add_matrix,
       `replacementtest::add_space` = .add_space,
       `replacementtest::replace_matrix` = .replace_matrix,
       `replacementtest::replace_space` = .replace_space))
