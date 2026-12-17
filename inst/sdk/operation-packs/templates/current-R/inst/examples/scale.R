# Transform two selected feature rows and check their values.
library(scworkbench)
wb_operation_pack_load("@PACKAGE@")
f <- wb_operation_pack_sdk_matrix_fixture(tempfile(), "fragmented")
rows <- f$features[c(3L, 1L)]
z <- wb_session_run_op(wb_session_new(), f$bundle, "@NAMESPACE@::scale_matrix",
  inputs = list(matrix = f$source, features = rows, cell_set = f$cell_set,
                min_cells = 1L, output_matrix_id = "scaled", chunk_size = 2L))
values <- wb_slice(wb_session_view(z$session), "scaled", features = rows, cells = f$selected)
stopifnot(identical(as.matrix(values), f$values[rows, f$selected, drop = FALSE] * 2 + 1))
invisible(wb_session_discard(z$session))
wb_close_bundle(f$bundle)
