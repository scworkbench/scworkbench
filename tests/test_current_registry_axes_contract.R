test_current_registry_axis_dependency_and_family_groups_contract <- function() {
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  ns <- asNamespace("scworkbench")
  m <- list(schema_version = "scworkbench.operation_pack.current", namespace = "registryfixture",
    package = list(name = "scwbRegistryFixture", version = "0.1.0"), backend = "R",
    entry_point = "scwbRegistryFixture::register_operation_pack", operations = list(list(
      name = "labels", qualified_name = "registryfixture::labels", runner = ".run",
      title = "Labels", description = "Selected session cells", inputs = list(),
      registry_reads = list(list(name = "cells", kind = "session_cell_axis")),
      outputs = list(list(name = "labels", kind = "cell_vector", axis_source = "cells", value_kind = "categorical")),
      params_schema = list(type = "object"))))
  normalize <- get(".wb_pack_normalize", ns)
  stopifnot(identical(normalize(m), m))
  bad <- m; bad$operations[[1L]]$registry_reads <- NULL
  e <- tryCatch(normalize(bad), error = identity)
  stopifnot(inherits(e, "error"), e$code == "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID")
  b <- wb_init_bundle(file.path(root, "bundle")); on.exit(wb_close_bundle(b), add = TRUE, after = FALSE)
  cells <- c("c2", "c1")
  declaration <- list(name = "out", kind = "cell_vector_family", axis_source = "matrix", value_kind = "continuous",
    key_groups = list(required_keys = list("count"), optional_groups = list(list(name = "optional", keys = list("a", "b")))))
  request <- list(current = TRUE, outputs = list(list(name = "out", descriptor = list(writer = "write_terminal_primitive"))))
  adapter <- function() get(".wb_operation_pack_v2_capability_adapter", ns)(request,
    list(outputs = list(declaration)), list(matrix = structure(list(kind = "matrix", cell_id = cells), class = "wb_primitive")), root, b)
  for (keys in list("a", c("count", "a"), c("a", "b", "count"), c("count", "foreign"))) {
    value <- wb_prim_cell_vector_family(rep(keys, each = 2L), rep(cells, length(keys)), rep(pi, length(keys) * 2L))
    e <- tryCatch(adapter()$writers$write_terminal_primitive("out", value), error = identity)
    stopifnot(inherits(e, "error"), e$code == "PRIMITIVE_OUTPUT_AXIS_INVALID")
  }
  value <- wb_prim_cell_vector_family(rep(c("count", "a", "b"), each = 2L), rep(cells, 3L), rep(pi, 6L))
  a <- adapter(); a$writers$write_terminal_primitive("out", value)
  stopifnot(identical(readRDS(file.path(root, "outputs/out/payload.rds")), value))
  TRUE
}
