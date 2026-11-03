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

test_current_runtime_sparse_axes_and_optional_defaults_contract <- function() {
  ns <- asNamespace("scworkbench"); axes <- get(".wb_pack_output_axes", ns)
  signal <- wb_prim_cell_vector_family(c("A", "A", "B", "B"),
    c("c3", "c1", "c2", "c3"), c(1, NA_real_, 3, 4))
  before <- serialize(signal, NULL)
  declaration <- list(name = "out", kind = "cell_vector_family", axis_source = "signal",
    key_axis = list(source = "input_keys", selector_parameter = "keys"), key_selector_parameter = "keys")
  actual <- axes(declaration, list(signal = signal), list(keys = c("B", "A")))
  stopifnot(identical(actual, list(cells = c("c3", "c1", "c2"), keys = c("B", "A"))),
    identical(serialize(signal, NULL), before),
    identical(axes(declaration, list(signal = signal), list(keys = "B")),
      list(cells = c("c2", "c3"), keys = "B")))
  for (keys in list(c("A", "A"), "foreign", character()))
    stopifnot(inherits(tryCatch(axes(declaration, list(signal = signal), list(keys = keys)), error = identity), "error"))
  project <- get(".wb_operation_pack_v2_params_to_catalog", ns)
  schema <- list(properties = list(keys = list(type = "array", items = list(type = "string"), default = list("b", "a")),
    dims = list(type = "array", items = list(type = "integer"), default = list(2L, 1L))))
  params <- project(schema)
  stopifnot(identical(params[[1L]]$default, c("b", "a")), identical(params[[2L]]$default, c(2L, 1L)))
  request <- list(); attr(request, "effective_cells") <- c("c3", "c1")
  stopifnot(identical(get(".wb_pack_context", ns)(request, list())$effective_cells, c("c3", "c1")))
  # Logical metadata supports the same declared reader alias while withholding
  # physical plan attributes and every numerical selection override.
  state <- new.env(parent = emptyenv()); state$used <- FALSE; state$reader_calls <- list()
  value <- structure(list(kind = "matrix", matrix_id = "m", dimensions = c(2L, 2L),
    feature_id = c("f2", "f1"), cell_id = c("c3", "c1"), meta = list()),
    class = "wb_primitive", native_intake_fragments = list(path = "/private/physical/plan"))
  declaration <- list(name = "matrix", kind = "matrix", read_mode = "metadata_only", reader_name = "metadata")
  operation <- list(); attr(operation, "primitive_contract") <- list(inputs = list(declaration))
  request <- list(current = TRUE, inputs = list(list(name = "matrix", descriptor = list(kind = "matrix"))),
    input_contracts = list(list(name = "matrix")), outputs = list())
  adapter <- get(".wb_operation_pack_v5_native_adapter", ns)(
    list(state = state, readers = list(matrix = function() stop("unscoped"))),
    request, operation, list(matrix = value), NULL, tempfile())
  metadata <- adapter$readers$metadata()
  stopifnot(is.null(adapter$readers$matrix), identical(metadata$feature_id, c("f2", "f1")),
    identical(metadata$cell_id, c("c3", "c1")), is.null(attr(metadata, "native_intake_fragments")),
    is.null(metadata$values), inherits(tryCatch(adapter$readers$metadata(cells = "c3"), error = identity), "error"))
  TRUE
}
