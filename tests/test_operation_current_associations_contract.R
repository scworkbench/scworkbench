test_current_named_io_closure_and_feature_association_contract <- function() {
  ns <- asNamespace("scworkbench")
  normalize <- get(".wb_pack_normalize", ns)
  bad <- function(expr, code) {
    e <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(e, "error"), identical(e$code, code))
  }
  ports <- c("one", "two", "three")
  op <- list(name = "combine", qualified_name = "contracttables::combine", runner = ".run",
    title = "Combine", description = "Core declaration fixture",
    inputs = lapply(ports, function(n) list(name = n, kind = "obs_table", participation = "reference")),
    outputs = lapply(ports, function(n) list(name = n, kind = "obs_table", table_type = "generic", entity_kind = "observation")),
    params_schema = list(type = "object", properties = structure(list(), names = character()), additionalProperties = FALSE),
    promotion_closure = setNames(rep(list(as.list(ports)), 3L), ports))
  m <- list(schema_version = "scworkbench.operation_pack.current", namespace = "contracttables",
    package = list(name = "scwbContractTables", version = "0.1.0"), backend = "R",
    entry_point = "scwbContractTables::register_operation_pack", operations = list(op))
  stopifnot(identical(normalize(m), m))
  for (change in list(function(x) {x$one <- NULL; x},
      function(x) {x$one <- list("two"); x},
      function(x) {x$one <- list("one", "foreign"); x},
      function(x) {x$one <- list("one", "two"); x})) {
    n <- m; n$operations[[1L]]$promotion_closure <- change(op$promotion_closure)
    bad(normalize(n), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID")
  }
  n <- m; n$operations[[1L]]$outputs[[1L]] <- list(name = "one", kind = "feature_table", table_type = "generic",
    feature_associations = list(policy = "supplied"))
  stopifnot(identical(normalize(n), n))
  n$operations[[1L]]$outputs[[1L]]$axis_source <- "one"
  bad(normalize(n), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID")
  n$operations[[1L]]$outputs[[1L]]$axis_source <- NULL
  n$operations[[1L]]$outputs[[1L]]$feature_associations$registry_source <- "two"
  bad(normalize(n), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID")
  TRUE
}

test_current_inherited_feature_axis_and_supplied_rows_writer_contract <- function() {
  ns <- asNamespace("scworkbench")
  b <- wb_init_bundle(tempfile("current-feature-owner-")); on.exit(wb_close_bundle(b))
  source <- wb_prim_feature_table(data.frame(feature_id = c("a", "b"), value = c(pi, 1e-300)))
  declaration <- list(name = "out", kind = "feature_table", axis_source = "in", table_type = "generic")
  request <- list(current = TRUE, outputs = list(list(name = "out", descriptor = list(writer = "write_terminal_primitive"))))
  inputs <- list(`in` = source)
  stage <- tempfile(); dir.create(stage); on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  adapter <- get(".wb_operation_pack_v2_capability_adapter", ns)(request,
    list(outputs = list(declaration)), inputs, stage, b)
  e <- tryCatch(adapter$writers$write_terminal_primitive("out",
    wb_prim_feature_table(source$table[2:1, ])), error = identity)
  stopifnot(inherits(e, "error"), e$code == "PRIMITIVE_OUTPUT_AXIS_INVALID")
  declaration$axis_source <- NULL; declaration$feature_associations <- list(policy = "supplied")
  rows <- wb_prim_feature_table(source$table[c(2, 1, 2), ])
  adapter <- get(".wb_operation_pack_v2_capability_adapter", ns)(request,
    list(outputs = list(declaration)), inputs, stage, b)
  adapter$writers$write_terminal_primitive("out", rows)
  stopifnot(identical(readRDS(file.path(stage, "outputs", "out", "payload.rds")), rows))
  TRUE
}
