# ABI7 preserves the selected legacy operation contract and adds only native
# table/space declarations. It uses the existing registry and executor.
.wb_operation_pack_v7_schema <- function(kind = c("manifest", "request", "receipt")) {
  kind <- match.arg(kind)
  name <- if (kind == "manifest") "operation-pack-v7.schema.json" else
    paste0("operation-pack-transition-", kind, "-v7.schema.json")
  path <- system.file("protocol", name, package = "scworkbench")
  if (!nzchar(path)) path <- file.path("inst", "protocol", name)
  .wb_operation_pack_v2_read_schema(normalizePath(path, mustWork = TRUE))
}
.wb_operation_pack_v7_schema_assert <- function(value, kind,
    code = "OPERATION_PACK_MANIFEST_SCHEMA_INVALID") {
  result <- .wb_json_schema_validate_2020(value, .wb_operation_pack_v7_schema(kind))
  if (!isTRUE(result$ok)) .wb_operation_pack_v3_error(code,
    paste0("ABI7 ", kind, " failed at ", result$path, ": ", result$message), "outer_schema")
  invisible(TRUE)
}
.wb_operation_pack_v7_normalizer <- function(abi) switch(abi,
  `3` = .wb_operation_pack_v3_normalize, `4` = .wb_operation_pack_v4_normalize,
  `5` = .wb_operation_pack_v5_normalize, `7` = .wb_operation_pack_v7_native_normalize)
.wb_operation_pack_v7_normalize <- function(manifest, package = NULL, package_description = NULL) {
  .wb_operation_pack_v7_schema_assert(manifest, "manifest")
  names <- vapply(manifest$operations, `[[`, character(1), "qualified_name")
  .wb_operation_pack_assert(!anyDuplicated(names) && !anyDuplicated(names(manifest$operation_abis)) &&
    setequal(names, names(manifest$operation_abis)), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
    "operation_abis must name each operation exactly once.")
  .wb_operation_pack_assert(utils::compareVersion(manifest$compatibility$scworkbench$minimum,
    "0.1.3") >= 0L, "OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE",
    "ABI7 requires an explicit minimum scworkbench version of 0.1.3.")
  for (abi in unique(unlist(manifest$operation_abis, use.names = FALSE)))
    .wb_operation_pack_v7_normalizer(abi)(.wb_operation_pack_v6_project(manifest, abi),
      package, package_description)
  manifest
}
.wb_operation_pack_v7_native_normalize <- function(manifest, package = NULL, package_description = NULL) {
  schema <- .wb_operation_pack_v7_schema("manifest")
  schema$properties$operations$items <- list(`$ref` = "#/$defs/operation")
  schema$required <- setdiff(schema$required, "operation_abis")
  checked <- .wb_json_schema_validate_2020(manifest, schema)
  .wb_operation_pack_assert(isTRUE(checked$ok), "OPERATION_PACK_MANIFEST_SCHEMA_INVALID",
    paste0("Native ABI7 failed at ", checked$path, ": ", checked$message))
  .wb_operation_pack_assert(!manifest$namespace %in% .wb_operation_pack_reserved_namespaces() &&
    identical(manifest$identity_scheme, .wb_operation_pack_identity_scheme()),
    "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Invalid native namespace or identity scheme.")
  .wb_operation_pack_assert(utils::compareVersion(as.character(utils::packageVersion("scworkbench")),
    manifest$compatibility$scworkbench$minimum) >= 0 &&
    utils::compareVersion(as.character(utils::packageVersion("scworkbench")),
    manifest$compatibility$scworkbench$maximum_exclusive) < 0,
    "OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE", "ABI7 excludes the current engine version.")
  if (!is.null(package)) .wb_operation_pack_assert(identical(package, manifest$package$name),
    "OPERATION_PACK_PACKAGE_IDENTITY_MISMATCH", "Installed package name differs.")
  if (!is.null(package_description)) .wb_operation_pack_assert(identical(package_description$Version,
    manifest$package$version), "OPERATION_PACK_PACKAGE_IDENTITY_MISMATCH", "Installed package version differs.")
  for (op in manifest$operations) {
    .wb_operation_pack_v2_param_profile_validate(op$params_schema, op$qualified_name)
    input_names <- vapply(op$inputs, `[[`, character(1), "name")
    .wb_operation_pack_assert(op$cell_axis_policy != "none" ||
      !any(vapply(op$inputs, function(x) x$participation == "cell_filter", logical(1))),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "No-cell operations cannot filter cells.")
    for (output in op$outputs) {
      .wb_operation_pack_assert(all(unlist(output$depends_on) %in% input_names),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Undeclared output dependency.")
      if (output$kind %in% c("feature_table", "space", "space_2d")) {
        source <- Filter(function(x) identical(x$name, output$axis_source), op$inputs)
        allowed <- if (output$kind == "feature_table") "feature_table" else c("space", "space_2d")
        valid <- length(source) == 1L && source[[1]]$kind %in% allowed &&
          output$axis_source %in% unlist(output$depends_on)
        if (output$kind %in% c("space", "space_2d")) valid <- valid &&
          identical(op$params_schema$properties[[output$space_id_parameter]]$type, "string") &&
          output$space_id_parameter %in% unlist(op$params_schema$required)
        .wb_operation_pack_assert(valid, "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
          "Output requires a compatible axis-source dependency and required string space ID parameter.")
      }
    }
  }
  lowered <- manifest
  lowered$operations <- lapply(manifest$operations, .wb_operation_pack_v7_lower_operation)
  .wb_operation_pack_v3_semantic_validate(lowered, validated_successor = TRUE,
    native_terminal_kinds = c("space", "space_2d"))
  manifest
}
.wb_operation_pack_v7_lower_operation <- function(op) {
  out <- .wb_operation_pack_v5_lower_operation(op)
  out$outputs <- lapply(op$outputs, function(output) {
    space <- output$kind %in% c("space", "space_2d")
    value <- list(name = output$name,
      category = if (space) "terminal_materialization" else "terminal_artifact",
      kind = output$kind, storage_profile = if (space) {if (output$kind == "space_2d") "space_2d_dense_v1" else "space_dense_v1"} else "terminal_primitive_v1",
      allocated_id_key = paste0(output$name, "_id"), required = TRUE, promotion_group = "primitives")
    if (space) value$materialized_by_terminals <- as.list(output$name) else value$table_type <- output$table_type
    value
  })
  names <- vapply(op$outputs, `[[`, character(1), "name")
  out$promotion_closure <- stats::setNames(lapply(names, function(x) as.list(sort(names, method = "radix"))), names)
  out$dimension_policies <- lapply(Filter(function(x) x$kind %in% c("feature_table", "obs_table"), op$outputs),
    function(x) list(output = x$name, policy = "data_dependent_table_v1"))
  out$publication_policies <- lapply(Filter(function(x) x$kind %in% c("space", "space_2d"), op$outputs),
    function(x) list(output = x$name, policy = "native_space_add_v7", target_kind = x$kind,
      target_id_parameter = x$space_id_parameter))
  attr(out, "primitive_contract") <- op
  out
}
.wb_operation_pack_v7_native_identity <- function(manifest, source_sha256, pack_content_identity) {
  # The layout is shared; every changed scientific identity is versioned.
  value <- .wb_operation_pack_v5_identity(manifest, source_sha256, pack_content_identity)
  definitions <- lapply(manifest$operations, function(op)
    .wb_operation_pack_v2_id("scworkbench.operation_pack.definition.v7", op))
  names(definitions) <- vapply(manifest$operations, `[[`, character(1), "qualified_name")
  definitions <- definitions[order(names(definitions), method = "radix")]
  value$pack_abi_version <- "7"
  value$operation_definition_identities <- definitions
  value$operation_definition_sha256 <- lapply(definitions, `[[`, "sha256")
  value$manifest_identity <- .wb_operation_pack_v2_id("scworkbench.operation_pack.manifest.v7", manifest)
  value$manifest_sha256 <- value$manifest_identity$sha256
  value$pack_identity <- .wb_operation_pack_v2_id("scworkbench.operation_pack.pack.v7",
    list(manifest_identity = value$manifest_identity, distribution_identity = pack_content_identity,
      operation_definition_identities = definitions))
  value$pack_sha256 <- value$pack_identity$sha256
  value
}
.wb_operation_pack_v7_identity_function <- function(abi) switch(abi,
  `3` = .wb_operation_pack_v3_identity, `4` = .wb_operation_pack_v4_identity,
  `5` = .wb_operation_pack_v5_identity, `7` = .wb_operation_pack_v7_native_identity)
.wb_operation_pack_v7_identity <- function(manifest, source_sha256, pack_content_identity) {
  routes <- sort(unique(unlist(manifest$operation_abis, use.names = FALSE)), method = "radix")
  identities <- stats::setNames(lapply(routes, function(abi)
    .wb_operation_pack_v7_identity_function(abi)(.wb_operation_pack_v6_project(manifest, abi),
      source_sha256, pack_content_identity)), routes)
  value <- .wb_operation_pack_v7_native_identity(manifest, source_sha256, pack_content_identity)
  value$operation_definition_identities <- stats::setNames(lapply(manifest$operations, function(op)
    identities[[manifest$operation_abis[[op$qualified_name]]]]$operation_definition_identities[[op$qualified_name]]),
    vapply(manifest$operations, `[[`, character(1), "qualified_name"))
  value$operation_definition_identities <- value$operation_definition_identities[
    order(names(value$operation_definition_identities), method = "radix")]
  value$operation_definition_sha256 <- lapply(value$operation_definition_identities, `[[`, "sha256")
  value$operation_abis <- manifest$operation_abis
  value$route_identities <- identities
  value$pack_identity <- .wb_operation_pack_v2_id("scworkbench.operation_pack.container.v7",
    list(manifest_identity = value$manifest_identity, distribution_identity = pack_content_identity,
      operation_abis = manifest$operation_abis, route_pack_identities = lapply(identities, `[[`, "pack_identity")))
  value$pack_sha256 <- value$pack_identity$sha256
  value
}
.wb_operation_pack_v7_catalog_definition <- function(op, manifest) {
  abi <- manifest$operation_abis[[op$qualified_name]]
  if (abi != "7") return((switch(abi, `3` = .wb_operation_pack_v3_catalog_definition,
    `4` = .wb_operation_pack_v4_catalog_definition, `5` = .wb_operation_pack_v5_catalog_definition))(op))
  definition <- .wb_operation_pack_v3_catalog_definition(.wb_operation_pack_v7_lower_operation(op))
  definition$pack_abi_version <- "7"
  definition$v7_definition <- op
  definition$cell_axis_policy <- op$cell_axis_policy
  definition$coverage <- stats::setNames(lapply(op$inputs, function(input)
    if (input$participation == "reference") "reference_only" else "cell_indexed"),
    vapply(op$inputs, `[[`, character(1), "name"))
  definition
}

# Shared catalog/promotion classification; legacy matrix behavior is unchanged.
.wb_operation_pack_direct_materialization <- function(definition, name, kind) {
  if (!is.null(definition$current_definition) && kind %in% c("matrix", "space", "space_2d")) return(TRUE)
  if ((definition$pack_abi_version %||% "") %in% c("5") && identical(kind, "matrix")) return(TRUE)
  if (!identical(definition$pack_abi_version %||% "", "7")) return(FALSE)
  output <- Filter(function(x) identical(x$name, name), definition$v3_definition$outputs)
  length(output) == 1L && identical(output[[1]]$category, "terminal_materialization") &&
    identical(output[[1]]$kind, kind) && kind %in% c("space", "space_2d")
}
