# Native primitive declarations lower into the existing transition machinery.
# This first checkpoint admits only whole, non-cell table primitives. Matrix
# contracts are deliberately unavailable pending the serial trust review.
.wb_operation_pack_v5_schema <- function(kind = c("manifest", "request", "receipt")) {
  kind <- match.arg(kind)
  name <- if (kind == "manifest") "operation-pack-v5.schema.json" else
    paste0("operation-pack-transition-", kind, "-v5.schema.json")
  path <- system.file("protocol", name, package = "scworkbench")
  if (!nzchar(path)) path <- file.path("inst", "protocol", name)
  .wb_operation_pack_v2_read_schema(normalizePath(path, mustWork = TRUE))
}

.wb_operation_pack_v5_schema_assert <- function(value, kind,
    code = "OPERATION_PACK_MANIFEST_SCHEMA_INVALID") {
  result <- .wb_json_schema_validate_2020(value, .wb_operation_pack_v5_schema(kind))
  if (!isTRUE(result$ok)) .wb_operation_pack_v3_error(code,
    paste0("ABI5 ", kind, " failed at ", result$path, ": ", result$message), "outer_schema")
  invisible(TRUE)
}

.wb_operation_pack_v5_lower_operation <- function(op) {
  out <- op
  out$cell_axis_policy <- out$trust_policy <- NULL
  out$inputs <- lapply(op$inputs, function(input) input[c("name", "kind", "required", "alignment")])
  output_names <- vapply(op$outputs, `[[`, character(1), "name")
  out$outputs <- lapply(op$outputs, function(output) list(
    name = output$name, category = "terminal_artifact", kind = output$kind,
    storage_profile = "terminal_primitive_v1", allocated_id_key = paste0(output$name, "_id"),
    required = TRUE, promotion_group = "primitives", table_type = output$table_type))
  out$dimension_policies <- lapply(op$outputs, function(output)
    list(output = output$name, policy = "data_dependent_table_v1"))
  out$promotion_closure <- stats::setNames(lapply(output_names, function(x)
    unname(as.list(output_names))), output_names)
  out$replay_equivalence <- stats::setNames(as.list(rep("exact_canonical_value",
    length(output_names))), output_names)
  out$provenance_reads <- lapply(op$inputs, function(input) list(
    name = paste0("core_reference_", input$name),
    category = "authenticated_core_provenance_snapshot", kind = "artifact_ancestry",
    reader = "read_artifact_ancestry", input = input$name,
    activation = "when_resolved_from_artifact", lifecycle_policy = "require_current"))
  attr(out, "primitive_contract") <- op
  out
}

.wb_operation_pack_v5_normalize <- function(manifest, package = NULL,
    package_description = NULL) {
  .wb_operation_pack_v5_schema_assert(manifest, "manifest")
  .wb_operation_pack_assert(!manifest$namespace %in% .wb_operation_pack_reserved_namespaces(),
    "OPERATION_PACK_NAMESPACE_RESERVED", "Operation-pack namespace is reserved.")
  .wb_operation_pack_assert(identical(manifest$identity_scheme, .wb_operation_pack_identity_scheme()),
    "OPERATION_PACK_IDENTITY_SCHEME_MISMATCH", "ABI5 requires canonical JSON v1.")
  version <- as.character(utils::packageVersion("scworkbench"))
  .wb_operation_pack_assert(utils::compareVersion(version, manifest$compatibility$scworkbench$minimum) >= 0 &&
    utils::compareVersion(version, manifest$compatibility$scworkbench$maximum_exclusive) < 0,
    "OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE", "ABI5 excludes the current engine version.")
  if (!is.null(package)) .wb_operation_pack_assert(identical(package, manifest$package$name),
    "OPERATION_PACK_PACKAGE_IDENTITY_MISMATCH", "Installed R package name differs.")
  if (!is.null(package_description)) .wb_operation_pack_assert(identical(
    package_description$Version, manifest$package$version),
    "OPERATION_PACK_PACKAGE_IDENTITY_MISMATCH", "Installed R package version differs.")
  for (op in manifest$operations) {
    .wb_operation_pack_v2_param_profile_validate(op$params_schema, op$qualified_name)
    input_names <- vapply(op$inputs, `[[`, character(1), "name")
    for (output in op$outputs) {
      .wb_operation_pack_assert(all(unlist(output$depends_on) %in% input_names),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Output dependency names an undeclared input.")
      if (output$kind == "feature_table") {
        source <- Filter(function(x) identical(x$name, output$axis_source), op$inputs)
        .wb_operation_pack_assert(length(source) == 1L && source[[1]]$kind == "feature_table" &&
          output$axis_source %in% unlist(output$depends_on),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Feature output requires a declared feature-table axis source dependency.")
      }
    }
  }
  lowered <- manifest
  lowered$operations <- lapply(manifest$operations, .wb_operation_pack_v5_lower_operation)
  .wb_operation_pack_v3_semantic_validate(lowered, validated_successor = TRUE)
  manifest
}

.wb_operation_pack_v5_identity <- function(manifest, source_sha256, pack_content_identity) {
  definitions <- stats::setNames(lapply(manifest$operations, function(op)
    .wb_operation_pack_v2_id("scworkbench.operation_pack.definition.v5", op)),
    vapply(manifest$operations, `[[`, character(1), "qualified_name"))
  definitions <- definitions[order(names(definitions), method = "radix")]
  manifest_id <- .wb_operation_pack_v2_id("scworkbench.operation_pack.manifest.v5", manifest)
  entry <- .wb_operation_pack_v2_id("scworkbench.operation_pack.entry_point.v2",
    list(backend = manifest$backend, package = manifest$package, value = manifest$entry_point))
  pack <- .wb_operation_pack_v2_id("scworkbench.operation_pack.pack.v5",
    list(scheme = "scworkbench.operation_pack.pack.v5", manifest_sha256 = manifest_id$sha256,
      namespace = manifest$namespace, package = manifest$package, backend = manifest$backend,
      entry_point = manifest$entry_point,
      operation_definition_sha256 = lapply(definitions, `[[`, "sha256"),
      pack_content_sha256 = pack_content_identity$sha256))
  list(identity_scheme = .wb_operation_pack_identity_scheme(),
    schema_version = manifest$schema_version, pack_abi_version = "5",
    namespace = manifest$namespace, package = manifest$package, backend = manifest$backend,
    compatibility = manifest$compatibility, entry_point = manifest$entry_point,
    manifest_source_identity = list(scheme = "scworkbench.operation_pack.manifest_source.bytes.v1",
      sha256 = source_sha256), manifest_identity = manifest_id, manifest_sha256 = manifest_id$sha256,
    operation_definition_identities = definitions,
    operation_definition_sha256 = lapply(definitions, `[[`, "sha256"),
    distribution_identity = pack_content_identity, entry_point_identity = entry,
    pack_identity = pack, pack_sha256 = pack$sha256)
}

.wb_operation_pack_v5_catalog_definition <- function(op) {
  definition <- .wb_operation_pack_v3_catalog_definition(.wb_operation_pack_v5_lower_operation(op))
  definition$pack_abi_version <- "5"
  definition$v5_definition <- op
  definition$cell_axis_policy <- "none"
  names <- vapply(op$inputs, `[[`, character(1), "name")
  definition$coverage <- stats::setNames(as.list(rep("reference_only", length(names))), names)
  definition
}
