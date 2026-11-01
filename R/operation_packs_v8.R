# ABI8 changes only graph source admission: completed staged occurrences may
# be read without inventing a retained artifact. Graph output remains ABI4.
.wb_operation_pack_v8_schema <- function(kind = c("manifest", "request", "receipt")) {
  kind <- match.arg(kind)
  name <- if (kind == "manifest") "operation-pack-v8.schema.json" else
    paste0("operation-pack-transition-", kind, "-v8.schema.json")
  path <- system.file("protocol", name, package = "scworkbench")
  if (!nzchar(path)) path <- file.path("inst", "protocol", name)
  .wb_operation_pack_v2_read_schema(normalizePath(path, mustWork = TRUE))
}
.wb_operation_pack_v8_schema_assert <- function(value, kind,
    code = "OPERATION_PACK_MANIFEST_SCHEMA_INVALID") {
  checked <- .wb_json_schema_validate_2020(value, .wb_operation_pack_v8_schema(kind))
  if (!isTRUE(checked$ok)) .wb_operation_pack_v3_error(code,
    paste0("ABI8 ", kind, " failed at ", checked$path, ": ", checked$message), "outer_schema")
  invisible(TRUE)
}
.wb_operation_pack_v8_normalize <- function(manifest, package = NULL, package_description = NULL) {
  .wb_operation_pack_v8_schema_assert(manifest, "manifest")
  .wb_operation_pack_assert(utils::compareVersion(manifest$compatibility$scworkbench$minimum,
    "0.1.4") >= 0L, "OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE", "ABI8 requires core 0.1.4.")
  # Validate unchanged semantics at their existing owner, without projecting
  # the execution identity or accepting new fields under a frozen ABI4 schema.
  old <- manifest; old$schema_version <- "scworkbench.operation_pack.v4"
  old$pack_abi_version <- "4"; old$compatibility$pack_abi <- list(minimum = "4", maximum = "4")
  old$compatibility$process_protocol <- NULL
  old$operations <- lapply(old$operations, function(op) {
    op$inputs <- lapply(op$inputs, function(x) {x$source_policy <- NULL; x}); op
  })
  .wb_operation_pack_v4_normalize(old, package, package_description)
  manifest
}
.wb_operation_pack_v8_identity <- function(manifest, source_sha256, pack_content_identity) {
  value <- .wb_operation_pack_v4_identity(manifest, source_sha256, pack_content_identity)
  definitions <- stats::setNames(lapply(manifest$operations, function(op)
    .wb_operation_pack_v2_id("scworkbench.operation_pack.definition.v8", op)),
    vapply(manifest$operations, `[[`, character(1), "qualified_name"))
  definitions <- definitions[order(names(definitions), method = "radix")]
  value$pack_abi_version <- "8"; value$operation_definition_identities <- definitions
  value$operation_definition_sha256 <- lapply(definitions, `[[`, "sha256")
  value$manifest_identity <- .wb_operation_pack_v2_id("scworkbench.operation_pack.manifest.v8", manifest)
  value$manifest_sha256 <- value$manifest_identity$sha256
  value$pack_identity <- .wb_operation_pack_v2_id("scworkbench.operation_pack.pack.v8",
    list(manifest_identity = value$manifest_identity, distribution_identity = pack_content_identity,
      operation_definition_identities = definitions))
  value$pack_sha256 <- value$pack_identity$sha256
  value
}
.wb_operation_pack_v8_catalog_definition <- function(op) {
  definition <- .wb_operation_pack_v4_catalog_definition(op)
  definition$pack_abi_version <- "8"
  definition
}
