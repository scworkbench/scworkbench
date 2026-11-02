# ABI6 is an R pack container, not a new execution or primitive contract.
# Each unchanged operation is validated/lowered by its explicitly selected ABI.
.wb_operation_pack_v6_project <- function(manifest, abi) {
  out <- manifest
  out$operation_abis <- NULL
  out$schema_version <- paste0("scworkbench.operation_pack.v", abi)
  out$pack_abi_version <- abi
  out$compatibility$pack_abi <- list(minimum = abi, maximum = abi)
  out$operations <- Filter(function(op) identical(
    manifest$operation_abis[[op$qualified_name]], abi), manifest$operations)
  out
}

.wb_operation_pack_v6_normalize <- function(manifest, package = NULL,
                                           package_description = NULL) {
  path <- system.file("protocol", "operation-pack-v6.schema.json", package = "scworkbench")
  if (!nzchar(path)) path <- file.path("inst", "protocol", "operation-pack-v6.schema.json")
  schema <- .wb_operation_pack_v2_read_schema(normalizePath(path, mustWork = TRUE))
  result <- .wb_json_schema_validate_2020(manifest, schema)
  .wb_operation_pack_assert(isTRUE(result$ok), "OPERATION_PACK_MANIFEST_SCHEMA_INVALID",
    paste0("ABI6 container failed at ", result$path, ": ", result$message))
  names <- vapply(manifest$operations, function(op)
    as.character(op$qualified_name %||% "")[1], character(1))
  .wb_operation_pack_assert(!anyDuplicated(names) && all(nzchar(names)) &&
    !anyDuplicated(names(manifest$operation_abis)) &&
    setequal(names, names(manifest$operation_abis)),
    "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
    "operation_abis must name every qualified operation exactly once, with no extras.")
  .wb_operation_pack_assert(utils::compareVersion(
    manifest$compatibility$scworkbench$minimum, "0.1.2") >= 0L,
    "OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE",
    "ABI6 coexistence requires an explicit scworkbench minimum of 0.1.2 or newer.")
  for (abi in unique(unlist(manifest$operation_abis, use.names = FALSE))) {
    normalize <- if (abi == "5") .wb_operation_pack_v5_normalize else .wb_operation_pack_v3_normalize
    normalize(.wb_operation_pack_v6_project(manifest, abi), package, package_description)
  }
  manifest
}

.wb_operation_pack_v6_identity <- function(manifest, source_sha256, pack_content_identity) {
  routes <- stats::setNames(lapply(sort(unique(unlist(manifest$operation_abis,
    use.names = FALSE)), method = "radix"), function(abi) {
    identity <- if (abi == "5") .wb_operation_pack_v5_identity else .wb_operation_pack_v3_identity
    identity(.wb_operation_pack_v6_project(manifest, abi), source_sha256, pack_content_identity)
  }), sort(unique(unlist(manifest$operation_abis, use.names = FALSE)), method = "radix"))
  definitions <- stats::setNames(lapply(manifest$operations, function(op)
    routes[[manifest$operation_abis[[op$qualified_name]]]]$
      operation_definition_identities[[op$qualified_name]]),
    vapply(manifest$operations, `[[`, character(1), "qualified_name"))
  definitions <- definitions[order(names(definitions), method = "radix")]
  manifest_id <- .wb_operation_pack_v2_id("scworkbench.operation_pack.manifest.v6", manifest)
  entry <- .wb_operation_pack_v2_id("scworkbench.operation_pack.entry_point.v2",
    list(backend = manifest$backend, package = manifest$package, value = manifest$entry_point))
  pack <- .wb_operation_pack_v2_id("scworkbench.operation_pack.pack.v6",
    list(manifest_identity = manifest_id, distribution_identity = pack_content_identity,
      operation_abis = manifest$operation_abis,
      route_pack_identities = lapply(routes, `[[`, "pack_identity")))
  list(identity_scheme = .wb_operation_pack_identity_scheme(),
    schema_version = manifest$schema_version, pack_abi_version = "6",
    namespace = manifest$namespace, package = manifest$package, backend = manifest$backend,
    compatibility = manifest$compatibility, entry_point = manifest$entry_point,
    manifest_source_identity = list(scheme = "scworkbench.operation_pack.manifest_source.bytes.v1",
      sha256 = source_sha256), manifest_identity = manifest_id, manifest_sha256 = manifest_id$sha256,
    operation_definition_identities = definitions,
    operation_definition_sha256 = lapply(definitions, `[[`, "sha256"),
    operation_abis = manifest$operation_abis, route_identities = routes,
    distribution_identity = pack_content_identity, entry_point_identity = entry,
    pack_identity = pack, pack_sha256 = pack$sha256)
}

.wb_operation_pack_v6_catalog_definition <- function(op, manifest) {
  abi <- manifest$operation_abis[[op$qualified_name]]
  (if (abi == "5") .wb_operation_pack_v5_catalog_definition else
    .wb_operation_pack_v3_catalog_definition)(op)
}

# Existing frozen transition schemas authenticate route projections. Their pack
# identity seals the projected declaration and the actual WHOLE distribution;
# manifest_source_identity is the actual container's original installed bytes.
# No old schema, identity scheme, executor or retained-record format is changed.
.wb_operation_pack_registration_for_operation <- function(registration, op_name) {
  if (!inherits(registration, "wb_operation_pack_registration_v6") &&
      !inherits(registration, "wb_operation_pack_registration_v7") &&
      !inherits(registration, "wb_operation_pack_registration_v8") &&
      !inherits(registration, "wb_operation_pack_registration_v9")) return(registration)
  abi <- registration$manifest$operation_abis[[op_name]]
  .wb_operation_pack_assert(!is.null(abi), "OPERATION_PACK_INCOMPATIBLE",
    "Operation has no authenticated ABI selection.")
  registration$identity <- registration$identity$route_identities[[abi]]
  registration$manifest <- .wb_operation_pack_v6_project(registration$manifest, abi)
  registration$protocol_version <- abi
  class(registration) <- c(if (abi == "9") "wb_operation_pack_registration_v9_native", if (abi == "8") "wb_operation_pack_registration_v8_native", if (abi == "7") "wb_operation_pack_registration_v7_native",
    if (abi %in% c("4", "8")) "wb_operation_pack_registration_v4", if (abi %in% c("5","9")) "wb_operation_pack_registration_v5",
    "wb_operation_pack_registration_v3", "wb_operation_pack_registration_v2",
    "wb_operation_pack_registration", "list")
  registration
}
