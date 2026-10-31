test_operation_pack_v6_manifest_contract <- function() {
  root <- tempfile('coexistence_manifest_'); dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  project <- wb_operation_pack_scaffold(file.path(root, 'pack'), 'scwbMixedAdmission',
    'mixedadmission', 'Fixture Author', 'fixture@example.org', template = 'coexistence')
  manifest <- jsonlite::read_json(project$manifest, simplifyVector = FALSE)
  report <- wb_operation_pack_manifest_validate(project$manifest)
  stopifnot(report$ok, !report$activated, report$identity$pack_abi_version == '6',
    identical(manifest$operation_abis, report$identity$operation_abis))
  for (abi in c('3','5')) {
    projection <- .wb_operation_pack_v6_project(manifest, abi)
    old <- wb_operation_pack_manifest_validate(projection)
    for (op in projection$operations) stopifnot(identical(
      report$identity$operation_definition_identities[[op$qualified_name]],
      old$identity$operation_definition_identities[[op$qualified_name]]))
  }
  before <- wb_list_ops()
  reject <- function(x) {
    bad <- tryCatch(wb_operation_pack_manifest_validate(x), error = identity)
    stopifnot(inherits(bad, 'wb_operation_pack_error'), identical(before, wb_list_ops()))
  }
  x <- manifest; x$operation_abis[[1]] <- NULL; reject(x)
  x <- manifest; x$operation_abis$extra <- '3'; reject(x)
  x <- manifest; x$operation_abis[[1]] <- '4'; reject(x)
  x <- manifest; x$operation_abis[[1]] <- '5'; reject(x)
  x <- manifest; x$operation_abis[[2]] <- '3'; reject(x)
  x <- manifest; x$backend <- 'Python'; reject(x)
  x <- manifest; x$compatibility$scworkbench$minimum <- '0.1.1'; reject(x)
  x <- manifest; x$operations[[1]]$trust_policy <- 'stable_foundation_inputs_v1'; reject(x)
  x <- manifest; x$operations <- c(x$operations, x$operations[1]); reject(x)
  x <- manifest; x$operation_abis <- c(x$operation_abis,x$operation_abis[1]); reject(x)
  # The native route still rejects a space output: coexistence is not IO migration.
  x <- manifest; x$operations[[2]]$outputs[[1]]$kind <- 'space'; reject(x)
  x <- manifest; x$operations[[1]]$description <- 'Different whole owning container'
  changed <- wb_operation_pack_manifest_validate(x)
  stopifnot(!identical(report$identity$pack_identity, changed$identity$pack_identity),
    !identical(report$identity$route_identities[['5']]$pack_identity,
      changed$identity$route_identities[['5']]$pack_identity))
  catalog <- wb_operation_pack_capabilities(pack_abi_version = '6')
  stopifnot(catalog$minimum_scworkbench == '0.1.2',
    identical(unlist(catalog$operation_abis), c('3','5')),
    identical(catalog$schema_sha256, .wb_operation_pack_v2_file_sha256(
      system.file('protocol','operation-pack-v6.schema.json', package='scworkbench'))))
  TRUE
}

test_operation_pack_v6_public_lifecycle_contract <- function() {
  root <- tempfile('coexistence_lifecycle_'); dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  project <- wb_operation_pack_scaffold(file.path(root, 'pack'), 'scwbMixedLifecycle',
    'mixedlifecycle', 'Fixture Author', 'fixture@example.org', template = 'coexistence')
  result <- wb_operation_pack_check(project$path, level = 'contract', trusted = TRUE,
    lib.loc = .libPaths())
  cat(paste(result$diagnostics$contract, collapse = '\n'), '\n')
  stopifnot(result$qualified, result$tests$executed == 20L,
    result$tests$passed == 20L, result$tests$failed == 0L, result$tests$skipped == 0L)
  TRUE
}
