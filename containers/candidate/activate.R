# Source this file, then explicitly activate the locked packs in the R process.
scwb_image_activate <- function() {
  lock <- jsonlite::fromJSON("/opt/scworkbench-image/sources.json", simplifyVector = FALSE)
  packs <- setdiff(names(lock$components), c("scworkbench", "pybench"))
  validated <- lapply(packs, function(package) {
    pin <- lock$components[[package]]
    identity <- scworkbench::wb_operation_pack_validate(package)$identity
    stopifnot(identical(identity$package$version, pin$version),
      identical(identity$manifest_source_identity$sha256, pin$manifest_file_sha256))
    identity
  })
  namespaces <- vapply(validated, `[[`, "", "namespace")
  packed <- unlist(lapply(validated, function(identity) {
    names(identity$operation_definition_sha256)
  }), use.names = FALSE)
  active <- scworkbench::wb_operation_packs()$namespace
  stopifnot(!anyDuplicated(namespaces), !anyDuplicated(packed), all(active %in% namespaces))
  for (namespace in active) {
    expected <- validated[[match(namespace, namespaces)]]
    stopifnot(identical(scworkbench::wb_operation_pack_inspect(namespace)$identity$pack_sha256,
      expected$pack_sha256))
  }
  expected_catalog <- union(scworkbench::wb_list_ops(), packed)
  loaded <- character()
  complete <- FALSE
  on.exit(if (!complete) for (namespace in rev(loaded)) {
    scworkbench::wb_operation_pack_unload(namespace)
  }, add = TRUE)
  for (index in which(!namespaces %in% active)) {
    scworkbench::wb_operation_pack_load(packs[[index]])
    loaded <- c(loaded, namespaces[[index]])
  }
  catalog <- scworkbench::wb_list_ops()
  stopifnot(setequal(scworkbench::wb_operation_packs()$namespace, namespaces),
    setequal(catalog, expected_catalog), !anyDuplicated(catalog))
  complete <- TRUE
  invisible(list(packs = packs, operations = catalog))
}
