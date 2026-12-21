# Run in a fresh R process with the distribution packs installed.
library(scworkbench)
packs <- jsonlite::read_json(system.file("distribution", "manifest.json",
  package = "scworkbench", mustWork = TRUE))$packs
for (entry in packs) {
  package <- entry$package
  manifest <- jsonlite::read_json(system.file("scworkbench", "operation-pack.json",
    package = package, mustWork = TRUE))
  preview <- wb_operation_pack_validate(package, manifest_only = TRUE)
  wb_operation_pack_load(package)
  count <- 0L
  for (op in manifest$operations) {
    id <- paste0(preview$namespace, "::", op$name)
    params <- wb_op_interface(id)$params
    props <- op$params_schema$properties
    stopifnot(identical(params, preview$interfaces[[id]]$params),
      identical(vapply(params, `[[`, "", "name"), as.character(names(props))))
    for (p in params) {
      key <- p$name
      prop <- props[[key]]
      public <- op$public_interface$parameters
      index <- match(key, vapply(public, `[[`, "", "name"))
      help <- if (is.na(index)) prop$description else public[[index]]$help
      # The core JSON parser retains numeric spelling in attributes.
      stopifnot(isTRUE(all.equal(p$schema, prop, check.attributes = FALSE, tolerance = 0)),
        nzchar(p$type), identical(p$help, help),
        identical(p$required, key %in% unlist(op$params_schema$required)),
        identical(p$nullable, "null" %in% unlist(prop$type)),
        identical(p$has_default, "default" %in% names(prop)),
        identical(p$has_default, "default" %in% names(p)),
        identical(is.null(p$default), is.null(prop$default)),
        isTRUE(all.equal(as.list(unlist(p$default)), as.list(unlist(prop$default)))),
        identical(as.character(p$choices), as.character(unlist(prop$enum))))
      if (id == "scwbnetworks::graph_from_neighbors" && key == "weighting")
        stopifnot(identical(p$choices, c("inverse_distance", "binary")),
          identical(p$default, "inverse_distance"))
      count <- count + 1L
    }
  }
  message(package, " checked ", count, " parameters across ", length(manifest$operations), " operations")
}
invisible(wb_operation_catalog_identity())
