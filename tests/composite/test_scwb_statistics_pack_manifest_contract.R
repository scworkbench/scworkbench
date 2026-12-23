test_manifest_owned_statistics_boundary <- function() {
  dispatch_sources <- paste(unlist(lapply(c("R/operation_pack_current.R",
    "R/operation_pack_execution.R"), readLines, warn = FALSE), use.names = FALSE),
    collapse = "\n")
  stopifnot(!grepl("scwbstatistics", dispatch_sources, fixed = TRUE),
    !grepl("migration_catalog_overlay", dispatch_sources, fixed = TRUE),
    !grepl("migrated_result_params", dispatch_sources, fixed = TRUE),
    !grepl("resolve_migrated_params", dispatch_sources, fixed = TRUE))
  source <- Sys.getenv("SCWBSTATISTICS_SOURCE", unset = "")
  stopifnot(nzchar(source), dir.exists(source))
  manifest <- jsonlite::read_json(file.path(source, "inst", "scworkbench",
    "operation-pack.json"), simplifyVector = FALSE)
  .wb_pack_normalize(manifest)
  idx <- which(vapply(manifest$operations, function(x)
    identical(x$name, "feature_trend_spearman"), logical(1)))
  stopifnot(length(idx) == 1L)

  other <- manifest
  other$namespace <- "otherstats"
  for (i in seq_along(other$operations)) {
    other$operations[[i]]$qualified_name <- paste0("otherstats::",
      other$operations[[i]]$name)
  }
  .wb_pack_normalize(other)
  snapshot <- ls(.wb_operation_pack_registry$operations, all.names = TRUE)
  reject <- function(value, code = "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID") {
    error <- tryCatch({ .wb_pack_normalize(value); NULL }, error = identity)
    stopifnot(inherits(error, "error"), identical(as.character(error$code), code))
  }
  # The current contract binds reads to parameters and outputs to retention
  # closures. Test those declarations independently of the pack namespace.
  for (field in c("feature_selection_parameter", "block_size_parameter")) {
    bad <- manifest
    bad$operations[[idx]]$inputs[[1]][[field]] <- "missing"
    reject(bad)
  }
  bad <- manifest
  bad$operations[[idx]]$promotion_closure$trend_table <- list("missing")
  reject(bad)
  bad <- manifest
  bad$operations[[idx]]$inputs[[2]]$name <- bad$operations[[idx]]$inputs[[1]]$name
  reject(bad)
  bad <- manifest
  bad$operations[[idx]]$outputs[[1]]$kind <- "unknown"
  reject(bad, "OPERATION_PACK_MANIFEST_SCHEMA_INVALID")
  bad <- manifest
  bad$operations <- c(bad$operations, list(bad$operations[[idx]]))
  reject(bad, "OPERATION_PACK_OPERATION_DUPLICATE")
  last <- length(bad$operations)
  bad$operations[[last]]$name <- "late_invalid"
  bad$operations[[last]]$qualified_name <- "scwbstatistics::late_invalid"
  bad$operations[[last]]$inputs[[1]]$feature_selection_parameter <- "missing"
  reject(bad)
  stopifnot(identical(ls(.wb_operation_pack_registry$operations, all.names = TRUE), snapshot))
  TRUE
}
