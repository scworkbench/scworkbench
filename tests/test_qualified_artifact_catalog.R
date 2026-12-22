# Isolated metadata fixtures share a method name, output name and table type.
test_qualified_artifact_catalog <- function() {
  registry <- scworkbench:::.wb_operation_pack_registry
  original <- registry$operations
  on.exit(registry$operations <- original)
  title <- scworkbench:::.wb_default_artifact_name
  for (owner in c("alpha", "beta")) {
    op <- paste0(owner, "::umap_transform")
    source <- list(operation_definition_sha256 = setNames(list(owner), op))
    definition <- list(op_name = op, title = paste(owner, "map"), source_pack = source,
      promotable = "summary", interface_produces = list(summary = list(
        kind = "obs_table", table_type = "common", description = paste(owner, "description"))))
    registry$operations[[op]] <- list(definition = definition)
    run <- list(op_name = op, operation_definition_sha256 = owner)
    stopifnot(identical(title(run, "summary", NULL, "test"), paste("test -", owner, "map (summary)")))
    run$operation_definition_sha256 <- "old"
    stopifnot(identical(title(run, "summary", NULL), paste(op, "(summary)")))
  }
  records <- Filter(function(x) identical(x$table_type, "common"),
                    wb_artifact_type_catalog_semantic()$artifact_types)
  stopifnot(length(records) == 2L, !anyDuplicated(vapply(records, `[[`, "", "artifact_type")))
  for (record in records) {
    owner <- sub("::.*", "", record$op_name)
    stopifnot(identical(record$description, paste(owner, "description")),
              identical(record$title, paste(owner, "map (summary)")),
              identical(record$operation_definition_sha256, owner))
  }
  stopifnot(identical(title(list(op_name = "unknown::slingshot_fit"), "model", NULL),
                      "unknown::slingshot_fit (model)"))
  TRUE
}
