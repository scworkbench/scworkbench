# Generic current-contract authority; no scientific method or pack-specific name.
test_current_source_bound_collections_and_model_closure_contract <- function() {
  normalize <- getFromNamespace(".wb_pack_normalize", "scworkbench")
  manifest <- function(operation) list(schema_version = "scworkbench.operation_pack.current",
    namespace = "scientificfixture", package = list(name = "scwbScientificFixture", version = "0.1.0"),
    backend = "R", entry_point = "scwbScientificFixture::register_operation_pack", operations = list(operation))
  operation <- list(name = "compose", qualified_name = "scientificfixture::compose", runner = ".run",
    title = "Compose", description = "Read native retained sources", inputs = list(),
    outputs = list(list(name = "summary", kind = "obs_table", table_type = "summary", entity_kind = "item")),
    params_schema = list(type = "object", properties = list(items = list(type = "array"))),
    artifact_collection_reads = list(list(name = "items", parameter = "items",
      reader = "read_retained_artifact_collection_item", item_key_field = "id", order_field = "order",
      minimum_items = 2L, maximum_items = 4L, reference_slots = list(list(slot = "table", field = "table",
        required = TRUE, allowed_kinds = list("obs_table"), activation = "always",
        lifecycle_policy = "require_current", ancestry_policy = "require_content_verified_producer")),
      maximum_references = 4L, maximum_single_payload_bytes = 1024L, maximum_total_payload_bytes = 4096L,
      call_discipline = "resolved_ordinal_slot_exactly_once")))
  m <- manifest(operation); stopifnot(identical(normalize(m), m))
  fails <- function(value) stopifnot(inherits(tryCatch(normalize(value), error = identity), "error"))
  bad <- m; bad$operations[[1L]]$artifact_collection_reads <- NULL; fails(bad)
  bad <- m; bad$operations[[1L]]$artifact_collection_reads[[1L]]$parameter <- "undeclared"; fails(bad)
  bad <- m; bad$operations[[1L]]$artifact_collection_reads[[1L]]$reference_slots[[1L]]$activation <- "when_present"; fails(bad)
  operation$inputs <- list(list(name = "source", kind = "space", participation = "selected"))
  operation$artifact_collection_reads <- NULL
  operation$params_schema <- list(type = "object", properties = list(dims = list(type = "array",
    items = list(type = "integer"), minItems = 1L)))
  operation$outputs <- list(list(name = "model", kind = "model_ref",
    contained_model_sibling_closure_policy = list(policy = "staged_contained_model_sibling_closure_v1",
      engine = "fixture", model_type = "scientific_fixture", primary_path = "model.rds",
      source_space_input = "source", dimensions_parameter = "dims", required_sibling_terminals = list("scores"),
      file_order = "utf8_path_lexicographic_v1", maximum_file_count = 2L, maximum_total_bytes = 4096L)),
    list(name = "scores", kind = "cell_vector", axis_source = "source", value_kind = "continuous"))
  m <- manifest(operation); stopifnot(identical(normalize(m), m))
  bad <- m; bad$operations[[1L]]$promotion_closure <- list(model = list("model"), scores = list("scores")); fails(bad)
  bad <- m; bad$operations[[1L]]$outputs[[1L]]$contained_model_sibling_closure_policy$required_sibling_terminals <- list("foreign"); fails(bad)
  TRUE
}

test_current_model_metadata_reader_withholds_payload_authority_contract <- function() {
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  value <- wb_prim_model_ref("fit", "fit", engine = "fixture")
  value$model_type <- "scientific_fixture"; value$cells <- c("c2", "c1")
  value$model_path <- "/committed/model.rds"; value$model_tree_root <- "/committed"
  value$model_obj <- list(private = "scientific model"); value$model_tree_manifest <- list(private = TRUE)
  operation <- list(inputs = list(list(name = "model", kind = "model_ref", participation = "reference", read_mode = "metadata_only")), outputs = list())
  request <- list(current = TRUE, inputs = list(list(name = "model", descriptor = list(kind = "model_ref"))), outputs = list())
  attr(request, "current_operation") <- operation
  adapter <- getFromNamespace(".wb_pack_adapter", "scworkbench")(request, operation, list(model = value), root, NULL)
  metadata <- adapter$readers$model()
  stopifnot(identical(metadata$cells, c("c2", "c1")), identical(metadata$engine, "fixture"),
    is.null(metadata$model_path), is.null(metadata$model_tree_root), is.null(metadata$model_obj),
    is.null(metadata$model_tree_manifest), is.null(adapter$readers$model_payload),
    inherits(tryCatch(adapter$readers$model(entry = "model.rds"), error = identity), "error"))
  adapter$consume()
  stopifnot(inherits(tryCatch(adapter$readers$model(), error = identity), "error"))
  TRUE
}
