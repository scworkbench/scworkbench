# Current scientific declaration and actual invocation facts use existing native
# matrix and primitive owners, never routing by ABI.
.wb_pack_current <- function(x) identical(x$schema_version, "scworkbench.operation_pack.current")

.wb_pack_matrix_layer <- function(output, params) {
  layer <- output$layer
  if (is.list(layer)) layer <- paste0(layer$prefix %||% "", as.character(params[[layer$parameter]]))
  wb_matrix_layer_semantics(layer)$layer
}

# Reuse the existing registry getters/snapshot owners, retaining only logical
# scientific metadata for these invocation-scoped, single-use readers.
.wb_pack_registry_values <- function(bundle, operation, inputs, cells, params = list(), input_records = list()) {
  declarations <- operation$registry_reads %||% list()
  stats::setNames(lapply(declarations, function(read) {
    if (read$kind %in% .wb_pack_genomic_kinds) {
      value <- .wb_operation_pack_v3_genomic_registry_snapshot(bundle, read, inputs,
        input_records, params, cells)
      value[c("input_descriptor_identity", "input_content_identity", "consumed_matrix_identity",
        "feature_order_identity", "cell_order_identity")] <- NULL
      return(value)
    }
    if (read$kind == "artifact_ancestry") {
      ref <- bundle$pybench_session_binding$input_refs[[read$input]]
      if (!identical(ref$ref_type, "artifact")) return(NULL)
      ancestry <- .wb_operation_pack_v3_artifact_ancestry(bundle, read, list(), ref, params)
      return(ancestry[c("artifact_id", "source_run_id", "source_snapshot_id")])
    }
    if (read$kind == "feature_set_registry") return(
      .wb_operation_pack_v2_feature_set_registry_snapshot(bundle, read, inputs, params))
    if (read$kind == "ordered_cell_metadata") return(
      .wb_operation_pack_v3_cell_metadata_snapshot(bundle, read, inputs,
        input_records, params, cells))
    if (read$kind == "session_cell_axis") {
      axis <- .wb_operation_pack_v3_session_axis_snapshot(list(
        selection_policy = "effective_session_cells_v1", coverage_policy = "exact_complete_order_v1"),
        cells, "current", "current", "current", NULL)
      return(list(cell_id = as.character(unlist(axis$cell_id, use.names = FALSE))))
    }
    snapshot <- .wb_operation_pack_v3_feature_annotation_snapshot(bundle, read, inputs, list())
    selected <- inputs[[read$matrix_input]]$feature_id
    rows <- snapshot$rows[match(selected, vapply(snapshot$rows, `[[`, character(1), "feature_id"))]
    .wb_operation_pack_assert(!any(vapply(rows, is.null, logical(1))),
      "PRIMITIVE_SOURCE_UNAVAILABLE", "Selected annotations exceed their declared matrix axis.")
    list(matrix_id = snapshot$matrix_id, fields = snapshot$fields, rows = rows)
  }), vapply(declarations, `[[`, character(1), "name"))
}

.wb_pack_dependency_facts <- function(operation, values) {
  lapply(Filter(function(read) !is.null(values[[read$name]]), operation$registry_reads %||% list()), function(read) {
    value <- values[[read$name]]
    if (read$kind %in% .wb_pack_genomic_kinds) return(list(
      name = read$name, kind = read$kind,
      reference = if (read$kind == "genomic_matrix_source") paste0("matrix:", value$matrix_id, "/genome") else
        if (read$kind == "motif_library") paste0("motif_library:", value$motif_library) else
          paste0("motif_match_set:", value$selection %||% "computed"),
      count = if (read$kind == "genomic_matrix_source") length(value$peaks) else
        if (read$kind == "motif_library") length(value$motifs) else length(value$membership),
      content_identity = .wb_operation_pack_v2_identity_plain("scworkbench.registry.selection", value)))
    list(name = read$name, kind = read$kind, reference = if (read$kind == "session_cell_axis")
      "session:selected_cells" else if (read$kind == "artifact_ancestry") paste0("artifact:", value$artifact_id) else
        paste0("matrix:", value$matrix_id, "/", if (read$kind == "matrix_feature_annotations") "feature_annotations" else if (read$kind == "ordered_cell_metadata") "cell_metadata" else "feature_sets"),
      count = if (read$kind == "session_cell_axis") length(value$cell_id) else
        if (read$kind == "feature_set_registry") length(value$sets) else if (read$kind == "artifact_ancestry") 1L else if (read$kind == "ordered_cell_metadata") length(value$cell_id) else length(value$rows),
      content_identity = .wb_operation_pack_v2_identity_plain("scworkbench.registry.selection", value))
  })
}

# Declared scientific runtime axes use logical input metadata, never a second
# persisted axis/grant store. Sparse input tuples remain unchanged on intake.
.wb_pack_output_axes <- function(output, inputs, params) {
  source <- inputs[[output$axis_source]]
  spec <- output$key_axis
  keys <- NULL
  if (!is.null(spec)) {
    if (spec$source == "feature_groups") {
      groups <- params[[spec$parameter]]
      if (is.character(groups)) groups <- list(module1 = groups)
      if (is.null(names(groups)) || any(!nzchar(names(groups))))
        names(groups) <- paste0(params[[spec$name_parameter]], seq_along(groups))
      matched <- lengths(lapply(groups, function(x) intersect(as.character(unlist(x, use.names = FALSE)), source$feature_id)))
      .wb_operation_pack_assert(spec$empty_groups != "error" || all(matched > 0L),
        "PRIMITIVE_OUTPUT_AXIS_INVALID", "A declared feature group has no matched features.")
      keys <- names(groups)[matched > 0L]
    } else keys <- unique(source$key)
    selector <- params[[spec$selector_parameter %||% ""]]
    if (!is.null(selector)) {
      selector <- as.character(unlist(selector, use.names = FALSE))
      .wb_operation_pack_assert(!anyDuplicated(selector) && all(selector %in% keys),
        "PRIMITIVE_OUTPUT_AXIS_INVALID", "Runtime key selection exceeds its declared family.")
      keys <- selector
    }
    .wb_operation_pack_assert(length(keys) > 0L && !anyNA(keys) && all(nzchar(keys)) && !anyDuplicated(keys),
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Runtime keys require a nonempty unique ordered axis.")
  }
  cells <- source$cell_id
  if (source$kind == "cell_vector_family") {
    selector <- params[[output$key_selector_parameter %||% ""]]
    admitted <- if (is.null(selector)) unique(source$key) else as.character(unlist(selector, use.names = FALSE))
    .wb_operation_pack_assert(!anyDuplicated(admitted) && all(admitted %in% source$key),
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Cell-axis selection exceeds its declared family.")
    cells <- unique(cells[source$key %in% admitted])
  }
  list(cells = cells, keys = keys)
}

# Supplied feature IDs are row associations, not a unique matrix axis. The
# existing table owner preserves them by row_idx, including empty/repeated rows.
.wb_pack_feature_associations <- function(value, declaration, inputs, bundle) {
  ids <- value$table$feature_id
  .wb_operation_pack_assert(is.character(ids) && !anyNA(ids) && all(nzchar(ids)),
    "PRIMITIVE_FEATURE_KEY_INVALID", "Supplied feature rows require nonmissing character feature IDs.")
  source_name <- declaration$feature_associations$registry_source
  if (!is.null(source_name)) {
    source <- inputs[[source_name]]
    matrix_id <- if (source$kind == "matrix") source$matrix_id else source$meta$matrix_id
    registry <- if (!is.null(matrix_id)) wb_feature_ids(bundle, matrix_id) else source$table$feature_id
    .wb_operation_pack_assert(all(ids %in% registry) &&
      (is.null(value$meta$matrix_id) || identical(value$meta$matrix_id, matrix_id)),
      "PRIMITIVE_FEATURE_KEY_INVALID", "Feature rows contradict their declared registry source.")
  }
  invisible(TRUE)
}

.wb_pack_schema <- function() .wb_operation_pack_v2_read_schema(
  system.file("protocol", "operation-contract.schema.json", package = "scworkbench"))

.wb_pack_normalize <- function(manifest, package = NULL, package_description = NULL,
                               schema = .wb_pack_schema()) {
  check <- .wb_json_schema_validate_2020(manifest, schema)
  .wb_operation_pack_assert(isTRUE(check$ok), "OPERATION_PACK_MANIFEST_SCHEMA_INVALID",
    paste0("Current declaration: ", check$path, ": ", check$message))
  .wb_operation_pack_assert(is.null(package) || identical(package, manifest$package$name),
    "OPERATION_PACK_PACKAGE_MISMATCH", "Declaration differs from installed package.")
  .wb_operation_pack_assert(is.null(package_description) ||
    identical(as.character(package_description$Version), manifest$package$version),
    "OPERATION_PACK_PACKAGE_MISMATCH", "Declaration differs from installed version.")
  .wb_operation_pack_assert(!manifest$namespace %in% .wb_operation_pack_reserved_namespaces(),
    "OPERATION_PACK_NAMESPACE_RESERVED", "Reserved namespace.")
  names <- vapply(manifest$operations, `[[`, character(1), "qualified_name")
  .wb_operation_pack_assert(!anyDuplicated(names), "OPERATION_PACK_OPERATION_DUPLICATE", "Duplicate operation.")
  for (op in manifest$operations) {
    .wb_operation_pack_assert(identical(op$qualified_name, paste0(manifest$namespace, "::", op$name)),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Operation namespace differs.")
    ins <- vapply(op$inputs, `[[`, character(1), "name")
    outs <- vapply(op$outputs, `[[`, character(1), "name")
    registry <- op$registry_reads %||% list()
    registry_names <- vapply(registry, `[[`, character(1), "name")
    .wb_operation_pack_assert(!anyDuplicated(c(ins, registry_names)),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Registry and primitive inputs require distinct names.")
    .wb_operation_pack_assert(length(ins) > 0L || length(op$artifact_collection_reads %||% list()) > 0L ||
      any(vapply(registry, function(x) x$kind == "session_cell_axis", logical(1))), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
      "An operation without primitive inputs requires an explicit artifact collection or selected session-cell dependency.")
    for (read in registry) if (read$kind %in% c("matrix_feature_annotations", "feature_set_registry", "ordered_cell_metadata", "genomic_matrix_source"))
      .wb_operation_pack_assert(read$matrix_input %in% ins &&
        op$inputs[[match(read$matrix_input, ins)]]$kind == "matrix",
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Matrix registry reads require a declared matrix input.")
    .wb_operation_pack_assert(!anyDuplicated(ins) && !anyDuplicated(outs),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Duplicate input/output name.")
    for (output in op$outputs) {
      contract <- output$table_contract
      if (is.null(contract)) next
      .wb_operation_pack_assert(
        !length(intersect(names(contract$columns), names(contract$optional))) &&
        all(unlist(contract$key, use.names = FALSE) %in% names(contract$columns)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
        paste0(op$qualified_name, " output ", output$name,
          " requires disjoint required and optional columns and a key drawn from required columns."))
    }
    for (entry in op$public_interface$outputs) {
      if (is.null(entry$columns)) next
      keys <- vapply(entry$columns, `[[`, character(1), "name")
      .wb_operation_pack_assert(entry$name %in% outs && !anyDuplicated(keys) &&
        all(nzchar(trimws(keys))) && all(vapply(entry$columns, function(col)
          nzchar(trimws(col$description)) && (is.null(col$when) || nzchar(trimws(col$when))), logical(1))),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
        paste0(op$qualified_name, " output ", entry$name,
               " needs a declared output, unique column names and nonblank column documentation."))
    }
    for (input in op$inputs) {
      if (!is.null(input$matrix_contract)) .wb_operation_pack_assert(
        identical(input$kind, "matrix") && (is.null(input$value_policy) ||
          identical(input$matrix_contract$measurement, "counts")),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
        "A count value policy requires the counts measurement.")
      .wb_operation_pack_assert((is.null(input$table_selection) || is.null(input$table_contract)) &&
        (is.null(input$vector_selection) || is.null(input$vector_contract)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Do not mix selection and invocation requirements.")
      selection <- input$vector_selection
      if (!is.null(selection$additional_roles))
        .wb_operation_pack_assert(!selection$role %in% unlist(selection$additional_roles),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Additional vector roles must differ from the primary role.")
      if (!is.null(input$column_parameters))
        .wb_operation_pack_assert(is.null(input$table_contract) && is.null(input$table_selection) &&
          all(unlist(input$column_parameters) %in% names(op$params_schema$properties)),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Flexible table columns require declared parameters.")
      for (schema in c(input$table_selection, if (!is.null(input$table_contract)) list(input$table_contract))) {
        cols <- names(schema$columns)
        .wb_operation_pack_assert(input$kind %in% c("obs_table","feature_table") &&
          length(cols) > 0L && !anyDuplicated(cols) && !anyNA(cols) && all(nzchar(trimws(cols))),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
          "Table contracts require unique, nonempty column names.")
      }
      pair <- input$paired_matrix
      if (!is.null(pair)) .wb_operation_pack_assert(input$kind == "matrix" &&
        pair$input %in% setdiff(ins, input$name) && pair$output != pair$peer_output &&
        op$inputs[[match(pair$input, ins)]]$kind == "matrix",
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Matrix pairing needs distinct matrix inputs and output roles.")
      keys <- c(input$block_size_parameter, input$feature_selection_parameter %||% character())
      .wb_operation_pack_assert(all(keys %in% names(op$params_schema$properties)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Axis/block parameter is undeclared.")
      .wb_operation_pack_assert(is.null(input$feature_associations) || input$kind == "feature_table",
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Only feature tables declare feature associations.")
      if (!is.null(input$read_mode) && input$read_mode == "ordered_features")
        .wb_operation_pack_assert(!is.null(input$block_size_parameter),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Ordered feature reads require a declared block parameter.")
    }
    bindings <- Filter(function(x) identical(x$reader, "read_artifact_producer_input_binding"),
      op$producer_lineage_reads %||% list())
    for (read in bindings) {
      .wb_operation_pack_assert(read$artifact_input %in% ins && read$space_input %in% ins &&
        op$inputs[[match(read$space_input, ins)]]$kind == "space" &&
        op$inputs[[match(read$space_input, ins)]]$participation == "reference" &&
        op$inputs[[match(read$artifact_input, ins)]]$kind %in% c("cell_vector", "cell_vector_family",
          "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph"),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Producer input binding requires declared artifact and space inputs.")
    }
    if (length(bindings)) .wb_operation_pack_assert(!anyDuplicated(vapply(op$producer_lineage_reads, `[[`, character(1), "name")) &&
      !any(vapply(bindings, `[[`, character(1), "name") %in% c(ins, outs, vapply(registry, `[[`, character(1), "name"),
        vapply(op$space_reads %||% list(), `[[`, character(1), "name"),
        vapply(op$contained_model_reads %||% list(), `[[`, character(1), "name"),
        vapply(op$self_linked_contained_model_reads %||% list(), `[[`, character(1), "name"))),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Producer input binding reader names must be distinct.")
    for (read in registry) {
      if (read$kind == "artifact_ancestry") .wb_operation_pack_assert(read$input %in% ins &&
        all(unlist(read$parameter_assertions, use.names = FALSE) %in% names(op$params_schema$properties)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Ancestry requires its explicit input and parameter assertions.")
      if (read$kind == "ordered_cell_metadata") {
        selections <- read$field_parameters
        .wb_operation_pack_assert(length(selections) > 0L &&
          !anyDuplicated(vapply(selections, `[[`, character(1), "parameter")) &&
          all(vapply(selections, function(x) .wb_operation_pack_v3_param_is(
            op$params_schema$properties, x$parameter,
            if (x$cardinality == "zero_or_one") "string" else "array", nullable = TRUE), logical(1))),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Ordered metadata requires declared typed covariate parameters.")
      }
      parameters <- unlist(read[c("namespace_parameter", "namespaces_parameter", "feature_sets_parameter")], use.names = FALSE)
      .wb_operation_pack_assert(all(parameters %in% names(op$params_schema$properties)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Registry selectors require declared parameters.")
    }
    .wb_operation_pack_v3_rfk_semantic_validate(op,
      stats::setNames(lapply(op$outputs, function(x) { x$required <- TRUE; x }), outs),
      stats::setNames(registry, registry_names), manifest$backend)
    for (read in registry) {
      selectors <- unlist(read[c("library_parameter", "match_set_parameter")], use.names = FALSE)
      .wb_operation_pack_assert(all(selectors %in% names(op$params_schema$properties)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Genomic registry selectors require declared parameters.")
    }
    readers <- c(vapply(op$inputs, function(x) x$reader_name %||% x$name, character(1)), registry_names)
    readers <- c(readers, vapply(op$space_reads %||% list(), `[[`, character(1), "name"),
      vapply(op$contained_model_reads %||% list(), `[[`, character(1), "name"))
    .wb_operation_pack_assert(!anyDuplicated(readers), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Duplicate reader name.")
    for (read in op$space_reads %||% list()) .wb_operation_pack_assert(
      read$input %in% ins && op$inputs[[match(read$input, ins)]]$kind == "space" &&
        read$chunk_size_parameter %in% names(op$params_schema$properties) &&
        (read$selection$policy == "full_input_axis_v1" ||
          read$selection$parameter %in% names(op$params_schema$properties)),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Space read requires its declared source and selection/block parameters.")
    for (selector in op$cell_selector_axes %||% list()) .wb_operation_pack_assert(
      selector$parameter %in% names(op$params_schema$properties),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Cell selectors require declared scientific parameters.")
    axes <- vapply(op$parameter_axes %||% list(), `[[`, character(1), "name")
    .wb_operation_pack_assert(!anyDuplicated(axes), "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Duplicate parameter axis.")
    for (policy in op$dimension_policies %||% list()) {
      # Key selection uses the source, while row validation uses the shape.
      # Reject inconsistent declarations before either side executes.
      .wb_operation_pack_assert(
        identical(policy$shape, "bounded_grouped_cell_key_cartesian") ==
          identical(policy$key_axis$source, "declared_bounded_key_groups_v1"),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
        "Bounded key groups and the bounded grouped cell-by-key shape must be declared together.")
      .wb_operation_pack_assert(policy$output %in% outs &&
        all(unlist(policy[c("parameter_axis", "dimension_axis")], use.names = FALSE) %in% axes) &&
        all(unlist(policy[c("query_space_read", "candidate_space_read")], use.names = FALSE) %in%
          vapply(op$space_reads %||% list(), `[[`, character(1), "name")) &&
        all(unlist(policy[c("k_parameter", "aggregate_parameter")], use.names = FALSE) %in%
          names(op$params_schema$properties)) &&
        all(unlist(policy[c("partner_output", "membership_output")], use.names = FALSE) %in% outs),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Output axes require their declared roles and scientific parameters.")
    }
    for (binding in op$parameter_bindings %||% list())
      .wb_operation_pack_assert(binding$parameter %in% names(op$params_schema$properties) &&
        binding$input %in% ins,
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Parameter binding requires its declared parameter and input.")
    for (binding in op$parameter_bindings %||% list()) {
      kind <- op$inputs[[match(binding$input, ins)]]$kind
      expected <- if (binding$policy == "model_space_id_v1") "model_ref" else
        if (binding$policy == "input_id_with_literal_affix_v1") c("space", "model_ref") else "matrix"
      .wb_operation_pack_assert(kind %in% expected, "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID",
        "Scientific parameter binding differs from its declared source kind.")
      if (binding$policy == "feature_ids_from_table_or_matrix_v1") .wb_operation_pack_assert(
        binding$table_input %in% ins && op$inputs[[match(binding$table_input, ins)]]$kind == "feature_table",
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Feature selection requires its declared optional table source.")
    }
    for (binding in op$parameter_bindings %||% list()) if (binding$policy == "input_id_with_numeric_suffix_v1")
      .wb_operation_pack_assert(binding$numeric_parameter %in% names(op$params_schema$properties) &&
        is.character(binding$affix) && length(binding$affix) == 1L,
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Derived target requires its declared numeric parameter and affix.")
    if (!is.null(op$promotion_closure)) {
      closure <- lapply(op$promotion_closure, unlist, use.names = FALSE)
      .wb_operation_pack_assert(setequal(names(closure), outs) && all(vapply(outs, function(name)
        name %in% closure[[name]] && all(closure[[name]] %in% outs) &&
          all(unlist(closure[closure[[name]]], use.names = FALSE) %in% closure[[name]]), logical(1))),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Output closure must contain each member and its transitive requirements.")
    }
    graph_route <- any(vapply(c(op$inputs, op$outputs), function(x) x$kind == "graph", logical(1)))
    managed_model <- any(vapply(op$inputs, function(x) x$kind == "model_ref", logical(1))) ||
      any(vapply(op$outputs, function(x) x$kind == "model_ref", logical(1)))
    if (!is.null(op$promotion_closure) && (any(vapply(op$outputs, function(x) x$kind == "model_ref", logical(1))) ||
        (length(outs) > 1L && any(vapply(op$outputs, function(x) x$kind == "graph", logical(1))))))
      .wb_operation_pack_assert(all(vapply(op$promotion_closure, function(x)
        setequal(unlist(x, use.names = FALSE), outs), logical(1))),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Declared closure cannot waive mandatory native siblings.")
    if (managed_model) {
      for (output in op$outputs) if (output$kind == "model_ref") {
        if (!is.null(output$contained_model_policy)) {
          policy <- output$contained_model_policy
          .wb_operation_pack_assert(policy$source_space_input %in% ins &&
            op$inputs[[match(policy$source_space_input, ins)]]$kind == "space" &&
            policy$dimensions_parameter %in% names(op$params_schema$properties) &&
            policy$paired_space_output %in% outs &&
            op$outputs[[match(policy$paired_space_output, outs)]]$kind == "space_2d" && length(outs) == 2L,
            "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Contained model requires its source and paired coordinate output.")
          next
        }
        if (!is.null(output$matrix_trained_contained_model_closure_policy)) {
          policy <- output$matrix_trained_contained_model_closure_policy
          derived <- !is.null(policy$source_model_input)
          origin <- policy$source_model_input %||% policy$source_matrix_input
          .wb_operation_pack_assert(origin %in% ins, "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Missing model source port.")
          source <- op$inputs[[match(origin, ins)]]
          if (derived) .wb_operation_pack_assert(is.null(policy$paired_space_output) &&
            is.null(policy$latent_dimensions_parameter) && identical(source$kind, "model_ref") &&
            sum(vapply(op$self_linked_contained_model_reads, function(r) identical(r$input, origin), logical(1))) == 1L,
            "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "A derived model requires one self-linked model reader and no embedding.")
          non_embedding <- is.null(policy$paired_space_output) && is.null(policy$latent_dimensions_parameter)
          if (non_embedding) {
            .wb_operation_pack_assert((derived || identical(source$kind, "matrix")) &&
              policy$model_id_parameter %in% names(op$params_schema$properties) &&
              identical(op$params_schema$properties[[policy$model_id_parameter]]$type, "string") &&
              all(unlist(policy$required_sibling_terminals, use.names = FALSE) %in% setdiff(outs, output$name)) &&
              all(vapply(op$outputs, function(x) x$kind %in% c("model_ref", "obs_table", "feature_table"), logical(1))) &&
              is.null(output$contained_model_sibling_closure_policy),
              "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Non-embedding matrix models require their matrix, explicit model ID and native summary closure.")
            next
          }
          paired <- op$outputs[[match(policy$paired_space_output, outs)]]
          .wb_operation_pack_assert(identical(source$kind, "matrix") &&
            identical(paired$kind, "space") && identical(paired$axis_source, source$name) &&
            policy$latent_dimensions_parameter %in% names(op$params_schema$properties) &&
            all(unlist(policy$required_sibling_terminals, use.names = FALSE) %in% setdiff(outs, output$name)) &&
            policy$paired_space_output %in% unlist(policy$required_sibling_terminals, use.names = FALSE) &&
            is.null(output$contained_model_sibling_closure_policy),
            "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Matrix-trained models require their actual matrix, latent parameter, paired space and complete native sibling closure.")
          next
        }
        policy <- output$contained_model_sibling_closure_policy
        .wb_operation_pack_assert(policy$source_space_input %in% ins &&
          op$inputs[[match(policy$source_space_input, ins)]]$kind == "space" &&
          (is.null(policy$dimensions_parameter) || policy$dimensions_parameter %in% names(op$params_schema$properties)) &&
          all(unlist(policy$required_sibling_terminals) %in% setdiff(outs, output$name)),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "A managed model requires its declared scientific siblings and fitted source dimensions.")
      }
      for (input in Filter(function(x) x$kind == "model_ref", op$inputs))
        .wb_operation_pack_assert(sum(vapply(c(op$self_linked_contained_model_reads, op$contained_model_reads) %||% list(),
            function(x) identical(x$input, input$name), logical(1))) ==
              if (identical(input$read_mode, "metadata_only")) 0L else 1L,
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "A model input requires a scoped payload reader or explicit metadata-only role.")
    }
    .wb_external_validate(op)
    roles <- .wb_pack_scientific_roles(op)
    imap <- stats::setNames(roles$inputs, ins); omap <- stats::setNames(roles$outputs, outs)
    .wb_operation_pack_v3_phase5_semantic_validate(roles, imap, omap, op$params_schema$properties)
    .wb_operation_pack_v3_dfa_semantic_validate(roles, imap, omap, "R")
    .wb_operation_pack_v3_g7_semantic_validate(roles, imap, omap, op$params_schema$properties, "R")
    .wb_operation_pack_v3_sscf_semantic_validate(roles, imap, omap, "R")
    .wb_operation_pack_v3_rf_semantic_validate(roles, imap, omap, "R")
    for (output in Filter(function(x) x$kind == "graph", op$outputs)) {
      axes <- output$axis_sources
      valid_axis <- function(axis) {
        if (!axis$input_name %in% ins) return(FALSE)
        kind <- op$inputs[[match(axis$input_name, ins)]]$kind
        identical(kind, switch(axis$selection_mode, retained_input_axis = "cell_vector",
          retained_matrix_axis = "matrix", selected_graph_binding = "graph"))
      }
      .wb_operation_pack_assert((output$binding_policy != "required" || length(axes) > 0L) &&
        !anyDuplicated(vapply(axes, .wb_operation_pack_canonical_json, character(1))) &&
        all(vapply(axes, valid_axis, logical(1))),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Graph axes require distinct sources of the declared input kind.")
    }
    if (graph_route) .wb_operation_pack_assert(
      sum(vapply(op$inputs, function(x) x$kind == "graph", logical(1))) <= 1L &&
      sum(vapply(op$outputs, function(x) x$kind == "graph", logical(1))) <= 1L &&
      all(vapply(op$inputs, function(x) x$kind %in% c("matrix", "graph", "cell_vector", "obs_table"), logical(1))) &&
      all(vapply(op$outputs, function(x) x$kind %in% c("graph", "obs_table"), logical(1))),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Graph operations require existing graph source and terminal owners.")
    for (output in op$outputs) if (output$kind %in% c("cell_vector", "cell_vector_family", "relation_family", "path_2d_family", "space_path_family")) {
      if (output$name %in% c(.wb_pack_computed_outputs(op), vapply(.wb_operation_pack_v3_rfk_policies(op), `[[`, character(1), "output"))) next
      registry_axis <- output$kind == "cell_vector" && output$axis_source %in% registry_names &&
        registry[[match(output$axis_source, registry_names)]]$kind == "session_cell_axis"
      groups <- output$key_groups
      runtime_axis <- !is.null(output$key_axis) || identical(output$cell_axis, "distinct_input_cells")
      if (runtime_axis) .wb_operation_pack_assert(output$axis_source %in% ins &&
        op$inputs[[match(output$axis_source, ins)]]$kind %in% c("matrix", "cell_vector_family"),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Runtime axes require their explicit matrix or family source.")
      if (!is.null(output$key_axis)) .wb_operation_pack_assert(output$kind == "cell_vector_family" &&
        all(unlist(output$key_axis[c("parameter", "name_parameter", "selector_parameter")], use.names = FALSE) %in%
          names(op$params_schema$properties)) &&
        identical(output$key_axis$source == "feature_groups", op$inputs[[match(output$axis_source, ins)]]$kind == "matrix"),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Runtime keys require their declared kind and scientific parameters.")
      if (!is.null(output$key_selector_parameter)) .wb_operation_pack_assert(
        output$key_selector_parameter %in% names(op$params_schema$properties),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Cell-axis key selector is undeclared.")
      if (!is.null(groups)) {
        keys <- c(unlist(groups$required_keys, use.names = FALSE),
          unlist(lapply(groups$optional_groups, `[[`, "keys"), use.names = FALSE))
        .wb_operation_pack_assert(output$kind == "cell_vector_family" && !anyNA(keys) &&
          all(nzchar(keys)) && !anyDuplicated(keys) && output$axis_source %in% ins &&
          op$inputs[[match(output$axis_source, ins)]]$kind == "matrix",
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Declared family groups require unique bounded keys and inherited matrix cells.")
      }
      sparse <- any(vapply(op$dimension_policies %||% list(), function(x)
        identical(x$output, output$name) && identical(x$policy, "authenticated_sparse_membership_v1"), logical(1)))
      .wb_operation_pack_assert(sparse || runtime_axis || registry_axis || !is.null(groups) || (output$axis_source %in% ins &&
        (identical(op$inputs[[match(output$axis_source, ins)]]$kind, output$kind) ||
          (output$kind == "cell_vector" && op$inputs[[match(output$axis_source, ins)]]$kind == "space"))),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Output requires its declared inherited input axes.")
    }
    for (output in op$outputs) if (output$kind %in% c("space", "space_2d")) {
      source <- if (output$axis_source %in% ins) op$inputs[[match(output$axis_source, ins)]] else NULL
      paired <- Filter(function(x) identical(x$matrix_trained_contained_model_closure_policy$paired_space_output, output$name), op$outputs)
      learned <- identical(source$kind, "matrix") && (length(paired) == 1L ||
        length(op$self_linked_contained_model_reads %||% list()) == 1L)
      .wb_operation_pack_assert(!is.null(source) &&
        (identical(source$kind, output$kind) ||
          (output$kind == "space_2d" && source$kind == "space") ||
          (source$kind == "matrix" && (learned || any(vapply(op$dimension_policies %||% list(), function(x)
            identical(x$output, output$name) && identical(x$policy, "cell_by_parameter_axis_v1"), logical(1)))))) &&
        ((is.null(output$space_id_parameter) && length(paired) == 1L) ||
          output$space_id_parameter %in% names(op$params_schema$properties)),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Space axes and explicit or model-paired allocated target must be declared.")
    }
    for (output in op$outputs) if (output$kind == "matrix")
      .wb_operation_pack_assert(output$axis_source %in% ins &&
        identical(op$inputs[[match(output$axis_source, ins)]]$kind, "matrix") &&
        output$matrix_id_parameter %in% names(op$params_schema$properties),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Output source/target is undeclared.")
    for (output in op$outputs) if (output$kind == "matrix") {
      .wb_operation_pack_assert(is.null(output$overwrite_parameter) ||
        output$overwrite_parameter %in% names(op$params_schema$properties),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Overwrite parameter is undeclared.")
      .wb_operation_pack_assert(!is.list(output$layer) || output$layer$parameter %in% names(op$params_schema$properties),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Layer parameter is undeclared.")
    }
    for (output in op$outputs) if (output$kind == "feature_table") {
      if (is.null(output$feature_associations))
        .wb_operation_pack_assert(output$axis_source %in% ins &&
          identical(op$inputs[[match(output$axis_source, ins)]]$kind, "feature_table"),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Feature output requires its declared inherited feature-table axis.")
      else .wb_operation_pack_assert(is.null(output$axis_source),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Supplied associations cannot also inherit a complete axis.")
    }
    for (port in c(op$inputs, op$outputs)) {
      source <- port$feature_associations$registry_source
      if (!is.null(source)) .wb_operation_pack_assert(source %in% ins &&
        op$inputs[[match(source, ins)]]$kind %in% c("matrix", "feature_table"),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Feature registry source must be an explicit matrix or feature-table input.")
    }
    for (item in op$retained_parameters %||% list()) .wb_operation_pack_assert(
      (item$source == "effective_parameter_value" && item$parameter %in% names(op$params_schema$properties)) ||
        (item$source == "output_meta" && item$output %in% outs),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Retained scientific metadata requires its actual declared parameter or output.")
    publications <- op$publication_policies %||% list()
    .wb_operation_pack_assert(!anyDuplicated(vapply(publications, `[[`, character(1), "output")),
      "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Duplicate publication policy.")
    for (policy in publications) {
      .wb_operation_pack_assert(policy$output %in% outs &&
        policy$target_id_parameter %in% names(op$params_schema$properties),
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Publication requires its declared output and target parameter.")
      if (policy$policy != "authenticated_space_2d_publication_v1") next
      binding <- policy$model_binding
      .wb_operation_pack_assert(op$outputs[[match(policy$output, outs)]]$kind == "space_2d" &&
        policy$cell_axis_input %in% ins && op$inputs[[match(policy$cell_axis_input, ins)]]$kind == "space",
        "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Coordinate publication requires its declared selected space source.")
      if (binding$source == "sibling_output") {
        model <- if (binding$name %in% outs) op$outputs[[match(binding$name, outs)]] else NULL
        .wb_operation_pack_assert(identical(model$kind, "model_ref") &&
          identical(model$contained_model_policy$paired_space_output, policy$output) &&
          identical(model$contained_model_policy$source_space_input, policy$cell_axis_input) &&
          identical(policy$mode$policy, "add_only_v1"),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Fitted coordinate publication requires its actual paired contained model.")
      } else {
        reads <- Filter(function(x) identical(x$input, binding$name), op$contained_model_reads %||% list())
        .wb_operation_pack_assert(binding$name %in% ins && op$inputs[[match(binding$name, ins)]]$kind == "model_ref" &&
          length(reads) == 1L && identical(reads[[1L]]$source_space_input, policy$cell_axis_input) &&
          identical(policy$mode$policy, "selected_merge_or_full_replace_v1") &&
          policy$mode$overwrite_parameter %in% names(op$params_schema$properties),
          "OPERATION_PACK_MANIFEST_SEMANTICS_INVALID", "Projected coordinates require their actual model/query binding and explicit merge control.")
      }
    }
  }
  manifest
}

.wb_pack_registration <- function(manifest, runners, context) {
  expected <- vapply(manifest$operations, `[[`, character(1), "qualified_name")
  .wb_operation_pack_assert(is.list(runners) && !anyDuplicated(names(runners)) &&
    setequal(names(runners), expected), "OPERATION_PACK_ENTRY_POINT_INVALID", "Runner closure differs.")
  for (f in runners) .wb_operation_pack_assert(is.function(f) &&
    identical(names(formals(f)), c("readers", "writers", "params", "context")),
    "OPERATION_PACK_ENTRY_POINT_INVALID", "Runner requires readers, writers, params, context.")
  for (op in manifest$operations) for (a in op$supported_external_state_adoptions)
    for (field in c("planner", "prepare")) .wb_external_callback(manifest$package$name, a, field)
  content <- .wb_operation_pack_v2_content_identity(context$installed_path)
  methods <- .wb_pack_methods(context$installed_path, manifest)
  defs <- stats::setNames(lapply(manifest$operations, function(op)
    .wb_operation_pack_v2_id("scworkbench.operation.definition", op)), expected)
  mid <- .wb_operation_pack_v2_id("scworkbench.operation.declaration", manifest)
  pid <- .wb_operation_pack_v2_id("scworkbench.operation.source", list(declaration = mid, distribution = content))
  identity <- list(schema_version = manifest$schema_version, namespace = manifest$namespace,
    package = manifest$package, backend = "R", entry_point = manifest$entry_point,
    manifest_source_identity = list(scheme = "scworkbench.operation_pack.manifest_source.bytes.v1",
      sha256 = .wb_operation_pack_v2_file_sha256(context$manifest_path)),
    manifest_identity = mid, manifest_sha256 = mid$sha256,
    distribution_identity = content, pack_identity = pid, pack_sha256 = pid$sha256,
    operation_definition_identities = defs, operation_definition_sha256 = lapply(defs, `[[`, "sha256"))
  operations <- .wb_pack_definitions(manifest, methods)
  structure(list(manifest = manifest, runners = runners, identity = identity,
    definitions = stats::setNames(operations, expected),
    runtime_attestation = list(backend = "R", package = manifest$package, distribution_identity = content)),
    class = c("wb_operation_pack_registration_current", "wb_operation_pack_registration", "list"))
}

.wb_pack_definitions <- function(manifest, methods) {
  lapply(manifest$operations, function(op) {
    # Candidate authority is private and never an ordinary session argument.
    op$inputs <- Filter(function(x) x$kind != "external_state_candidate", op$inputs)
    # These catalog fields are derived, not author-supplied administrative facts.
    op$inputs <- lapply(op$inputs, function(x) { x$required <- x$required %||% TRUE; x })
    op$outputs <- lapply(op$outputs, function(x) {
      x$required <- TRUE; x$category <- "terminal_materialization"
      x$storage_profile <- if (x$kind == "matrix") "matrix_backed_chunked_v1" else
        if (x$kind == "space_2d") "space_2d_dense_v1" else if (x$kind == "space") "space_dense_v1" else "r_primitive_rds_v1"
      if (x$kind %in% c("cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph")) x$category <- "terminal_artifact"
      if (x$kind == "graph") { x$category <- "terminal_artifact"; x$storage_profile <- "graph_hdf5_v2" }
      if (x$kind == "model_ref") x$storage_profile <- "model_ref_contained_tree_v1"
      if (x$kind == "cell_set_family_admission") x$category <- "core_registry_request"
      x$promotion_group <- x$name
      x$allocated_id_key <- x$matrix_id_parameter %||% x$space_id_parameter; x
    })
    op$promotion_closure <- op$promotion_closure %||% stats::setNames(lapply(op$outputs, function(x) list(x$name)),
      vapply(op$outputs, `[[`, character(1), "name"))
    if (any(vapply(op$outputs, function(x) x$kind == "model_ref", logical(1)))) {
      terminals <- vapply(op$outputs, `[[`, character(1), "name")
      op$promotion_closure <- stats::setNames(rep(list(as.list(terminals)), length(terminals)), terminals)
      for (i in seq_along(op$outputs)) op$outputs[[i]]$promotion_group <- "managed_model"
    }
    if (length(op$outputs) > 1L && any(vapply(op$outputs, function(x) x$kind == "graph", logical(1)))) {
      terminals <- vapply(op$outputs, `[[`, character(1), "name")
      op$promotion_closure <- stats::setNames(rep(list(as.list(terminals)), length(terminals)), terminals)
      for (i in seq_along(op$outputs)) op$outputs[[i]]$promotion_group <- "graph"
    }
    op$replay_equivalence <- stats::setNames(lapply(op$outputs, function(x) if (x$kind == "model_ref") "loadable_reference" else if (x$kind == "graph") "exact_graph_descriptor" else "exact_canonical_value"), vapply(op$outputs, `[[`, character(1), "name"))
    attr(op, "current_contract") <- TRUE
    definition <- .wb_operation_pack_v2_catalog_definition(op)
    definition$method <- methods[[op$qualified_name]]
    definition$current_definition <- op
    declarations <- .wb_scientific_contracts(op)
    if (length(declarations)) definition$scientific_arguments <- declarations
    definition$replay_equivalence <- op$replay_equivalence
    # A table summary of reference spaces consumes their complete axes.
    # An explicit session selection cannot restrict those reference inputs.
    table_summary <- length(op$inputs) > 0L &&
      all(vapply(op$inputs, function(x) x$kind %in% c("space", "space_2d") &&
        x$participation == "reference", logical(1))) &&
      all(vapply(op$outputs, function(x) x$kind == "obs_table", logical(1)))
    definition$cell_axis_policy <- if (!any(vapply(op$registry_reads %||% list(), function(x) x$kind == "session_cell_axis", logical(1))) &&
      (table_summary || all(vapply(op$inputs, function(x) x$kind %in% c("feature_table", "obs_table", "path_2d_family", "graph"), logical(1))))) "none" else "required"
    definition$coverage <- stats::setNames(lapply(op$inputs, function(x)
      if (x$participation == "reference") "reference_only" else "cell_indexed"),
      vapply(op$inputs, `[[`, character(1), "name"))
    definition
  })
}

# Discovery of the entry point and registration both inspect the same installed
# declaration. Re-read it at registration, but validate identical bytes against
# the same schema just once per invocation. Never reuse across invocations.
.wb_pack_declaration <- function(path, package, description, previous = NULL) {
  text <- readChar(path, nchars = file.info(path)$size, useBytes = TRUE)
  schema <- .wb_pack_schema()
  if (!is.null(previous) && identical(path, previous$path) &&
      identical(package, previous$package) && identical(description, previous$description) &&
      identical(charToRaw(text), charToRaw(previous$text)) && identical(schema, previous$schema) &&
      identical(.wb_operation_pack_v2_file_sha256(path),
                attr(previous$manifest, "operation_pack_v3_source_sha256", exact = TRUE)))
    return(previous)
  manifest <- .wb_pack_normalize(.wb_operation_pack_v3_read_manifest(path, text),
                                  package, description, schema)
  list(path = path, text = text, schema = schema, package = package,
       description = description, manifest = manifest)
}

.wb_pack_invoke <- function(package, lib.loc = NULL) {
  path <- .wb_operation_pack_manifest_path(package, lib.loc)
  description <- utils::packageDescription(package, lib.loc = lib.loc)
  declaration <- .wb_pack_declaration(path, package, description)
  manifest <- declaration$manifest
  .wb_operation_pack_assert(requireNamespace(package, quietly = TRUE, lib.loc = lib.loc),
    "OPERATION_PACK_PACKAGE_UNAVAILABLE", "Pack cannot be loaded.")
  parts <- strsplit(manifest$entry_point, "::", fixed = TRUE)[[1]]
  .wb_operation_pack_assert(length(parts) == 2L && identical(parts[[1]], package) &&
    parts[[2]] %in% getNamespaceExports(package), "OPERATION_PACK_ENTRY_POINT_INVALID", "Invalid entry point.")
  entry <- getExportedValue(package, parts[[2]])
  .wb_operation_pack_assert(is.function(entry) && !length(formals(entry)),
    "OPERATION_PACK_ENTRY_POINT_INVALID", "Entry point must take no arguments.")
  context <- new.env(parent = emptyenv())
  context$declaration <- declaration
  context$current <- TRUE; context$package <- package; context$package_description <- description
  context$manifest_path <- path; context$installed_path <- dirname(dirname(path)); context$result <- NULL
  .wb_operation_pack_registry$registration_context <- context
  on.exit({ .wb_operation_pack_registry$registration_context <- NULL }, add = TRUE)
  result <- entry()
  .wb_operation_pack_assert(inherits(result, "wb_operation_pack_registration_current") &&
    identical(result, context$result), "OPERATION_PACK_ENTRY_POINT_INVALID", "Expected one exact registration.")
  result
}

# Shared by preflight and execution. Inspect typed columns in place, without
# converting rows, guessing semantics from names or duplicating the payload.
.wb_pack_table_contract_errors <- function(contract, value, kind = "obs_table") {
  if (!identical(value$kind, kind) || !is.data.frame(value$table))
    return(paste("Expected", kind))
  if (!identical(value$table_type, contract$type))
    return(paste0("Expected table type ", contract$type, ", found ",
      value$table_type %||% "<unknown>"))
  cols <- names(value$table)
  if (anyDuplicated(cols) || anyNA(cols) || any(!nzchar(cols)))
    return("Expected unique nonempty column names")
  errors <- character()
  for (name in names(contract$columns)) {
    expected <- contract$columns[[name]]
    if (!name %in% cols) {
      errors <- c(errors, paste("Missing column", name))
      next
    }
    column <- value$table[[name]]
    accepted <- if (identical(expected, "numeric")) c("integer", "double") else expected
    if (!is.null(attributes(column)) || !typeof(column) %in% accepted)
      errors <- c(errors, paste("Column", name, "requires plain", expected))
  }
  errors
}

.wb_pack_runner <- function(op_name) {
  force(op_name)
  function(bundle, resolved, effective_cells, inputs, ...) {
    op <- .wb_operation_pack_registry$operations[[op_name]]$definition$current_definition
    declared_inputs <- vapply(op$inputs, `[[`, character(1), "name")
    op$inputs <- Filter(function(input) !is.null(resolved[[input$name]]), op$inputs)
    bound <- stats::setNames(lapply(op$inputs, function(input) {
      value <- resolved[[input$name]]
      if (input$kind %in% c("space", "space_2d")) return(.wb_operation_pack_v7_bind_space(bundle, value,
        if (input$participation == "reference") NULL else effective_cells))
      if (input$kind %in% c("model_ref", "graph")) return(value)
      if (input$kind == "space_path_family") {
        .wb_pack_space_path_validate(value, bundle)
        return(value)
      }
      if (input$kind == "path_2d_family") {
        .wb_path_2d_family_validate(value)
        return(value)
      }
      if (input$kind == "relation_family") {
        ids <- value$cell_id; n <- length(ids)
        .wb_operation_pack_assert(is.character(ids) && is.character(value$key) && length(value$key) == n &&
          !anyNA(ids) && !anyNA(value$key) && all(nzchar(ids)) && all(nzchar(value$key)) &&
          !anyDuplicated(data.frame(key = value$key, cell_id = ids)),
          "PRIMITIVE_INPUT_AXIS_INVALID", "Relations require unique nonmissing ordered key/cell tuples.")
        for (field in c("weight", "value", "distance")) .wb_operation_pack_assert(is.null(value[[field]]) ||
          (is.double(value[[field]]) && length(value[[field]]) == n),
          "PRIMITIVE_INPUT_INVALID", "Relation numeric fields must retain native doubles and exact rows.")
        # Keep all fields aligned in selected cell order, preserving the
        # original order of multiple relation keys within each cell.
        index <- if (input$participation == "reference") seq_len(n) else {
          rank <- match(ids, effective_cells)
          order(rank, na.last = NA, method = "radix")
        }
        for (field in c("key", "cell_id", "weight", "value", "distance"))
          if (!is.null(value[[field]])) value[[field]] <- value[[field]][index]
        return(value)
      }
      if (!is.null(input$vector_contract))
        .wb_operation_pack_assert(.wb_vector_accepts(input$vector_contract, value$value_type),
          "PRIMITIVE_VECTOR_CONTRACT_MISMATCH", paste("Input", input$name, "requires",
          paste(unlist(input$vector_contract$value_kinds), collapse = " or "), "values."))
      if (input$kind == "cell_vector_family" && .wb_family_rectangular(value)) {
        .wb_family_validate(value)
        selected <- if (input$participation == "reference") value$cell_id else
          effective_cells[effective_cells %in% value$cell_id]
        .wb_operation_pack_assert(length(selected) > 0L, "PRIMITIVE_INPUT_AXIS_INVALID", "No family cells remain.")
        if (.wb_family_owned(value)) value$value <- value$value[, match(selected, value$cell_id), drop = FALSE] else
          attr(value, "family_source_axes") <- .wb_family_source_axes(value)
        value$cell_id <- selected
        value$rectangular$row_order <- "key_major"
        return(value)
      }
      if (input$kind %in% c("cell_vector", "cell_vector_family")) {
        ids <- value$cell_id
        .wb_operation_pack_assert(is.character(ids) && !anyNA(ids) &&
          all(nzchar(ids)) && length(ids) == length(value$value),
          "PRIMITIVE_INPUT_AXIS_INVALID", "Cell vectors require unique nonmissing keys and one value per cell.")
        if (input$kind == "cell_vector_family") {
          .wb_operation_pack_assert(is.character(value$key) && length(value$key) == length(ids) &&
            !anyNA(value$key) && all(nzchar(value$key)) &&
            !anyDuplicated(data.frame(key = value$key, cell_id = ids)) && is.numeric(value$value),
            "PRIMITIVE_INPUT_AXIS_INVALID", "Families require unique nonmissing key/cell tuples and numeric values.")
          index <- if (input$participation == "reference") seq_along(ids) else unlist(lapply(unique(value$key), function(key) {
            rows <- which(value$key == key)
            rows[match(effective_cells[effective_cells %in% ids[rows]], ids[rows])]
          }), use.names = FALSE)
          value$key <- value$key[index]
        } else {
          .wb_operation_pack_assert(!anyDuplicated(ids), "PRIMITIVE_INPUT_AXIS_INVALID", "Vector cell IDs must be unique.")
          index <- match(effective_cells, ids)
        }
        .wb_operation_pack_assert(!anyNA(index), "PRIMITIVE_INPUT_AXIS_INVALID", "Selected cells exceed the vector axis.")
        value$cell_id <- ids[index]; value$value <- value$value[index]
        if (!is.null(names(value$value))) names(value$value) <- value$cell_id
        return(value)
      }
      if (input$kind %in% c("feature_table", "obs_table")) {
        storage <- .wb_table_storage(value)
        .wb_operation_pack_assert(!is.null(storage) && !any(storage$types == "legacy"),
          "PRIMITIVE_INPUT_INVALID", "Current tables require scalar integer, double, logical or character columns.")
        if (!is.null(input$table_contract)) {
          errors <- .wb_pack_table_contract_errors(input$table_contract, value)
          .wb_operation_pack_assert(!length(errors), "PRIMITIVE_TABLE_CONTRACT_MISMATCH",
            paste0("Input ", input$name, " requires ", input$table_contract$type, ". ",
              paste(errors, collapse = "; ")))
        }
        if (input$kind == "feature_table") {
          ids <- value$table$feature_id
          .wb_operation_pack_assert(is.character(ids) && !anyNA(ids) &&
            (!is.null(input$feature_associations) || !anyDuplicated(ids)) &&
            all(nzchar(ids)), "PRIMITIVE_FEATURE_KEY_INVALID", "Feature tables require unique nonmissing character feature IDs.")
          if (is.null(input$feature_associations) && !is.null(value$meta$matrix_id)) .wb_operation_pack_assert(
            all(ids %in% wb_feature_ids(bundle, value$meta$matrix_id)),
            "PRIMITIVE_FEATURE_KEY_INVALID", "Feature IDs are outside their explicitly linked matrix registry.")
        }
        return(value)
      }
      .wb_operation_pack_assert(is.null(value$values) && !is.null(value$matrix_id),
        "PRIMITIVE_SOURCE_UNAVAILABLE", "Current matrix inputs require a registered getter-backed source.")
      features <- if (is.null(input$feature_selection_parameter) ||
        is.null(inputs[[input$feature_selection_parameter]])) NULL else
        as.character(unlist(inputs[[input$feature_selection_parameter]], use.names = FALSE))
      # Coverage already intersects selected inputs in the requested order.
      # Keep that axis for every reader, even when stored columns are permuted.
      selection <- if (input$participation == "reference") NULL else effective_cells
      .wb_operation_pack_v5_bind_matrix(bundle, value, selection, features)
    }), vapply(op$inputs, `[[`, character(1), "name"))
    inputs <- .wb_operation_pack_v3_bind_cell_selectors(bundle, op, inputs, bound)
    for (input in op$inputs) if (!is.null(input$feature_associations))
      .wb_pack_feature_associations(bound[[input$name]], input, bound, bundle)
    # Graph axes must retain the exact matrix producer selected before staging.
    attr(bound, "operation_pack_v4_matrix_source_selections") <-
      attr(resolved, "operation_pack_v4_matrix_source_selections", exact = TRUE)
    attr(bound, "current_sources") <- stats::setNames(lapply(op$inputs, function(input)
      if (input$kind %in% c("matrix", "space", "space_2d")) NULL else .wb_pack_primitive_source(bundle, input$name, resolved[[input$name]])),
      vapply(op$inputs, `[[`, character(1), "name"))
    params <- inputs[setdiff(names(inputs), c(declared_inputs, names(.wb_op_engine_input_specs())))]
    params <- .wb_operation_pack_v2_bind_parameters(bundle, op, params, bound, effective_cells)
    for (input in op$inputs) if (input$kind == "matrix" &&
        (!is.null(input$feature_selection_parameter) || !is.null(input$cell_selection_parameter))) {
      features <- params[[input$feature_selection_parameter %||% ""]]
      key <- input$cell_selection_parameter %||% ""
      cells <- params[[key]] %||% .wb_pack_implicit_space_axis(op, key, bound) %||%
        bound[[input$name]]$cell_id
      # A nullable selector means all features of this authenticated matrix.
      # Explicit singleton IDs still travel as arrays, never JSON scalars.
      if (!is.null(features) && is.character(features))
        params[[input$feature_selection_parameter]] <- unname(as.list(features))
      cells <- as.character(unlist(cells, use.names = FALSE))
      if (!is.null(features)) features <- as.character(unlist(features, use.names = FALSE))
      if (!identical(cells, bound[[input$name]]$cell_id) ||
          (!is.null(features) && !identical(features, bound[[input$name]]$feature_id)))
        bound[[input$name]] <- .wb_operation_pack_v5_bind_matrix(bundle, resolved[[input$name]],
          cells, features)
    }
    for (key in names(params)) if (identical(op$params_schema$properties[[key]]$type, "array"))
      params[[key]] <- unname(as.list(params[[key]]))
    context <- .wb_current_mutation_context(bundle$con, bundle$dir)
    .wb_operation_pack_assert(!is.null(context) && identical(context$route, "session_execution"),
      "OPERATION_PACK_EXECUTION_CONTEXT_REQUIRED", "A session owns operation execution.")
    result <- .wb_operation_pack_execute(bundle, op_name, bound, params,
      session_id = bundle$pybench_session_binding$session_id %||% NULL,
      run_id = context$run_id, effective_cells = effective_cells)
    requests <- .wb_operation_pack_v2_stage_registry_requests(bundle, result)
    value <- list(outputs = Filter(function(x) x$kind != "cell_set_family_admission", result$outputs), params = result$receipt$ledger$parameters,
      operation_pack_registry_requests = requests,
      primitive_source_occurrences = .wb_prov_native_source_occurrences(bundle, result$request$inputs),
      derived_family_axes = result$receipt$ledger$derived_family_axes,
      registry_dependencies = result$receipt$ledger$dependencies %||% list())
    tables <- Filter(function(x) x$kind %in% c("cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph"), resolved)
    if (length(tables)) value$primitive_input_references <- lapply(tables, .wb_prim_summary)
    value
  }
}

# Transient admission data for existing typed writers/materializers. None of
# these grants/capability identities is a separately persisted witness record.
.wb_pack_prepare <- function(bundle, registration, operation, inputs, params,
    transition_id, session_id, run_id, generation, preflight, stage_root,
    effective_cells = NULL, source_refs = list()) {
  request <- list(current = TRUE, params = params, transition = list(transition_id = transition_id,
    session_id = session_id, run_id = run_id))
  attr(request, "resolved_dependencies") <- lapply(preflight$dispositions, function(x) {
    fact <- list(name = x$name %||% x$resolved_package$name, version = x$version %||% x$resolved_package$version,
      requirement_id = x$requirement_id, status = x$status)
    # Keep the existing package summary and the evidence for a dynamic provider.
    if (identical(x$metadata_field, "genome_provider"))
      fact$resolved_package <- x$resolved_package
    fact
  })
  request$inputs <- lapply(operation$inputs, function(input) {
    if (input$kind == "matrix") return(.wb_operation_pack_v5_matrix_input_descriptor(
      bundle, input$name, inputs[[input$name]], input, stage_root))
    value <- inputs[[input$name]]
    if (input$kind %in% c("space", "space_2d")) {
      source <- attr(value, "native_space_plan")$source
      binding <- bundle$pybench_session_binding$source_runs[[input$name]]
      if (!is.null(binding)) {
        parent <- jsonlite::read_json(file.path(.wb_pack_call_path(bundle, binding$run_id), "invocation.json"))
        selected <- Filter(function(x) identical(x$name, binding$output), parent$outputs)
        .wb_operation_pack_assert(identical(parent$completion, "complete") && length(selected) == 1L &&
          identical(selected[[1L]]$kind, input$kind) && identical(selected[[1L]]$space_id, value$space_id),
          "PRIMITIVE_SOURCE_UNAVAILABLE", "Selected staged space differs from its actual invocation output.")
        source$producer_occurrence <- list(run_id = binding$run_id, output = binding$output)
      }
      else {
        producer <- .wb_certificate_producer(bundle$con, "space", value$space_id)
        if (!is.null(producer$run_id)) source$producer_occurrence <- list(snapshot_id = producer$snapshot_id,
          run_id = producer$run_id, output = producer$output$output_name)
      }
      return(list(name = input$name, descriptor = list(kind = input$kind, source_reference = source)))
    }
    source <- attr(inputs, "current_sources")[[input$name]] %||%
      .wb_pack_primitive_source(bundle, input$name, value)
    list(name = input$name, descriptor = list(kind = input$kind,
      content_identity = source$content_identity, source_reference = source,
      dimensions = as.list(if (.wb_family_rectangular(value)) as.double(length(value$key)) * length(value$cell_id) else if (input$kind %in% c("cell_vector", "cell_vector_family", "relation_family")) length(value$cell_id) else if (input$kind == "path_2d_family") length(value$key) else if (input$kind == "space_path_family") length(value$path_id) else dim(value$table))))
  })
  request$execution_capability <- list(source_state_identity =
    .wb_operation_pack_v2_identity_plain("scworkbench.invocation.sources",
      lapply(request$inputs, function(record) record$descriptor$source_reference)))
  attr(request, "registry_values") <- .wb_pack_registry_values(bundle, operation, inputs, effective_cells, params,
    stats::setNames(lapply(request$inputs, `[[`, "descriptor"), vapply(request$inputs, `[[`, character(1), "name")))
  attr(request, "current_registry_input_records") <- stats::setNames(
    lapply(request$inputs, `[[`, "descriptor"), vapply(request$inputs, `[[`, character(1), "name"))
  attr(request, "registry_inputs") <- inputs
  attr(request, "effective_cells") <- effective_cells
  attr(request, "space_reads") <- stats::setNames(lapply(operation$space_reads %||% list(), function(read) {
    source <- inputs[[read$input]]
    cells <- if (identical(read$selection$policy, "full_input_axis_v1")) source$cell_id else
      as.character(unlist(params[[read$selection$parameter]] %||%
        .wb_pack_implicit_space_axis(operation, read$selection$parameter, inputs), use.names = FALSE))
    width <- as.integer(params[[read$chunk_size_parameter]])
    .wb_operation_pack_assert(source$kind == "space" && length(cells) > 0L &&
      !anyNA(cells) && !anyDuplicated(cells) && all(cells %in% source$cell_id) &&
      length(width) == 1L && !is.na(width) && width > 0L,
      "PRIMITIVE_SELECTION_INVALID", "Space read requires its declared unique source axis and positive block bound.")
    list(name = read$name, input_name = read$input, role = read$role,
      cells = cells, dimension_count = as.integer(source$dimensions[[2L]]), requested_chunk_size = width)
  }), vapply(operation$space_reads %||% list(), `[[`, character(1), "name"))
  attr(request, "parameter_axes") <- stats::setNames(lapply(operation$parameter_axes %||% list(), function(axis) {
    source <- Filter(function(input) identical(input$reader_name %||% input$name,
      axis$maximum$typed_slice_read), operation$inputs)
    .wb_operation_pack_assert(length(source) == 1L && source[[1L]]$kind == "matrix",
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Parameter axis requires its declared matrix read.")
    value <- inputs[[source[[1L]]$name]]; n <- as.integer(params[[axis$parameter]])
    upper <- min(length(value$cell_id) + axis$maximum$cell_offset,
      length(value$feature_id) + axis$maximum$feature_offset)
    .wb_operation_pack_assert(length(n) == 1L && !is.na(n) && n >= axis$minimum && n <= upper,
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Parameter axis exceeds its declared fitted rank bound.")
    out <- list(value = n)
    attr(out, "operation_pack_v3_cells") <- value$cell_id
    attr(out, "operation_pack_v3_features") <- value$feature_id
    attr(out, "operation_pack_v3_labels") <- paste0(axis$labels$prefix, seq_len(n))
    out
  }), vapply(operation$parameter_axes %||% list(), `[[`, character(1), "name"))
  attr(request, "sparse_axes") <- stats::setNames(lapply(Filter(function(x)
    identical(x$policy, "authenticated_sparse_membership_v1"), operation$dimension_policies %||% list()), function(policy) {
      reads <- attr(request, "space_reads")
      out <- list(representation = policy$representation, maximum_per_query = as.integer(params[[policy$k_parameter]]))
      attr(out, "operation_pack_v3_query_cells") <- reads[[policy$query_space_read]]$cells
      attr(out, "operation_pack_v3_candidate_cells") <- reads[[policy$candidate_space_read]]$cells
      out
    }), vapply(Filter(function(x) identical(x$policy, "authenticated_sparse_membership_v1"),
      operation$dimension_policies %||% list()), `[[`, character(1), "output"))
  request$registry_reads <- list()
  attr(request, "runtime_axes") <- stats::setNames(lapply(operation$outputs, function(output)
    if (!is.null(output$key_axis) || identical(output$cell_axis, "distinct_input_cells"))
      .wb_pack_output_axes(output, inputs, params) else NULL), vapply(operation$outputs, `[[`, character(1), "name"))
  request$outputs <- lapply(operation$outputs, function(output) {
    if (output$kind == "matrix") return(.wb_operation_pack_v5_matrix_output_grant(
      bundle, request, operation, output, inputs, params,
      list(name = output$name, descriptor = list(kind = "matrix", writer = "write_matrix"))))
    if (output$kind %in% c("space", "space_2d")) {
      source <- inputs[[output$axis_source]]; labels <- attr(source, "native_space_plan")$meta$dim_labels
      axis <- Filter(function(x) identical(x$output, output$name) &&
        identical(x$policy, "cell_by_parameter_axis_v1"), operation$dimension_policies %||% list())
      computed <- length(axis) > 0L || !identical(source$kind, output$kind)
      if (length(axis)) labels <- attr(attr(request, "parameter_axes")[[axis[[1L]]$dimension_axis]], "operation_pack_v3_labels")
      paired <- Filter(function(x) identical(x$matrix_trained_contained_model_closure_policy$paired_space_output, output$name), operation$outputs)
      learned_count <- NULL
      if (length(paired) == 1L) learned_count <- as.integer(params[[paired[[1L]]$matrix_trained_contained_model_closure_policy$latent_dimensions_parameter]])
      else if (!length(axis) && source$kind == "matrix" && length(operation$self_linked_contained_model_reads) == 1L) {
        model <- inputs[[operation$self_linked_contained_model_reads[[1L]]$input]]
        learned_count <- as.integer((model$model_source_linkage %||% model$model_linkage)$latent_dimension_count)
      }
      if (!is.null(learned_count)) {
        .wb_operation_pack_assert(length(learned_count) == 1L && !is.na(learned_count) && learned_count > 0L && learned_count <= 4096L,
          "PRIMITIVE_OUTPUT_AXIS_INVALID", "Learned output requires its declared model dimension count.")
        labels <- NULL; computed <- TRUE
      }
      if (output$kind == "space_2d") labels <- c("x", "y")
      allocated <- if (is.null(output$space_id_parameter))
        .wb_target_replay_space_allocate(bundle, operation, output) %||% .wb_allocate_identifier(
          paste0(output$name, "_"), 16L, purpose = "current model-paired space") else params[[output$space_id_parameter]]
      policy <- .wb_operation_pack_v3_publication_map(operation)[[output$name]] %||%
        list(output = output$name, policy = "native_space_add_v7", target_kind = "space",
          target_id_parameter = output$space_id_parameter)
      publication <- if (is.null(output$space_id_parameter) || policy$policy == "authenticated_space_2d_publication_v1") NULL else
        .wb_operation_pack_v3_publication_grant(bundle, policy, operation, params,
          request$execution_capability$source_state_identity)
      grant <- list(name = output$name, allocated_id = allocated,
        descriptor = list(kind = output$kind, writer = if (output$kind == "space_2d") "write_space_2d" else "write_space", publication_grant = publication,
          expected_dimensions = as.list(as.integer(c(length(source$cell_id), learned_count %||% length(labels)))),
          expected_cell_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", source$cell_id),
          expected_dimension_order_identity = .wb_operation_pack_v2_identity_plain("scworkbench.dimension_order.v1", labels)))
      attr(grant, "current_axes") <- list(cells = source$cell_id, components = labels, component_count = learned_count %||% length(labels))
      attr(grant, "current_computed_axes") <- computed
      return(grant)
    }
    list(name = output$name, descriptor = list(kind = output$kind, writer = if (output$kind == "cell_set_family_admission") "request_cell_set_family_admission" else if (output$kind == "graph") "write_graph" else if (output$kind == "path_2d_family") "write_path_2d_family" else if (output$kind == "space_path_family") "write_space_path_family" else "write_terminal_primitive"))
  })
  request$input_contracts <- lapply(operation$inputs, function(input) list(name = input$name,
    kind = input$kind, cell_count = length(inputs[[input$name]]$cell_id),
    max_block_cells = if (input$kind == "matrix") if (is.null(input$block_size_parameter) ||
      identical(input$read_mode, "ordered_features")) length(inputs[[input$name]]$cell_id) else as.integer(params[[input$block_size_parameter]]) else NULL))
  for (i in seq_along(operation$inputs)) if (!is.null(operation$inputs[[i]]$reference_policy)) {
    input <- operation$inputs[[i]]
    ref <- bundle$pybench_session_binding$input_refs[[input$name]]
    reference <- if (identical(input$reference_policy, "completed_producer_bound_v1"))
      .wb_completed_producer_reference(bundle, input$name, inputs[[input$name]],
        request$execution_capability$source_state_identity) else NULL
    if (is.null(reference)) {
      ancestry <- .wb_operation_pack_v3_artifact_ancestry(bundle,
        list(name = input$name, input = input$name), request$inputs[[i]]$descriptor, ref, params)
      reference <- .wb_operation_pack_v5_reference(ancestry, request$execution_capability$source_state_identity)
    }
    if (reference$status == "verified") reference$source_associations <-
      .wb_operation_pack_v5_source_associations(bundle, reference$producer_occurrence)
    .wb_operation_pack_assert(input$reference_policy != "current_provenance_bound_v1" || reference$status == "verified",
      "PRIMITIVE_REFERENCE_REQUIRED", "Input requires a current provenance-bound retained artifact.")
    .wb_operation_pack_assert(input$reference_policy != "completed_producer_bound_v1" ||
      reference$status %in% c("verified", "verified_staged"),
      "PRIMITIVE_REFERENCE_REQUIRED", "Input requires its actual completed staged or retained producer.")
    request$input_contracts[[i]]$reference <- reference
  }
  attr(operation, "primitive_contract") <- list(inputs = operation$inputs, outputs = operation$outputs)
  attr(request, "current_operation") <- operation
  attr(request, "source_guards") <- lapply(Filter(function(value) value$kind == "matrix", inputs), function(value)
    .wb_operation_pack_matrix_light_guard(bundle, value$matrix_id))
  request <- .wb_pack_model_prepare(bundle, request, operation, inputs, params, stage_root)
  request <- .wb_pack_scientific_prepare(bundle, request, operation, inputs, params, stage_root)
  request <- .wb_pack_graph_prepare(bundle, request, operation, inputs, params, stage_root, source_refs)
  # Read-only context facts use the existing provenance metadata owner. Keep
  # them ephemeral: they do not alter source descriptors or invocation records.
  matrix_records <- Filter(function(record) identical(record$descriptor$kind,
    "matrix"), request$inputs)
  attr(request, "matrix_producer_associations") <-
    .wb_prov_native_source_occurrences(bundle, matrix_records)
  for (port in operation$inputs) {
    pair <- port$paired_matrix
    if (is.null(pair) || is.null(inputs[[port$name]])) next
    facts <- attr(request, "matrix_producer_associations")
    left <- facts[[port$name]]$producer_occurrence
    right <- facts[[pair$input]]$producer_occurrence
    .wb_operation_pack_assert(is.character(left$run_id) && length(left$run_id) == 1L && !is.na(left$run_id) && nzchar(left$run_id) &&
        identical(left$run_id, right$run_id) && identical(left$output, pair$output) &&
        identical(right$output, pair$peer_output),
      "PRIMITIVE_INPUT_PAIR_INVALID", paste0("Supply ", port$name, " and ", pair$input,
        " from the same producer run (outputs ", pair$output, " and ", pair$peer_output, ")."))
  }
  request
}

.wb_pack_sources_current <- function(bundle, request, final_publication = FALSE) {
  if (isTRUE(final_publication)) .wb_family_reference_sources_current(bundle, request)
  for (input in attr(request, "current_operation")$inputs) if (input$kind == "model_ref" &&
      !is.null(bundle$pybench_session_binding$source_runs[[input$name]]))
    .wb_completed_invocation_source(bundle, input$name, attr(request, "registry_inputs")[[input$name]])
  .wb_operation_pack_assert(identical(attr(request, "registry_values"), .wb_pack_registry_values(bundle,
    attr(request, "current_operation"), attr(request, "registry_inputs"), attr(request, "effective_cells"), request$params,
      attr(request, "current_registry_input_records"))),
    "PRIMITIVE_SOURCE_STALE", "A declared registry selection changed during invocation.")
  .wb_pack_graph_sources_current(bundle, request)
  for (contract in request$input_contracts) if (identical(contract$reference$status, "verified"))
    .wb_operation_pack_v3_lifecycle_snapshot(bundle$con, contract$reference$artifact_id)
  .wb_operation_pack_v5_sources_assert_current(bundle, request, attr(request, "registry_inputs"))
  .wb_operation_pack_v3_phase5_sources_assert_current(bundle, attr(request, "current_operation"), request,
    request$params, attr(request, "registry_inputs"))
  .wb_operation_pack_v3_producer_lineage_assert_current(bundle,
    attr(request, "current_operation"), attr(request, "registry_inputs"),
    bundle$pybench_session_binding$input_refs %||% list(), request)
  .wb_operation_pack_v3_g7_sources_assert_current(attr(request, "current_operation"),
    attr(request, "registry_inputs"), request$params, request)
  .wb_operation_pack_v3_sscf_source_assert_current(bundle, request, attr(request, "registry_inputs"), "audit")
  .wb_operation_pack_v3_rf_source_assert_current(bundle, request, attr(request, "registry_inputs"), "audit")
  for (guard in attr(request, "source_guards")) guard()
  for (grant in c(request$self_linked_model_payload_grants, request$model_payload_grants) %||% list())
    .wb_operation_pack_v3_validate_model_read(attr(request, "current_stage_root"), grant, request)
  for (record in request$inputs) {
    if (record$descriptor$kind %in% c("space", "space_2d")) {
      id <- sub("space:", "", record$descriptor$source_reference$reference, fixed = TRUE)
      actual <- .wb_space_payload_native_source(bundle, id)$source
      expected <- record$descriptor$source_reference; expected$producer_occurrence <- NULL
      .wb_operation_pack_assert(identical(actual, expected), "PRIMITIVE_SOURCE_STALE", "Space source changed after binding.")
      next
    }
  }
  invisible(TRUE)
}

.wb_pack_adapter <- function(request, operation, inputs, stage_root, bundle) {
  base <- .wb_operation_pack_v2_capability_adapter(request, operation, inputs, stage_root, bundle,
    registry_read_values = Filter(Negate(is.null), attr(request, "registry_values")))
  state <- base$state
  state$matrix_reader_plans <- list(); state$native_readers <- list()
  base$close_matrix_readers <- function() {
      for (reader in state$matrix_reader_plans) reader$close()
      invisible(TRUE)
    }
  # Until the adapter is returned, the caller cannot release a row index
  # if setup of another input fails.
  ready <- FALSE
  on.exit(if (!ready) for (plan in state$matrix_reader_plans) plan$close(), add = TRUE)
  base <- .wb_operation_pack_v5_native_adapter(base, request,
    attr(request, "current_operation"), inputs, bundle, stage_root)
  base <- .wb_operation_pack_v7_adapter(base, request, operation, inputs, bundle)
  base <- .wb_operation_pack_v3_dfa_adapter(base, request, bundle, stage_root)
  base <- .wb_operation_pack_v3_model_adapters(base, request, operation, stage_root)
  base <- .wb_operation_pack_v3_sscf_adapter(base, request, bundle, inputs)
  base <- .wb_operation_pack_v3_rf_adapter(base, request, bundle, inputs)
  base <- .wb_operation_pack_v3_add_phase5_readers(base, request)
  for (name in names(attr(request, "producer_lineage_values"))) base$readers[[name]] <- local({
    name <- name; value <- attr(request, "producer_lineage_values")[[name]]
    function(...) {
      .wb_operation_pack_assert(!isTRUE(state$used) && !length(list(...)) &&
        !any(vapply(state$reader_calls, function(x) identical(x$category, "producer_lineage_read") && identical(x$name, name), logical(1))),
        "PRIMITIVE_READER_CLOSED", "Producer lineage reader is closed, repeated or has arguments.")
      state$reader_calls[[length(state$reader_calls) + 1L]] <- list(category = "producer_lineage_read", name = name)
      .wb_operation_pack_v2_deep_copy(value)
    }
  })
  base <- .wb_pack_runtime_family_adapter(base, request, operation)
  base$state$current_axis_declarations <- list()
  base$writers$declare_cell_output_axis <- function(name, cells, member_selections = NULL) {
    grants <- request$derived_cell_output_axis_grants %||% list()
    selected <- Filter(function(x) identical(x$name, name), grants)
    .wb_operation_pack_assert(!isTRUE(state$used) && length(selected) == 1L &&
      is.null(state$current_axis_declarations[[name]]), "PRIMITIVE_OUTPUT_AXIS_INVALID",
      "A derived output axis must be declared once against its issued source.")
    state$current_axis_declarations[[name]] <- wb_derived_cell_output_axis_declaration(
      selected[[1L]], cells, member_selections)
    invisible(NULL)
  }
  for (input in operation$inputs) if (identical(input$kind, "model_ref") && identical(input$read_mode, "metadata_only")) {
    name <- input$name
    base$readers[[name]] <- local({ name <- name; value <- .wb_operation_pack_v3_phase5_private_primitive(inputs[[name]])
      function(...) {
        .wb_operation_pack_assert(!isTRUE(state$used) && !length(list(...)), "PRIMITIVE_READER_CLOSED", "Metadata reader is closed or has invalid arguments.")
        state$reader_calls[[length(state$reader_calls)+1L]] <- list(category = "input", input = name)
        .wb_operation_pack_v2_deep_copy(value)
      }
    })
  }
  result <- .wb_pack_graph_adapter(base, request, bundle, stage_root)
  ready <- TRUE
  result
}

.wb_pack_context <- function(request, inputs) {
  list(effective_cells = attr(request, "effective_cells"),
    space_reads = attr(request, "space_reads"),
    optional_display_axis_groups = lapply(request$optional_display_axis_group_grants %||% list(), function(grant) {
      key <- paste(grant$name, grant$group_key, sep = "\034")
      value <- attr(request, "operation_pack_v3_optional_display_values")[[key]]
      list(name = grant$name, group_key = grant$group_key, scope = grant$scope,
        display_cells = as.character(value$display$cell_id),
        endpoint_roles = vapply(grant$endpoint_axes, `[[`, character(1), "role"))
    }),
    graph_source_axes = .wb_operation_pack_v4_graph_source_context(request),
    run_id = request$transition$run_id, input_ids = lapply(inputs, function(x) x$matrix_id %||% x$space_id %||% x$model_space_id),
    inputs = stats::setNames(lapply(names(inputs), function(name) {
    value <- inputs[[name]]
    contract <- Filter(function(x) identical(x$name, name), request$input_contracts)[[1L]]
    declaration <- Filter(function(x) identical(x$name, name), attr(request, "current_operation")$inputs)[[1L]]
    list(kind = value$kind, reference = contract$reference,
      producer_association = if (identical(value$kind, "matrix"))
        attr(request, "matrix_producer_associations")[[name]] else NULL,
      features = if (value$kind %in% c("matrix", "feature_table"))
      .wb_operation_pack_v2_primitive_features(value) else NULL, cells = value$cell_id,
      keys = if (value$kind == "cell_vector_family") unique(value$key) else NULL,
      max_block_cells = contract$max_block_cells,
      chunk_axis = if (value$kind == "matrix") if (identical(declaration$read_mode, "ordered_features")) "features" else "cells" else NULL,
      requested_chunk_size = if (value$kind == "matrix") if (is.null(declaration$block_size_parameter)) length(value$cell_id) else as.integer(request$params[[declaration$block_size_parameter]]) else NULL,
      call_discipline = if (value$kind == "matrix") if (isTRUE(declaration$read_mode %in% c("indexed_selection", "indexed_multipass", "metadata_only")))
        declaration$read_mode else "ordered_partition_exactly_once" else NULL)
  }), names(inputs)))
}

.wb_pack_completion <- function(request, registration, operation, writes, adapter) {
  expected <- vapply(operation$outputs, `[[`, character(1), "name")
  .wb_operation_pack_assert(setequal(names(writes), expected),
    "PRIMITIVE_OUTPUT_INCOMPLETE", "Required output closure is incomplete.")
  .wb_pack_runtime_family_complete(request, operation, writes, adapter$state)
  reads <- unname(lapply(adapter$state$native_readers, function(reader) reader$completion()))
  for (input in operation$inputs) if (input$kind == "matrix" && identical(input$read_mode, "metadata_only")) {
    calls <- Filter(function(x) identical(x$input, input$name), adapter$state$reader_calls)
    reads[[length(reads) + 1L]] <- list(name = input$name, call_count = length(calls), completion = "bound_metadata")
  }
  for (read in operation$registry_reads %||% list()) {
    if (is.null(attr(request, "registry_values")[[read$name]])) next
    calls <- Filter(function(x) identical(x$category, "registry_read") && identical(x$name, read$name), adapter$state$reader_calls)
    .wb_operation_pack_assert(length(calls) == 1L, "PRIMITIVE_READER_INCOMPLETE", "Declared registry reader must be consumed exactly once.")
    reads[[length(reads) + 1L]] <- list(name = read$name, call_count = 1L, completion = "complete")
  }
  for (input in operation$inputs) if (input$kind != "matrix") {
    if (input$kind == "graph") {
      cursor <- adapter$state$graph_cursors[[input$name]]
      .wb_graph_require(!is.null(cursor), "GRAPH_READER_INCOMPLETE", "Graph reader was never consumed.")
      reads[[length(reads) + 1L]] <- cursor$usage()
      next
    }
    if (input$kind == "model_ref" && !identical(input$read_mode, "metadata_only")) {
      grant <- Filter(function(x) x$input_name == input$name,
        c(request$self_linked_model_payload_grants, request$model_payload_grants))[[1L]]
      .wb_operation_pack_assert(identical(adapter$state$model_payload_calls[[grant$name]], 1L),
        "PRIMITIVE_READER_INCOMPLETE", "The scoped managed model reader must be consumed exactly once.")
      reads[[length(reads) + 1L]] <- list(name = input$name, call_count = 1L, completion = "complete")
      next
    }
    calls <- Filter(function(x) identical(x$input, input$name), adapter$state$reader_calls)
    .wb_operation_pack_assert(length(calls) > 0L, "PRIMITIVE_READER_INCOMPLETE", "An owned primitive input was not read.")
    reads[[length(reads) + 1L]] <- list(name = input$name, call_count = length(calls), completion = "complete")
  }
  reads <- c(reads, .wb_pack_scientific_complete(request, operation, writes, adapter))
  writes <- .wb_pack_graph_writes(request, writes)
  writes <- .wb_pack_model_writes(request, writes)
  sparse <- lapply(names(attr(request, "sparse_axes")), function(name)
    .wb_sparse_membership_columns(writes[[name]]$value, attr(request, "sparse_axes")[[name]]))
  names(sparse) <- names(attr(request, "sparse_axes"))
  for (policy in operation$dimension_policies %||% list()) {
    value <- writes[[policy$output]]$value
    axis <- attr(request, "parameter_axes")[[policy$parameter_axis %||% policy$dimension_axis %||% ""]]
    if (!is.null(axis)) .wb_operation_pack_v3_parameter_axis_observe(value, policy, axis)
    if (identical(policy$policy, "authenticated_sparse_membership_v1") &&
        !identical(policy$partner_output, policy$output)) .wb_operation_pack_assert(
      identical(sparse[[policy$output]], sparse[[policy$partner_output]]),
      "PRIMITIVE_OUTPUT_AXIS_INVALID", "Sparse scientific siblings disagree on their actual membership.")
    if (identical(policy$policy, "authenticated_pseudobulk_v1")) {
      matrix <- Filter(function(x) identical(x$reader_name %||% x$name, policy$matrix_slice_read), operation$inputs)[[1L]]
      .wb_operation_pack_v3_pseudobulk_observe(value, list(
        query_cells = as.list(attr(request, "space_reads")[[policy$query_space_read]]$cells),
        features = as.list(attr(request, "registry_inputs")[[matrix$name]]$feature_id),
        aggregate = request$params[[policy$aggregate_parameter]], zero_neighbor_policy = policy$zero_neighbor_policy),
        .wb_sparse_membership_observation(sparse[[policy$membership_output]],
          attr(request, "sparse_axes")[[policy$membership_output]]))
    }
  }
  outputs <- lapply(expected, function(name) {
    value <- writes[[name]]$value
    declaration <- operation$outputs[[match(name, expected)]]
    if (value$kind %in% c("cell_vector", "cell_vector_family")) .wb_operation_pack_assert(
      identical(value$value_type, declaration$value_kind), "PRIMITIVE_OUTPUT_INVALID", "Vector semantics differ from the declaration.")
    if (.wb_family_rectangular(value)) .wb_family_validate(value)
    if (value$kind == "cell_vector_family" && !.wb_family_rectangular(value)) .wb_operation_pack_assert(
      is.double(value$value) && !any(is.nan(value$value) | is.infinite(value$value)),
      "PRIMITIVE_OUTPUT_INVALID", "Family values must retain double precision and admit only NA_real_ as missing.")
    if (value$kind %in% c("feature_table", "obs_table")) {
      storage <- .wb_table_storage(value)
      .wb_operation_pack_assert(!is.null(storage) && !any(storage$types == "legacy"),
        "PRIMITIVE_OUTPUT_INVALID", "Current output tables require supported scalar columns.")
      .wb_pack_check_output_table(operation$qualified_name, declaration, value)
      semantics <- declaration$table_semantics %||% list(list(table_type = declaration$table_type,
        entity_kind = declaration$entity_kind))
      .wb_operation_pack_assert(any(vapply(semantics, function(pair)
        identical(value$table_type, pair$table_type) && identical(value$entity_kind, pair$entity_kind), logical(1))),
        "PRIMITIVE_OUTPUT_INVALID", "Table semantics differ from the declared pairs.")
    }
    list(name = name, allocated_id = value$matrix_id,
      descriptor = c(list(kind = value$kind, matrix_fragment_manifest = value$fragment_manifest),
        if (value$kind == "model_ref") list(contained_model_sibling_tree = list(
          tree_manifest = value$model_tree_manifest, tree_manifest_identity =
            .wb_operation_pack_v3_unscoped_identity(value$model_tree_manifest$manifest_identity)),
          payload_manifest_identity = value$model_payload_manifest_identity) else list()))
  })
  retained <- .wb_operation_pack_v2_retained_parameters(operation,
    request$params, request$params, attr(request, "registry_inputs"),
    lapply(writes, `[[`, "value"))
  effective_parameters <- if (length(retained)) utils::modifyList(request$params,
    retained, keep.null = TRUE) else request$params
  # Only invocation facts and scientific output references/seals are persisted.
  ledger <- list(schema = "scworkbench.operation.invocation", run_id = request$transition$run_id,
    operation = operation$qualified_name,
    source = list(distribution = registration$identity$distribution_identity,
      definition = registration$identity$operation_definition_identities[[operation$qualified_name]]),
    parameters = effective_parameters,
    inputs = lapply(request$inputs, function(record) list(name = record$name,
      kind = record$descriptor$kind, matrix_id = record$descriptor$matrix_id,
      source = list(reference = record$descriptor$source_reference$reference,
        content_identity = record$descriptor$source_reference$content_identity,
        producer_occurrence = record$descriptor$source_reference$producer_occurrence %||% NULL))),
    outputs = lapply(expected, function(name) {
      value <- writes[[name]]$value
      list(name = name, kind = value$kind, matrix_id = value$matrix_id, space_id = value$space_id,
        family_identity = if (value$kind == "cell_set_family_admission") attr(value, "family_identity") else NULL,
        path = file.path("outputs", name, "payload.rds"),
        payload_sha256 = .wb_operation_pack_v2_file_sha256(writes[[name]]$payload),
        graph = writes[[name]]$graph_observation, graph_policy = if (value$kind == "graph")
          Filter(function(x) identical(x$output_name, name), request$graph_write_grants)[[1L]] else NULL)
    }), dependencies = c(.wb_pack_dependency_facts(operation, attr(request, "registry_values")),
      attr(request, "scientific_dependency_facts") %||% list()),
    resolved_dependencies = attr(request, "resolved_dependencies"),
    reads = reads, completion = "published")
  if (length(adapter$state$derived_family_axes))
    ledger$derived_family_axes <- adapter$state$derived_family_axes
  list(outputs = Filter(function(x) x$descriptor$kind != "cell_set_family_admission", outputs),
    registry_requests = Filter(function(x) x$descriptor$kind == "cell_set_family_admission", outputs), ledger = ledger)
}

.wb_pack_write_ledger <- function(ledger, path, completion = ledger$completion) {
  ledger$completion <- completion
  .wb_operation_pack_v2_atomic_json(ledger, file.path(path, "invocation.json"))
  invisible(ledger)
}

.wb_pack_assert_retention <- function(bundle, run, output, primitive, .checked = NULL) {
  if (primitive$kind %in% c("space", "space_2d")) {
    path <- .wb_pack_call_path(bundle, run$run_id)
    committed <- .wb_pack_published_primitive(bundle, run$run_id)$committed
    checked <- if (!is.null(.checked)) .checked else
      .wb_operation_pack_record_validate(path, load_payloads = TRUE, bundle = if (committed) bundle else NULL)
    value <- checked$retained_payloads[[output]]
    .wb_operation_pack_assert(isTRUE(checked$ok) &&
      .wb_pack_call_matches(checked$ledger, run$op_name, run$params, run$operation_pack, run$inputs, primitive$cell_id) &&
      identical(value$space_id, primitive$space_id) && identical(value$cell_id, primitive$cell_id),
      "PRIMITIVE_OUTPUT_INVALID", "Retained space differs from its exact invocation output.")
    return(invisible(file.path("operation_calls", basename(path))))
  }
  if (primitive$kind %in% c("cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph")) {
    path <- .wb_pack_call_path(bundle, run$run_id)
    committed <- .wb_pack_published_primitive(bundle, run$run_id)$committed
    checked <- if (!is.null(.checked)) .checked else
      .wb_operation_pack_record_validate(path, load_payloads = TRUE,
        bundle = if (committed) bundle else NULL)
    verification_stages <- lapply(checked$retained_payloads, function(value) attr(value, "graph_stage", exact = TRUE))
    verification_stages <- Filter(is.environment, verification_stages)
    if (is.null(.checked)) on.exit(for (stage in verification_stages) .wb_graph_stage_discard(stage), add = TRUE)
    .wb_pack_assert_retained_table(checked, run, output, primitive)
    return(invisible(file.path("operation_calls", basename(path))))
  }
  info <- wb_matrix_info(bundle, primitive$matrix_id)
  .wb_operation_pack_assert(nrow(info) == 1L, "PRIMITIVE_SOURCE_UNAVAILABLE", "Staged output is unavailable.")
  parts <- strsplit(as.character(info$path[[1L]]), "/", fixed = TRUE)[[1L]]
  at <- which(parts == "operation_calls")
  .wb_operation_pack_assert(length(at) == 1L && length(parts) >= at + 5L &&
    identical(parts[[at + 2L]], "outputs") && identical(parts[[at + 3L]], output),
    "PRIMITIVE_OUTPUT_INVALID", "Staged matrix does not resolve its named invocation output.")
  relative <- paste(parts[seq_len(at + 1L)], collapse = "/")
  path <- .wb_read_path(bundle, relative, expected_type = "directory", purpose = "current output retention")
  checked <- .wb_operation_pack_record_validate(path, load_payloads = TRUE)
  value <- checked$retained_payloads[[output]]
  .wb_operation_pack_assert(isTRUE(checked$ok) && identical(checked$ledger$completion, "complete") &&
    identical(checked$ledger$run_id, run$run_id) &&
    .wb_pack_call_matches(checked$ledger, run$op_name, run$params, run$operation_pack,
      run$inputs, value$cell_id) &&
    !is.null(value) && identical(value$matrix_id, primitive$matrix_id) &&
    identical(value$feature_id, primitive$feature_id) && identical(value$cell_id, primitive$cell_id),
    "PRIMITIVE_OUTPUT_INVALID", "Retained matrix differs from its actual completed invocation output.")
  .wb_operation_pack_assert(identical(info$layer[[1L]],
    .wb_matrix_layer_checked(value$meta[[.wb_matrix_layer_field()]])$layer),
    "PRIMITIVE_OUTPUT_LAYER_INVALID", "Registered matrix layer differs from its completed output.")
  invisible(relative)
}

# Report only the output, failed invariant and counts. Keep cell IDs, keys,
# parameters and scientific values out of the publication error.
.wb_pack_assert_retained_table <- function(checked, run, output, primitive) {
  reject <- function(reason) .wb_operation_pack_assert(FALSE, "PRIMITIVE_OUTPUT_INVALID",
    paste0("Cannot retain ", run$op_name, "$", output, " (", primitive$kind, "). ", reason))
  if (!isTRUE(checked$ok)) reject(paste0("Invocation validation failed (",
    checked$code %||% "invalid_invocation", ")."))
  if (!identical(checked$ledger$completion, "complete")) reject("The invocation is incomplete.")
  ids <- if (primitive$kind %in% c("cell_vector", "cell_vector_family", "relation_family")) primitive$cell_id
  keys <- if (primitive$kind %in% c("cell_vector_family", "relation_family")) primitive$key
  if (!.wb_pack_call_matches(checked$ledger, run$op_name, run$params, run$operation_pack, run$inputs,
      ids, keys, rectangular_family = .wb_family_rectangular(primitive), output = output)) {
    # Retry only on failure, without output selection, to distinguish a
    # changed call record from an axis mismatch.
    if (!.wb_pack_call_matches(checked$ledger, run$op_name, run$params, run$operation_pack, run$inputs))
      reject("The run and invocation disagree on operation, parameters, inputs or recorded axes.")
    n <- length(unique(ids))
    effective <- run$inputs$effective_n %||% NA_integer_
    counts <- sprintf("%d distinct output cells and %d effective input cells.", n, effective)
    axis <- checked$ledger$derived_family_axes[[output]]
    if (!is.null(axis)) {
      observed <- .wb_operation_pack_v3_g7_plain("scworkbench.cell_order.v1", unname(as.list(unique(ids))))
      if (!identical(.wb_operation_pack_canonical_json(axis), .wb_operation_pack_canonical_json(observed)))
        reject(paste("The family differs from its sealed cell order.", counts))
      reject(paste("The family key layout or selection differs from the invocation.", counts))
    }
    if (isTRUE(n != effective))
      reject(paste("The output failed selection validation with", counts))
    reject(paste("Cell membership or order differs from the invocation selection.", counts))
  }
  retained <- checked$retained_payloads[[output]]
  if (is.null(retained)) reject("The completed invocation has no payload for this output.")
  fields <- switch(primitive$kind,
    graph = c("content_identity", "binding_identity", "descriptor_identity"),
    model_ref = c("engine", "model_type", "model_space_id", "in_space_id", "model_primary_path",
      "meta", "model_source_ref", "fitted_cell_ids", "model_tree_manifest",
      "model_payload_manifest_identity", "model_source_linkage", "model_linkage"))
  if (length(fields)) {
    for (field in fields) if (!identical(retained[[field]], primitive[[field]]))
      reject(paste0("The ", field, " field differs from the completed invocation."))
  } else if (!identical(retained, primitive)) {
    for (field in c("kind", "cell_id", "key", "value", "value_type", "table", "meta"))
      if (!identical(retained[[field]], primitive[[field]]))
        reject(paste0("The ", field, " field differs from the completed invocation."))
    reject("The output payload or its attributes differ from the completed invocation.")
  }
  invisible(TRUE)
}

# Compare actual call facts, without another persisted hash/witness layer.
.wb_pack_call_matches <- function(ledger, operation, params, source, inputs, cell_ids = NULL, cell_keys = NULL,
    rectangular_family = FALSE, output = NULL) {
  same <- function(x, y) identical(.wb_operation_pack_canonical_json(x),
    .wb_operation_pack_canonical_json(y))
  # Canonical run params include engine controls as well as scientific params.
  # Compare the entire scientific closure, including applied defaults.
  scientific <- params[setdiff(names(params), names(.wb_op_engine_input_specs()))]
  empty_parameters <- identical(class(ledger$parameters), "list") &&
    identical(class(scientific), "list") && !length(ledger$parameters) && !length(scientific)
  if (!(is.list(source) && !is.null(source$distribution_identity) &&
    !is.null(source$operation_definition_identities[[operation]]) &&
    identical(ledger$operation, operation) &&
    !anyDuplicated(names(ledger$parameters)) &&
    setequal(names(ledger$parameters), names(scientific)) &&
    (empty_parameters || same(ledger$parameters, scientific)) &&
    same(ledger$source$distribution, source$distribution_identity) &&
    same(ledger$source$definition, source$operation_definition_identities[[operation]]))) return(FALSE)
  resolved <- inputs$execution_inputs$resolved
  input_names <- vapply(ledger$inputs, function(x) x$name %||% "", character(1))
  if (!same(ledger$dependencies %||% list(), inputs$registry_dependencies %||% list())) return(FALSE)
  axes <- ledger$derived_family_axes
  if (!is.null(axes) || !is.null(inputs$derived_family_axes)) {
    families <- Filter(function(x) identical(x$kind, "cell_vector_family"), ledger$outputs)
    if (!is.list(axes) || !length(axes) || is.null(names(axes)) || anyDuplicated(names(axes)) ||
        !all(names(axes) %in% vapply(families, `[[`, character(1), "name")) ||
        !same(axes, inputs$derived_family_axes)) return(FALSE)
  }
  admissions <- lapply(Filter(function(x) identical(x$kind, "cell_set_family_admission"), ledger$outputs),
    function(x) list(output_name = x$name, request_kind = x$kind, family_identity = x$family_identity))
  if (!same(admissions, inputs$operation_pack_registry_requests %||% list())) return(FALSE)
  if (anyDuplicated(input_names) || !setequal(input_names, names(resolved))) return(FALSE)
  for (input in ledger$inputs) {
    actual <- resolved[[input$name]]
    fact <- inputs$primitive_source_occurrences[[input$name]]
    symbolic <- inputs$user_inputs[[input$name]]
    symbolic_type <- if (is.list(symbolic)) symbolic$ref_type else NULL
    if (actual$kind %in% c("cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph")) {
      expected <- list(name = input$name, kind = actual$kind, matrix_id = NULL,
        source = list(reference = fact$entity_id, content_identity = fact$content_identity,
          producer_occurrence = fact$producer_occurrence %||% NULL))
      if (is.null(fact$content_identity) || !same(input, expected)) return(FALSE)
      if (identical(symbolic_type, "run")) {
        if (actual$kind %in% c("relation_family", "path_2d_family", "space_path_family", "model_ref", "graph") && is.null(fact$producer_occurrence)) {
          if (!identical(fact$status, "unknown") || !identical(fact$entity_id,
              paste0("run:", symbolic$run_id, "/", symbolic$output))) return(FALSE)
        } else if (!same(fact$producer_occurrence,
            list(run_id = symbolic$run_id, output = symbolic$output))) return(FALSE)
      }
      if (identical(symbolic_type, "artifact") &&
          (!identical(fact$entity_id, paste0("artifact:", symbolic$artifact_id)) ||
           !identical(fact$producer_occurrence$output, symbolic$output))) return(FALSE)
      next
    }
    # Staged run references record a run/output occurrence without a durable
    # snapshot. Retained direct references record their association in fact;
    # their invocation source has no staged occurrence. Never resolve today's
    # logical name or infer an occurrence from equal content.
    occurrence <- if (identical(symbolic_type, "run"))
      list(run_id = symbolic$run_id, output = symbolic$output) else
      if (actual$kind %in% c("space", "space_2d")) fact$producer_occurrence else
      if (is.null(fact$producer_occurrence$snapshot_id)) fact$producer_occurrence else NULL
    id <- actual$matrix_id %||% actual$space_id
    source_kind <- if (actual$kind == "space_2d") "space" else actual$kind
    expected <- list(name = input$name, kind = actual$kind, matrix_id = actual$matrix_id,
      source = list(reference = paste0(source_kind, ":", id),
        content_identity = fact$content_identity, producer_occurrence = occurrence))
    if (is.null(fact$content_identity) || !identical(fact$kind, source_kind) ||
        !identical(fact$entity_id, id) || !same(input, expected)) return(FALSE)
  }
  # Only the writer's sealed ordered subset can replace the full cell axis.
  # Check it even when coverage spans several inputs or no IDs were requested.
  if (!is.null(output) && !is.null(axes[[output]])) {
    cells <- unique(cell_ids)
    keys <- unique(cell_keys)
    if (!length(cells) || !length(keys) || anyNA(keys) || any(!nzchar(keys)) ||
        !same(axes[[output]], .wb_operation_pack_v3_g7_plain(
          "scworkbench.cell_order.v1", unname(as.list(cells))))) return(FALSE)
    # The sealed Cartesian grant requires key-major tuples. Rectangular
    # storage already shares one intrinsic cell axis across all keys.
    if (isTRUE(rectangular_family)) {
      if (!identical(cell_ids, cells) || !identical(cell_keys, keys)) return(FALSE)
    } else if (length(cell_ids) != length(cells) * as.double(length(keys)) ||
        !identical(cell_ids, rep(cells, times = length(keys))) ||
        !identical(cell_keys, rep(keys, each = length(cells)))) return(FALSE)
    selected <- unlist(inputs$user_inputs$cell_ids, use.names = FALSE)
    return(isTRUE(length(cells) <= inputs$effective_n) &&
      (!length(selected) || .wb_operation_pack_v3_g7_ordered_subset(cells, selected)))
  }
  coverage <- inputs$coverage$per_input
  if (!is.null(cell_ids) && length(coverage) == 1L &&
      identical(coverage[[1L]]$coverage_mode, "cell_indexed")) {
    selected <- unlist(inputs$user_inputs$cell_ids, use.names = FALSE)
    # Rectangular families store intrinsic axes, rather than parallel tuples.
    # Every key has the same ordered cell axis, so prove its exact selected
    # order once without expanding the Cartesian product.
    selected_order_matches <- function() {
      if (isTRUE(rectangular_family))
        return(identical(cell_ids, selected[selected %in% cell_ids]))
      all(vapply(unique(cell_keys), function(key) {
        member <- cell_ids[cell_keys == key]
        identical(member, selected[selected %in% member])
      }, logical(1)))
    }
    if (length(resolved) == 1L && identical(resolved[[1L]]$kind, "relation_family")) {
      if (length(unique(cell_ids)) != inputs$effective_n ||
          (length(selected) && !all(cell_ids %in% selected))) return(FALSE)
    } else if (length(resolved) == 1L && identical(resolved[[1L]]$kind, "cell_vector_family")) {
      # A scientific key selection can reduce the distinct cell axis of sparse
      # input tuples. The writer checks that exact first-occurrence axis; native
      # output identity retains its order without copying the original input.
      n <- length(unique(cell_ids))
      if (n < 1L || n > inputs$effective_n ||
          (length(selected) && !all(cell_ids %in% selected))) return(FALSE)
      if (!is.null(cell_keys) && length(selected) && !selected_order_matches()) return(FALSE)
    } else if (is.null(cell_keys)) {
      if (length(cell_ids) != inputs$effective_n ||
          (length(selected) && !identical(cell_ids, selected[selected %in% cell_ids]))) return(FALSE)
    } else if (length(unique(cell_ids)) != inputs$effective_n ||
      (length(selected) && !selected_order_matches())) return(FALSE)
  }
  TRUE
}

# Resolve one exact actual run, never a latest-name or equal-content candidate.
.wb_pack_call_path <- function(bundle, run_id) {
  .wb_pack_call_location(bundle, run_id)$absolute
}

# Read the same canonical database through a separate reader on writable
# bundles: rows visible only inside the caller's transaction are not durable.
# Finalized read-only bundles already have a committed immutable connection.
.wb_pack_published_primitive <- function(bundle, run_id, output = NULL, space_id = NULL,
  .read_connection = NULL) {
  source <- bundle
  source$con <- if (is.null(.read_connection)) .wb_sqlite_aux_read_connect(bundle$con) else .read_connection
  if (is.null(.read_connection)) on.exit(DBI::dbDisconnect(source$con), add = TRUE)
  if (!is.null(.read_connection)) .wb_operation_pack_assert(
    identical(.wb_sqlite_aux_read_target(source$con), .wb_sqlite_aux_read_target(bundle$con)),
    "PRIMITIVE_OUTPUT_INVALID", "Promotion reader differs from its actual bundle source.")
  source$read_only <- TRUE
  committed <- DBI::dbGetQuery(source$con, paste0(
    "SELECT 1 FROM prov_runs r JOIN prov_heads h ON h.snapshot_id=r.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id ",
    "WHERE r.run_id=? AND c.state='complete' UNION ",
    "SELECT 1 FROM prov_run_outputs o JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id WHERE o.run_id=? AND c.state='complete' UNION ",
    "SELECT 1 FROM prov_run_entity_bindings b JOIN prov_commits c ON c.commit_id=b.commit_id ",
    "WHERE b.run_id=? AND c.state='complete' LIMIT 1;"), params = list(run_id, run_id, run_id))
  if (!nrow(committed)) return(list(committed = FALSE))
  if (is.null(output)) return(list(committed = TRUE))
  rows <- DBI::dbGetQuery(source$con, paste0(
    "SELECT o.artifact_id,o.primitive_kind,o.content_sha256,o.content_identity_scheme,o.structural_fingerprint ",
    "FROM prov_run_outputs o JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id ",
    "WHERE o.run_id=? AND o.output_name=? AND c.state='complete';"), params = list(run_id, output))
  .wb_operation_pack_assert(nrow(rows) > 0L, "PRIMITIVE_OUTPUT_INVALID", "Committed output association is missing.")
  if (length(unique(rows$primitive_kind)) == 1L && all(rows$primitive_kind %in% c("space", "space_2d"))) {
    bindings <- DBI::dbGetQuery(source$con, paste0(
      "SELECT DISTINCT b.entity_id FROM prov_run_entity_bindings b JOIN prov_commits c ON c.commit_id=b.commit_id ",
      "WHERE b.run_id=? AND b.binding_name=? AND b.direction='output' AND b.entity_kind='space' AND c.state='complete';"),
      params = list(run_id, output))
    if (!nrow(bindings) && is.character(space_id) && length(space_id) == 1L &&
        !is.na(space_id) && nzchar(space_id)) {
      primitive <- if (rows$primitive_kind[[1L]] == "space_2d") wb_prim_space_2d(space_id) else wb_prim_space(space_id)
      # The retained logical ID must agree with the immutable output summary.
      # A different, independently valid committed producer proves name reuse;
      # its coordinates are never returned as the old output's payload.
      .wb_operation_pack_assert(all(rows$structural_fingerprint == .wb_prov_structural_fingerprint(primitive)),
        "PRIMITIVE_OUTPUT_INVALID", "Historical space ID differs from its committed output summary.")
      current <- DBI::dbGetQuery(source$con, paste0(
        "SELECT DISTINCT b.run_id,b.binding_name FROM prov_run_entity_bindings b ",
        "JOIN prov_commits c ON c.commit_id=b.commit_id WHERE b.entity_kind='space' ",
        "AND b.entity_id=? AND b.direction='output' AND c.state='complete';"), params = list(space_id))
      .wb_operation_pack_assert(nrow(current) == 1L && !identical(current$run_id[[1L]], run_id),
        "PRIMITIVE_OUTPUT_INVALID", "Missing space association has no exact committed replacement.")
      replacement <- .wb_pack_published_primitive(source, current$run_id[[1L]], current$binding_name[[1L]])
      .wb_operation_pack_assert(isTRUE(replacement$published) && identical(replacement$value$space_id, space_id),
        "PRIMITIVE_OUTPUT_INVALID", "Replacement space does not match its exact current producer.")
      return(list(committed = TRUE, published = FALSE, unavailable = TRUE,
        kind = rows$primitive_kind[[1L]], reason = "superseded_space", space_id = space_id))
    }
    .wb_operation_pack_assert(nrow(bindings) == 1L, "PRIMITIVE_OUTPUT_INVALID", "Committed space association is missing or ambiguous.")
    id <- bindings$entity_id[[1L]]
    primitive <- if (rows$primitive_kind[[1L]] == "space_2d") wb_prim_space_2d(id) else wb_prim_space(id)
    value <- .wb_operation_pack_v7_bind_space(source, primitive)
    attr(value, "native_space_plan") <- NULL
    producer <- .wb_certificate_producer(source$con, "space", id)
    identity <- .wb_prov_payload_identity(source, value)
    .wb_operation_pack_assert(identical(producer$run_id, run_id) && identical(producer$output$output_name, output) &&
      all(rows$content_sha256 == identity$content_sha256) && all(rows$content_identity_scheme == identity$content_identity_scheme),
      "PRIMITIVE_OUTPUT_INVALID", "Published space differs from its exact committed output.")
    return(list(committed = TRUE, published = TRUE, value = value, artifact_id = NA_character_,
      snapshot_id = producer$snapshot_id))
  }
  # A later publication can supply the original unbound output slot. The
  # producer and digest checks below still cover every historical occurrence.
  ids <- unique(rows$artifact_id[!is.na(rows$artifact_id) & nzchar(rows$artifact_id)])
  if (!length(ids)) return(list(committed = TRUE, published = FALSE))
  if (anyNA(rows$artifact_id)) {
    resolved <- .wb_save_binding(source, run_id, output)
    .wb_operation_pack_assert(!is.null(resolved) && identical(resolved$artifact_id, ids),
      "PRIMITIVE_OUTPUT_INVALID", "Published binding conflicts with its earlier occurrence.")
  }
  .wb_operation_pack_assert(length(ids) == 1L && !anyNA(ids) && nzchar(ids) &&
    length(unique(rows$primitive_kind)) == 1L && all(rows$primitive_kind %in% c("cell_vector", "cell_vector_family", "feature_table", "obs_table", "relation_family", "path_2d_family", "space_path_family", "model_ref", "graph")), "PRIMITIVE_OUTPUT_INVALID", "Committed table association is ambiguous.")
  # A single read snapshot binds the loaded SQL rows to the producer and
  # envelope checked below. End it before the reader is reused by retirement
  # so a later lookup always sees changes, including those from fault hooks.
  table_snapshot <- rows$primitive_kind[[1L]] %in% c("obs_table", "feature_table") &&
    !RSQLite::sqliteIsTransacting(source$con)
  if (table_snapshot) {
    DBI::dbBegin(source$con)
    on.exit(DBI::dbRollback(source$con), add = TRUE, after = FALSE)
  }
  getter_source <- source
  native_owner <- source$staging_source_bundle
  projected_model <- identical(rows$primitive_kind[[1L]], "model_ref") &&
    inherits(native_owner, "scworkbench_bundle") && nrow(DBI::dbGetQuery(native_owner$con,
      "SELECT 1 FROM artifacts WHERE artifact_id=?;", params = list(ids[[1L]]))) == 1L
  if (projected_model) {
    retained <- .wb_pack_published_primitive(native_owner, run_id, output)
    anchor <- DBI::dbGetQuery(source$con,
      "SELECT provenance_snapshot_id FROM artifacts WHERE artifact_id=?;", params = list(ids[[1L]]))
    .wb_operation_pack_assert(isTRUE(retained$published) && identical(retained$artifact_id, ids[[1L]]) &&
      nrow(anchor) == 1L && identical(anchor$provenance_snapshot_id[[1L]], retained$snapshot_id),
      "PRIMITIVE_OUTPUT_INVALID", "Projected model differs from its exact native artifact anchor.")
    getter_source <- native_owner
    value <- retained$value
  } else {
    value <- if (rows$primitive_kind[[1L]] == "cell_vector_family")
      .wb_family_artifact_reference(source, ids[[1L]]) else NULL
    if (is.null(value)) value <- wb_art_load(source, ids[[1L]], expected_kind = rows$primitive_kind[[1L]])
  }
  if (value$kind == "space_path_family") .wb_pack_space_path_validate(value, source)
  # The producer check reads and validates the same native owner envelope.
  # Projected models have separate staged and retained owners. Check both.
  producer <- .wb_certificate_producer(getter_source$con, "artifact", ids[[1L]], publication = TRUE)
  if (projected_model) {
    owner <- DBI::dbGetQuery(source$con, "SELECT provenance_json,source_op FROM artifacts WHERE artifact_id=?;", params = list(ids[[1L]]))
    fact <- if (nrow(owner) == 1L) jsonlite::fromJSON(owner$provenance_json[[1L]], simplifyVector = FALSE) else NULL
    source_op <- owner$source_op[[1L]]
  } else {
    fact <- producer$owner
    source_op <- producer$source_op
  }
  operations <- unique(DBI::dbGetQuery(source$con, "SELECT op_name FROM prov_runs WHERE run_id=?;", params = list(run_id))$op_name)
  .wb_operation_pack_assert(identical(fact$run_id, run_id) && identical(fact$output_name, output) &&
    length(operations) == 1L && identical(fact$op_name, operations[[1L]]) && identical(source_op, operations[[1L]]),
    "PRIMITIVE_OUTPUT_INVALID", "Published artifact differs from its exact native producer/output slot.")
  # wb_art_load() verifies the ordered native digest against table_sql_sha256
  # and all producer evidence while decoding the rows. Reuse that exact digest
  # only within this snapshot. Older table encodings need their own hash pass.
  identity <- if (value$kind %in% c("feature_table", "obs_table")) {
    native <- table_snapshot && identical(value$table_storage$format, .wb_sql_table_format)
    list(content_sha256 = if (native) fact$table_sql_sha256 else
        .wb_prov_stored_table_content_sha256(getter_source$con, ids[[1L]]),
      content_identity_scheme = .wb_table_stored_identity_scheme(getter_source$con, ids[[1L]]))
  } else .wb_prov_payload_identity(getter_source, value)
  .wb_operation_pack_assert(identical(producer$run_id, run_id) &&
    identical(producer$output$output_name, output) &&
    all(rows$content_sha256 == identity$content_sha256) &&
    all(rows$content_identity_scheme == identity$content_identity_scheme),
    "PRIMITIVE_OUTPUT_INVALID", "Published table differs from its exact committed output.")
  list(committed = TRUE, published = TRUE, value = value,
    artifact_id = ids[[1L]], snapshot_id = producer$snapshot_id)
}

.wb_pack_primitive_source <- function(bundle, name, value) {
  identity <- .wb_prov_payload_identity(bundle, value, staging_bundle = bundle$staging_source_bundle)
  binding <- bundle$pybench_session_binding$source_runs[[name]]
  ref <- bundle$pybench_session_binding$input_refs[[name]]
  occurrence <- NULL
  reference <- paste0("input:", name)
  if (!is.null(binding)) {
    claims_current <- identical(binding$source_schema, "scworkbench.operation_pack.current")
    if (value$kind %in% c("relation_family", "path_2d_family", "space_path_family", "model_ref", "graph") && claims_current) {
      if (identical(value$kind, "model_ref")) .wb_completed_invocation_source(bundle, name, value) else {
        path <- .wb_pack_call_path(bundle, binding$run_id)

        call <- jsonlite::read_json(file.path(path, "invocation.json"), simplifyVector = FALSE)
        output <- Filter(function(x) identical(x$name, binding$output), call$outputs)
        .wb_operation_pack_assert(identical(call$schema, "scworkbench.operation.invocation") &&
          identical(call$completion, "complete") && identical(call$run_id, binding$run_id) &&
          identical(call$operation, binding$operation) &&
          length(output) == 1L && identical(output[[1L]]$kind, value$kind),
          "PRIMITIVE_SOURCE_UNAVAILABLE", "Selected primitive source is not its actual completed current output.")
      }
    }
    occurrence <- list(run_id = binding$run_id, output = binding$output)
    if (value$kind %in% c("relation_family", "path_2d_family", "space_path_family", "model_ref", "graph") &&
        (is.null(binding$source_schema) || identical(binding$source_schema, ""))) occurrence <- NULL
    reference <- paste0("run:", binding$run_id, "/", binding$output)
  } else if (identical(ref$ref_type, "artifact")) {
    reference <- paste0("artifact:", ref$artifact_id)
    producer <- .wb_certificate_producer(bundle$con, "artifact", ref$artifact_id)
    .wb_operation_pack_assert(!is.null(producer$run_id), "PRIMITIVE_SOURCE_UNAVAILABLE", "The selected table producer is unavailable.")
    .wb_operation_pack_assert(identical(ref$output, producer$output$output_name) &&
      identical(identity$content_sha256, producer$output$content_sha256) &&
      identical(identity$content_identity_scheme, producer$output$content_identity_scheme),
      "PRIMITIVE_SOURCE_UNAVAILABLE", "The selected table differs from its exact recorded producer output.")
    occurrence <- list(snapshot_id = producer$snapshot_id, run_id = producer$run_id,
      output = producer$output$output_name)
  }
  list(reference = reference, content_identity = list(scheme = identity$content_identity_scheme,
    sha256 = identity$content_sha256), producer_occurrence = occurrence)
}

# Existing analytical-path row and registered-space domains, without a cell axis.
.wb_pack_space_path_validate <- function(value, bundle = NULL) {
  fields <- c("space_id", "path_id", "point", "dim", "value")
  .wb_operation_pack_assert(all(fields %in% names(value)) &&
    all(vapply(value[fields], Negate(is.null), logical(1))) &&
    length(unique(lengths(value[fields]))) == 1L && length(value$path_id) > 0L &&
    is.character(value$space_id) && !anyNA(value$space_id) &&
    length(unique(value$space_id)) == 1L && all(nzchar(value$space_id)) &&
    is.character(value$path_id) && !anyNA(value$path_id) &&
    is.numeric(value$point) && all(is.finite(value$point)) &&
    all(value$point == as.integer(value$point)) &&
    is.numeric(value$dim) && all(is.finite(value$dim)) &&
    all(value$dim == as.integer(value$dim)) && all(value$dim >= 1L) &&
    is.double(value$value) && !anyDuplicated(data.frame(
      space_id = value$space_id, path_id = value$path_id, point = value$point, dim = value$dim)),
    "PRIMITIVE_INPUT_AXIS_INVALID", "Analytical paths require exact unique ordered space/path/point/dimension rows.")
  if (!is.null(bundle)) wb_cells_with_space(bundle, unique(value$space_id), dims = unique(value$dim))
  invisible(TRUE)
}

# Current declarations issue the existing managed-tree SDK capabilities directly.
# Versioned request/receipt envelopes are neither built nor persisted here.
.wb_pack_model_prepare <- function(bundle, request, operation, inputs, params, stage_root) {
  attr(request, "current_stage_root") <- stage_root
  if (!any(vapply(c(operation$inputs, operation$outputs), function(x) x$kind == "model_ref", logical(1))) &&
      !length(operation$producer_lineage_reads)) return(request)
  records <- stats::setNames(lapply(request$inputs, `[[`, "descriptor"), vapply(request$inputs, `[[`, character(1), "name"))
  plans <- list()
  memory_budget <- .wb_operation_pack_v3_broker_projection_budget(bundle)
  on.exit(for (plan in plans) plan$close(), add = TRUE)
  for (input in operation$inputs) if (input$kind %in% c("space", "space_2d")) {
    value <- inputs[[input$name]]
    plan <- .wb_space_payload_reader(bundle, value$space_id, .budget=memory_budget)
    plan$cells <- value$cell_id; plan$dimensions <- value$dimensions
    plans[[input$name]] <- plan
    records[[input$name]] <- .wb_operation_pack_v2_input_descriptor(input$name, value,
      list(kind = "space", alignment = "cell_ordered"), space_plan = plan)$descriptor
  }
  attr(inputs, "operation_pack_v3_space_plans") <- plans
  # Keep authenticated space-view metadata for the publication recheck.
  attr(request, "current_model_space_metadata") <- lapply(plans, function(plan)
    list(cells = plan$cells, dimensions = plan$dimensions, labels = plan$labels))
  output_records <- stats::setNames(request$outputs, vapply(request$outputs, `[[`, character(1), "name"))
  for (name in names(output_records)) {
    output_records[[name]]$allocated_id <- output_records[[name]]$allocated_id %||% name
    output_records[[name]]$descriptor$grant_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.operation_pack.output_grant.v2", list(run_id = request$transition$run_id, output = name))
  }
  for (output in operation$outputs) if (output$kind == "model_ref") {
    if (!is.null(output$contained_model_policy)) {
      grant <- .wb_operation_pack_v3_model_write_grant(output, operation,
        inputs, records, params, unname(output_records))
      output_records[[output$name]]$descriptor$contained_model_write_grant <- grant
    } else if (!is.null(output$matrix_trained_contained_model_closure_policy)) {
      policy <- output$matrix_trained_contained_model_closure_policy
      source <- inputs[[policy$source_model_input %||% policy$source_matrix_input]]
      grant <- .wb_operation_pack_v3_matrix_model_grant(bundle, output, operation,
        inputs, records, params, list(), output_records,
        request$execution_capability$source_state_identity,
        current_axes = list(cells = source$cell_id, features = source$feature_id))
      output_records[[output$name]]$descriptor$contained_matrix_model_sibling_write_grant <- grant
    } else if (is.null(output$derived_fitted_axis_policy)) {
      grant <- .wb_operation_pack_v3_model_sibling_write_grant(bundle, output, operation,
        inputs, records, params, output_records)
      output_records[[output$name]]$descriptor$contained_model_sibling_write_grant <- grant
    }
  }
  contained <- .wb_operation_pack_v3_prepare_model_reads(bundle, operation, inputs, records, params, stage_root)
  request$model_payload_grants <- contained$grants
  attr(request, "operation_pack_v3_model_read_values") <- contained$values
  records <- contained$input_records
  for (policy in operation$publication_policies %||% list()) if (policy$policy == "authenticated_space_2d_publication_v1")
    output_records[[policy$output]]$descriptor$publication_grant <-
      .wb_operation_pack_v3_publication_grant(bundle, policy, operation, params,
        request$execution_capability$source_state_identity, inputs, records, unname(output_records))
  request$outputs <- unname(output_records)
  prepared <- .wb_operation_pack_v3_prepare_self_linked_model_reads(bundle, operation,
    inputs, records, stage_root, params)
  request$self_linked_model_payload_grants <- prepared$grants
  attr(request, "operation_pack_v3_self_linked_model_read_values") <- prepared$values
  attr(request, "current_lineage_input_records") <- records
  request$producer_lineage_grants <- .wb_operation_pack_v3_producer_lineage_records(bundle, operation,
    inputs, bundle$pybench_session_binding$input_refs %||% list(), records,
    request$execution_capability$source_state_identity)
  attr(request, "producer_lineage_values") <- stats::setNames(request$producer_lineage_grants,
    vapply(request$producer_lineage_grants, `[[`, character(1), "name"))
  attr(request, "current_final_root") <- file.path(substring(
    .wb_operation_pack_v2_store(bundle), nchar(bundle$dir) + 2L), basename(stage_root))
  request
}

.wb_pack_model_writes <- function(request, writes) {
  for (name in names(writes)) if (writes[[name]]$value$kind == "model_ref") {
    write <- writes[[name]]; value <- write$value
    grant <- Filter(function(x) identical(x$name, name), request$outputs)[[1L]]$descriptor$contained_model_write_grant
    if (!is.null(grant)) {
      source <- Filter(function(x) identical(x$name, grant$source_space$input_name), request$inputs)[[1L]]
      source_id <- sub("^space:", "", source$descriptor$source_reference$reference)
      linkage <- .wb_operation_pack_v3_model_linkage(grant$engine, grant$model_type, source_id,
        list(count = grant$source_space$selected_dimension_count,
          identity = grant$source_space$selected_dimension_order_identity))
      .wb_operation_pack_assert(identical(value$in_space_id, source_id) &&
        identical(value$model_space_id, grant$paired_space_output$allocated_id) &&
        identical(value$model_linkage, linkage), "PRIMITIVE_OUTPUT_INVALID",
        "Contained model must retain its actual fitted source, dimensions and paired coordinate target.")
    }
    tree <- .wb_operation_pack_v3_model_tree_manifest(write$tree_root,
      value$engine, value$model_type, value$model_payload_entry)
    .wb_operation_pack_assert(identical(tree, write$tree_manifest), "PRIMITIVE_OUTPUT_INVALID",
      "Closed model tree changed after its writer finished.")
    value$model_tree_manifest <- tree
    value$model_primary_path <- tree$primary_path
    value$model_payload_manifest_identity <- .wb_operation_pack_v3_model_payload_identity(tree)
    value$model_path <- value$model_tree_root <- file.path(attr(request, "current_final_root"), "outputs", name, "model_tree")
    writes[[name]]$value <- value
    saveRDS(value, write$payload, version = 3L, compress = FALSE)
  }
  writes
}

# Scientific role preparation reuses existing kind owners directly. These private
# bindings are transient; only actual source/read/output/completion facts persist.
.wb_pack_scientific_roles <- function(operation) {
  seal <- function(value, schema, field, scope) {
    value$schema <- schema
    value[[field]] <- NULL
    value[[field]] <- .wb_operation_pack_v2_identity_scoped(schema, scope, value)
    value
  }
  if (length(operation$supported_external_state_adoptions))
    operation$supported_external_state_adoptions <- lapply(operation$supported_external_state_adoptions,
      seal, "scworkbench.operation_pack.external_adoption.v1", "declaration_identity",
      "declaration excluding declaration_identity")
  operation$inputs <- lapply(operation$inputs, function(x) {
    x$required <- x$required %||% TRUE
    x$alignment <- switch(x$kind, matrix = "cell_and_feature_ordered", model_ref = "model_linked",
      space_path_family = "associated_space", path_2d_family = "canonical_row_ordered",
      feature_table = "feature_ordered", obs_table = "none", external_state_candidate = "none", "cell_ordered")
    x
  })
  operation$outputs <- lapply(operation$outputs, function(x) {
    x$required <- TRUE
    x$category <- if (x$kind %in% c("matrix", "space", "space_2d")) "materialization" else "terminal_artifact"
    closure <- operation$promotion_closure[[x$name]]
    if (is.null(closure) && any(vapply(operation$outputs, function(output)
        identical(output$kind, "model_ref"), logical(1))))
      closure <- vapply(operation$outputs, `[[`, character(1), "name")
    x$promotion_group <- paste(sort(unique(as.character(unlist(closure %||% list(x$name))))), collapse = ":")
    if (x$kind %in% c("matrix", "space", "space_2d")) x$materialized_by_terminals <-
      as.list(vapply(Filter(function(output) !output$kind %in% c("matrix", "space", "space_2d") &&
        x$name %in% unlist(operation$promotion_closure[[output$name]], use.names = FALSE),
        operation$outputs), `[[`, character(1), "name"))
    if (!is.null(x$derived_fitted_axis_policy)) x$derived_fitted_axis_policy <- seal(
      x$derived_fitted_axis_policy, "scworkbench.operation_pack.derived_fitted_axis_policy.v1",
      "policy_identity", "policy excluding policy_identity")
    x
  })
  operation$dimension_policies <- lapply(operation$dimension_policies %||% list(), function(x) {
    if (x$policy == "standalone_sparse_cell_family_v1") x <- seal(x,
      "scworkbench.operation_pack.standalone_sparse_cell_family_policy.v1", "policy_identity", "policy excluding policy_identity")
    if (x$policy == "sealed_relation_family_v1") x <- seal(x,
      "scworkbench.operation_pack.sealed_relation_family_policy.v1", "policy_identity", "policy excluding policy_identity")
    x
  })
  operation$derived_cell_output_axes <- lapply(operation$derived_cell_output_axes %||% list(), function(x)
    seal(x, "scworkbench.operation_pack.derived_cell_output_axis.v1", "declaration_identity",
      "derived cell output axis declaration excluding declaration_identity"))
  attr(operation, "current_contract") <- TRUE
  operation
}

.wb_pack_computed_outputs <- function(operation) {
  unique(c(vapply(Filter(function(x) x$policy %in% c("authenticated_output_axes_v1",
    "standalone_sparse_cell_family_v1", "sealed_relation_family_v1", "data_dependent_family_v1"),
    operation$dimension_policies %||% list()), `[[`, character(1), "output"),
    unlist(lapply(operation$derived_cell_output_axes %||% list(), function(x)
      vapply(x$linked_outputs, `[[`, character(1), "name")), use.names = FALSE),
    unlist(lapply(operation$outputs, function(x) vapply(x$derived_fitted_axis_policy$required_siblings %||% list(),
      `[[`, character(1), "name")), use.names = FALSE)))
}
.wb_pack_scientific_prepare <- function(bundle, request, operation, inputs, params, stage_root) {
  operation <- .wb_pack_scientific_roles(operation)
  attr(request, "current_operation") <- operation
  attr(request, "current_computed_outputs") <- .wb_pack_computed_outputs(operation)
  attr(request, "operation_pack_stage_root") <- stage_root
  request$transition$transition_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.invocation", list(run_id = request$transition$run_id,
      sources = request$execution_capability$source_state_identity))
  records <- stats::setNames(lapply(request$inputs, `[[`, "descriptor"), vapply(request$inputs, `[[`, character(1), "name"))
  for (name in names(records)) {
    value <- inputs[[name]]
    if (is.null(records[[name]]$content_identity)) records[[name]]$content_identity <- records[[name]]$source_reference$content_identity
    records[[name]]$cell_order_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", as.list(value$cell_id))
    records[[name]]$descriptor_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.input.binding", records[[name]])
  }
  collections <- .wb_operation_pack_v3_prepare_artifact_collections(bundle, operation, params, stage_root)
  named <- .wb_operation_pack_v3_prepare_named_axis_collections(bundle, operation, inputs, records, params, stage_root)
  displays <- .wb_operation_pack_v3_prepare_optional_display_groups(bundle, operation, params, stage_root, collections)
  request$artifact_collection_grants <- unname(collections$grants)
  request$named_cell_axis_collection_grants <- unname(named$grants)
  request$optional_display_axis_group_grants <- unname(displays$grants)
  attr(request, "operation_pack_v3_artifact_collection_values") <- collections$values
  attr(request, "operation_pack_v3_artifact_collection_sources") <- collections$sources
  attr(request, "operation_pack_v3_named_axis_values") <- named$values
  attr(request, "operation_pack_v3_named_axis_sources") <- named$sources
  attr(request, "operation_pack_v3_optional_display_values") <- displays$values
  attr(request, "operation_pack_v3_optional_display_sources") <- displays$sources
  facts <- lapply(collections$sources, function(source) {
    if (identical(source$reference$source_mode, "completed_staged_producer_v1")) return(list(
      name = paste0("artifact_collection:", source$reference$slot), kind = source$reference$kind,
      reference = paste0("run:", source$reference$producer_occurrence$run_id, "/", source$reference$output_name),
      count = 1L, content_identity = source$reference$content_identity,
      producer_occurrence = source$reference$producer_occurrence))
    list(name = paste0("artifact_collection:", source$reference$slot), kind = "artifact_ancestry",
      reference = paste0("artifact:", source$reference$artifact_id), count = 1L,
      content_identity = source$reference$content_identity,
      producer_occurrence = list(snapshot_id = source$ancestry$source_snapshot_id,
        run_id = source$ancestry$source_run_id, output = source$ancestry$source_output_name))
  })
  # Carry native source identities into the ordinary provenance binding owner.
  # Selection identity and native registry identity describe different facts.
  cell_set_fact <- function(name, role, count, selection) {
    fact <- list(name = role, kind = "cell_set", reference = name,
      count = as.integer(count), content_identity = selection)
    if (name %in% wb_cell_sets(bundle, include_history = TRUE)) {
      fact$entity_kind <- "cell_set"; fact$entity_id <- name
      fact$entity_content_identity <- list(
        scheme = unname(.wb_content_identity_schemes()[["registry"]]),
        sha256 = .wb_registry_entity_content_hash(bundle, "cell_set", name))
    }
    fact
  }
  facts <- c(facts, lapply(named$sources, function(source) cell_set_fact(
    source$name, "named_cell_axis", source$descriptor$selected_count,
    source$descriptor$selection_identity)),
    lapply(displays$grants, function(grant) {
      id <- grant$display_space$space_id
      list(name = paste("display_space", grant$name, grant$group_key, sep = ":"),
        kind = "space", reference = paste0("space:", id), entity_kind = "space", entity_id = id,
        count = as.integer(grant$display_space$cell_count),
        content_identity = .wb_space_payload_native_source(bundle, id)$source$content_identity)
    }), lapply(displays$sources, function(source) {
      count <- sum(source$display_cells %in% source$source_cells)
      if (source$selected$kind == "named_cell_set") return(cell_set_fact(
        source$selected$name, source$descriptor$role, count, source$descriptor$selection_identity))
      list(name = source$descriptor$role, kind = "cell_axis",
        reference = paste0("parameter:", source$selected$selector$parameter_path),
        count = as.integer(count), content_identity = source$descriptor$selection_identity)
    }))
  facts <- c(facts, lapply(Filter(function(x) identical(x$reader,
      "read_artifact_producer_input_binding"), request$producer_lineage_grants %||% list()), function(x)
    list(name = x$name, kind = "producer_input_binding", reference = paste0("run:", x$source_run_id),
      count = 1L, producer_occurrence = x$artifact$producer_occurrence,
      artifact_content_identity = x$artifact$content_identity,
      consumed_space_id = x$consumed_input$space_id,
      consumed_content_identity = x$consumed_input$content_identity)))
  facts <- c(facts, lapply(Filter(function(x) !identical(x$reader,
      "read_artifact_producer_input_binding"), request$producer_lineage_grants %||% list()), function(x)
    list(name = x$name, kind = "producer_lineage", reference = paste0("run:", x$source_run_id),
      count = 1L, producer_occurrence = list(snapshot_id = x$source_snapshot_id, run_id = x$source_run_id),
      query_space_id = x$query_space$space_id, summary_artifact_id = x$projection_summary$artifact_id,
      model_artifact_id = x$model$artifact_id, fitted_space_id = x$fitted_space$space_id)))
  attr(request, "scientific_dependency_facts") <- unname(facts)
  outputs <- stats::setNames(request$outputs, vapply(request$outputs, `[[`, character(1), "name"))
  for (name in names(outputs)) {
    declaration <- operation$outputs[[match(name, vapply(operation$outputs, `[[`, character(1), "name"))]]
    if (!is.null(declaration$value_kind)) outputs[[name]]$descriptor$semantic_constraints <- list(value_kind = declaration$value_kind)
    outputs[[name]]$descriptor$grant_identity <- outputs[[name]]$descriptor$grant_identity %||%
      .wb_operation_pack_v2_identity_plain("scworkbench.output.binding", list(run_id = request$transition$run_id, output = name))
  }
  plans <- list()
  memory_budget <- .wb_operation_pack_v3_broker_projection_budget(bundle)
  on.exit(for (plan in plans) plan$close(), add = TRUE)
  for (name in names(inputs)) if (inputs[[name]]$kind %in% c("space", "space_2d"))
    plans[[name]] <- .wb_space_payload_reader(bundle, inputs[[name]]$space_id,
      .budget=memory_budget)
  attr(inputs, "operation_pack_v3_space_plans") <- plans
  fitted <- .wb_operation_pack_v3_dfa_prepare(bundle, operation, inputs, records, params,
    outputs, request$transition$transition_identity)
  request$derived_fitted_axis_grants <- fitted$grants
  if (length(fitted$grants)) {
    attr(request, "operation_pack_v3_dfa_parent_cells") <- fitted$values$parent_cells
    attr(request, "operation_pack_v3_dfa_session_cells") <- fitted$values$session_cells
    attr(request, "operation_pack_v3_dfa_sibling_policy") <- fitted$values$sibling_policy
    attr(request, "operation_pack_v3_dfa_promotion_group") <- .wb_operation_pack_v3_dfa_policy(operation)$output$promotion_group
  }
  # The existing derived-axis owner consumes the actual current space bindings.
  # These private axis facts do not invoke a legacy request builder or persist a read receipt.
  space_axes <- lapply(attr(request, "space_reads"), function(read) list(
    name = read$name, input_name = read$input_name, dimension_count = read$dimension_count,
    full_source_cell_axis = list(ordered_cell_ids = as.list(read$cells)),
    source_reference = list(input_content_identity = records[[read$input_name]]$content_identity),
    grant_identity = records[[read$input_name]]$descriptor_identity))
  attr(request, "current_space_axis_sources") <- space_axes
  linked <- .wb_operation_pack_v3_g7_linked_map(operation)
  for (name in names(linked)) outputs[[name]]$descriptor$derived_cell_output_axis_policy <-
    .wb_operation_pack_v3_g7_output_policy(linked[[name]]$declaration, linked[[name]]$policy, inputs, params, records, space_axes)
  derived <- .wb_operation_pack_v3_g7_prepare(operation, inputs, records, params, collections, outputs, space_axes)
  request$derived_cell_output_axis_grants <- derived$grants
  for (grant in derived$grants) for (linked in grant$linked_output_closure$linked_outputs) if (identical(linked$shape, "one_per_cell_space_v1")) {
    name <- linked$name; axes <- attr(outputs[[name]], "current_axes")
    axes$cells <- attr(request, "effective_cells")
    attr(outputs[[name]], "current_axes") <- axes
    outputs[[name]]$descriptor$expected_dimensions[[1L]] <- as.integer(length(axes$cells))
    outputs[[name]]$descriptor$expected_cell_order_identity <- .wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", axes$cells)
  }
  attr(request, "operation_pack_v3_derived_axis_state") <- derived$state
  self_reads <- list(grants = request$self_linked_model_payload_grants %||% list(),
    values = attr(request, "operation_pack_v3_self_linked_model_read_values") %||% list())
  request$standalone_sparse_cell_family_grants <- lapply(.wb_operation_pack_v3_sscf_policy(operation), function(policy) {
    source <- .wb_operation_pack_v3_sscf_source(bundle, policy, inputs, records, self_reads,
      request$execution_capability$source_state_identity)
    .wb_operation_pack_v3_sscf_grant(policy, source, outputs[[policy$output]], request$transition$transition_identity)
  })
  request$sealed_relation_family_grants <- lapply(.wb_operation_pack_v3_rf_policy(operation), function(policy) {
    source <- if (identical(policy$axis_source$source, "typed_input_v1"))
      .wb_operation_pack_v3_rf_typed_source(bundle, policy, inputs, records,
        request$execution_capability$source_state_identity) else NULL
    .wb_operation_pack_v3_rf_grant(policy, outputs[[policy$output]], request$transition$transition_identity,
      source_axis = source, g2_grant = if (is.null(source)) fitted$grants[[1L]] else NULL)
  })
  cardinality <- Filter(function(x) identical(x$policy, "authenticated_output_axes_v1"), operation$dimension_policies)
  attr(request, "current_cardinality") <- stats::setNames(lapply(cardinality, function(policy)
    .wb_operation_pack_v3_cardinality_grant(policy,
      operation$outputs[[match(policy$output, vapply(operation$outputs, `[[`, character(1), "name"))]],
      inputs, params, records, attr(request, "effective_cells"))), vapply(cardinality, `[[`, character(1), "output"))
  for (name in names(records)) request$inputs[[match(name, vapply(request$inputs, `[[`, character(1), "name"))]]$descriptor <- records[[name]]
  # Keep only the issued selection and logical rows after closing the plans.
  # These facts are private to the invocation and never enter its ledger.
  reads <- attr(request, "space_reads")
  if (length(reads)) {
    selected <- unique(vapply(reads, `[[`, character(1), "input_name"))
    attr(request, "space_read_issuance") <- list(reads = reads,
      inputs = Filter(function(x) x$name %in% selected, request$inputs),
      logical = lapply(plans[selected], function(plan) plan$.authority()$logical))
  }
  request$outputs <- unname(outputs)
  request
}

.wb_pack_scientific_complete <- function(request, operation, writes, adapter) {
  state <- adapter$state
  for (name in names(attr(request, "current_cardinality")))
    .wb_operation_pack_v3_observe_cardinality(writes[[name]]$value, attr(request, "current_cardinality")[[name]])
  if (length(request$derived_fitted_axis_grants)) {
    fitted <- state$derived_fitted_axis
    .wb_operation_pack_assert(!is.null(fitted) &&
      fitted$sibling_write_count == length(fitted$sibling_grants), "PRIMITIVE_OUTPUT_INCOMPLETE",
      "Fitted scientific siblings or their axis declaration are incomplete.")
    name <- fitted$model_grant$output
    .wb_operation_pack_assert(!is.null(writes[[name]]) &&
      identical(writes[[name]]$value$model_source_linkage, fitted$model_source_linkage),
      "PRIMITIVE_OUTPUT_INVALID", "Model differs from its sealed fitted-axis source.")
  }
  if (length(request$standalone_sparse_cell_family_grants)) {
    layout <- state$standalone_sparse_cell_family
    name <- request$standalone_sparse_cell_family_grants[[1L]]$output_name
    .wb_operation_pack_assert(!is.null(layout), "PRIMITIVE_OUTPUT_INCOMPLETE", "Sparse family layout was not declared.")
    .wb_operation_pack_v3_sscf_assert_value(writes[[name]]$value, layout,
      request$outputs[[match(name, vapply(request$outputs, `[[`, character(1), "name"))]]$descriptor$semantic_constraints$value_kind)
  }
  if (length(request$sealed_relation_family_grants)) {
    layout <- state$sealed_relation_family
    name <- request$sealed_relation_family_grants[[1L]]$output_name
    .wb_operation_pack_assert(!is.null(layout), "PRIMITIVE_OUTPUT_INCOMPLETE", "Relation rows were not declared.")
    .wb_operation_pack_v3_rf_assert_value(writes[[name]]$value, layout)
  }
  grants <- request$derived_cell_output_axis_grants %||% list()
  declarations <- lapply(grants, function(x) state$current_axis_declarations[[x$name]])
  sealed <- .wb_operation_pack_v3_g7_seal(request, declarations)
  output_map <- stats::setNames(request$outputs, vapply(request$outputs, `[[`, character(1), "name"))
  for (axis in sealed) for (output in axis$grant$linked_output_closure$linked_outputs) {
    name <- output$name
    policy <- .wb_operation_pack_v3_g7_sealed_cardinality(output_map[[name]], axis)
    .wb_operation_pack_v3_g7_observe_cardinality(writes[[name]]$value, policy)
    if (identical(policy$kind, "cell_vector_family") &&
        identical(axis$derivation$derivation_mode, "ordered_unique_subset_v1"))
      state$derived_family_axes[[name]] <- axis$seal$final_cell_order_identity
  }
  reads <- list()
  check <- function(name, count, expected) {
    .wb_operation_pack_assert(identical(as.integer(count), as.integer(expected)), "PRIMITIVE_READER_INCOMPLETE",
      "A declared scientific dependency reader did not complete its ordered schedule.")
    reads[[length(reads)+1L]] <<- list(name = name, call_count = count, completion = "complete")
  }
  for (grant in request$producer_lineage_grants %||% list()) check(grant$name,
    sum(vapply(state$reader_calls, function(x) identical(x$category, "producer_lineage_read") && identical(x$name, grant$name), logical(1))), 1L)
  for (grant in request$artifact_collection_grants %||% list()) check(grant$name,
    length(state$artifact_collection_calls[[grant$name]]), sum(vapply(grant$items, function(x) length(x$references), integer(1))))
  for (grant in request$named_cell_axis_collection_grants %||% list()) check(grant$name,
    length(state$named_axis_calls[[grant$name]]), length(grant$axes))
  for (grant in request$optional_display_axis_group_grants %||% list()) {
    key <- paste(grant$name, grant$group_key, sep = "\034")
    calls <- state$optional_display_calls[[key]] %||% list()
    .wb_operation_pack_assert(sum(vapply(calls, function(x) x$count, integer(1))) == grant$display_space$cell_count,
      "PRIMITIVE_READER_INCOMPLETE", "Optional display reader did not cover its full declared axis.")
    check(key, length(state$optional_endpoint_calls[[key]]), length(grant$endpoint_axes))
  }
  reads
}
