# The operation owns the scientific fields of a table. Shared primitive views
# use the same return shape regardless of which operation produced them.
.wb_output_column <- function(type, description, when = NULL) {
  x <- list(type = type, description = description)
  if (!is.null(when)) x$when <- when
  x
}

.wb_output_columns <- function(...) {
  columns <- list(...)
  for (key in names(columns)) columns[[key]]$name <- key
  columns
}

.wb_primitive_view_columns <- local({
  col <- .wb_output_column
  fields <- .wb_output_columns
  cell <- col("character", "Full bundle cell identifier.")
  point <- col("integer", "Ordered point index within this path.")
  coords <- list(x = col("double", "First coordinate in the display space."),
                 y = col("double", "Second coordinate in the display space."))
  plane <- function(...) do.call(fields, c(list(...), coords))
  long <- "Long representation only. Rectangular families return a key-by-cell matrix."
  views <- list(
    space_2d = plane(cell_id = cell),
    path_2d_family = plane(key = col("character", "Curve identifier."), point = point),
    space_path_family = fields(
      space_id = col("character", "Space in which the path was defined."),
      path_id = col("character", "Path identifier within the space."),
      point = point, dim = col("integer", "Coordinate dimension of this point."),
      value = col("double", "Point coordinate in that dimension.")),
    relation_family = fields(
      key = col("character", "Relation identifier."), cell_id = cell,
      weight = col("double", "Strength of this cell's association.", "Weights recorded"),
      value = col("double", "Measurement for this association.", "Values recorded"),
      distance = col("double", "Distance for this association.", "Distances recorded")),
    cell_vector_family = fields(
      key = col("character", "Member identifier within the family.", long),
      cell_id = col("character", "Full bundle cell identifier.", long),
      value = col("double", "Member value for this cell.", long)),
    graph = fields(
      edge_id = col("character", "Unique edge identifier in the retained graph."),
      source = col("character", "Node identifier at the first endpoint."),
      target = col("character", "Node identifier at the second endpoint."),
      direction = col("character", "Direction mode of the retained graph."),
      `{attribute}` = col("source", "Recorded edge attribute in storage order.",
                          "One column per retained edge attribute.")))
  function(kind) views[[kind]]
})

# Reuse field definitions across summaries and manifests. Selection by name
# below preserves the row constructor's column order in each public view.
.wb_core_table_columns <- local({
  text <- function(x) .wb_output_column("character", x)
  count <- function(x) .wb_output_column("integer", x)
  flag <- function(x) .wb_output_column("logical", x)
  number <- function(x) .wb_output_column("double", x)
  fields <- .wb_output_columns(
    namespace_requested = text("Namespace supplied to the importer."),
    namespaces_registered = text("Distinct namespaces in the import manifest, comma separated."),
    namespace = text("Destination namespace for this set."),
    matrix_id = text("Matrix defining the feature universe."),
    source_id = text("Identifier of the input source."),
    source_path = text("Import path when the source was a file."),
    source_format = text("Requested input format, including automatic detection."),
    n_sets_parsed = count("Number of set identifiers parsed."),
    n_sets_imported = count("Sets written to the registry."),
    n_sets_skipped = count("Sets left unchanged."),
    n_sets_rejected = count("Sets rejected by the operation."),
    n_genes_raw_total = count("Raw memberships summed across sets."),
    n_genes_mapped_total = count("Mapped memberships summed across sets."),
    split_by_collection = flag("Whether collection names partition the destination namespace."),
    overwrite = flag("Whether existing sets may be replaced."),
    feature_set = text("Feature-set identifier within its namespace."),
    set_name = text("Display name of the set."),
    description = text("Description supplied for the set."),
    collection = text("Collection containing this feature set."),
    subcollection = text("Subdivision within the collection."),
    n_genes_raw = count("Input genes in this set."),
    n_genes_mapped_to_bundle = count("Genes present in the matrix feature universe."),
    n_genes_missing_from_bundle = count("Input genes absent from the matrix."),
    status = text("Recorded status of this set."),
    reason = text("Explanation for the recorded outcome."),
    source_version = text("Version of the source collection."),
    organism = text("Organism supplied with the collection."),
    gene_id_type = text("Identifier convention used for genes."),
    source_matrix_id = text("Matrix supplying feature sets."),
    target_matrix_id = text("Matrix receiving feature sets."),
    source_namespaces = text("Comma-separated source namespaces selected."),
    target_namespaces = text("Comma-separated destination namespaces selected."),
    source_namespace = text("Namespace on the source matrix."),
    target_namespace = text("Namespace on the target matrix."),
    mode = text("Requested universe matching policy."),
    universe_identical = flag("Whether the source and target feature universes match."),
    source_feature_type = text("Feature type of the source matrix."),
    target_feature_type = text("Feature type of the destination matrix."),
    n_sets_selected = count("Sets examined for transfer."),
    n_sets_transferred = count("Sets copied to the target."),
    min_retained_features = count("Minimum retained member count required."),
    min_retained_fraction = number("Minimum fraction of source members required."),
    strict = flag("Whether a rejection aborts transfer."),
    notes = text("Notes attached to the transfer."),
    n_source_features = count("Source members before transfer."),
    n_retained_features = count("Source members retained on the target."),
    n_dropped_features = count("Source members missing from the target."),
    retained_fraction = number("Fraction of source members retained."),
    dropped_features_preview = text("First 20 dropped feature identifiers, comma separated."),
    source_set_id = text("Registry identifier of the source set."),
    target_set_id = text("Destination registry identifier when transferred."),
    cell_set = text("Name of the derived cell set."),
    role = text("Purpose assigned to the cell set."),
    n_cells = count("Number of cells recorded in the set."),
    base_n = count("Size of the starting population."),
    created_by = text("Author recorded for this selection."),
    created_at = text("Recorded creation time."),
    origin = text("Origin of this selection revision."),
    verified = flag("Whether the selection revision is verified."),
    revision = text("Immutable identifier of this membership revision."),
    parent = text("Parent revision identifier, empty for an initial revision."),
    recipe_available = flag("Whether a selector recipe was recorded."),
    recipe_json = text("Serialized selector recipe when available."),
    source_kind = text("Kind of input to the selection rule."),
    source_run_id = text("Upstream run identifier when recorded."),
    source_snapshot_id = text("Upstream snapshot identifier when recorded."),
    derivation_type = text("Selector recipe or explicit cell identifiers."),
    rule_index = count("One-based position in the selection recipe."),
    rule_type = text("Selector used at this step."),
    input_n = count("Cells entering the rule."),
    output_n = count("Cells remaining after the rule."),
    n_removed = count("Number of cells removed at this step."),
    rule_description = text("Readable selection criterion."),
    field = text("Column, vector, feature or space evaluated."),
    operator = text("Comparison or selection operator."),
    value = text("Selected values or range limits, comma separated."),
    source_sha256 = text("SHA-256 of the external source."),
    source_object_sha256 = text("SHA-256 of the adopted object."),
    trajectory_fit_id = text("Identifier shared by the adopted trajectory results."),
    fit_space_id = text("Space in which the external model was fitted."),
    n_lineages = count("Lineages recorded in the external fit."),
    coordinate_match_required = flag("Whether matching source coordinates was required."),
    coordinate_match_max_abs_difference = number("Maximum absolute coordinate discrepancy."),
    upstream_execution = text("Execution origin of the fit."),
    scworkbench_refit_performed = flag("Whether adoption refitted the model."))
  select <- function(...) fields[unlist(strsplit(c(...), " ", fixed = TRUE))]
  matrices <- "source_matrix_id target_matrix_id"
  transfer <- paste(matrices, "source_namespace target_namespace feature_set mode")
  retention <- "n_source_features n_retained_features n_dropped_features retained_fraction dropped_features_preview"
  schemas <- list(
    import_summary = select("namespace_requested namespaces_registered matrix_id source_id source_path source_format",
      "n_sets_parsed n_sets_imported n_sets_skipped n_sets_rejected n_genes_raw_total n_genes_mapped_total",
      "split_by_collection overwrite"),
    import_manifest = select("namespace feature_set set_name description collection subcollection matrix_id",
      "n_genes_raw n_genes_mapped_to_bundle n_genes_missing_from_bundle status reason",
      "source_id source_version organism gene_id_type"),
    rejected_sets = select("namespace feature_set set_name reason n_genes_raw n_genes_mapped_to_bundle"),
    transfer_summary = select(matrices, "source_namespaces target_namespaces mode universe_identical",
      "source_feature_type target_feature_type n_sets_selected n_sets_transferred n_sets_skipped n_sets_rejected",
      "min_retained_features min_retained_fraction overwrite strict notes"),
    transfer_manifest = select(transfer, retention, "status reason source_set_id target_set_id",
      "source_feature_type target_feature_type universe_identical"),
    transfer_rejected = select(transfer, "reason", retention),
    manifest = select("cell_set role status n_cells base_n created_by created_at description origin verified",
      "revision parent recipe_available recipe_json source_kind source_id source_run_id source_snapshot_id derivation_type"),
    rule_table = select("rule_index rule_type input_n output_n n_removed rule_description source_kind source_id field operator value"),
    adoption_summary = select("source_id source_sha256 source_object_sha256 trajectory_fit_id fit_space_id n_cells",
      "n_lineages coordinate_match_required coordinate_match_max_abs_difference upstream_execution scworkbench_refit_performed"))
  schemas$adoption_summary$n_cells$description <- "Cells in the adopted trajectory fit."
  function(output) schemas[[output]]
})
