# Bounded, source-bound genomic and motif registry snapshots for ABI v3.
# These readers carry data, never a bundle handle or filesystem authority.

.wb_operation_pack_v3_registry_scalar <- function(value) {
  if (!length(value) || is.na(value[[1L]])) NULL else
    as.character(value[[1L]])
}

.wb_operation_pack_v3_genomic_matrix <- function(bundle, declaration, inputs,
    input_records, effective_cells) {
  input_name <- as.character(declaration$matrix_input)[1L]
  input <- inputs[[input_name]]
  matrix_id <- as.character(input$matrix_id %||% "")[1L]
  descriptor <- input_records[[input_name]]
  features <- as.character(input$feature_id %||% character())
  cells <- as.character(effective_cells %||% input$cell_id %||% character())
  if (!nzchar(matrix_id) || !length(features) || length(features) > 2000000L ||
      anyNA(features) || any(!nzchar(features)) || anyDuplicated(features) ||
      !length(cells) || anyDuplicated(cells) ||
      !identical(cells, as.character(input$cell_id)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Genomic source requires one authenticated ordered matrix axis.",
      "resolution")
  matrices <- wb_matrices(bundle)
  row <- matrices[as.character(matrices$matrix_id) == matrix_id, , drop = FALSE]
  peaks <- wb_features(bundle, matrix_id = matrix_id)
  if (nrow(row) != 1L || !identical(as.character(peaks$feature_id), features))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Genomic source matrix or ordered feature rows changed.", "resolution")
  fields <- c("feature_id", "feature_type", "chr", "start", "end")
  peak_rows <- lapply(seq_len(nrow(peaks)), function(i) list(
    feature_id = as.character(peaks$feature_id[[i]]),
    feature_type = .wb_operation_pack_v3_registry_scalar(peaks$feature_type[i]),
    chr = .wb_operation_pack_v3_registry_scalar(peaks$chr[i]),
    start = if (is.na(peaks$start[[i]])) NULL else as.integer(peaks$start[[i]]),
    end = if (is.na(peaks$end[[i]])) NULL else as.integer(peaks$end[[i]])))
  list(schema = "scworkbench.genomic_matrix_source.snapshot.v1",
    matrix_input = input_name, matrix_id = matrix_id,
    input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
      descriptor$descriptor_identity),
    input_content_identity = descriptor$content_identity,
    feature_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.feature_order.v1", unname(as.list(features))),
    cell_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells))),
    consumed_matrix_identity = .wb_operation_pack_v3_matrix_consumed_identity(
      bundle, matrix_id),
    feature_count = as.integer(length(features)),
    cell_count = as.integer(length(cells)),
    cell_id = unname(as.list(cells)),
    feature_type = .wb_operation_pack_v3_registry_scalar(row$feature_type),
    organism = .wb_operation_pack_v3_registry_scalar(row$organism),
    genome_build = .wb_operation_pack_v3_registry_scalar(row$genome_build),
    genome_provider = .wb_operation_pack_v3_registry_scalar(
      row$genome_provider),
    fields = unname(as.list(fields)), peaks = unname(peak_rows))
}

.wb_operation_pack_v3_motif_library <- function(bundle, declaration, params) {
  parameter <- as.character(declaration$library_parameter)[1L]
  library <- as.character(params[[parameter]] %||% "")[1L]
  libraries <- wb_motif_libraries(bundle)
  row <- libraries[as.character(libraries$motif_library) == library,
    , drop = FALSE]
  if (!nzchar(library) || nrow(row) != 1L)
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Motif library selection is absent or ambiguous.", "resolution")
  motifs <- wb_motifs(bundle, motif_library = library)
  if (!nrow(motifs) || nrow(motifs) > 10000L ||
      anyDuplicated(as.character(motifs$motif_key)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Motif library is empty, duplicated or over the bounded reader limit.",
      "resolution")
  library_fields <- c("motif_library", "source_type", "organism",
    "genome_build", "collection", "source_id", "source_version",
    "description", "created_at", "created_by")
  motif_fields <- c("motif_key", "motif_library", "motif_id", "motif_name",
    "source_type", "matrix_class", "payload_json", "metadata_json",
    "created_at", "created_by")
  list(schema = "scworkbench.motif_library.snapshot.v1",
    library_parameter = parameter, motif_library = library,
    library = stats::setNames(lapply(library_fields, function(field)
      .wb_operation_pack_v3_registry_scalar(row[[field]])), library_fields),
    motifs = unname(lapply(seq_len(nrow(motifs)), function(i)
      stats::setNames(lapply(motif_fields, function(field)
        .wb_operation_pack_v3_registry_scalar(motifs[[field]][i])),
        motif_fields))))
}

.wb_operation_pack_v3_motif_match_set <- function(bundle, declaration,
    params) {
  parameter <- as.character(declaration$match_set_parameter)[1L]
  match_set <- params[[parameter]] %||% NULL
  if (is.null(match_set)) return(list(
    schema = "scworkbench.motif_match_set.snapshot.v1",
    match_set_parameter = parameter, selection = NULL,
    match_set = NULL, membership = list()))
  match_set <- as.character(match_set)[1L]
  rows <- wb_motif_match_sets(bundle, motif_match_set = match_set)
  if (!nzchar(match_set) || nrow(rows) != 1L)
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Motif match-set selection is absent or ambiguous.", "resolution")
  membership <- wb_motif_match_get(bundle, motif_match_set = match_set)
  if (nrow(membership) > 5000000L)
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Motif match membership exceeds the bounded reader limit.",
      "resolution")
  fields <- c("motif_match_set", "matrix_id", "motif_library", "organism",
    "genome_build", "genome_provider", "match_engine",
    "match_params_json", "n_features", "n_motifs", "description",
    "created_at", "created_by")
  binding <- stats::setNames(lapply(fields, function(field) {
    value <- rows[[field]][[1L]]
    if (is.na(value)) NULL else if (field %in% c("n_features", "n_motifs"))
      as.integer(value) else as.character(value)
  }), fields)
  list(schema = "scworkbench.motif_match_set.snapshot.v1",
    match_set_parameter = parameter, selection = match_set,
    match_set = binding,
    membership = unname(lapply(seq_len(nrow(membership)), function(i)
      list(motif_key = as.character(membership$motif_key[[i]]),
        feature_id = as.character(membership$feature_id[[i]])))))
}

.wb_operation_pack_v3_genomic_registry_snapshot <- function(bundle,
    declaration, inputs, input_records, params, effective_cells) {
  kind <- as.character(declaration$kind)[1L]
  if (identical(kind, "genomic_matrix_source"))
    .wb_operation_pack_v3_genomic_matrix(bundle, declaration, inputs,
      input_records, effective_cells)
  else if (identical(kind, "motif_library"))
    .wb_operation_pack_v3_motif_library(bundle, declaration, params)
  else if (identical(kind, "motif_match_set"))
    .wb_operation_pack_v3_motif_match_set(bundle, declaration, params)
  else stop("Unsupported bounded genomic registry kind.", call. = FALSE)
}

.wb_operation_pack_v3_genomic_provider_preflight <- function(bundle,
    operation, inputs, preflight) {
  dependencies <- Filter(function(x) identical(as.character(x$kind %||%
    "")[1L], "dynamic_matrix_registry_package"), operation$dependencies %||%
    list())
  if (!length(dependencies)) return(preflight)
  for (dependency in dependencies) {
    input_name <- as.character(dependency$matrix_input)[1L]
    matrix_id <- as.character(inputs[[input_name]]$matrix_id %||% "")[1L]
    rows <- wb_matrices(bundle)
    row <- rows[as.character(rows$matrix_id) == matrix_id, , drop = FALSE]
    provider <- if (nrow(row) == 1L)
      .wb_operation_pack_v3_registry_scalar(row$genome_provider) else NULL
    if (is.null(provider) || !grepl("^[A-Za-z][A-Za-z0-9.]*$",
        provider, perl = TRUE))
      .wb_operation_pack_v3_error("OPERATION_PACK_DYNAMIC_PROVIDER_INVALID",
        "Core-attested matrix genome provider is absent or malformed.",
        "preflight")
    if (!requireNamespace(provider, quietly = TRUE))
      .wb_operation_pack_v3_error("OPERATION_PACK_DEPENDENCY_MISSING",
        paste0("Core-attested genome provider package '", provider,
          "' is unavailable."), "preflight")
    version <- as.character(utils::packageVersion(provider))
    consumed <- .wb_operation_pack_v3_matrix_consumed_identity(bundle,
      matrix_id, "preflight")
    resolution <- list(requirement_id = dependency$requirement_id,
      selector_identity = .wb_operation_pack_v2_identity_plain(
        "scworkbench.operation_pack.dynamic_dependency_selector.v2",
        dependency),
      input_name = input_name,
      input_identity = list(scheme = consumed$content_identity_scheme,
        sha256 = consumed$content_sha256),
      metadata_field = "genome_provider", ecosystem = "R",
      provider_name = provider,
      package_name_scheme = "r_package_name_v1",
      probe = "r_namespace_exports_v1", disposition = "required",
      resolved_package = list(name = provider, version = version,
        artifact_identity = .wb_operation_pack_v2_identity_plain(
          "scworkbench.r_package.artifact.v1",
          list(name = provider, version = version)),
        probe_evidence_identity = .wb_operation_pack_v2_identity_plain(
          "scworkbench.r_namespace_exports.v1",
          getNamespaceExports(provider))), status = "available")
    resolution$resolution_identity <-
      .wb_operation_pack_v2_identity_scoped(
        "scworkbench.operation_pack.dynamic_dependency_resolution.v2",
        "resolution excluding resolution_identity", resolution)
    preflight$dynamic <- c(preflight$dynamic %||% list(),
      list(resolution))
    preflight$dispositions[[as.character(dependency$requirement_id)[1L]]] <-
      resolution
  }
  preflight$preflight_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.preflight.v2", list(
      declared = preflight$declared, selected = preflight$selected,
      dispositions = preflight$dispositions, dynamic = preflight$dynamic,
      network_policy = "deny"))
  preflight
}

.wb_operation_pack_v3_genomic_provider_assert_current <- function(bundle,
    operation, inputs, preflight) {
  for (dependency in operation$dependencies %||% list()) {
    if (!identical(as.character(dependency$kind %||% "")[1L],
        "dynamic_matrix_registry_package")) next
    resolution <- preflight$dispositions[[as.character(
      dependency$requirement_id)[1L]]]
    matrix_id <- as.character(inputs[[resolution$input_name]]$matrix_id)[1L]
    rows <- wb_matrices(bundle)
    row <- rows[as.character(rows$matrix_id) == matrix_id,
      , drop = FALSE]
    provider <- if (nrow(row) == 1L)
      .wb_operation_pack_v3_registry_scalar(row$genome_provider) else NULL
    observed <- .wb_operation_pack_v3_matrix_consumed_identity(bundle,
      matrix_id, "dispatch")
    if (!identical(list(scheme = observed$content_identity_scheme,
          sha256 = observed$content_sha256), resolution$input_identity) ||
        !.wb_operation_pack_v3_genomic_provider_resolution_current(
          provider, resolution))
      .wb_operation_pack_v3_error(
        "OPERATION_PACK_DYNAMIC_PROVIDER_CHANGED",
        "Matrix provider or stage-visible source bytes changed after preflight.",
        "dispatch")
  }
  invisible(TRUE)
}

.wb_operation_pack_v3_genomic_provider_resolution_current <- function(
    provider, resolution) {
  if (!identical(provider, resolution$provider_name) ||
      !identical(resolution$probe, "r_namespace_exports_v1") ||
      !requireNamespace(provider, quietly = TRUE)) return(FALSE)
  version <- as.character(utils::packageVersion(provider))
  identical(resolution$resolved_package$name, provider) &&
    identical(resolution$resolved_package$version, version) &&
    identical(resolution$resolved_package$artifact_identity,
      .wb_operation_pack_v2_identity_plain(
        "scworkbench.r_package.artifact.v1",
        list(name = provider, version = version))) &&
    identical(resolution$resolved_package$probe_evidence_identity,
      .wb_operation_pack_v2_identity_plain(
        "scworkbench.r_namespace_exports.v1",
        getNamespaceExports(provider)))
}

# Rebuild only declared genomic reads against the destination under its write
# transaction. The ordered cell selection lives in the session (including RDS
# checkpoints), while the invocation already binds it in the selection digest.
.wb_pack_genomic_kinds <- c("genomic_matrix_source", "motif_library", "motif_match_set")

.wb_pack_check_genomic_promotion <- function(bundle, run, operation) {
  genomic <- function(x) isTRUE(x$kind %in% .wb_pack_genomic_kinds)
  reads <- Filter(genomic, operation$registry_reads %||% list())
  expected <- Filter(genomic, run$inputs$registry_dependencies %||% list())
  if (!length(reads) && !length(expected)) return(invisible(TRUE))
  .wb_operation_pack_assert(length(reads) == length(expected),
    "PRIMITIVE_SOURCE_STALE", "Genomic registry declarations changed before promotion.")
  inputs <- list()
  for (read in reads) if (read$kind == "genomic_matrix_source") {
    name <- read$matrix_input
    id <- run$inputs$primitive_source_occurrences[[name]]$entity_id
    .wb_operation_pack_assert(length(id) == 1L && length(run$genomic_cells) > 0L,
      "PRIMITIVE_SOURCE_STALE", "Missing genomic input selection. Rerun the operation before promotion.")
    inputs[[name]] <- list(matrix_id = id, cell_id = run$genomic_cells,
      feature_id = wb_features(bundle, matrix_id = id)$feature_id)
  }
  spec <- list(registry_reads = reads)
  values <- .wb_pack_registry_values(bundle, spec, inputs, run$genomic_cells, run$params)
  actual <- .wb_pack_dependency_facts(spec, values)
  for (i in seq_along(expected)) {
    .wb_operation_pack_assert(identical(.wb_operation_pack_canonical_json(actual[[i]]),
        .wb_operation_pack_canonical_json(expected[[i]])), "PRIMITIVE_SOURCE_STALE",
      paste0("Genomic registry source changed before promotion: ", reads[[i]]$name),
      phase = "promotion")
  }
  invisible(TRUE)
}
