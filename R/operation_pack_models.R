# Current contained fitted-model and authenticated space_2d publication.

.wb_operation_pack_v3_selected_dimensions <- function(value, params,
    parameter, .metadata = NULL) {
  metadata <- .metadata %||% .wb_operation_pack_v3_space_metadata(value)
  dimensions <- as.integer(unlist(params[[as.character(parameter)[1]]] %||%
    seq_len(metadata$dimensions[[2L]]), use.names = FALSE))
  labels <- metadata$labels
  .wb_operation_pack_v3_error_if <- function(condition, message) {
    if (isTRUE(condition)) .wb_operation_pack_v3_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH", message, "resolution")
  }
  .wb_operation_pack_v3_error_if(!length(dimensions) || anyNA(dimensions) ||
    any(dimensions < 1L) || any(dimensions > metadata$dimensions[[2L]]) ||
    anyDuplicated(dimensions),
    "Selected fitted-model dimensions are empty, duplicated, or out of bounds.")
  labels <- if (is.null(labels)) paste0("dim", seq_len(metadata$dimensions[[2L]])) else
    as.character(labels)
  selected <- labels[dimensions]
  list(indices = dimensions, labels = selected, count = length(selected),
    identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.dimension_order.v1", unname(as.list(selected))))
}

.wb_operation_pack_v3_safe_model_entry <- function(path) {
  path <- as.character(path %||% "")[1]
  nzchar(path) && !.wb_path_is_absolute(path) && !grepl("\\\\", path) &&
    !any(strsplit(path, "/", fixed = TRUE)[[1]] %in% c("", ".", ".."))
}

.wb_operation_pack_v3_model_tree_manifest <- function(root, engine,
    model_type, primary_path, maximum_file_count = 32L,
    maximum_total_bytes = 1073741824, code = "PYBENCH_OUTPUT_INVALID",
    phase = "audit") {
  fail <- function(message) .wb_operation_pack_v3_error(code, message, phase)
  if (!dir.exists(root) || nzchar(Sys.readlink(root)))
    fail("Contained model tree root is absent or linked.")
  paths <- list.files(root, recursive = TRUE, all.files = TRUE,
    include.dirs = TRUE, no.. = TRUE)
  if (!length(paths)) fail("Contained model tree is empty.")
  if (any(!vapply(paths, .wb_operation_pack_v3_safe_model_entry,
      logical(1)))) fail("Contained model tree has an unsafe relative path.")
  absolute <- file.path(root, paths)
  info <- file.info(absolute)
  linked <- nzchar(Sys.readlink(absolute))
  if (any(linked) || any(is.na(info$isdir)))
    fail("Contained model tree has a linked or unreadable entry.")
  files <- paths[!info$isdir]
  file_abs <- absolute[!info$isdir]
  file_info <- info[!info$isdir, , drop = FALSE]
  regular <- vapply(file_abs, function(path) isTRUE(utils::file_test("-f", path)),
    logical(1))
  if (!length(files) || any(!regular) || any(file_info$size <= 0))
    fail("Contained model tree must contain nonempty regular files only.")
  files <- sort(files, method = "radix")
  file_abs <- file.path(root, files)
  sizes <- as.numeric(file.info(file_abs)$size)
  if (length(files) > as.integer(maximum_file_count) ||
      sum(sizes) > as.numeric(maximum_total_bytes))
    fail("Contained model tree exceeds its authenticated resource limits.")
  if (!.wb_operation_pack_v3_safe_model_entry(primary_path) ||
      !primary_path %in% files)
    fail("Contained model tree primary file is missing or unsafe.")
  entries <- Map(function(path, size, absolute) list(path = path,
    size = as.integer(size), sha256 = .wb_operation_pack_v2_file_sha256(
      absolute)), files, sizes, file_abs)
  value <- list(schema =
      "scworkbench.operation_pack.contained_model_tree_manifest.v1",
    engine = as.character(engine)[1], model_type = as.character(model_type)[1],
    primary_path = as.character(primary_path)[1],
    file_count = as.integer(length(entries)), total_size = as.integer(sum(sizes)),
    entries = unname(entries))
  value$manifest_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.contained_model_tree_manifest.v1",
    "manifest excluding manifest_identity", value)
  value
}

.wb_operation_pack_v3_model_payload_identity <- function(manifest) {
  entry_ids <- lapply(manifest$entries, function(entry)
    .wb_operation_pack_v2_identity_plain(
      "scworkbench.operation_pack.payload_file.v1", entry))
  .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.payload_manifest.v2", list(
      contained_model_tree_manifest_identity =
        .wb_operation_pack_v3_unscoped_identity(manifest$manifest_identity),
      entry_payload_identities = entry_ids))
}

.wb_operation_pack_v3_assert_model_tree_manifest <- function(manifest,
    engine = NULL, model_type = NULL,
    code = "PYBENCH_INPUT_IDENTITY_MISMATCH", phase = "resolution") {
  fail <- function(message) .wb_operation_pack_v3_error(code, message, phase)
  required <- c("schema", "engine", "model_type", "primary_path",
    "file_count", "total_size", "entries", "manifest_identity")
  if (!is.list(manifest) || !all(required %in% names(manifest)) ||
      !identical(as.character(manifest$schema)[1],
        "scworkbench.operation_pack.contained_model_tree_manifest.v1"))
    fail("Contained model tree manifest is absent or malformed.")
  if (!is.null(engine) && !identical(as.character(manifest$engine)[1],
      as.character(engine)[1])) fail("Contained model tree engine changed.")
  if (!is.null(model_type) && !identical(
      as.character(manifest$model_type)[1], as.character(model_type)[1]))
    fail("Contained model tree model type changed.")
  entries <- manifest$entries
  if (!is.list(entries) || !length(entries) ||
      any(!vapply(entries, is.list, logical(1))))
    fail("Contained model tree manifest has no authenticated entries.")
  paths <- vapply(entries, function(entry)
    as.character(entry$path %||% "")[1], character(1))
  sizes <- vapply(entries, function(entry)
    as.numeric(entry$size %||% NA_real_)[1], numeric(1))
  hashes <- vapply(entries, function(entry)
    as.character(entry$sha256 %||% "")[1], character(1))
  if (any(!vapply(paths, .wb_operation_pack_v3_safe_model_entry,
      logical(1))) || anyDuplicated(paths) ||
      !identical(paths, sort(paths, method = "radix")) || anyNA(sizes) ||
      any(sizes <= 0) || any(sizes != floor(sizes)) ||
      any(!grepl("^[a-f0-9]{64}$", hashes)))
    fail("Contained model tree entries are unsafe, duplicated, unordered, or malformed.")
  primary <- as.character(manifest$primary_path %||% "")[1]
  if (!.wb_operation_pack_v3_safe_model_entry(primary) ||
      !primary %in% paths)
    fail("Contained model tree primary path is not an authenticated entry.")
  if (!identical(as.integer(manifest$file_count), as.integer(length(entries))) ||
      !identical(as.numeric(manifest$total_size), sum(sizes)))
    fail("Contained model tree counts do not match its entries.")
  expected <- manifest
  expected$manifest_identity <- NULL
  identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.contained_model_tree_manifest.v1",
    "manifest excluding manifest_identity", expected)
  if (!identical(manifest$manifest_identity, identity))
    fail("Contained model tree manifest identity is invalid.")
  invisible(TRUE)
}

# The sealed writer adds one core-owned axis record after authentication.
# Check that record separately and compare every imported entry unchanged.
.wb_check_adopted_tree <- function(manifest, candidate, evidence = NULL) {
  if (!is.null(evidence)) {
    .wb_operation_pack_v3_assert_model_tree_manifest(manifest)
    sidecar <- which(vapply(manifest$entries, function(entry)
      identical(entry$path, evidence$relative_path), logical(1)))
    .wb_assert(length(sidecar) == 1L &&
      identical(manifest$entries[[sidecar]]$sha256, evidence$sha256),
      "Missing or modified fitted-axis evidence during adoption.")
    manifest$entries <- manifest$entries[-sidecar]
    manifest$file_count <- length(manifest$entries)
    manifest$total_size <- sum(vapply(manifest$entries, function(x) x$size, integer(1)))
    manifest$manifest_identity <- candidate$manifest_identity
    .wb_operation_pack_v3_assert_model_tree_manifest(manifest)
  }
  .wb_assert(identical(manifest, candidate),
    "Finished tree differs from the authenticated candidate.")
}

.wb_operation_pack_v3_copy_model_tree <- function(source_root, manifest,
    target_root) {
  .wb_operation_pack_v3_assert_model_tree_manifest(manifest)
  if (!dir.exists(source_root) || nzchar(Sys.readlink(source_root)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Contained model tree root is absent or linked.", "resolution")
  dir.create(target_root, recursive = TRUE, showWarnings = FALSE)
  for (entry in manifest$entries) {
    relative <- as.character(entry$path)[1]
    source <- file.path(source_root, relative)
    target <- file.path(target_root, relative)
    status <- .wb_path_status(source_root, relative, expected_type = "file",
      must_exist = TRUE, purpose = "authenticated contained model entry")
    if (!isTRUE(status$ok) || nzchar(Sys.readlink(source)))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Contained model tree entry is missing, escaped, or linked.",
        "resolution")
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (!isTRUE(file.copy(source, target, copy.mode = FALSE,
        copy.date = FALSE)))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Contained model tree could not be copied privately.", "staging")
    Sys.chmod(target, mode = "0444")
  }
  invisible(target_root)
}

.wb_operation_pack_v3_model_path <- function(bundle, value) {
  raw <- as.character(value$model_path %||% "")[1]
  if (!nzchar(raw)) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH", "model_ref has no contained payload.",
    "resolution")
  if (.wb_path_is_absolute(raw)) {
    absolute <- normalizePath(raw, winslash = "/", mustWork = FALSE)
    roots <- unique(c(normalizePath(bundle$dir, winslash = "/",
      mustWork = TRUE), if (nzchar(as.character(bundle$staging_source_dir %||%
        "")[1])) normalizePath(bundle$staging_source_dir, winslash = "/",
          mustWork = TRUE) else character()))
    if (!any(vapply(roots, function(root) .wb_path_inside(absolute, root),
        logical(1))) || !file.exists(absolute))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "model_ref payload is outside the authenticated bundle boundary.",
        "resolution")
    return(absolute)
  }
  .wb_read_path(bundle, raw, expected_type = "file",
    purpose = "contained model input")
}

.wb_operation_pack_v3_model_tree_source <- function(bundle, value, engine,
    model_type) {
  artifact_id <- as.character(value$artifact_id %||% "")[1L]
  stored <- NULL
  if (nzchar(artifact_id)) {
    owner <- bundle$staging_source_bundle %||% bundle
    if (!inherits(owner, "scworkbench_bundle")) owner <- bundle
    producer <- .wb_operation_pack_v3_artifact_producer_output(owner,
      artifact_id)
    if (!identical(as.character(producer$primitive_kind[[1L]]), "model_ref"))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Retained model lacks its actual model producer output.", "resolution")
    stored <- list(scheme = .wb_operation_pack_v3_scalar_db(
      producer$content_identity_scheme), sha256 = .wb_operation_pack_v3_scalar_db(
        producer$content_sha256))
  }
  assert_producer <- function(path, manifest) {
    if (is.null(stored)) return(invisible(TRUE))
    # Validation already authenticated these entry bytes. Let the existing
    # provenance owner keep its canonical ordering/preimage, reusing only
    # these invocation-local hashes; never read/hash model bytes again here.
    root <- normalizePath(if (dir.exists(path)) path else dirname(path),
      winslash = "/", mustWork = TRUE)
    hashes <- stats::setNames(vapply(manifest$entries, `[[`, character(1),
      "sha256"), vapply(manifest$entries, `[[`, character(1), "path"))
    observed <- tryCatch(.wb_prov_path_identity(path,
      .file_sha256 = function(file) {
        relative <- substring(normalizePath(file, winslash = "/",
          mustWork = TRUE), nchar(root) + 2L)
        hash <- hashes[[relative]]
        if (is.null(hash)) .wb_operation_pack_v3_error(
          "PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Model provenance identity contains an unvalidated entry.", "resolution")
        hash
      }), error = identity)
    if (!inherits(observed, "error")) observed$verification_status <- "content_verified"
    .wb_operation_pack_v3_assert_artifact_source_identity(stored, observed)
  }
  declared <- value$model_tree_manifest %||% NULL
  if (!is.null(declared)) {
    .wb_operation_pack_v3_assert_model_tree_manifest(declared, engine,
      model_type)
    raw_root <- as.character(value$model_tree_root %||%
      value$model_path %||% "")[1]
    if (!nzchar(raw_root)) .wb_operation_pack_v3_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Contained model tree has no durable root.", "resolution")
    root <- if (.wb_path_is_absolute(raw_root)) {
      absolute <- normalizePath(raw_root, winslash = "/", mustWork = FALSE)
      roots <- unique(c(normalizePath(bundle$dir, winslash = "/",
        mustWork = TRUE), if (nzchar(as.character(
          bundle$staging_source_dir %||% "")[1])) normalizePath(
            bundle$staging_source_dir, winslash = "/", mustWork = TRUE) else
              character()))
      if (!any(vapply(roots, function(candidate)
          .wb_path_inside(absolute, candidate), logical(1))) ||
          !dir.exists(absolute)) .wb_operation_pack_v3_error(
            "PYBENCH_INPUT_IDENTITY_MISMATCH",
            "Contained model tree is outside the authenticated bundle boundary.",
            "resolution")
      absolute
    } else .wb_read_path(bundle, raw_root,
      expected_type = "directory",
      purpose = "contained model tree")
    observed <- .wb_operation_pack_v3_model_tree_manifest(root, engine,
      model_type, declared$primary_path,
      code = "PYBENCH_INPUT_IDENTITY_MISMATCH", phase = "resolution")
    payload <- .wb_operation_pack_v3_model_payload_identity(observed)
    if (!identical(observed, declared) ||
        (!is.null(value$model_payload_manifest_identity) &&
          !identical(payload, value$model_payload_manifest_identity)))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Durable contained model tree differs from its authenticated manifest.",
        "resolution")
    assert_producer(root, observed)
    return(list(root = root, manifest = observed,
      payload_manifest_identity = payload, historical = FALSE))
  }

  # Historical artifacts did not retain a tree manifest. Present a contained
  # single-file model as a one-entry tree at the reader boundary without
  # rewriting durable state. A legacy directory is accepted only when its
  # primary file is unambiguous.
  source <- .wb_operation_pack_v3_model_path(bundle, value)
  if (dir.exists(source)) {
    candidates <- list.files(source, recursive = TRUE, all.files = TRUE,
      include.dirs = FALSE, no.. = TRUE)
    primary <- as.character(value$model_primary_path %||% "")[1]
    if (!nzchar(primary) && "model.uwot" %in% candidates)
      primary <- "model.uwot"
    if (!nzchar(primary) && length(candidates) == 1L)
      primary <- candidates[[1L]]
    if (!nzchar(primary)) .wb_operation_pack_v3_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Historical model directory has no unambiguous primary file.",
      "resolution")
    manifest <- .wb_operation_pack_v3_model_tree_manifest(source, engine,
      model_type, primary, code = "PYBENCH_INPUT_IDENTITY_MISMATCH",
      phase = "resolution")
    assert_producer(source, manifest)
    return(list(root = source, manifest = manifest,
      payload_manifest_identity =
        .wb_operation_pack_v3_model_payload_identity(manifest),
      historical = TRUE))
  }
  temporary <- tempfile("scwb-model-single-file-")
  dir.create(temporary, recursive = TRUE, showWarnings = FALSE)
  primary <- basename(source)
  if (!isTRUE(file.copy(source, file.path(temporary, primary),
      copy.mode = FALSE, copy.date = FALSE)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Historical model file could not be normalized.", "staging")
  manifest <- .wb_operation_pack_v3_model_tree_manifest(temporary, engine,
    model_type, primary, code = "PYBENCH_INPUT_IDENTITY_MISMATCH",
    phase = "resolution")
  assert_producer(source, manifest)
  list(root = temporary, manifest = manifest,
    payload_manifest_identity =
      .wb_operation_pack_v3_model_payload_identity(manifest),
    historical = TRUE, temporary = TRUE)
}

.wb_operation_pack_v3_model_linkage <- function(engine, model_type,
    source_space_id, dimensions) {
  value <- list(engine = as.character(engine)[1],
    model_type = as.character(model_type)[1],
    source_space_id = as.character(source_space_id)[1],
    selected_dimension_count = as.integer(dimensions$count),
    selected_dimension_order_identity = dimensions$identity)
  value$linkage_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.model_linkage.v1",
    "linkage excluding linkage_identity", value)
  value
}

.wb_operation_pack_v3_model_source_linkage_v2 <- function(engine, model_type,
    source_space_id, source_space_content_identity,
    fitted_cell_order_identity, dimensions, source_snapshot_id) {
  value <- list(engine = as.character(engine)[1],
    model_type = as.character(model_type)[1],
    source_space_id = as.character(source_space_id)[1],
    source_space_content_identity = source_space_content_identity,
    fitted_cell_order_identity = fitted_cell_order_identity,
    selected_dimension_count = as.integer(dimensions$count),
    selected_dimension_order_identity = dimensions$identity,
    source_snapshot_id = as.character(source_snapshot_id)[1])
  value$linkage_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.model_source_linkage.v2",
    "linkage excluding linkage_identity", value)
  value
}

.wb_operation_pack_v3_assert_model_source_linkage_v2 <- function(value,
    code = "PYBENCH_INPUT_IDENTITY_MISMATCH", phase = "resolution") {
  required <- c("engine", "model_type", "source_space_id",
    "source_space_content_identity", "fitted_cell_order_identity",
    "selected_dimension_count", "selected_dimension_order_identity",
    "source_snapshot_id", "linkage_identity")
  if (!is.list(value) || !setequal(names(value), required) ||
      !nzchar(as.character(value$source_space_id %||% "")[1]) ||
      !nzchar(as.character(value$source_snapshot_id %||% "")[1]) ||
      !identical(as.character(value$linkage_identity$scheme %||% "")[1],
        "scworkbench.operation_pack.model_source_linkage.v2") ||
      !identical(as.character(value$linkage_identity$scope %||% "")[1],
        "linkage excluding linkage_identity"))
    .wb_operation_pack_v3_error(code,
      "Contained model has no complete durable source linkage v2.", phase)
  .wb_operation_pack_v3_assert_self_identity(value, "linkage_identity",
    code, phase)
  invisible(TRUE)
}

.wb_operation_pack_v3_assert_model_source_linkage <- function(value,
    code = "PYBENCH_INPUT_IDENTITY_MISMATCH", phase = "resolution") {
  if (as.character(value$schema %||% "")[1] %in% c(
      "scworkbench.operation_pack.matrix_model_source_linkage.v1",
      "scworkbench.operation_pack.matrix_model_source_linkage.v2"))
    .wb_operation_pack_v3_assert_matrix_model_linkage(value, code, phase)
  else if (identical(as.character(value$schema %||% "")[1],
      "scworkbench.operation_pack.model_source_linkage.v3"))
    .wb_operation_pack_v3_assert_model_source_linkage_v3(value, code, phase)
  else .wb_operation_pack_v3_assert_model_source_linkage_v2(value, code,
    phase)
  invisible(TRUE)
}

.wb_operation_pack_v3_prepare_model_reads <- function(bundle, operation,
    inputs, input_records, params, stage_root) {
  grants <- list(); values <- list(); records <- input_records
  temporary_roots <- character()
  on.exit(for (path in unique(temporary_roots))
    unlink(path, recursive = TRUE, force = TRUE), add = TRUE)
  for (declaration in operation$contained_model_reads %||% list()) {
    name <- as.character(declaration$name)[1]
    input_name <- as.character(declaration$input)[1]
    source_name <- as.character(declaration$source_space_input)[1]
    model <- inputs[[input_name]]; source <- inputs[[source_name]]
    engine <- as.character(declaration$engine)[1]
    model_type <- as.character(declaration$model_type)[1]
    if (!identical(as.character(model$engine %||% "")[1], engine) ||
        !identical(as.character(model$model_type %||% engine)[1], model_type))
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "Contained model engine or model type differs from its declaration.",
        "resolution")
    dimensions <- .wb_operation_pack_v3_selected_dimensions(source, params,
      declaration$dimensions_parameter,.metadata=.wb_operation_pack_v3_space_metadata(source,
        (attr(inputs,"operation_pack_v3_space_plans") %||% list())[[source_name]]))
    linkage <- model$model_linkage %||% list()
    expected <- .wb_operation_pack_v3_model_linkage(engine, model_type,
      as.character(model$in_space_id %||% source$space_id)[1], dimensions)
    if (!identical(linkage$linkage_identity, expected$linkage_identity))
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "Contained model fitted dimensions, engine, or source linkage differ from the query space.",
        "resolution")
    source_tree <- .wb_operation_pack_v3_model_tree_source(bundle, model,
      engine, model_type)
    if (isTRUE(source_tree$temporary))
      temporary_roots <- c(temporary_roots, source_tree$root)
    root_rel <- paste0("model_payload_reads/", name, "/tree")
    root <- file.path(stage_root, root_rel)
    .wb_operation_pack_v3_copy_model_tree(source_tree$root,
      source_tree$manifest, root)
    primary <- source_tree$manifest$primary_path
    tree <- .wb_operation_pack_v3_model_tree_manifest(root, engine,
      model_type, primary, code = "PYBENCH_INPUT_IDENTITY_MISMATCH",
      phase = "staging")
    payload_identity <- .wb_operation_pack_v3_model_payload_identity(tree)
    if (!identical(tree, source_tree$manifest) ||
        !identical(payload_identity,
          source_tree$payload_manifest_identity))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Private contained-model tree copy changed during staging.",
        "staging")
    descriptor <- records[[input_name]]
    descriptor$content_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.model_ref.content.v1", list(
        engine = engine, model_type = model_type,
        linkage_identity = linkage$linkage_identity,
        tree_manifest_identity =
          .wb_operation_pack_v3_unscoped_identity(tree$manifest_identity)))
    descriptor$model_linkage_identity <-
      .wb_operation_pack_v3_unscoped_identity(linkage$linkage_identity)
    descriptor$contained_payload_identity <-
      .wb_operation_pack_v2_identity_plain(
        "scworkbench.operation_pack.contained_payload.v2",
        .wb_operation_pack_v3_unscoped_identity(tree$manifest_identity))
    descriptor$payload_manifest_identity <- payload_identity
    descriptor$descriptor_identity <- NULL
    descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
      "scworkbench.operation_pack.input_descriptor.v2",
      "descriptor excluding descriptor_identity", descriptor)
    records[[input_name]] <- descriptor
    grant <- list(schema =
        "scworkbench.operation_pack.contained_model_read_grant.v1",
      name = name, input_name = input_name,
      reader = "read_contained_model_payload", engine = engine,
      model_type = model_type,
      input_descriptor_identity =
        .wb_operation_pack_v3_unscoped_identity(descriptor$descriptor_identity),
      model_content_identity = descriptor$content_identity,
      model_linkage_identity = descriptor$model_linkage_identity,
      contained_payload_identity = descriptor$contained_payload_identity,
      payload_manifest_identity = payload_identity, tree_manifest = tree,
      source_space_binding = list(input_name = source_name,
        input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
          records[[source_name]]$descriptor_identity),
        selected_dimension_count = as.integer(dimensions$count),
        selected_dimension_order_identity = dimensions$identity),
      relative_root = root_rel,
      access = "verified_private_copy_read_only_v1",
      call_discipline = "exactly_once")
    grant$grant_identity <- .wb_operation_pack_v2_identity_scoped(
      "scworkbench.operation_pack.contained_model_read_grant.v1",
      "grant excluding grant_identity", grant)
    grants[[name]] <- grant
    values[[name]] <- list(root = root, manifest = tree)
  }
  list(grants = grants, values = values, input_records = records)
}

.wb_operation_pack_v3_model_fitted_cell_identity <- function(linkage,
    canonical_cells, operation, inputs, input_records, params, space_metadata = list()) {
  observed <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.cell_order.v1", unname(as.list(canonical_cells)))
  if (identical(observed, linkage$fitted_cell_order_identity)) return(observed)
  # A source snapshot authenticates the registered coordinates; its default
  # getter order need not be the order of the authenticated fitted input view.
  # Reuse that view only when both its ordered cells and complete content
  # identity match the model writer's existing linkage. No order is inferred
  # from a hash, payload storage order, or a caller-supplied axis alone.
  for (declaration in operation$inputs) {
    if (!identical(declaration$kind, "space")) next
    name <- as.character(declaration$name)[1]
    source <- inputs[[name]]; record <- input_records[[name]]
    if (!identical(source$kind, "space") ||
        !identical(source$space_id, linkage$source_space_id) ||
        !identical(record$content_identity,
          linkage$source_space_content_identity)) next
    cells <- as.character(source$cell_id %||% rownames(source$values))
    if (!length(cells) || anyNA(cells) || anyDuplicated(cells) ||
        length(setdiff(cells, canonical_cells))) next
    fitted <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells)))
    if (!identical(fitted, record$cell_order_identity) ||
        !identical(fitted, linkage$fitted_cell_order_identity)) next
    # Reading the authenticated model does not require a model output. Its
    # original selected dimensions remain bound by the unchanged linkage and
    # full source snapshot. A declared successor additionally binds its current
    # dimension selection through the existing writer policy.
    policies <- Filter(function(policy) !is.null(policy) &&
      identical(policy$engine, linkage$engine) &&
      identical(policy$model_type, linkage$model_type) &&
      identical(policy$source_space_input, name), lapply(operation$outputs,
        `[[`, "contained_model_sibling_closure_policy"))
    matches <- vapply(policies, function(policy) {
      dimensions <- .wb_operation_pack_v3_selected_dimensions(source, params,
        policy$dimensions_parameter %||% "", .metadata =
          space_metadata[[name]] %||% .wb_operation_pack_v3_space_metadata(source,
            (attr(inputs, "operation_pack_v3_space_plans") %||% list())[[name]]))
      identical(as.integer(dimensions$count),
        as.integer(linkage$selected_dimension_count)) &&
        identical(dimensions$identity, linkage$selected_dimension_order_identity)
    }, logical(1))
    if (all(matches)) return(fitted)
  }
  observed
}

.wb_operation_pack_v3_prepare_self_linked_model_reads <- function(bundle,
    operation, inputs, input_records, stage_root, params = list()) {
  grants <- list(); values <- list(); records <- input_records
  owned_plans <- list()
  on.exit(for (plan in owned_plans) plan$close(),add=TRUE)
  for (declaration in operation$self_linked_contained_model_reads %||% list()) {
    name <- as.character(declaration$name)[1]
    input_name <- as.character(declaration$input)[1]
    model <- inputs[[input_name]]
    engine <- as.character(model$engine %||% "")[1]
    model_type <- as.character(model$model_type %||% engine)[1]
    pairs <- vapply(declaration$allowed_models, function(x) paste0(
      as.character(x$engine)[1], "\034", as.character(x$model_type)[1]),
      character(1))
    selected <- paste0(engine, "\034", model_type)
    if (sum(pairs == selected) != 1L) .wb_operation_pack_v3_error(
      "PYBENCH_CAPABILITY_MISMATCH",
      "Self-linked model engine/type is outside its exact allowlist.",
      "resolution")
    linkage <- model$model_source_linkage %||% model$model_linkage %||% list()
    matrix_trained <- as.character(linkage$schema %||% "")[1] %in% c(
      "scworkbench.operation_pack.matrix_model_source_linkage.v1",
      "scworkbench.operation_pack.matrix_model_source_linkage.v2")
    derived_fitted <- identical(as.character(linkage$schema %||% "")[1],
      "scworkbench.operation_pack.model_source_linkage.v3")
    .wb_operation_pack_v3_assert_model_source_linkage(linkage)
    if (!identical(linkage$engine, engine) ||
        !identical(linkage$model_type, model_type))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Self-linked model engine/type differs from its durable linkage.",
        "resolution")
    artifact_id <- as.character(model$artifact_id %||% "")[1]
    if (nzchar(artifact_id)) {
      stored <- DBI::dbGetQuery(bundle$con, paste0(
        "SELECT linkage_json FROM artifact_model_ref WHERE artifact_id = ?;"),
        params = list(artifact_id))
      stored_linkage <- if (nrow(stored) == 1L && !is.na(
          stored$linkage_json[[1L]]) && nzchar(stored$linkage_json[[1L]]))
        jsonlite::fromJSON(stored$linkage_json[[1L]],
          simplifyVector = FALSE) else NULL
      if (is.null(stored_linkage) || !identical(
          .wb_operation_pack_canonical_json(stored_linkage),
          .wb_operation_pack_canonical_json(linkage)))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Self-linked model linkage differs from its durable artifact row.",
          "resolution")
    }
    source_tree_for_linkage <- .wb_operation_pack_v3_model_tree_source(bundle,
      model, engine, model_type)
    fitted_space <- NULL
    if (matrix_trained && identical(linkage$schema,
        "scworkbench.operation_pack.matrix_model_source_linkage.v2")) {
      matrix_id <- as.character(linkage$source_matrix_id)[1]
      snapshot <- .wb_operation_pack_v3_phase5_primitive_identity(
        .wb_operation_pack_v3_matrix_identity_bundle(bundle, matrix_id), wb_prim_matrix(matrix_id))
      features <- wb_features(bundle, matrix_id)$feature_id
      available_cells <- wb_cells_with_matrix(bundle, matrix_id)
      fitted_cells <- as.character(unlist(linkage$fitted_cell_ids, use.names = FALSE))
      if (!identical(as.character(model$model_space_id), linkage$model_id) ||
          !identical(as.character(model$in_space_id %||% ""), "") ||
          !identical(snapshot$sha256, linkage$source_matrix_snapshot_id) ||
          !identical(snapshot, linkage$source_matrix_content_identity) ||
          !identical(.wb_operation_pack_v2_identity_plain("scworkbench.feature_order.v1",
            unname(as.list(features))), linkage$feature_order_identity) ||
          !all(fitted_cells %in% available_cells))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Non-embedding matrix model source, fitted axis or model identity changed.", "resolution")
      .wb_operation_pack_v3_matrix_model_fitted_space_recheck(bundle,
        artifact_id, linkage, input_name = input_name, model = model)
    } else if (matrix_trained) {
      matrix_id <- as.character(linkage$source_matrix_id)[1]
      matrix <- wb_prim_matrix(matrix_id)
      snapshot <- .wb_operation_pack_v3_phase5_primitive_identity(
        .wb_operation_pack_v3_matrix_identity_bundle(bundle, matrix_id),
        matrix)
      fitted_id <- as.character(model$model_space_id %||%
        model$in_space_id %||% "")[1]
      if (!identical(fitted_id,
          as.character(linkage$paired_fitted_space_id)[1]))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Matrix-trained model changed its paired fitted-space identity.",
          "resolution")
      fitted_plan <- if (nzchar(fitted_id)) .wb_space_payload_reader(bundle,fitted_id) else NULL
      if (!is.null(fitted_plan)) owned_plans[[length(owned_plans)+1L]] <- fitted_plan
      fitted_cells <- if (is.null(fitted_plan)) character() else fitted_plan$cells
      features <- wb_features(bundle, matrix_id)$feature_id
      available_cells <- wb_cells_with_matrix(bundle, matrix_id)
      if (!identical(snapshot$sha256, linkage$source_matrix_snapshot_id) ||
          !identical(snapshot, linkage$source_matrix_content_identity) ||
          !identical(.wb_operation_pack_v2_identity_plain(
            "scworkbench.feature_order.v1", unname(as.list(features))),
            linkage$feature_order_identity) ||
          !length(fitted_cells) ||
          !all(fitted_cells %in% available_cells) ||
          !identical(.wb_operation_pack_v2_identity_plain(
            "scworkbench.cell_order.v1", unname(as.list(fitted_cells))),
            linkage$fitted_cell_order_identity) ||
          !identical(as.integer(fitted_plan$dimensions[[2L]]),
            as.integer(linkage$latent_dimension_count)))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Matrix-trained model source, fitted axis, or latent space changed.",
          "resolution")
      .wb_operation_pack_v3_matrix_model_fitted_space_recheck(bundle,
        artifact_id, linkage, .plan=fitted_plan, input_name=input_name, model=model)
      fitted_plan$close()
      owned_plans[[length(owned_plans)]] <- NULL
      fitted_plan <- NULL
    } else if (derived_fitted) {
      fitted_space <- .wb_operation_pack_v3_dfa_reopen(bundle, model, linkage,
        source_tree_for_linkage$root)
    } else {
      source <- wb_prim_space(linkage$source_space_id)
      plan <- .wb_space_payload_reader(bundle,linkage$source_space_id)
      checked <- tryCatch(list(content=.wb_operation_pack_v3_phase5_primitive_identity(
        bundle,source,.plan=plan),cells=plan$cells),finally=plan$close())
      plan <- NULL
      durable_content <- checked$content
      observed_cells <- .wb_operation_pack_v3_model_fitted_cell_identity(
        linkage, checked$cells, operation, inputs, input_records, params)
      if (!identical(as.character(
          linkage$source_space_content_identity$scheme)[1],
            "scworkbench.space.content.v1") ||
          !identical(observed_cells, linkage$fitted_cell_order_identity) ||
          !identical(as.character(linkage$source_snapshot_id)[1],
            as.character(durable_content$sha256)[1]))
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Self-linked model source space or fitted cell axis changed.",
          "resolution")
    }
    limits <- list(maximum_file_count = as.integer(
      declaration$maximum_file_count), maximum_total_bytes = as.integer(
        declaration$maximum_total_bytes))
    source_tree <- source_tree_for_linkage
    if (source_tree$manifest$file_count > limits$maximum_file_count ||
        source_tree$manifest$total_size > limits$maximum_total_bytes)
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "Self-linked model tree exceeds its declared limits.", "resolution")
    root_rel <- paste0("model_payload_reads/", name, "/tree")
    # The matrix reader can grant a guarded worker access to a sealed
    # source. A pack that requests an ordinary R path gets a private copy.
    bound <- matrix_trained && identical(source_tree$historical, FALSE)
    root <- if (bound) source_tree$root else file.path(stage_root, root_rel)
    if (!bound) .wb_operation_pack_v3_copy_model_tree(source_tree$root,
      source_tree$manifest, root)
    tree <- .wb_operation_pack_v3_model_tree_manifest(root, engine,
      model_type, source_tree$manifest$primary_path,
      limits$maximum_file_count, limits$maximum_total_bytes)
    payload_identity <- .wb_operation_pack_v3_model_payload_identity(tree)
    if (!identical(tree, source_tree$manifest) || !identical(
        payload_identity, source_tree$payload_manifest_identity))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Self-linked model input differs from its durable tree.",
        "staging")
    descriptor <- records[[input_name]]
    descriptor$content_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.model_ref.content.v1", list(engine = engine,
        model_type = model_type, linkage_identity = linkage$linkage_identity,
        tree_manifest_identity = .wb_operation_pack_v3_unscoped_identity(
          tree$manifest_identity)))
    descriptor$model_linkage_identity <- .wb_operation_pack_v3_unscoped_identity(
      linkage$linkage_identity)
    descriptor$contained_payload_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.operation_pack.contained_payload.v2",
      .wb_operation_pack_v3_unscoped_identity(tree$manifest_identity))
    descriptor$payload_manifest_identity <- payload_identity
    descriptor$descriptor_identity <- NULL
    descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
      "scworkbench.operation_pack.input_descriptor.v2",
      "descriptor excluding descriptor_identity", descriptor)
    records[[input_name]] <- descriptor
    declaration_identity <- .wb_operation_pack_v2_identity_plain(
      "scworkbench.operation_pack.self_linked_contained_model_read.v1",
      declaration)
    grant <- list(schema =
        "scworkbench.operation_pack.self_linked_contained_model_read_grant.v1",
      name = name, input_name = input_name,
      reader = "read_self_linked_contained_model_payload",
      declaration_identity = declaration_identity,
      selected_model = list(engine = engine, model_type = model_type),
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
        descriptor$descriptor_identity),
      model_content_identity = descriptor$content_identity,
      model_source_linkage = linkage,
      model_source_linkage_identity = .wb_operation_pack_v3_unscoped_identity(
        linkage$linkage_identity),
      contained_payload_identity = descriptor$contained_payload_identity,
      payload_manifest_identity = payload_identity, tree_manifest = tree,
      limits = limits, relative_root = root_rel,
      access = if (bound) "verified_worker_or_private_copy_v1" else
        "verified_private_copy_read_only_v1",
      call_discipline = "exactly_once")
    grant$grant_identity <- .wb_operation_pack_v2_identity_scoped(grant$schema,
      "grant excluding grant_identity", grant)
    grants[[name]] <- grant
    values[[name]] <- list(root = root, manifest = tree,
      private_copy = new.env(parent = emptyenv()), fitted_space = fitted_space,
      matrix_fitted_cells = if (matrix_trained) fitted_cells else NULL,
      matrix_fitted_features = if (matrix_trained) features else NULL)
  }
  list(grants = grants, values = values, input_records = records)
}

.wb_operation_pack_v3_all_model_read_grants <- function(request) c(
  request$model_payload_grants %||% list(),
  request$self_linked_model_payload_grants %||% list())

.wb_operation_pack_v3_model_write_grant <- function(output, operation,
    inputs, input_records, params, base_outputs) {
  policy <- output$contained_model_policy
  if (is.null(policy)) return(NULL)
  source_name <- as.character(policy$source_space_input)[1]
  paired_name <- as.character(policy$paired_space_output)[1]
  source <- inputs[[source_name]]
  metadata <- .wb_operation_pack_v3_space_metadata(source,
    (attr(inputs,"operation_pack_v3_space_plans") %||% list())[[source_name]])
  dims <- .wb_operation_pack_v3_selected_dimensions(source, params,
    policy$dimensions_parameter,.metadata=metadata)
  paired <- base_outputs[[match(paired_name, vapply(base_outputs, `[[`,
    character(1), "name"))]]
  grant <- list(schema =
      "scworkbench.operation_pack.contained_model_write_grant.v1",
    output = as.character(output$name)[1], engine = as.character(policy$engine)[1],
    model_type = as.character(policy$model_type)[1],
    primary_path = as.character(policy$primary_path)[1],
    relative_root = paste0("outputs/", output$name, "/model_tree"),
    source_space = list(input_name = source_name,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
        input_records[[source_name]]$descriptor_identity),
      content_identity = input_records[[source_name]]$content_identity,
      cell_order_identity = input_records[[source_name]]$cell_order_identity,
      dimensions = unname(as.list(metadata$dimensions)),
      selected_dimension_count = as.integer(dims$count),
      selected_dimension_order_identity = dims$identity),
    paired_space_output = list(name = paired_name,
      allocated_id = as.character(paired$allocated_id)[1],
      expected_dimensions = unname(as.list(c(metadata$dimensions[[1L]], 2L))),
      expected_cell_order_identity = input_records[[source_name]]$cell_order_identity),
    limits = list(maximum_file_count = as.integer(policy$maximum_file_count),
      maximum_total_bytes = as.integer(policy$maximum_total_bytes)))
  grant$write_grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.contained_model_write_grant.v1",
    "grant excluding write_grant_identity", grant)
  grant
}

.wb_operation_pack_v3_model_sibling_write_grant <- function(bundle, output,
    operation, inputs, input_records, params, output_records) {
  policy <- output$contained_model_sibling_closure_policy
  if (is.null(policy)) return(NULL)
  source_name <- as.character(policy$source_space_input)[1]
  source <- inputs[[source_name]]
  metadata <- .wb_operation_pack_v3_space_metadata(source,
    (attr(inputs,"operation_pack_v3_space_plans") %||% list())[[source_name]])
  parameter <- policy$dimensions_parameter
  dims <- if (is.null(parameter)) {
    labels <- metadata$labels
    list(indices = seq_len(metadata$dimensions[[2L]]), labels = labels,
      count = metadata$dimensions[[2L]], identity =
        .wb_operation_pack_v2_identity_plain(
          "scworkbench.dimension_order.v1", unname(as.list(labels))))
  } else .wb_operation_pack_v3_selected_dimensions(source, params, parameter,.metadata=metadata)
  engine <- as.character(policy$engine)[1]
  model_type <- as.character(policy$model_type)[1]
  source_record <- input_records[[source_name]]
  # The language-neutral G2 protocol binds the source content field to the
  # authenticated input descriptor.  Retain the independently verified
  # durable payload hash as the source snapshot so G1 can re-authenticate both
  # the ABI projection and its backing bytes after reopen.
  durable_source_identity <- .wb_operation_pack_v3_phase5_primitive_identity(
    bundle, source)
  source_content_identity <- source_record$content_identity
  linkage <- .wb_operation_pack_v3_model_source_linkage_v2(engine,
    model_type, as.character(source$space_id)[1],
    source_content_identity, source_record$cell_order_identity, dims,
    durable_source_identity$sha256)
  sibling_names <- as.character(unlist(policy$required_sibling_terminals,
    use.names = FALSE))
  declarations <- stats::setNames(operation$outputs,
    vapply(operation$outputs, `[[`, character(1), "name"))
  siblings <- lapply(sibling_names, function(name) {
    record <- output_records[[name]]
    kind <- as.character(declarations[[name]]$kind)[1]
    cell_indexed <- kind %in% c("matrix", "space", "space_2d",
      "cell_vector", "cell_vector_family", "relation_family")
    list(name = name, allocated_id = as.character(record$allocated_id)[1],
      kind = kind, grant_identity =
        .wb_operation_pack_v3_unscoped_identity(
          record$descriptor$grant_identity),
      replay_policy = as.character(operation$replay_equivalence[[name]])[1],
      expected_cell_order_identity_if_cell_indexed = if (cell_indexed)
        source_record$cell_order_identity else NULL)
  })
  model_name <- as.character(output$name)[1]
  model_record <- output_records[[model_name]]
  closure_preimage <- list(model_output = model_name,
    model_grant_identity = .wb_operation_pack_v3_unscoped_identity(
      model_record$descriptor$grant_identity),
    model_source_linkage_identity = .wb_operation_pack_v3_unscoped_identity(
      linkage$linkage_identity), promotion_group = as.character(
        output$promotion_group)[1], siblings = lapply(siblings, function(x)
          x[c("name", "grant_identity", "replay_policy")]))
  closure_identity <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.model_sibling_closure.v1", closure_preimage)
  grant <- list(schema =
      "scworkbench.operation_pack.contained_model_sibling_write_grant.v1",
    output = model_name, engine = engine, model_type = model_type,
    primary_path = as.character(policy$primary_path)[1],
    relative_root = paste0("outputs/", model_name, "/model_tree"),
    source_space = list(input_name = source_name,
      input_descriptor_identity = .wb_operation_pack_v3_unscoped_identity(
        source_record$descriptor_identity),
      content_identity = source_record$content_identity,
      cell_order_identity = source_record$cell_order_identity,
      dimensions = unname(as.list(metadata$dimensions)),
      selected_dimension_count = as.integer(dims$count),
      selected_dimension_order_identity = dims$identity),
    model_source_linkage = linkage,
    required_sibling_terminals = siblings,
    model_sibling_closure_identity = closure_identity,
    limits = list(maximum_file_count = as.integer(policy$maximum_file_count),
      maximum_total_bytes = as.integer(policy$maximum_total_bytes)))
  grant$write_grant_identity <- .wb_operation_pack_v2_identity_scoped(
    grant$schema, "grant excluding write_grant_identity", grant)
  grant
}

.wb_operation_pack_v3_model_adapters <- function(base, request, operation,
    stage_root) {
  grants <- stats::setNames(request$outputs, vapply(request$outputs, `[[`,
    character(1), "name"))
  declarations <- stats::setNames(operation$outputs, vapply(operation$outputs,
    `[[`, character(1), "name"))
  state <- base$state
  state$model_payload_calls <- list()
  matrix_model_grants <- Filter(Negate(is.null), lapply(grants, function(x)
    x$descriptor$contained_matrix_model_sibling_write_grant %||% NULL))
  if (length(matrix_model_grants)) {
    ordinary_write_space <- base$writers$write_space
    base$writers$write_space <- function(name, value,
        semantic_metadata = list()) {
      matching <- Filter(function(x) identical(as.character(
        x$paired_space_output$name)[1], as.character(name)[1]),
        matrix_model_grants)
      if (length(matching) == 1L) {
        if (!.wb_is_primitive(value) ||
            !identical(as.character(value$kind)[1], "space"))
          .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
            "Matrix-trained writer requires a typed latent space.",
            "execution")
        allocated <- as.character(matching[[1L]]$
          paired_space_output$allocated_id)[1]
        declared <- as.character(value$space_id %||% "")[1]
        if (nzchar(declared) && !identical(declared, allocated))
          .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
            "Matrix-trained latent space may not substitute its core ID.",
            "execution")
        value$space_id <- allocated
      }
      ordinary_write_space(name, value, semantic_metadata)
    }
  }
  model_values <- c(attr(request, "operation_pack_v3_model_read_values") %||%
    list(), attr(request,
      "operation_pack_v3_self_linked_model_read_values") %||% list())
  all_read_grants <- .wb_operation_pack_v3_all_model_read_grants(request)
  if (length(model_values)) {
    model_input_names <- vapply(all_read_grants, `[[`,
      character(1), "input_name")
    base$readers <- base$readers[setdiff(names(base$readers), model_input_names)]
    readers <- stats::setNames(lapply(all_read_grants,
      function(grant) {
        name <- as.character(grant$name)[1]; force(name); force(grant)
        function(...) {
          if (isTRUE(state$used) || length(list(...)) ||
              !is.null(state$model_payload_calls[[name]]))
            .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
              "Contained-model reader is private, no-argument, and exactly once.",
              "execution")
          .wb_operation_pack_v3_validate_model_read(stage_root, grant, request)
          state$model_payload_calls[[name]] <- 1L
          bound <- identical(grant$access, "verified_worker_or_private_copy_v1")
          private <- file.path(stage_root, grant$relative_root)
          root <- if (bound) model_values[[name]]$root else private
          safe <- function(path) {
            if (isTRUE(state$used) || !is.character(path) || length(path) != 1L || is.na(path))
              .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
                "Expired reader or invalid model entry.", "execution")
            if (!path %in% vapply(grant$tree_manifest$entries, `[[`,
                character(1), "path")) .wb_operation_pack_v3_error(
                  "PYBENCH_CAPABILITY_MISMATCH",
                  "Contained-model reader requested an unauthenticated entry.",
                  "execution")
            file.path(root, path)
          }
          result <- list(primary_path = grant$tree_manifest$primary_path,
            entries = .wb_operation_pack_v2_deep_copy(
              grant$tree_manifest$entries),
            read_bytes = function(path) readBin(safe(path), "raw",
              n = file.info(safe(path))$size))
          fitted <- model_values[[name]]$fitted_space %||% NULL
          if (!is.null(fitted)) {
            attr(fitted,"scworkbench_payload_read") <- NULL
            result$fitted_source_space <- .wb_operation_pack_v2_deep_copy(fitted)
          }
          matrix_cells <- model_values[[name]]$matrix_fitted_cells %||% NULL
          if (!is.null(matrix_cells)) result$fitted_cells <-
            unname(as.character(matrix_cells))
          matrix_features <- model_values[[name]]$matrix_fitted_features %||%
            NULL
          if (!is.null(matrix_features)) result$fitted_features <-
            unname(as.character(matrix_features))
          if (as.character(grant$model_source_linkage$schema %||% "")[1] %in% c(
              "scworkbench.operation_pack.matrix_model_source_linkage.v1",
              "scworkbench.operation_pack.matrix_model_source_linkage.v2")) {
            if (!is.null(grant$model_source_linkage$latent_dimension_count))
              result$latent_dimension_count <- as.integer(grant$model_source_linkage$latent_dimension_count)
            result$model_source_linkage <-
              .wb_operation_pack_v2_deep_copy(
                grant$model_source_linkage)
          }
          if (!is.null(grant$model_source_linkage) &&
              !is.null(grant$model_source_linkage$source_space_id))
            result$source_space_id <- as.character(
              grant$model_source_linkage$source_space_id)[1L]
          if (identical(grant$reader,
              "read_self_linked_contained_model_payload"))
            result$runtime_private_path <- safe else result$path <- safe
          if (bound) {
            active <- function() {
              if (isTRUE(state$used))
                .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
                  "Model reader has expired.", "execution")
              .wb_operation_pack_v3_validate_model_read(stage_root, grant, request)
            }
            result$read_bytes <- function(path) {
              active()
              entry <- safe(path)
              readBin(entry, "raw", n = file.info(entry)$size)
            }
            result$runtime_private_path <- function(path) {
              active()
              safe(path)
              copy <- model_values[[name]]$private_copy
              if (!isTRUE(copy$created)) {
                if (file.exists(private)) stop("Unexpected private model tree.")
                .wb_operation_pack_v3_copy_model_tree(root, grant$tree_manifest, private)
                copy$created <- TRUE
                active()
              }
              file.path(private, path)
            }
            result$start_model_worker <- function(python, script, stage, control, inputs) {
              active()
              .wb_start_bound_model_worker(python, script, stage, control, inputs,
                root, grant$tree_manifest$entries)
            }
          }
          result
        }
      }), vapply(all_read_grants, `[[`, character(1), "name"))
    base$readers <- c(base$readers, readers)
  }
  open_model <- function(output) {
    output <- as.character(output)[1]
    grant <- grants[[output]]$descriptor$contained_model_write_grant %||%
      grants[[output]]$descriptor$contained_model_sibling_write_grant %||%
      grants[[output]]$descriptor$contained_matrix_model_sibling_write_grant %||%
      .wb_operation_pack_v3_dfa_model_grant(state, output) %||% NULL
    if (is.null(grant) || !is.null(state$writes[[output]]))
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "No unused contained-model writer grant exists for this output.",
        "execution")
    root <- file.path(stage_root, grant$relative_root)
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    closed <- FALSE
    adoption_grants <- request$supported_external_state_adoption_grants %||%
      list()
    adoption <- Filter(function(x) identical(as.character(
      x$adopted_closure$outputs[[1L]]$name)[1], output), adoption_grants)
    adoption <- if (length(adoption)) adoption[[1L]] else NULL
    path <- function(relative = grant$primary_path) {
      if (closed || !.wb_operation_pack_v3_safe_model_entry(relative))
        .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
          "Contained-model writer requested an unsafe or closed path.",
          "execution")
      target <- file.path(root, relative)
      dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
      target
    }
    finish <- function(value, semantic_metadata = list()) {
      if (closed || !.wb_is_primitive(value) ||
          !identical(as.character(value$kind)[1], "model_ref"))
        .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
          "Contained-model writer requires one model_ref close.", "audit")
      manifest <- .wb_operation_pack_v3_model_tree_manifest(root,
        grant$engine, grant$model_type, grant$primary_path,
        grant$limits$maximum_file_count, grant$limits$maximum_total_bytes)
      if (!is.null(adoption)) .wb_check_adopted_tree(manifest,
        adoption$candidate_snapshot$tree_manifest, grant$selected_axis_evidence)
      sibling <- as.character(grant$schema)[1] %in% c(
        "scworkbench.operation_pack.contained_model_sibling_write_grant.v1",
        "scworkbench.operation_pack.contained_matrix_model_sibling_write_grant.v1",
        "scworkbench.operation_pack.sealed_model_sibling_grant.v1")
      matrix_trained <- identical(as.character(grant$schema)[1],
        "scworkbench.operation_pack.contained_matrix_model_sibling_write_grant.v1")
      derived <- identical(as.character(grant$schema)[1],
        "scworkbench.operation_pack.sealed_model_sibling_grant.v1")
      .wb_assert(!anyDuplicated(names(value)) &&
        !any(c("model_source_ref", "fitted_cell_ids") %in% names(value)),
        "Model source and fitted axis are core-owned.")
      if (derived && !is.null(value[["cells"]])) {
        .wb_assert(identical(value$cells, unlist(state$derived_fitted_axis$seal$fitted_cell_ids,
          use.names = FALSE)), "Model cells differ from the sealed axis.")
        value$cells <- NULL
      }
      value$model_source_ref <- adoption$model_source_ref
      if (!is.null(value$model_source_ref)) {
        .wb_assert(is.null(value[["source_sha256"]]) ||
          identical(value$source_sha256, value$model_source_ref$sha256),
          "Model source differs from the registered capture.")
        value$source_sha256 <- NULL
      }
      if (.wb_model_meta_write(root, value, value$model_source_ref))
        manifest <- .wb_operation_pack_v3_model_tree_manifest(root,
          grant$engine, grant$model_type, grant$primary_path,
          grant$limits$maximum_file_count, grant$limits$maximum_total_bytes)
      if (!length(value[["meta"]])) value$meta <- NULL
      non_embedding <- matrix_trained && is.null(grant$paired_space_output)
      if (non_embedding && (!identical(as.character(value$in_space_id %||% ""), "") ||
          !identical(as.character(value$model_space_id), grant$operational_model_id)))
        .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID", "Non-embedding model must retain its declared model ID without a space claim.", "audit")
      if (matrix_trained && !non_embedding && nzchar(as.character(value$in_space_id %||% "")[1]) &&
          !identical(as.character(value$in_space_id)[1],
            as.character(grant$paired_space_output$allocated_id)[1]))
        .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
          "Matrix-trained model must link to its allocated latent space.",
          "audit")
      if (sibling && !matrix_trained &&
          nzchar(as.character(value$in_space_id %||% "")[1]) &&
          !identical(as.character(value$in_space_id)[1],
            as.character(if (derived) grant$source_space_id else
              grant$model_source_linkage$source_space_id)[1]))
        .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
          "Contained-model source-space substitution is forbidden.", "audit")
      linkage <- if (sibling) grant$model_source_linkage else
        .wb_operation_pack_v3_model_linkage(grant$engine,
          grant$model_type, as.character(value$in_space_id)[1], list(
            count = grant$source_space$selected_dimension_count,
            identity = grant$source_space$selected_dimension_order_identity))
      value$engine <- grant$engine; value$model_type <- grant$model_type
      if (sibling) value$model_source_linkage <- linkage else
        value$model_linkage <- linkage
      if (matrix_trained) {
        value$in_space_id <- if (non_embedding) "" else as.character(grant$paired_space_output$allocated_id)[1]
        value$model_space_id <- if (non_embedding) grant$operational_model_id else value$in_space_id
      }
      value$model_payload_entry <- grant$primary_path
      payload <- file.path(stage_root, "outputs", output, "payload.rds")
      saveRDS(value, payload, version = 3L, compress = FALSE)
      state$writes[[output]] <- list(value = value, payload = payload,
        semantic_metadata = semantic_metadata %||% list(),
        writer = "write_model_ref", tree_manifest = manifest,
        tree_root = root)
      closed <<- TRUE
      if (derived) .wb_operation_pack_v2_fault(
        "derived_fitted_axis_model_closed", stage_root = stage_root,
        model_output = output)
      invisible(list(name = output,
        allocated_id = grants[[output]]$allocated_id,
        grant_identity = grants[[output]]$descriptor$grant_identity))
    }
    if (!is.null(adoption)) {
      write_bytes <- function(relative, bytes) {
        if (closed || !is.raw(bytes) || !length(bytes) ||
            !relative %in% vapply(adoption$candidate_snapshot$tree_manifest$
              entries, `[[`, character(1), "path"))
          .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
            "Adoption writer accepts only authenticated entries as raw bytes.",
            "execution")
        target <- file.path(root, relative)
        .wb_assert(length(relative) == 1L && !file.exists(target) &&
          identical(bytes, adoption$reader()$read_entry(relative)), "Repeated or substituted adoption entry.")
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        con <- file(target, open = "wb")
        tryCatch(writeBin(bytes, con), finally = close(con))
        invisible(TRUE)
      }
      return(list(primary_path = grant$primary_path,
        write_bytes = write_bytes, finish = finish))
    }
    list(path = path, primary_path = grant$primary_path, finish = finish)
  }
  if (length(request$derived_fitted_axis_grants %||% list()) ||
      any(vapply(grants, function(x) !is.null(x$descriptor$
      contained_model_write_grant) || !is.null(x$descriptor$
        contained_model_sibling_write_grant) || !is.null(x$descriptor$
        contained_matrix_model_sibling_write_grant), logical(1))))
    base$writers$open_model_tree <- open_model
  base
}

# The runtime owner never enters the public grant, request or process args.
.wb_start_bound_model_worker <- function(python, script, stage, control, inputs, root,
    entries) {
  guard <- system.file("python", "scwb_worker.py", package = "scworkbench", mustWork = TRUE)
  root <- normalizePath(root, mustWork = TRUE)
  dirs <- c(stage, control, inputs)
  if (length(dirs) != 3L || anyDuplicated(dirs) || !all(dir.exists(dirs)) ||
      any(nzchar(Sys.readlink(dirs))) ||
      !identical(normalizePath(dirs, mustWork = TRUE), dirs) ||
      any(dirname(dirs) != normalizePath(tempdir(), mustWork = TRUE)) ||
      any(vapply(dirs, function(d) .wb_path_inside(root, d) ||
        .wb_path_inside(d, root) || identical(d, root), logical(1))))
    stop("Expected disjoint private worker directories.")
  logs <- file.path(stage, c("stdout.log", "stderr.log"))
  if (any(file.exists(logs)) || any(!is.na(Sys.readlink(logs))))
    stop("Worker logs must be new private files.")
  # Match the complete set of approved entries immediately before loading
  # even if matrix transport takes a long time. No payload in this seal.
  expected <- jsonlite::toJSON(unname(entries), auto_unbox = TRUE)
  worker <- processx::process$new(python, c("-I", "-S", guard, control, stage,
    "--", "--bound-model", script, "--stage-root", stage), stdin = "|",
    env = c("current", SCWB_WORKER_STREAM = inputs, SCWB_WORKER_MODEL_ENTRIES = expected),
    stdout = logs[1], stderr = logs[2])
  sent <- FALSE
  on.exit(if (!sent && worker$is_alive()) worker$kill())
  worker$write_input(paste0(jsonlite::toJSON(root, auto_unbox = TRUE), "\n"))
  sent <- TRUE
  worker
}

.wb_operation_pack_v3_validate_model_read <- function(stage_root, grant, request = NULL) {
  root <- file.path(stage_root, grant$relative_root)
  if (identical(grant$access, "verified_worker_or_private_copy_v1")) {
    value <- attr(request, "operation_pack_v3_self_linked_model_read_values")[[grant$name]]
    if (is.null(value$root)) stop("Missing authenticated model owner.")
    .wb_check_model_tree(value$root, grant)
    if (!isTRUE(value$private_copy$created)) return(invisible(TRUE))
  }
  .wb_check_model_tree(root, grant)
}

.wb_check_model_tree <- function(root, grant) {
  engine <- grant$engine %||% grant$selected_model$engine
  model_type <- grant$model_type %||% grant$selected_model$model_type
  observed <- .wb_operation_pack_v3_model_tree_manifest(root, engine,
    model_type, grant$tree_manifest$primary_path,
    code = "PYBENCH_INPUT_IDENTITY_MISMATCH", phase = "audit")
  if (!identical(observed, grant$tree_manifest) ||
      !identical(.wb_operation_pack_v3_model_payload_identity(observed),
        grant$payload_manifest_identity))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Contained-model bytes changed after authentication.", "audit")
  invisible(TRUE)
}

# Generic ABI-v3 authority for a model fitted from an authenticated matrix.
# This is deliberately separate from the accepted space-trained G2 grant.

.wb_operation_pack_v3_matrix_model_linkage <- function(bundle, policy,
    source, source_record, axis_grant, latent_count, transition_state,
    paired_fitted_space_id, model_id = NULL) {
  cells <- attr(axis_grant, "operation_pack_v3_cells")
  features <- attr(axis_grant, "operation_pack_v3_features")
  source_bundle <- if (nzchar(as.character(source$matrix_id %||% "")[1]))
    .wb_operation_pack_v3_matrix_identity_bundle(bundle, source$matrix_id) else
      bundle
  snapshot <- .wb_operation_pack_v3_phase5_primitive_identity(
    source_bundle, source)
  value <- list(schema =
      "scworkbench.operation_pack.matrix_model_source_linkage.v1",
    engine = as.character(policy$engine)[1],
    model_type = as.character(policy$model_type)[1],
    source_matrix_id = as.character(source$matrix_id %||% "")[1],
    # Model reopen checks the whole logical matrix, not one staged fragment.
    # Keep its verified snapshot distinct from the native input descriptor.
    source_matrix_content_identity = snapshot,
    source_matrix_descriptor_identity =
      .wb_operation_pack_v3_unscoped_identity(
        source_record$descriptor_identity),
    feature_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.feature_order.v1", unname(as.list(features))),
    fitted_cell_order_identity = .wb_operation_pack_v2_identity_plain(
      "scworkbench.cell_order.v1", unname(as.list(cells))),
    paired_fitted_space_id = paired_fitted_space_id,
    latent_dimension_count = as.integer(latent_count),
    source_matrix_snapshot_id = snapshot$sha256,
    transition_source_state_identity = transition_state)
  if (is.null(paired_fitted_space_id)) {
    value$schema <- "scworkbench.operation_pack.matrix_model_source_linkage.v2"
    value[c("paired_fitted_space_id", "latent_dimension_count")] <- NULL
    value$model_id <- as.character(model_id)[1]
    value$fitted_cell_ids <- unname(as.list(cells))
  }
  value$linkage_identity <- .wb_operation_pack_v2_identity_scoped(
    value$schema, "linkage excluding linkage_identity", value)
  value
}

.wb_operation_pack_v3_assert_matrix_model_linkage <- function(value,
    code = "PYBENCH_INPUT_IDENTITY_MISMATCH", phase = "resolution") {
  required <- c("schema", "engine", "model_type", "source_matrix_id",
    "source_matrix_content_identity", "source_matrix_descriptor_identity",
    "feature_order_identity", "fitted_cell_order_identity",
    "paired_fitted_space_id",
    "latent_dimension_count", "source_matrix_snapshot_id",
    "transition_source_state_identity", "linkage_identity")
  non_embedding <- identical(as.character(value$schema %||% "")[1],
    "scworkbench.operation_pack.matrix_model_source_linkage.v2")
  if (non_embedding) required <- c(setdiff(required,
    c("paired_fitted_space_id", "latent_dimension_count")), "model_id", "fitted_cell_ids")
  if (non_embedding && !is.null(value$parent_model)) {
    origin <- value$parent_model
    if (!is.list(origin) || !setequal(names(origin), c("input_name","model_id","linkage_sha256","payload_sha256","transform")) ||
        anyDuplicated(names(origin)) || !all(vapply(origin, function(v)
          is.character(v) && length(v)==1L && !is.na(v) && nzchar(v), logical(1))) ||
        !all(grepl("^[0-9a-f]{64}$", c(origin$linkage_sha256, origin$payload_sha256))))
      .wb_operation_pack_v3_error(code, "Invalid parent model identity.", phase)
    required <- c(required,"parent_model")
  }
  cells <- if (non_embedding) as.character(unlist(value$fitted_cell_ids, use.names = FALSE)) else NULL
  valid_role <- if (non_embedding) {
    is.list(value$fitted_cell_ids) && all(vapply(value$fitted_cell_ids,
      function(x) is.character(x) && length(x) == 1L && !is.na(x), logical(1))) &&
    length(cells) > 0L && !anyNA(cells) && all(nzchar(cells)) && !anyDuplicated(cells) &&
      is.character(value$model_id) && length(value$model_id) == 1L && !is.na(value$model_id) && nzchar(value$model_id) &&
      identical(.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1", unname(as.list(cells))),
        value$fitted_cell_order_identity)
  } else identical(as.character(value$schema %||% "")[1],
      "scworkbench.operation_pack.matrix_model_source_linkage.v1") &&
    is.character(value$paired_fitted_space_id) && length(value$paired_fitted_space_id) == 1L &&
    !is.na(value$paired_fitted_space_id) && nzchar(value$paired_fitted_space_id) &&
    length(value$latent_dimension_count) == 1L && !is.na(value$latent_dimension_count) && value$latent_dimension_count >= 1L
  if (!is.list(value) || !setequal(names(value), required) ||
      !nzchar(as.character(value$source_matrix_id)[1]) || !isTRUE(valid_role))
    .wb_operation_pack_v3_error(code,
      "Matrix-trained model has incomplete source linkage.", phase)
  .wb_operation_pack_v3_assert_self_identity(value, "linkage_identity",
    code, phase)
  invisible(TRUE)
}

# A matrix-trained model's fitted space is an output, so its content cannot
# appear in the pre-execution source linkage. Recover the one authenticated
# terminal receipt through the promoted artifact/run binding instead. This is
# deliberately read-only and fails closed on missing or ambiguous evidence.

.wb_operation_pack_v3_matrix_model_fitted_space_recheck <- function(bundle,
    artifact_id, linkage, fitted_values = NULL, .plan = NULL,
    input_name = NULL, model = NULL) {
  non_embedding <- identical(linkage$schema, "scworkbench.operation_pack.matrix_model_source_linkage.v2")
  if (!nzchar(as.character(artifact_id)[1]) && !is.null(input_name)) {
    source <- .wb_completed_invocation_source(bundle, input_name, model)
    if (is.null(source)) .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Matrix-trained model lacks its actual completed native producer.", "resolution")
    if (non_embedding) return(invisible(TRUE)) # completed selected model and its whole closure were authenticated above
    siblings <- Filter(function(x) identical(x$kind, "space") &&
      identical(x$space_id, linkage$paired_fitted_space_id), source$values)
    if (length(siblings) != 1L) .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      "Matrix-trained model lacks its exact fitted-space producer sibling.", "resolution")
    .wb_completed_space_association(bundle, siblings[[1L]])
    if (!is.null(.plan)) .plan$guard()
    return(invisible(TRUE))
  }
  source <- bundle$staging_source_bundle %||% NULL
  if (inherits(source, "scworkbench_bundle") &&
      nrow(DBI::dbGetQuery(source$con,
        "SELECT 1 FROM artifact_model_ref WHERE artifact_id=? LIMIT 1;",
        params = list(artifact_id))) == 1L) bundle <- source
  bindings <- unique(DBI::dbGetQuery(bundle$con, paste0(
    "SELECT run_id, output_name FROM prov_run_outputs ",
    "WHERE artifact_id = ?;"), params = list(artifact_id)))
  # Current models bind their native fitted space through the actual producer
  # run/output rows and minimal invocation. No legacy receipt/template is built.
  native <- lapply(seq_len(nrow(bindings)), function(i) {
    path <- tryCatch(.wb_pack_call_path(bundle, bindings$run_id[[i]]), error = function(e) NULL)
    if (!is.null(path) && file.exists(file.path(path, "invocation.json"))) path else NULL
  })
  native <- Filter(Negate(is.null), native)
  if (length(native)) {
    if (length(native) != 1L || nrow(bindings) != 1L) .wb_operation_pack_v3_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH", "Matrix-trained native producer is ambiguous.", "resolution")
    checked <- .wb_operation_pack_record_validate(native[[1L]], load_payloads = FALSE, bundle = bundle)
    ledger <- checked$ledger
    model <- Filter(function(x) identical(x$name, bindings$output_name[[1L]]) &&
      identical(x$kind, "model_ref"), ledger$outputs %||% list())
    if (non_embedding) {
      if (!isTRUE(checked$ok) || !identical(ledger$completion, "complete") || length(model) != 1L)
        .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
          "Matrix-trained model differs from its actual completed native producer and sibling closure.", "resolution")
      return(invisible(TRUE))
    }
    space <- Filter(function(x) identical(x$kind, "space") &&
      identical(x$space_id, linkage$paired_fitted_space_id), ledger$outputs %||% list())
    rows <- unique(DBI::dbGetQuery(bundle$con, paste0(
      "SELECT b.binding_name,b.content_hash,b.content_identity_scheme FROM prov_run_entity_bindings b ",
      "JOIN prov_run_outputs m ON m.snapshot_id=b.snapshot_id AND m.run_id=b.run_id ",
      "WHERE m.artifact_id=? AND b.direction='output' AND b.entity_kind='space' AND b.entity_id=?;"),
      params = list(artifact_id, linkage$paired_fitted_space_id)))
    actual <- .wb_prov_payload_identity(bundle, wb_prim_space(linkage$paired_fitted_space_id))
    if (!isTRUE(checked$ok) || !identical(ledger$completion, "complete") ||
        length(model) != 1L || length(space) != 1L || nrow(rows) != 1L ||
        !identical(rows$binding_name[[1L]], space[[1L]]$name) ||
        !identical(rows$content_hash[[1L]], actual$content_sha256) ||
        !identical(rows$content_identity_scheme[[1L]], actual$content_identity_scheme))
      .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
        "Matrix-trained native model and fitted space differ from their actual complete producer.", "resolution")
    if (!is.null(.plan)) .plan$guard()
    return(invisible(TRUE))
  }
  .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Matrix-trained model lacks its actual completed native producer.", "resolution")
}

.wb_operation_pack_v3_matrix_model_grant <- function(bundle, output,
    operation, inputs, input_records, params, typed_slice_grants,
    output_records, transition_state, current_axes = NULL) {
  policy <- output$matrix_trained_contained_model_closure_policy
  if (is.null(policy)) return(NULL)
  derived <- !is.null(policy$source_model_input)
  source_name <- as.character(policy$source_model_input %||% policy$source_matrix_input)[1]
  source <- inputs[[source_name]]
  source_record <- input_records[[source_name]]
  if (derived) {
    # Never re-admit the expression matrix as an input of the transform.
    # The mandatory self-linked read independently verifies the parent tree,
    # its fitted axes and the source matrix before the runner is invoked.
    parent <- source$model_source_linkage
    .wb_operation_pack_v3_assert_matrix_model_linkage(parent)
    if (!identical(parent$schema, "scworkbench.operation_pack.matrix_model_source_linkage.v2"))
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
        "Derived fits require a non-embedding matrix model.", "resolution")
  } else if (!is.null(current_axes)) {
    cells <- as.character(current_axes$cells); features <- as.character(current_axes$features)
    axis_grant <- list()
    attr(axis_grant, "operation_pack_v3_cells") <- cells
    attr(axis_grant, "operation_pack_v3_features") <- features
  } else {
    candidates <- Filter(function(x) identical(as.character(x$input_name)[1],
      source_name), typed_slice_grants)
    if (length(candidates) != 1L) .wb_operation_pack_v3_error(
      "PYBENCH_CAPABILITY_MISMATCH",
      "Matrix-trained model requires exactly one typed matrix reader.",
      "resolution")
    axis_grant <- candidates[[1L]]
    cells <- attr(axis_grant, "operation_pack_v3_cells")
    features <- attr(axis_grant, "operation_pack_v3_features")
  }
  if (!derived && (!length(cells) || !length(features) ||
      !identical(features, as.character(source$feature_id))))
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
      "Matrix-trained model requires the complete authenticated feature axis.",
      "resolution")
  non_embedding <- is.null(policy$paired_space_output)
  model_id <- if (non_embedding) as.character(params[[policy$model_id_parameter]] %||% "")[1] else NULL
  if (non_embedding && (is.na(model_id) || !nzchar(model_id)))
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH", "Non-embedding model requires its explicit operational model ID.", "resolution")
  latent_count <- if (non_embedding) NULL else as.integer(params[[as.character(
    policy$latent_dimensions_parameter)[1]]])[1]
  if (!non_embedding && (is.na(latent_count) || latent_count < 1L || latent_count > 4096L))
    .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH",
      "Matrix-trained latent dimension is outside its bound.", "resolution")
  paired <- if (non_embedding) NULL else output_records[[as.character(policy$paired_space_output)[1]]]
  if (derived) {
    if (identical(parent$model_id, model_id))
      .wb_operation_pack_v3_error("PYBENCH_CAPABILITY_MISMATCH", "Choose a new model ID for the derived fit.", "resolution")
    linkage <- parent
    linkage$parent_model <- list(input_name = source_name, model_id = parent$model_id,
      linkage_sha256 = parent$linkage_identity$sha256,
      payload_sha256 = source$model_payload_manifest_identity$sha256, transform = operation$qualified_name)
    linkage$model_id <- model_id
    linkage$engine <- policy$engine
    linkage$model_type <- policy$model_type
    linkage$transition_source_state_identity <- transition_state
    linkage$linkage_identity <- NULL
    linkage$linkage_identity <- .wb_operation_pack_v2_identity_scoped(
      linkage$schema, "linkage excluding linkage_identity", linkage)
  } else linkage <- .wb_operation_pack_v3_matrix_model_linkage(bundle, policy,
    source, source_record, axis_grant, latent_count, transition_state,
    if (non_embedding) NULL else as.character(paired$allocated_id)[1], model_id)
  sibling_names <- as.character(unlist(policy$required_sibling_terminals,
    use.names = FALSE))
  definitions <- stats::setNames(operation$outputs,
    vapply(operation$outputs, `[[`, character(1), "name"))
  siblings <- lapply(sibling_names, function(name) {
    record <- output_records[[name]]
    kind <- as.character(definitions[[name]]$kind)[1]
    list(name = name, allocated_id = as.character(record$allocated_id)[1],
      kind = kind, grant_identity = .wb_operation_pack_v3_unscoped_identity(
        record$descriptor$grant_identity),
      replay_policy = as.character(operation$replay_equivalence[[name]])[1],
      expected_cell_order_identity_if_cell_indexed = if (identical(kind,
        "space")) linkage$fitted_cell_order_identity else NULL)
  })
  model_name <- as.character(output$name)[1]
  model_record <- output_records[[model_name]]
  closure <- .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.matrix_model_sibling_closure.v1", list(
      model_output = model_name,
      model_grant_identity = .wb_operation_pack_v3_unscoped_identity(
        model_record$descriptor$grant_identity),
      model_source_linkage_identity = .wb_operation_pack_v3_unscoped_identity(
        linkage$linkage_identity),
      promotion_group = as.character(output$promotion_group)[1],
      siblings = lapply(siblings, function(x) x[c("name", "grant_identity",
        "replay_policy")])))
  grant <- list(schema =
      "scworkbench.operation_pack.contained_matrix_model_sibling_write_grant.v1",
    output = model_name, engine = linkage$engine, model_type = linkage$model_type,
    primary_path = as.character(policy$primary_path)[1],
    relative_root = paste0("outputs/", model_name, "/model_tree"),
    source_matrix = if (!derived) list(input_name = source_name,
      input_descriptor_identity = linkage$source_matrix_descriptor_identity,
      content_identity = source_record$content_identity,
      cell_order_identity = linkage$fitted_cell_order_identity,
      feature_order_identity = linkage$feature_order_identity,
      dimensions = unname(as.list(as.integer(source$dimensions)))),
    model_source_linkage = linkage,
    paired_space_output = if (non_embedding) NULL else list(name = as.character(
      policy$paired_space_output)[1],
      allocated_id = as.character(paired$allocated_id)[1],
      expected_dimensions = list(as.integer(length(cells)), latent_count),
      expected_cell_order_identity = linkage$fitted_cell_order_identity),
    required_sibling_terminals = siblings,
    model_sibling_closure_identity = closure,
    limits = list(maximum_file_count = as.integer(policy$maximum_file_count),
      maximum_total_bytes = as.integer(policy$maximum_total_bytes)))
  if (non_embedding) grant$operational_model_id <- model_id
  grant$write_grant_identity <- .wb_operation_pack_v2_identity_scoped(
    grant$schema, "grant excluding write_grant_identity", grant)
  grant
}
