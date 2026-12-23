# Storage-independent scientific identity and explicit, bounded projections.
test_rectangular_family_identity_and_selection_contract <- function() {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  keys <- c("zeta", "αλφα", "missing")
  cells <- paste0("cell_", seq_len(17L))
  values <- matrix(seq_len(length(keys) * length(cells)) / 128, length(keys))
  values[1] <- -0; values[7] <- NA_real_; values[3, ] <- NA_real_
  values[2, 2] <- 1e-300; values[2, 3] <- 1e300
  meta <- list(nested = list(empty = list(), label = "λ", values = c(-0, NA_real_, pi, 1, 1 + .Machine$double.eps)))
  old_options <- options(); on.exit(options(old_options), add = TRUE)
  root <- tempfile("rectangular-family-contract-")
  bundle <- scworkbench::wb_init_bundle(root)
  on.exit({ scworkbench::wb_close_bundle(bundle); unlink(root, recursive = TRUE) }, add = TRUE)
  scworkbench::wb_define_cells(bundle, cells)
  for (layout in c("cell_major", "key_major")) {
    primitive <- scworkbench::wb_prim_cell_vector_family(keys, cells, values,
      meta = meta, row_order = layout)
    plain <- scworkbench:::.wb_family_materialize(NULL, primitive)
    identity <- scworkbench:::.wb_prov_payload_identity(NULL, plain)
    stopifnot(identical(identity, scworkbench:::.wb_prov_payload_identity(NULL, primitive)))
    run <- scworkbench::wb_new_run("fixture_terminal",
      inputs = list(parents = character(), cell_set = "all"),
      outputs = list(pseudotime = primitive))
    session <- scworkbench::wb_session_add_run(scworkbench::wb_session_new(), run)
    promoted <- scworkbench::wb_session_promote_current(bundle, session, outputs = "pseudotime")
    id <- promoted$promoted$artifact_id[[1L]]
    stopifnot(identical(scworkbench::wb_art_load(bundle, id), plain),
      DBI::dbGetQuery(bundle$con, "SELECT COUNT(*) n FROM artifact_pseudotime;")$n == 0L)
    retained <- scworkbench:::.wb_family_artifact_reference(bundle, id)
    source_path <- attr(retained, "family_payload_file", exact = TRUE)
    clone_run <- scworkbench::wb_new_run("fixture_terminal",
      inputs = list(parents = character(), cell_set = "all"),
      outputs = list(pseudotime = retained))
    clone_session <- scworkbench::wb_session_add_run(scworkbench::wb_session_new(), clone_run)
    cloned <- scworkbench::wb_session_promote_current(bundle, clone_session, outputs = "pseudotime")
    stopifnot(file.exists(source_path), identical(scworkbench::wb_art_load(bundle, id), plain),
      identical(scworkbench::wb_art_load(bundle, cloned$promoted$artifact_id[[1L]]), plain),
      scworkbench::wb_entity_certificate(bundle, 'artifact', id)$identity$verification_status == 'content_verified')
    stage <- file.path(root, paste0("stage-", layout)); dir.create(stage)
    backed <- scworkbench:::.wb_family_write(bundle, primitive, stage, "scores")
    stopifnot(identical(identity, scworkbench:::.wb_prov_payload_identity(bundle, backed)),
      identical(plain, scworkbench:::.wb_family_materialize(bundle, backed)),
      identical(scworkbench::wb_primitive_to_table(plain), scworkbench::wb_primitive_to_table(backed)),
      identical(scworkbench::wb_primitive_to_table(plain, key = "unknown", include_context = FALSE),
        scworkbench::wb_primitive_to_table(backed, key = "unknown", include_context = FALSE)))
    repacked_path <- file.path(stage, "repacked.h5")
    rhdf5::h5createFile(repacked_path)
    rhdf5::h5createDataset(repacked_path, "values", dims = dim(values),
      chunk = c(3L, 7L), storage.mode = "double", level = 4L)
    rhdf5::h5write(values, repacked_path, "values")
    repacked <- backed
    repacked$rectangular$payload$sha256 <- scworkbench:::.wb_prov_sha256_file(repacked_path)
    # Binding paths are core-owned; the physical name is deliberately constant.
    codec_dir <- file.path(stage, "codec"); dir.create(codec_dir)
    file.rename(repacked_path, file.path(codec_dir, "values.h5"))
    repacked <- scworkbench:::.wb_family_bind_file(repacked, file.path(codec_dir, "values.h5"))
    stopifnot(identical(identity, scworkbench:::.wb_prov_payload_identity(bundle, repacked)))
    bound <- backed
    attr(bound, "family_source_axes") <- list(keys = keys, cells = cells)
    bound$cell_id <- cells[c(17, 3, 1)]; bound$rectangular$row_order <- "key_major"
    bound_owned <- scworkbench::wb_prim_cell_vector_family(keys, bound$cell_id,
      values[, c(17, 3, 1), drop = FALSE], meta = meta, row_order = "key_major")
    stopifnot(identical(scworkbench:::.wb_family_materialize(bundle, bound),
      scworkbench:::.wb_family_materialize(NULL, bound_owned)),
      identical(scworkbench:::.wb_family_hash(bundle, bound),
        scworkbench:::.wb_family_hash(NULL, bound_owned)))
    selected_keys <- keys[c(2, 1, 2)]; selected_cells <- cells[c(17, 1, 3, 1)]
    selected <- scworkbench:::.wb_family_read_block(bundle, backed, selected_keys, selected_cells)
    want <- values[c(2, 1, 2), c(17, 1, 3, 1), drop = FALSE]
    dimnames(want) <- list(selected_keys, selected_cells)
    stopifnot(identical(selected, want),
      is.na(scworkbench:::.wb_family_read_block(bundle, backed, "unmeasured", cells[1])[1]),
      all(is.na(scworkbench:::.wb_family_read_block(bundle, backed, keys[1], c(NA_character_, "absent")))),
      1 / selected[2, 2] == -Inf)
    options_before <- options(scworkbench.max_dense_materialize_mb = .0001)
    stopifnot(inherits(try(scworkbench:::.wb_family_materialize(bundle, backed), silent = TRUE), "try-error"))
    # A small selection remains lawful under the same materialization budget.
    stopifnot(length(scworkbench:::.wb_family_read_block(bundle, backed, keys[1], cells[1])) == 1L)
    options(options_before)
    extra <- primitive; extra$unsealed_field <- 42
    stopifnot(inherits(try(scworkbench:::.wb_family_validate(extra), silent = TRUE), "try-error"))
    damaged <- backed; damaged$rectangular$payload$dimensions <- c(1L, 1L)
    stopifnot(inherits(try(scworkbench:::.wb_family_validate(damaged), silent = TRUE), "try-error"))
    path <- attr(backed, "family_payload_file", exact = TRUE)
    rhdf5::h5write(42, path, "values", index = list(1L, 1L))
    stopifnot(inherits(try(scworkbench:::.wb_family_payload_file(bundle, backed, verify = TRUE), silent = TRUE), "try-error"))
  }
  for (layout in list(NA_character_, c("cell_major", "key_major"), "unknown", 1L))
    stopifnot(inherits(try(scworkbench::wb_prim_cell_vector_family(keys, cells, values,
      row_order = layout), silent = TRUE), "try-error"))
  for (invalid in c(Inf, -Inf, NaN)) {
    bad <- values; bad[1] <- invalid
    stopifnot(inherits(try(scworkbench::wb_prim_cell_vector_family(keys, cells, bad), silent = TRUE), "try-error"))
  }
  TRUE
}

# Intrinsic rectangular axes must prove the same explicit selection order as
# long tuples, including when key and cell counts differ.
test_rectangular_family_explicit_selection_retention <- function() {
  fixture_scope <- new.env()
  sys.source("tests/fixtures/terminal.R", envir = fixture_scope)
  on.exit(fixture_scope$registry$operations$fixture_terminal <- NULL, add = TRUE)
  operation <- "proof::shape"
  source <- list(distribution_identity = list(id = "source"),
    operation_definition_identities = setNames(list(list(id = "definition")), operation))
  cells <- c("c8", "c2", "c5", "c1")
  keys <- c("k3", "k1", "k2")
  inputs <- list(execution_inputs = list(resolved = list(matrix = list(kind = "matrix", matrix_id = "m"))),
    primitive_source_occurrences = list(matrix = list(kind = "matrix", entity_id = "m", content_identity = list(id = "content"))),
    user_inputs = list(matrix = "m", cell_ids = cells),
    coverage = list(per_input = list(matrix = list(coverage_mode = "cell_indexed"))), effective_n = 4L)
  ledger <- list(operation = operation, parameters = list(), source = list(
    distribution = source$distribution_identity, definition = source$operation_definition_identities[[operation]]),
    inputs = list(list(name = "matrix", kind = "matrix", matrix_id = "m", source = list(
      reference = "matrix:m", content_identity = list(id = "content"), producer_occurrence = NULL))))
  matches <- function(cell_ids, cell_keys, rectangular = FALSE, bound_inputs = inputs)
    scworkbench:::.wb_pack_call_matches(ledger, operation, list(), source, bound_inputs,
      cell_ids, cell_keys, rectangular_family = rectangular)
  stopifnot(matches(cells, keys, TRUE), !matches(rev(cells), keys, TRUE),
    !matches(cells[-1], keys, TRUE), !matches(c(cells[-1], "foreign"), keys, TRUE))
  for (cell_major in c(TRUE, FALSE)) {
    long_cells <- if (cell_major) rep(cells, each = length(keys)) else rep(cells, times = length(keys))
    long_keys <- if (cell_major) rep(keys, times = length(cells)) else rep(keys, each = length(cells))
    stopifnot(matches(long_cells, long_keys), !matches(rev(long_cells), long_keys))
  }
  # Sparse family inputs may legitimately reduce the cell axis after selecting
  # keys, but still must retain exact membership and order.
  family_inputs <- inputs
  family_inputs$execution_inputs$resolved$matrix$kind <- "cell_vector_family"
  family_inputs$primitive_source_occurrences$matrix$entity_id <- "artifact:a"
  family_ledger <- ledger
  family_ledger$inputs[[1]] <- list(name = "matrix", kind = "cell_vector_family", matrix_id = NULL,
    source = list(reference = "artifact:a", content_identity = list(id = "content"), producer_occurrence = NULL))
  ledger <- family_ledger
  stopifnot(matches(cells[c(1, 3)], keys, TRUE, family_inputs),
    !matches(cells[c(3, 1)], keys, TRUE, family_inputs),
    !matches(c("c8", "foreign"), keys, TRUE, family_inputs))

  # A single scalar input can produce a family on a sealed ordered subset.
  # Check the output name, invocation/run binding and every member's axis.
  ledger$inputs[[1]]$kind <- family_inputs$execution_inputs$resolved$matrix$kind <- "cell_vector"
  subset <- cells[c(1, 3)]
  ledger$outputs <- list(list(name = "family", kind = "cell_vector_family"))
  derived <- function(ids, keys = rep("k", length(ids)), output = "family", rectangular = FALSE)
    scworkbench:::.wb_pack_call_matches(ledger, operation, list(), source, family_inputs,
      ids, keys, rectangular_family = rectangular, output = output)
  # Publication diagnostics identify the failing companion without exposing
  # its values, keys or cell IDs.
  payload <- list(kind = "cell_vector_family", key = rep("private_key", 2L),
    cell_id = subset, value = c(12345, 67890))
  check <- function(value) scworkbench:::.wb_pack_assert_retained_table(
    list(ok = TRUE, ledger = c(ledger, list(completion = "complete")),
      retained_payloads = list(family = payload)),
    list(op_name = operation, params = list(), operation_pack = source, inputs = family_inputs),
    "family", value)
  rejected <- function(value, reason) {
    err <- tryCatch(check(value), error = identity)
    stopifnot(inherits(err, "wb_operation_pack_validation_error"),
      identical(err$code, "PRIMITIVE_OUTPUT_INVALID"),
      grepl("proof::shape$family", conditionMessage(err), fixed = TRUE),
      grepl(reason, conditionMessage(err), fixed = TRUE),
      !grepl("private_key|12345|67890|c8|c5", conditionMessage(err)))
  }
  rejected(payload, "2 distinct output cells and 4 effective input cells")
  stopifnot(!derived(subset))
  ledger$derived_family_axes <- list(family = scworkbench:::.wb_operation_pack_v3_g7_plain(
    "scworkbench.cell_order.v1", as.list(subset)))
  stopifnot(!derived(subset))
  family_inputs$derived_family_axes <- ledger$derived_family_axes
  stopifnot(isTRUE(check(payload)))
  rejected(within(payload, cell_id <- rev(cell_id)), "sealed cell order")
  rejected(within(payload, value <- rev(value)), "value field")
  stopifnot(derived(subset), !derived(subset, output = "sibling"),
    !derived(rev(subset)), !derived(cells[1:2]), !derived(cells),
    !derived(c("c8", "foreign")), !derived(rep(subset, 2)),
    derived(rep(subset, 2), rep(c("a", "b"), each = 2L)),
    !derived(c(subset, subset[1]), c("a", "a", "b")))
  stopifnot(derived(subset, keys, rectangular = TRUE),
    !derived(c(subset, subset[1]), keys, rectangular = TRUE),
    !derived(rep(subset, each = 2L), rep(c("a", "b"), 2L)),
    !derived(c(subset, rev(subset)), rep(c("a", "b"), each = 2L)))
  ledger$outputs[[1]]$kind <- "relation_family"
  stopifnot(!derived(subset))
  ledger$outputs[[1]]$kind <- "cell_vector_family"
  family_inputs$user_inputs$cell_ids <- rev(cells)
  stopifnot(!derived(subset))
  family_inputs$user_inputs$cell_ids <- NULL
  stopifnot(derived(subset), !derived(rev(subset)), !derived(cells[1:2]))
  ledger$inputs[[1]]$kind <- family_inputs$execution_inputs$resolved$matrix$kind <- "cell_vector_family"
  stopifnot(derived(subset), !derived(rev(subset)))
  family_inputs$coverage <- NULL
  stopifnot(derived(subset), !derived(rev(subset)))
  family_inputs$effective_n <- 1L
  stopifnot(!derived(subset))
  TRUE
}
