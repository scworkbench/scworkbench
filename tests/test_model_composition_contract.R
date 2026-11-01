# Generic model authority and lifecycle conformance. Scientific transformations
# live in the existing fixture owner and use only its issued public handles.
.model_composition_fixture <- function(bundle_cells = NULL) {
  registry <- .wb_operation_pack_registry
  image <- list(packs = registry$packs, operations = registry$operations)
  oldlibs <- .libPaths(); lib <- tempfile("model-composition-pack-")
  dir.create(lib); log <- tempfile(fileext = ".log")
  status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
    paste0("--library=", shQuote(lib)),
    shQuote(normalizePath("tests/fixtures/operation-pack-v3-phase5"))),
    stdout = log, stderr = log)
  if (status != 0L) stop(paste(readLines(log), collapse = "\n"))
  .libPaths(c(lib, oldlibs)); wb_operation_pack_load("scwbV3Phase5", lib.loc = lib)
  b <- wb_init_bundle(tempfile("model-composition-bundle-"))
  cells <- c("c4", "c1", "c6", "c2", "c5", "c3")
  values <- matrix(as.double(1:18), 6L,
    dimnames = list(cells, c("PC3", "PC1", "PC2")))
  wb_define_cells(b, bundle_cells %||% cells); wb_add_space(b, "pca", values)
  wb_add_space(b, "foreign_source", values)
  sessions <- list(); track <- function(result) {
    sessions[[length(sessions) + 1L]] <<- result$session; result
  }
  args <- function(model, gain = .5, offset = -.25, attack = "none",
      source = "pca") list(source = wb_prim_space(source), model = model,
    dims = c(3L, 1L), gain = gain, offset = offset, attack = attack,
    cell_set = "all", min_cells = 1L)
  list(b = b, cells = cells, values = values, library = lib, args = args,
    track = track,
    seed = function() track(wb_session_run_op(wb_session_new(), b,
      "scwbv3phase5::fit_numeric_model", inputs = list(
        source = wb_prim_space("pca"), dims = c(3L, 1L),
        cell_set = "all", min_cells = 1L))),
    transform = function(model, session = wb_session_new(), gain = .5,
        offset = -.25, attack = "none", source = "pca")
      track(wb_session_run_op(session, b,
        "scwbv3phase5::transform_numeric_model",
        inputs = args(model, gain, offset, attack, source))),
    close = function() {
      for (s in sessions) try(invisible(wb_session_discard(s)), silent = TRUE)
      try(wb_close_bundle(b), silent = TRUE); unlink(b$dir, recursive = TRUE)
      registry$packs <- image$packs; registry$operations <- image$operations
      if ("scwbV3Phase5" %in% loadedNamespaces())
        try(unloadNamespace("scwbV3Phase5"), silent = TRUE)
      .libPaths(oldlibs); unlink(lib, recursive = TRUE)
    })
}

.model_composition_record <- function(name, value) {
  root <- getOption("scworkbench.model_composition_evidence", NULL)
  if (!is.null(root)) {
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    saveRDS(value, file.path(root, paste0(name, ".rds")), version = 3L)
    plain <- function(x) if (is.data.frame(x)) x else
      if (is.list(x)) lapply(x, plain) else x
    jsonlite::write_json(plain(value), file.path(root, paste0(name, ".json")),
      pretty = TRUE, auto_unbox = TRUE, null = "null")
  }
  invisible(value)
}

.model_composition_state <- function(bundle, model) {
  root <- model$model_tree_root
  if (!grepl("^(/|[A-Za-z]:)", root)) root <- file.path(bundle$dir, root)
  read <- function(p) readBin(file.path(root, p), "raw",
    n = file.info(file.path(root, p))$size)
  bytes <- read(model$model_primary_path)
  format <- strsplit(rawToChar(read("support/format.txt")), "\n", fixed = TRUE)[[1L]]
  list(coefficients = readBin(bytes, "double", n = length(bytes) / 8L,
      size = 8L, endian = "little"), format = format,
    engine = model$engine, model_type = model$model_type,
    model_space_id = model$model_space_id, in_space_id = model$in_space_id,
    linkage = model$model_source_linkage %||% model$model_linkage,
    tree = model$model_tree_manifest,
    payload_identity = model$model_payload_manifest_identity,
    file_hashes = setNames(vapply(model$model_tree_manifest$entries,
      function(entry) digest::digest(read(entry$path), algo = "sha256",
        serialize = FALSE), character(1)),
      vapply(model$model_tree_manifest$entries, `[[`, character(1), "path")))
}

.model_composition_error <- function(code) {
  error <- tryCatch({force(code); NULL}, error = identity)
  stopifnot(inherits(error, "error"))
  list(code = error$code, message = conditionMessage(error), class = class(error))
}

.model_composition_old_records <- function(b) {
  files <- list.files(file.path(b$dir, "operation_pack_v2"),
    pattern = "^(request|receipt)[.]json$", recursive = TRUE, full.names = TRUE)
  list(runs = DBI::dbReadTable(b$con, "prov_runs"),
    outputs = DBI::dbReadTable(b$con, "prov_run_outputs"),
    headers = setNames(vapply(files, function(p) digest::digest(file = p,
      algo = "sha256"), character(1)), substring(files, nchar(b$dir) + 2L)))
}

.model_composition_assert_old_records <- function(b, old) {
  rows <- function(table, original, fields) {
    key <- function(x) do.call(paste, c(x[fields], sep = "\034"))
    now <- DBI::dbReadTable(b$con, table)
    now <- now[match(key(original), key(now)), , drop = FALSE]
    rownames(now) <- rownames(original) <- NULL
    stopifnot(identical(now, original))
  }
  rows("prov_runs", old$runs, c("snapshot_id", "run_id"))
  rows("prov_run_outputs", old$outputs, c("snapshot_id", "run_id", "output_name"))
  stopifnot(identical(unname(old$headers), unname(vapply(
    file.path(b$dir, names(old$headers)), function(p)
      digest::digest(file = p, algo = "sha256"), character(1)))))
  invisible(TRUE)
}

test_model_composition_lifecycle_contract <- function() {
  f <- .model_composition_fixture(); on.exit(f$close(), add = TRUE); b <- f$b
  seed <- f$seed(); seed_state <- .model_composition_state(
    seed$session$staging_bundle, seed$run$outputs$model)
  stopifnot(identical(seed_state$coefficients, c(1.5, 1.9375, .4375)),
    identical(seed_state$format, c("scwb.fixture.affine.v1", "little-endian-f64",
      "0", "PC2", "PC3")), identical(seed_state$in_space_id, "pca"))
  rejected <- list()
  for (attack in c("partial_tree", "omit_finish", "foreign_entry",
      "foreign_model_source", "unauthenticated_read")) {
    result <- wb_operation_pack_sdk_run(b,
      "scwbv3phase5::transform_numeric_model",
      f$args(wb_ref_run(seed$run$run_id, "model"), attack = attack),
      session = seed$session)
    stopifnot(!result$ok, result$unchanged, result$staging_unchanged)
    rejected[[attack]] <- list(code = result$error$code,
      message = conditionMessage(result$error), unchanged = TRUE)
  }
  for (fault in c("after_first_terminal", "before_publication", "published")) {
    result <- wb_operation_pack_sdk_run(b,
      "scwbv3phase5::transform_numeric_model",
      f$args(wb_ref_run(seed$run$run_id, "model")), fault = fault,
      session = seed$session)
    stopifnot(!result$ok, result$unchanged, result$staging_unchanged)
    rejected[[fault]] <- list(code = result$error$code,
      message = conditionMessage(result$error), unchanged = TRUE)
  }
  one <- f$transform(wb_ref_run(seed$run$run_id, "model"), seed$session)
  two <- f$transform(wb_ref_run(one$run$run_id, "model"), one$session,
    gain = -1, offset = 2)
  stopifnot(identical(as.numeric(seed$run$outputs$embedding$value),
      c(27.125, 29.5, 31.875, 34.25, 36.625, 39)),
    identical(as.numeric(one$run$outputs$embedding$value),
      c(14.0625, 15.25, 16.4375, 17.625, 18.8125, 20)),
    identical(as.numeric(two$run$outputs$embedding$value),
      c(-9.5625, -10.75, -11.9375, -13.125, -14.3125, -15.5)),
    identical(seed_state, .model_composition_state(two$session$staging_bundle,
      seed$run$outputs$model)))
  dag <- wb_session_dag(two$session)
  states <- list(seed_state,
    .model_composition_state(two$session$staging_bundle, one$run$outputs$model),
    .model_composition_state(two$session$staging_bundle, two$run$outputs$model))
  selectors <- do.call(c, lapply(c(seed$run$run_id, one$run$run_id,
    two$run$run_id), function(id) lapply(c("model", "embedding"),
      function(output) wb_ref_run(id, output))))
  for (pair in list(c(seed$run$run_id, one$run$run_id),
      c(one$run$run_id, two$run$run_id))) stopifnot(any(
    dag$edges$from == paste0("run:", pair[[1L]]) &
      dag$edges$to == paste0("run:", pair[[2L]]) &
      dag$edges$edge_type == "input_run_ref" & dag$edges$label == "model"))
  before <- wb_operation_pack_sdk_state(b)
  staged <- wb_operation_pack_sdk_state(two$session$staging_bundle)
  hook <- options(scworkbench.promotion_transaction_test_hook = function(event, ...) {
    if (event == "after_payload_move_before_database_commit")
      stop("MODEL_COMPOSITION_PROMOTION_FAULT")
  })
  on.exit(options(hook), add = TRUE)
  promotion_fault <- .model_composition_error(wb_session_promote_current(
    b, two$session, outputs = selectors)); options(hook)
  stopifnot(grepl("MODEL_COMPOSITION_PROMOTION_FAULT", promotion_fault$message),
    identical(before, wb_operation_pack_sdk_state(b)),
    identical(staged, wb_operation_pack_sdk_state(two$session$staging_bundle)))
  promoted <- wb_session_promote_current(b, two$session, outputs = selectors)
  id <- promoted$promoted$artifact_id[promoted$promoted$output == "model" &
    promoted$promoted$run_id == two$run$run_id][[1L]]
  invisible(wb_session_discard(two$session))
  old <- .model_composition_old_records(b)
  retained <- wb_art_load(b, id, expected_kind = "model_ref")
  retained_state <- .model_composition_state(b, retained)
  stopifnot(identical(retained_state$coefficients, c(3.25, -.96875, -.21875)))
  missing <- retained; missing$model_linkage <- missing$model_source_linkage <- NULL
  missing_link <- .model_composition_error(f$transform(missing))
  outside <- tempfile("foreign-contained-model-")
  on.exit(unlink(outside, recursive = TRUE), add = TRUE)
  fs::dir_copy(retained$model_tree_root, outside)
  foreign <- retained; foreign$model_tree_root <- foreign$model_path <- outside
  foreign_tree <- .model_composition_error(f$transform(foreign))
  foreign_source <- .model_composition_error(f$transform(
    wb_ref_artifact(id, "model"), source = "foreign_source"))
  fresh <- f$transform(wb_ref_artifact(id, "model"), gain = 2, offset = .5)
  stopifnot(identical(as.numeric(fresh$run$outputs$embedding$value),
      c(-21.875, -24.25, -26.625, -29, -31.375, -33.75)),
    identical(retained_state, .model_composition_state(b,
      wb_art_load(b, id, expected_kind = "model_ref"))))
  states[[4L]] <- .model_composition_state(fresh$session$staging_bundle,
    fresh$run$outputs$model)
  fresh_promoted <- wb_session_promote_current(b, fresh$session,
    outputs = c("model", "embedding"))
  invisible(wb_session_discard(fresh$session))
  .model_composition_assert_old_records(b, old)
  all_runs <- list(seed = seed$run, one = one$run, two = two$run, fresh = fresh$run)
  outputs <- rbind(promoted$promoted[, c("run_id", "output", "artifact_id")],
    fresh_promoted$promoted[, c("run_id", "output", "artifact_id")])
  names(outputs)[names(outputs) == "output"] <- "output_name"
  expected <- list(cells = f$cells, values = f$values, outputs = outputs,
    runs = all_runs, model_metadata = states,
    states = list(c(1.5, 1.9375, .4375),
      c(1.25, .96875, .21875), c(3.25, -.96875, -.21875),
      c(3.75, -1.9375, -.4375)), predictions = list(
      c(27.125, 29.5, 31.875, 34.25, 36.625, 39),
      c(14.0625, 15.25, 16.4375, 17.625, 18.8125, 20),
      c(-9.5625, -10.75, -11.9375, -13.125, -14.3125, -15.5),
      c(-21.875, -24.25, -26.625, -29, -31.375, -33.75)))
  .model_composition_record("lifecycle", list(runs = all_runs, staged_dag = dag,
    durable_dag = wb_prov_bundle_dag(b, include_superseded = TRUE),
    seed_state = seed_state, retained_state = retained_state, rejected = rejected,
    promotion_fault = promotion_fault, missing_link = missing_link,
    foreign_tree = foreign_tree, foreign_source = foreign_source,
    old_records_unchanged = TRUE))
  root <- getOption("scworkbench.model_composition_evidence", tempfile("model-recipient-"))
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  destination <- file.path(root, "recipient"); dir.create(destination)
  stopifnot(wb_finalize_recipient_bundle(b)$ready); wb_close_bundle(b)
  fs::dir_copy(b$dir, file.path(destination, "bundle"))
  saveRDS(expected, file.path(destination, "expected.rds"), version = 3L)
  libs <- setdiff(.libPaths(), f$library)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla",
    shQuote(normalizePath("tests/fixtures/model_composition_recipient.R")),
    shQuote(destination)), env = paste0("R_LIBS=",
      shQuote(paste(libs, collapse = .Platform$path.sep))),
    stdout = file.path(destination, "recipient.log"),
    stderr = file.path(destination, "recipient.log"))
  if (status != 0L) stop(paste(readLines(file.path(destination, "recipient.log")),
    collapse = "\n"))
  report <- jsonlite::read_json(file.path(destination, "recipient.json"))
  stopifnot(report$ok, report$values_metadata_source_DAG_exact,
    report$pack_unavailable, report$readonly_fingerprint_unchanged)
  TRUE
}

test_model_composition_old_owner_contract <- function() {
  f <- .model_composition_fixture(); on.exit(f$close(), add = TRUE)
  old <- jsonlite::read_json(system.file("scworkbench", "old-contract-identities.json",
    package = "scwbV3Phase5"))
  now <- wb_operation_pack_inspect("scwbv3phase5")
  ids <- old$operation_definition_identities
  stopifnot(length(ids) == 11L,
    identical(now$identity$operation_definition_identities[names(ids)], ids))
  for (name in names(old$callback_AST_regression_sha256)) {
    fn <- get(name, asNamespace("scwbV3Phase5"))
    stopifnot(identical(digest::digest(list(body = body(fn), formals = formals(fn)),
      algo = "sha256", serialize = TRUE), old$callback_AST_regression_sha256[[name]]))
  }
  fit <- wb_session_run_op(wb_session_new(), f$b,
    "scwbv3phase5::fit_sibling_model", inputs = list(source = "pca",
      dims = c(1L, 2L), cell_set = "all", min_cells = 1L))
  f$track(fit)
  read <- wb_session_run_op(fit$session, f$b,
    "scwbv3phase5::consume_self_linked_model", inputs = list(
      model = wb_ref_run(fit$run$run_id, "model"), cell_set = "all", min_cells = 1L))
  f$track(read); stopifnot(identical(read$run$outputs$summary$table$byte_count, 25L))
  .model_composition_record("old_owner", list(old_methods = 11L,
    definition_identities_exact = TRUE, callback_bodies_formals_exact = TRUE,
    unchanged_old_fit_and_staged_read = TRUE))
  TRUE
}

test_model_composition_retained_link_authority_contract <- function() {
  f <- .model_composition_fixture(); on.exit(f$close(), add = TRUE); b <- f$b
  seed <- f$seed()
  promoted <- wb_session_promote_current(b, seed$session, outputs = "model")
  id <- promoted$promoted$artifact_id[promoted$promoted$output == "model"][[1L]]
  invisible(wb_session_discard(seed$session))
  original <- .model_composition_state(b,
    wb_art_load(b, id, expected_kind = "model_ref"))
  old <- .model_composition_old_records(b)
  row <- DBI::dbGetQuery(b$con, "SELECT rowid,* FROM prov_run_outputs WHERE artifact_id=?",
    params = list(id)); stopifnot(nrow(row) == 1L)
  snapshot <- row$snapshot_id[[1L]]; run_id <- row$run_id[[1L]]
  source <- wb_ref_artifact(id, "model")
  candidate <- f$transform(source)
  sibling <- DBI::dbGetQuery(b$con, paste0("SELECT artifact_id FROM prov_run_outputs ",
    "WHERE snapshot_id=? AND run_id=? AND output_name='embedding'"),
    params = list(snapshot, run_id))$artifact_id[[1L]]
  other <- DBI::dbGetQuery(b$con,
    "SELECT snapshot_id FROM prov_heads WHERE snapshot_id<>? ORDER BY snapshot_id",
    params = list(snapshot))$snapshot_id[[1L]]
  update_output <- function(field, value, output = "model") {
    stopifnot(field %in% c("artifact_id", "primitive_kind", "verification_status",
      "content_sha256", "content_identity_scheme"))
    DBI::dbExecute(b$con, paste0("UPDATE prov_run_outputs SET ", field,
      "=? WHERE snapshot_id=? AND run_id=? AND output_name=?"),
      params = list(value, snapshot, run_id, output))
  }
  cases <- list(
    missing = list(function() DBI::dbExecute(b$con,
      "DELETE FROM prov_run_outputs WHERE artifact_id=?", params = list(id)),
      function() DBI::dbAppendTable(b$con, "prov_run_outputs", row)),
    wrong_snapshot = list(function() DBI::dbExecute(b$con,
      "UPDATE artifacts SET provenance_snapshot_id=? WHERE artifact_id=?",
      params = list(other, id)), function() DBI::dbExecute(b$con,
      "UPDATE artifacts SET provenance_snapshot_id=? WHERE artifact_id=?",
      params = list(snapshot, id))),
    ambiguous = list(function() update_output("artifact_id", id, "embedding"),
      function() update_output("artifact_id", sibling, "embedding")),
    wrong_kind = list(function() update_output("primitive_kind", "obs_table"),
      function() update_output("primitive_kind", row$primitive_kind[[1L]])),
    unverified = list(function() update_output("verification_status", "structural_only"),
      function() update_output("verification_status", row$verification_status[[1L]])))
  results <- list()
  for (name in names(cases)) {
    baseline <- wb_operation_pack_sdk_state(b)
    stage <- wb_operation_pack_sdk_state(candidate$session$staging_bundle)
    cases[[name]][[1L]](); fault_state <- wb_operation_pack_sdk_state(b)
    failure <- .model_composition_error(f$transform(source, candidate$session))
    stopifnot(identical(failure$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"),
      identical(fault_state, wb_operation_pack_sdk_state(b)),
      identical(stage, wb_operation_pack_sdk_state(candidate$session$staging_bundle)))
    cases[[name]][[2L]]()
    .model_composition_record(paste0("restored_state_", name), list(
      before = baseline, after = wb_operation_pack_sdk_state(b)))
    stopifnot(identical(baseline, wb_operation_pack_sdk_state(b)))
    candidate <- f$transform(source, candidate$session)
    stopifnot(identical(as.numeric(candidate$run$outputs$embedding$value),
      c(14.0625, 15.25, 16.4375, 17.625, 18.8125, 20)))
    results[[name]] <- list(failure = failure, durable_and_staging_unchanged = TRUE,
      original_source_restored_exactly = TRUE, same_session_retry = TRUE)
  }
  identity_cases <- list(
    wrong_sha256 = list(field = "content_sha256", value = paste(rep("0", 64L), collapse = "")),
    wrong_scheme = list(field = "content_identity_scheme",
      value = unname(.wb_content_identity_schemes()[["raw_file"]])),
    NULL_sha256 = list(field = "content_sha256", value = NA_character_),
    NULL_scheme = list(field = "content_identity_scheme", value = NA_character_))
  identity_results <- list()
  for (name in names(identity_cases)) {
    baseline <- wb_operation_pack_sdk_state(b)
    stage <- wb_operation_pack_sdk_state(candidate$session$staging_bundle)
    fresh_session <- wb_session_new()
    sessions <- list(fresh = fresh_session, existing_overlay = candidate$session)
    case <- identity_cases[[name]]
    stopifnot(!identical(case$value, row[[case$field]][[1L]]))
    update_output(case$field, case$value)
    fault_state <- wb_operation_pack_sdk_state(b)
    rejected <- list()
    for (scope in names(sessions)) {
      events <- character()
      saved <- options(scworkbench.operation_pack_v2_test_hook = function(event, ...)
        events <<- c(events, event))
      on.exit(options(saved), add = TRUE)
      failure <- .model_composition_error(f$transform(source, sessions[[scope]]))
      options(saved)
      stopifnot(identical(failure$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"),
        !any(events %in% c("staged", "before_dispatch", "receipt_received")),
        identical(fault_state, wb_operation_pack_sdk_state(b)),
        identical(stage, wb_operation_pack_sdk_state(candidate$session$staging_bundle)))
      rejected[[scope]] <- list(failure = failure, observed_events = events,
        before_callback_and_writer_adapters = TRUE,
        durable_and_existing_stage_unchanged = TRUE)
    }
    update_output("content_sha256", row$content_sha256[[1L]])
    update_output("content_identity_scheme", row$content_identity_scheme[[1L]])
    restored <- DBI::dbGetQuery(b$con,
      "SELECT rowid,* FROM prov_run_outputs WHERE artifact_id=?", params = list(id))
    stopifnot(identical(row, restored), identical(baseline, wb_operation_pack_sdk_state(b)))
    for (scope in names(sessions)) {
      retry <- f$transform(source, sessions[[scope]])
      stopifnot(nzchar(sessions[[scope]]$session_id),
        identical(retry$session$session_id, sessions[[scope]]$session_id),
        identical(as.numeric(retry$run$outputs$embedding$value),
          c(14.0625, 15.25, 16.4375, 17.625, 18.8125, 20)),
        identical(.model_composition_state(retry$session$staging_bundle,
          retry$run$outputs$model)$coefficients, c(1.25, .96875, .21875)),
        identical(original, .model_composition_state(b,
          wb_art_load(b, id, expected_kind = "model_ref"))))
      rejected[[scope]]$same_session_restored_retry_exact <- TRUE
      if (scope == "existing_overlay") candidate <- retry else
        invisible(wb_session_discard(retry$session))
    }
    identity_results[[name]] <- list(field = case$field, fault_value = case$value,
      scopes = rejected, exact_original_row_and_rowid_restored = TRUE,
      original_model_bytes_metadata_exact = TRUE)
  }
  DBI::dbExecute(b$con, "DELETE FROM prov_run_outputs WHERE artifact_id=?", params = list(id))
  fresh_missing <- .model_composition_error(f$transform(source))
  DBI::dbAppendTable(b$con, "prov_run_outputs", row)
  stopifnot(identical(fresh_missing$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"))
  wb_session_promote_current(b, candidate$session, outputs = "model")
  invisible(wb_session_discard(candidate$session))
  .model_composition_assert_old_records(b, old)
  stopifnot(identical(original, .model_composition_state(b,
    wb_art_load(b, id, expected_kind = "model_ref"))))
  .model_composition_record("retained_link_authority", list(
    original_snapshot = snapshot, original_run = run_id, original_output_role = "model",
    source_artifact = id, existing_overlay = results,
    producer_content_identity_faults = identity_results, fresh_missing = fresh_missing,
    original_model_bytes_metadata_rows_headers_unchanged = TRUE))
  TRUE
}

# The fitted input order is independent of the default registered getter order.
# Use the same scientific fixture callbacks; only generic authority varies here.
test_model_composition_selected_axis_contract <- function() {
  canonical <- rev(c("c4", "c1", "c6", "c2", "c5", "c3"))
  cases <- list(
    all_123 = list(cells = rev(canonical), dims = 1:3,
      beta = c(.4375, 1.1875, 1.9375), predictions = list(
        c(35.4375, 39, 42.5625, 46.125, 49.6875, 53.25),
        c(18.21875, 20, 21.78125, 23.5625, 25.34375, 27.125),
        c(-13.71875, -15.5, -17.28125, -19.0625, -20.84375, -22.625),
        c(-30.1875, -33.75, -37.3125, -40.875, -44.4375, -48))),
    all_312 = list(cells = rev(canonical), dims = c(3L, 1L, 2L),
      beta = c(1.9375, .4375, 1.1875), predictions = list(
        c(35.4375, 39, 42.5625, 46.125, 49.6875, 53.25),
        c(18.21875, 20, 21.78125, 23.5625, 25.34375, 27.125),
        c(-13.71875, -15.5, -17.28125, -19.0625, -20.84375, -22.625),
        c(-30.1875, -33.75, -37.3125, -40.875, -44.4375, -48))),
    subset_312 = list(cells = c("c5", "c1", "c4", "c2"),
      dims = c(3L, 1L, 2L), beta = c(1.875, .375, 1.125),
      predictions = list(c(47.625, 37.5, 34.125, 44.25),
        c(24.3125, 19.25, 17.5625, 22.625),
        c(-19.8125, -14.75, -13.0625, -18.125),
        c(-42.375, -32.25, -28.875, -39))))
  root <- getOption("scworkbench.model_composition_evidence", tempfile("model-axis-"))
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  run_case <- function(case, name) {
    f <- .model_composition_fixture(canonical); on.exit(f$close(), add = TRUE)
    b <- f$b; before <- wb_space(b, "pca")
    attr(before, "scworkbench_payload_read") <- NULL
    stopifnot(identical(rownames(before), canonical))
    args <- function(model = NULL, gain = .5, offset = -.25,
        cells = case$cells, dims = case$dims, source = "pca") {
      x <- list(source = wb_prim_space(source), dims = dims,
        cell_ids = cells, min_cells = 1L)
      if (!is.null(model)) x <- c(x, list(model = model, gain = gain, offset = offset))
      x
    }
    run <- function(session, model = NULL, ...) f$track(wb_session_run_op(
      session, b, if (is.null(model)) "scwbv3phase5::fit_numeric_model" else
        "scwbv3phase5::transform_numeric_model", inputs = args(model, ...)))
    seed <- run(wb_session_new()); seed_model <- .model_composition_state(
      seed$session$staging_bundle, seed$run$outputs$model)
    ref <- wb_ref_run(seed$run$run_id, "model")
    inspect <- function(session, model, cells = case$cells, source = "pca") f$track(
      wb_session_run_op(session, b, "scwbv3phase5::inspect_numeric_model",
        inputs = list(coordinates = wb_prim_space(source), model = model,
          cell_ids = cells, min_cells = 1L)))
    read_only_definition <- .wb_operation_pack_registry$operations[[
      "scwbv3phase5::inspect_numeric_model"]]$definition$v3_definition
    stopifnot(!any(vapply(read_only_definition$outputs,
      function(x) identical(x$kind, "model_ref") ||
        !is.null(x$contained_model_sibling_closure_policy), logical(1))))
    read_only_staged <- inspect(seed$session, ref)
    stopifnot(identical(read_only_staged$run$outputs$summary$table$value,
      c(1.5, case$beta)), identical(
        read_only_staged$run$outputs$summary$table$coefficient,
        c("intercept", colnames(f$values)[case$dims])))
    seed$session <- read_only_staged$session
    durable <- wb_operation_pack_sdk_state(b)
    staged <- wb_operation_pack_sdk_state(seed$session$staging_bundle)
    rejections <- list()
    for (fault in c("cell_order", "missing_cell", "dimension_order", "source_id")) {
      events <- character()
      hook <- options(scworkbench.operation_pack_v2_test_hook = function(event, ...)
        events <<- c(events, event))
      error <- tryCatch(.model_composition_error(switch(fault,
        cell_order = run(seed$session, ref, cells = rev(case$cells)),
        missing_cell = run(seed$session, ref, cells = case$cells[-1L]),
        dimension_order = run(seed$session, ref, dims = rev(case$dims)),
        source_id = run(seed$session, ref, source = "foreign_source"))),
        finally = options(hook))
      stopifnot(identical(error$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"),
        !any(events %in% c("staged", "before_dispatch", "receipt_received")),
        identical(durable, wb_operation_pack_sdk_state(b)),
        identical(staged, wb_operation_pack_sdk_state(seed$session$staging_bundle)))
      rejections[[fault]] <- list(error = error, events = events,
        before_callback_writer = TRUE, state_unchanged = TRUE)
    }
    read_only_wrong_order <- .model_composition_error(
      inspect(seed$session, ref, cells = rev(case$cells)))
    stopifnot(identical(read_only_wrong_order$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"),
      identical(durable, wb_operation_pack_sdk_state(b)),
      identical(staged, wb_operation_pack_sdk_state(seed$session$staging_bundle)))
    rejections$read_only_cell_order <- read_only_wrong_order
    read_only_wrong_source <- .model_composition_error(
      inspect(seed$session, ref, source = "foreign_source"))
    stopifnot(identical(read_only_wrong_source$code, "PYBENCH_INPUT_IDENTITY_MISMATCH"),
      identical(durable, wb_operation_pack_sdk_state(b)),
      identical(staged, wb_operation_pack_sdk_state(seed$session$staging_bundle)))
    rejections$read_only_same_shape_foreign_source <- read_only_wrong_source
    # Mutate actual registered source bytes, then restore their exact original
    # bytes. Do not generate a new source certificate or rewrite any old proof.
    row <- DBI::dbGetQuery(b$con, "SELECT path FROM space_payloads WHERE space_id='pca';")
    path <- file.path(b$dir, row$path[[1L]])
    original <- readBin(path, "raw", n = file.info(path)$size)
    for (fault in c("coordinates", "cell_ids", "dim_labels")) {
      if (fault == "coordinates") rhdf5::h5write(999, path, fault,
        index = list(1L, 1L)) else if (fault == "cell_ids")
          rhdf5::h5write(c("c1", "c4"), path, fault, index = list(1:2)) else
          rhdf5::h5write(c("PC1", "PC3"), path, fault, index = list(1:2))
      fault_durable <- wb_operation_pack_sdk_state(b)
      fault_stage <- wb_operation_pack_sdk_state(seed$session$staging_bundle)
      error <- .model_composition_error(run(seed$session, ref))
      stopifnot(identical(fault_durable, wb_operation_pack_sdk_state(b)),
        identical(fault_stage, wb_operation_pack_sdk_state(seed$session$staging_bundle)))
      writeBin(original, path)
      stopifnot(identical(original, readBin(path, "raw", n = file.info(path)$size)),
        identical(durable, wb_operation_pack_sdk_state(b)),
        identical(staged, wb_operation_pack_sdk_state(seed$session$staging_bundle)))
      rejections[[fault]] <- list(error = error, state_unchanged = TRUE,
        exact_original_bytes_restored = TRUE)
    }
    one <- run(seed$session, ref)
    stopifnot(identical(one$session$session_id, seed$session$session_id))
    two <- run(one$session, wb_ref_run(one$run$run_id, "model"), gain = -1, offset = 2)
    stopifnot(identical(seed_model, .model_composition_state(two$session$staging_bundle,
      seed$run$outputs$model)))
    first_runs <- list(seed$run, one$run, two$run)
    states <- lapply(first_runs, function(x) .model_composition_state(
      two$session$staging_bundle, x$outputs$model))
    selected <- do.call(c, lapply(first_runs, function(x) lapply(c("model", "embedding"),
      function(output) wb_ref_run(x$run_id, output))))
    promoted <- wb_session_promote_current(b, two$session, outputs = selected)
    invisible(wb_session_discard(two$session))
    id <- promoted$promoted$artifact_id[promoted$promoted$run_id == two$run$run_id &
      promoted$promoted$output == "model"][[1L]]
    old <- .model_composition_old_records(b)
    read_only_retained <- inspect(wb_session_new(), wb_ref_artifact(id, "model"))
    stopifnot(identical(read_only_retained$run$outputs$summary$table$value,
      c(3.25, -case$beta / 2)))
    fresh <- run(read_only_retained$session, wb_ref_artifact(id, "model"),
      gain = 2, offset = .5)
    states[[4L]] <- .model_composition_state(fresh$session$staging_bundle,
      fresh$run$outputs$model)
    runs <- c(first_runs, list(fresh$run))
    coefficients <- list(c(1.5, case$beta), c(1.25, case$beta / 2),
      c(3.25, -case$beta / 2), c(3.75, -case$beta))
    labels <- colnames(f$values)[case$dims]
    for (i in seq_along(runs)) stopifnot(
      identical(runs[[i]]$outputs$embedding$cell_id, case$cells),
      identical(as.numeric(runs[[i]]$outputs$embedding$value), case$predictions[[i]]),
      identical(states[[i]]$coefficients, coefficients[[i]]),
      identical(states[[i]]$format[-(1:3)], labels))
    retained <- wb_session_promote_current(b, fresh$session, outputs = c("model", "embedding"))
    invisible(wb_session_discard(fresh$session)); .model_composition_assert_old_records(b, old)
    after <- wb_space(b, "pca"); attr(after, "scworkbench_payload_read") <- NULL
    stopifnot(identical(before, after))
    outputs <- rbind(promoted$promoted[, c("run_id", "output", "artifact_id")],
      retained$promoted[, c("run_id", "output", "artifact_id")])
    names(outputs)[names(outputs) == "output"] <- "output_name"
    expected <- list(cells = case$cells, source_values = before,
      dimension_labels = labels, outputs = outputs, runs = runs,
      model_metadata = states, states = coefficients, predictions = case$predictions)
    destination <- file.path(root, paste0("recipient_", name)); dir.create(destination)
    stopifnot(wb_finalize_recipient_bundle(b)$ready); wb_close_bundle(b)
    fs::dir_copy(b$dir, file.path(destination, "bundle"))
    saveRDS(expected, file.path(destination, "expected.rds"), version = 3L)
    libs <- setdiff(.libPaths(), f$library)
    status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla",
      shQuote(normalizePath("tests/fixtures/model_composition_recipient.R")),
      shQuote(destination)), env = paste0("R_LIBS=",
        shQuote(paste(libs, collapse = .Platform$path.sep))),
      stdout = file.path(destination, "recipient.log"),
      stderr = file.path(destination, "recipient.log"))
    if (status != 0L) stop(paste(readLines(file.path(destination, "recipient.log")), collapse = "\n"))
    report <- jsonlite::read_json(file.path(destination, "recipient.json"))
    stopifnot(report$ok, report$values_metadata_source_DAG_exact,
      report$pack_unavailable, report$readonly_fingerprint_unchanged)
    list(canonical_cells = canonical, fitted_cells = case$cells,
      dimensions = case$dims, dimension_labels = labels, runs = runs,
      read_only_without_model_output = list(staged = read_only_staged$run,
        retained_fresh_session = read_only_retained$run,
        aliased_source_input = "coordinates", exact_coefficient_summaries = TRUE),
      rejections = rejections, exact_same_session_retry = TRUE,
      source_default_getter_unchanged = TRUE, prior_proofs_unchanged = TRUE,
      recipient = report)
  }
  records <- lapply(names(cases), function(name) run_case(cases[[name]], name))
  names(records) <- names(cases)
  .model_composition_record("selected_axis", records)
  TRUE
}
