# Public execution boundary for portable target-reproduction scripts.

.wb_target_plan_assert_executable <- function(plan) {
  .wb_assert(inherits(plan, "wb_target_reproduction_plan"),
             "plan must be a wb_target_reproduction_plan")
  .wb_assert(isTRUE(plan$reproducible) && identical(as.character(plan$status), "ok"),
             "plan lacks a resolved acyclic closure: status must be ok and reproducible TRUE")
  .wb_assert(is.data.frame(plan$runs) && nrow(plan$runs) > 0L,
             "plan$runs must be a non-empty data frame")
  required_run_fields <- c(
    "run_id", "op_name", "notes", "params_json", "inputs_json",
    "symbolic_inputs_json"
  )
  .wb_assert(all(required_run_fields %in% names(plan$runs)),
             "plan$runs is missing required persisted replay fields")
  run_order <- as.character(plan$run_order %||% character())
  .wb_assert(length(run_order) > 0L && !anyNA(run_order) &&
               all(nzchar(run_order)) && !anyDuplicated(run_order),
             "plan$run_order must contain unique non-empty run IDs")
  .wb_assert(identical(run_order, as.character(plan$runs$run_id)),
             "plan$runs must be in the exact declared topological run order")
  .wb_assert(all(vapply(as.character(plan$runs$op_name), function(op) {
    !inherits(try(.wb_get_op(op), silent = TRUE), "try-error")
  }, logical(1))), "plan contains an unavailable operation")
  .wb_assert(is.list(plan$target) &&
               as.character(plan$target$producing_run_id %||% "")[1] %in% run_order,
             "plan target producer is absent from run_order")

  required_frames <- list(
    boundary_prerequisites = c(
      "run_id", "entity_kind", "entity_id", "binding_name", "content_hash"
    ),
    terminal_outputs = c(
      "run_id", "output_name", "primitive_kind", "content_sha256",
      "content_identity_scheme", "replay_equivalence_policy",
      "replay_equivalence_reference"
    ),
    promotion_outputs = c("run_id", "output_name"),
    durable_outputs = c("run_id", "entity_kind", "entity_id"),
    artifact_sources = c("artifact_id", "run_id", "output_name"),
    registry_requests = c(
      "run_id", "output_name", "request_kind", "family_sha256",
      "family_json"
    )
  )
  for (name in names(required_frames)) {
    value <- plan[[name]] %||% data.frame()
    .wb_assert(is.data.frame(value) && all(required_frames[[name]] %in% names(value)),
               paste0("plan$", name, " is missing required fields"))
  }
  .wb_assert(nrow(plan$promotion_outputs) > 0L,
             "plan has no promotable terminal outputs")
  terminal_keys <- paste(
    plan$terminal_outputs$run_id, plan$terminal_outputs$output_name, sep = "\r"
  )
  promotion_keys <- paste(
    plan$promotion_outputs$run_id, plan$promotion_outputs$output_name, sep = "\r"
  )
  .wb_assert(all(promotion_keys %in% terminal_keys),
             "plan promotion outputs must be terminal outputs")
  policies <- as.character(plan$terminal_outputs$replay_equivalence_policy)
  .wb_assert(all(policies %in% .wb_replay_equivalence_policies()) &&
               !any(policies == "not_comparable"),
             "all terminal outputs require a supported replay-equivalence policy")
  invisible(plan)
}

.wb_target_path_has_write_mode <- function(path) {
  info <- file.info(path)
  isTRUE(!is.na(info$mode[1])) && bitwAnd(as.integer(info$mode[1]), 146L) != 0L
}

.wb_target_boundary_identity <- function(bundle, kind, id) {
  if (identical(kind, "cell_set")) {
    return(.wb_cell_set_membership_identity(wb_cells(bundle, cell_set = id)))
  }
  if (identical(kind, "matrix")) {
    return(.wb_prov_payload_identity(bundle, wb_prim_matrix(id)))
  }
  if (identical(kind, "space")) {
    return(.wb_prov_payload_identity(bundle, wb_prim_space(id)))
  }
  if (identical(kind, "artifact")) {
    return(.wb_prov_payload_identity(bundle, wb_art_load(bundle, id)))
  }
  if (identical(kind, "model_ref")) {
    parts <- strsplit(id, "|", fixed = TRUE)[[1L]]
    .wb_assert(length(parts) >= 3L,
               paste0("Missing immutable boundary model_ref:", id))
    return(.wb_prov_payload_identity(
      bundle, wb_prim_model_ref(parts[2L], parts[3L], engine = parts[1L])
    ))
  }
  stop("Unsupported immutable boundary kind: ", kind, call. = FALSE)
}

.wb_target_preflight_execution_bundle <- function(plan, execution_bundle_dir) {
  destination <- as.character(execution_bundle_dir %||% "")[1]
  .wb_assert(nzchar(destination) &&
               !identical(destination, "<WRITABLE_INGESTION_READY_CLONE>"),
             "Destination must identify an existing writable ingestion-ready clone.")
  .wb_assert(dir.exists(destination),
             "Destination must be an existing writable ingestion-ready clone.")
  destination <- normalizePath(destination, winslash = "/", mustWork = TRUE)
  source <- as.character(plan$source_bundle_dir %||% "")[1]
  if (nzchar(source)) {
    source <- normalizePath(source, winslash = "/", mustWork = FALSE)
    .wb_assert(!identical(destination, source),
               "Refusing to mutate the inspected source bundle.")
  }

  manifest_path <- file.path(destination, "manifest.json")
  .wb_assert(file.exists(manifest_path),
             "Destination must be an existing writable ingestion-ready clone.")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
  db_path <- .wb_bundle_path_require(
    destination, as.character(manifest$storage$sqlite$path %||% "")[1],
    expected_type = "file", purpose = "target reproduction SQLite database"
  )
  .wb_assert(
    file.access(destination, 2L) == 0L && file.access(db_path, 2L) == 0L &&
      .wb_target_path_has_write_mode(destination) &&
      .wb_target_path_has_write_mode(db_path),
    "Destination is a read-only recipient bundle, not a writable execution clone."
  )

  inspection <- wb_open_bundle(destination, read_only = TRUE)
  on.exit(wb_close_bundle(inspection), add = TRUE)

  # Typed historical selection checks run before generic boundary checks so a
  # missing, superseded, or changed named set retains its actionable condition.
  for (i in seq_len(nrow(plan$runs))) {
    recorded <- jsonlite::fromJSON(
      as.character(plan$runs$inputs_json[i] %||% "{}"), simplifyVector = FALSE
    )
    .wb_verify_cell_set_resolution_records(
      inspection, recorded$cell_set_resolutions %||% list(),
      context = "target reproduction"
    )
  }

  if (nrow(plan$boundary_prerequisites)) {
    for (i in seq_len(nrow(plan$boundary_prerequisites))) {
      row <- plan$boundary_prerequisites[i, , drop = FALSE]
      kind <- as.character(row$entity_kind[1])
      id <- as.character(row$entity_id[1])
      expected <- as.character(row$content_hash[1] %||% "")[1]
      present <- if (kind == "matrix") {
        id %in% wb_matrices(inspection, include_history = TRUE)$matrix_id
      } else if (kind == "space") {
        id %in% wb_spaces(inspection, include_history = TRUE)$space_id
      } else if (kind == "artifact") {
        id %in% wb_art_list(inspection, include_history = TRUE)$artifact_id
      } else if (kind == "model_ref") {
        parts <- strsplit(id, "|", fixed = TRUE)[[1L]]
        length(parts) >= 2L &&
          parts[2L] %in% wb_spaces(inspection, include_history = TRUE)$space_id
      } else if (kind == "cell_set") {
        id %in% wb_cell_sets(inspection)
      } else FALSE
      .wb_assert(isTRUE(present),
                 paste0("Missing immutable boundary ", kind, ":", id))
      .wb_assert(grepl("^[0-9a-f]{64}$", expected),
                 paste0("Missing immutable boundary identity ", kind, ":", id))
      observed_identity <- .wb_target_boundary_identity(inspection, kind, id)
      observed <- observed_identity$content_sha256
      .wb_assert(identical(tolower(expected), tolower(as.character(observed))),
                 paste0("Immutable boundary identity mismatch ", kind, ":", id))
      expected_count <- if ("member_count" %in% names(row)) suppressWarnings(as.integer(row$member_count[1])) else NA_integer_
      if (identical(kind,"cell_set") && !is.na(expected_count)) {
        .wb_assert(identical(expected_count,as.integer(observed_identity$count)),
                   paste0("Immutable boundary membership count mismatch ",kind,":",id))
      }
    }
  }

  matrices <- wb_matrices(inspection, include_history = TRUE)$matrix_id
  spaces <- wb_spaces(inspection, include_history = TRUE)$space_id
  if (nrow(plan$durable_outputs)) {
    for (i in seq_len(nrow(plan$durable_outputs))) {
      row <- plan$durable_outputs[i, , drop = FALSE]
      kind <- as.character(row$entity_kind[1])
      id <- as.character(row$entity_id[1])
      collision <- (kind == "matrix" && id %in% matrices) ||
        (kind == "space" && id %in% spaces) ||
        (kind == "model_ref" && {
          parts <- strsplit(id, "|", fixed = TRUE)[[1L]]
          length(parts) >= 2L && parts[2L] %in% spaces
        })
      .wb_assert(!isTRUE(collision),
                 paste0("Durable output collision: ", kind, ":", id))
    }
  }

  if (all(c("prov_runs", "prov_heads") %in% DBI::dbListTables(inspection$con))) {
    analytical <- DBI::dbGetQuery(inspection$con, "
      SELECT DISTINCT r.run_id
        FROM prov_runs AS r
       WHERE NOT EXISTS (
         SELECT 1 FROM prov_heads AS h
          WHERE h.snapshot_id = r.snapshot_id AND h.name_prefix = 'ingestion'
       );
    ")$run_id
    .wb_assert(!length(analytical),
               "Destination is not source-only: analytical provenance runs are already present.")
  }
  destination
}

.wb_target_rewrite_refs <- function(x, replay_map, artifact_replay_map) {
  if (!is.list(x)) return(x)
  type <- as.character(x$ref_type %||% "")[1]
  if (identical(type, "run")) {
    old <- as.character(x$run_id %||% "")[1]
    if (nzchar(old) && !is.null(replay_map[[old]])) x$run_id <- replay_map[[old]]
    return(x)
  }
  if (identical(type, "artifact")) {
    source <- artifact_replay_map[[as.character(x$artifact_id %||% "")[1]]]
    if (!is.null(source) && !is.null(replay_map[[source$run_id]])) {
      return(wb_ref_run(replay_map[[source$run_id]], source$output))
    }
    return(x)
  }
  out <- lapply(
    x, .wb_target_rewrite_refs,
    replay_map = replay_map, artifact_replay_map = artifact_replay_map
  )
  if (!is.null(names(x))) names(out) <- names(x)
  out
}

.wb_target_reproduction_atomicity_hook <- function(event, ...) {
  hook <- getOption("scworkbench.target_reproduction_atomicity_test_hook")
  if (is.function(hook)) hook(event = event, ...)
  invisible(TRUE)
}

.wb_target_reproduction_receipts_persist <- function(bundle, receipts,
                                                       promoted_df,
                                                       snapshot_id, workspace = NULL) {
  .wb_assert(is.data.frame(receipts) && nrow(receipts) > 0L,
             "Target reproduction requires terminal verification receipts.")
  .wb_assert(
    all(as.character(receipts$verification_status) == "verified") &&
      all(as.integer(receipts$equivalence_verified) == 1L),
    "Target reproduction receipts must be verified before promotion."
  )
  receipt_keys <- paste(
    as.character(receipts$replay_run_id),
    as.character(receipts$original_output_name), sep = "\r"
  )
  promoted_keys <- paste(
    as.character(promoted_df$run_id), as.character(promoted_df$output), sep = "\r"
  )
  match_index <- match(receipt_keys, promoted_keys)
  .wb_assert(
    !anyNA(match_index) && !anyDuplicated(receipt_keys) &&
      !anyDuplicated(promoted_keys[match_index]),
    "Every terminal verification receipt must resolve to exactly one promoted output."
  )
  receipts$replay_snapshot_id <- as.character(snapshot_id)[1]
  receipts$replay_artifact_id <- as.character(
    promoted_df$artifact_id[match_index]
  )
  .wb_assert(RSQLite::sqliteIsTransacting(bundle$con),
    "Replay receipts require the actual promotion transaction.")
  for (i in seq_len(nrow(receipts))) {
    receipt <- receipts[i, , drop = FALSE]
    output <- DBI::dbGetQuery(bundle$con, paste0(
      "SELECT o.*,r.op_name,c.commit_id AS receipt_commit_id FROM prov_run_outputs o JOIN prov_runs r ",
      "ON r.snapshot_id=o.snapshot_id AND r.run_id=o.run_id ",
      "JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
      "JOIN prov_commits c ON c.commit_id=h.commit_id ",
      "WHERE o.snapshot_id=? AND o.run_id=? AND o.output_name=? AND c.state='complete';"),
      params = list(snapshot_id, receipt$replay_run_id[[1L]], receipt$original_output_name[[1L]]))
    .wb_assert(nrow(output) == 1L &&
      identical(output$primitive_kind[[1L]], receipt$primitive_kind[[1L]]) &&
      identical(output$verification_status[[1L]], "content_verified") &&
      identical(output$content_sha256[[1L]], receipt$replayed_content_sha256[[1L]]) &&
      identical(output$content_identity_scheme[[1L]], receipt$replayed_content_identity_scheme[[1L]]),
      "Terminal receipt differs from its actual completed promotion output.")
    artifact <- receipt$replay_artifact_id[[1L]]
    if (!is.na(artifact) && nzchar(artifact)) {
      .wb_assert(identical(output$artifact_id[[1L]], artifact) &&
        nrow(DBI::dbGetQuery(bundle$con,
          "SELECT 1 FROM artifacts WHERE artifact_id=? AND provenance_snapshot_id=? AND type=?;",
          params = list(artifact, snapshot_id, receipt$primitive_kind[[1L]]))) == 1L,
        "Terminal receipt lacks its exact promoted artifact association.")
      next
    }
    kind <- receipt$primitive_kind[[1L]]
    definition <- .wb_operation_pack_registry$operations[[output$op_name[[1L]]]]$definition
    declared <- Filter(function(x) identical(x$name, receipt$original_output_name[[1L]]) &&
      identical(x$kind, kind), definition$current_definition$outputs %||% list())
    .wb_assert(kind %in% c("matrix", "space", "space_2d") && length(declared) == 1L &&
      .wb_operation_pack_direct_materialization(definition, receipt$original_output_name[[1L]], kind) &&
      identical(promoted_df$status[[match_index[[i]]]], "ok") &&
      (is.na(output$artifact_id[[1L]]) || !nzchar(output$artifact_id[[1L]])),
      "Every artifact terminal receipt requires its genuine promoted artifact.")
    entity_kind <- if (kind == "matrix") "matrix" else "space"
    bindings <- DBI::dbGetQuery(bundle$con, paste0(
      "SELECT DISTINCT entity_id,content_hash,content_identity_scheme FROM prov_run_entity_bindings ",
      "WHERE snapshot_id=? AND run_id=? AND binding_name=? AND direction='output' AND entity_kind=?;"),
      params = list(snapshot_id, receipt$replay_run_id[[1L]], receipt$original_output_name[[1L]], entity_kind))
    .wb_assert(nrow(bindings) == 1L &&
      identical(bindings$content_hash[[1L]], receipt$replayed_content_sha256[[1L]]) &&
      identical(bindings$content_identity_scheme[[1L]], receipt$replayed_content_identity_scheme[[1L]]),
      "Direct terminal receipt lacks its exact materialization binding.")
    id <- bindings$entity_id[[1L]]
    primitive <- switch(kind, matrix = wb_prim_matrix(id), space = wb_prim_space(id), space_2d = wb_prim_space_2d(id))
    .wb_assert(inherits(workspace, "wb_promotion_workspace") &&
      identical(workspace$bundle$dir, bundle$dir) &&
      identical(workspace$bundle$con, bundle$con) &&
      identical(workspace$commit_id, output$receipt_commit_id[[1L]]) &&
      identical(workspace$pending_root, file.path(bundle$dir, "provenance", ".pending", workspace$commit_id)),
      "Direct terminal receipts require their actual private promotion workspace.")
    # These are newly promoted direct outputs. Their registry paths already
    # name the final layout, while all prepared bytes (including descendants
    # of a copied native invocation root) live under this exact pending root.
    materialized <- bundle
    materialized$dir <- workspace$pending_root
    if (entity_kind == "space") .wb_space_payload_summary(materialized, id,
      verify_hash = TRUE)
    actual <- .wb_prov_payload_identity(materialized, primitive)
    .wb_assert(identical(actual$content_sha256, receipt$replayed_content_sha256[[1L]]) &&
      identical(actual$content_identity_scheme, receipt$replayed_content_identity_scheme[[1L]]),
      "Direct terminal materialization content differs from its verified replay output.")
  }

  for (i in seq_len(nrow(receipts))) {
    if (i == 1L) {
      .wb_target_reproduction_atomicity_hook(
        "before_first_receipt_insertion", snapshot_id = snapshot_id
      )
    } else {
      .wb_target_reproduction_atomicity_hook(
        "between_terminal_receipt_insertions", snapshot_id = snapshot_id,
        receipt_index = i
      )
    }
    .wb_db_append_chunked(
      bundle$con, "prov_replay_equivalence_results",
      receipts[i, , drop = FALSE], chunk_size = 1L
    )
  }
  receipts
}

#' Execute and verify a target reproduction plan
#'
#' This is the sole public mutation boundary used by target-reproduction
#' scripts. It accepts a structurally resolved plan and one existing source-only writable
#' clone. Before analytical execution it rejects the inspected source path,
#' filesystem-read-only recipient bundles, missing or changed immutable
#' boundaries, pre-existing analytical runs, ambiguous plans, and durable
#' output collisions. Runs execute in a private session overlay.
#' Terminal replay-equivalence and model-loadability checks complete before
#' promotion. The verified receipt set is then inserted inside the same private
#' promotion transaction and payload workspace as every output, artifact,
#' snapshot, binding, and materialization, so none can become visible alone.
#'
#' @param plan A structurally resolved `wb_target_reproduction_plan`. Its
#'   `reproducible` field alone does not establish eligibility or equivalence.
#' @param execution_bundle_dir Existing writable ingestion-ready source clone.
#' @return A `wb_target_reproduction_result` list with `schema_version`,
#'   `status`, `execution_bundle_dir`, `original_run_order`, `run_map`,
#'   `promotion`, and durable `verification` rows. The function stops before
#'   publication on any invalid input, preflight failure, replay error, failed
#'   equivalence/loadability policy, receipt error, or payload publication
#'   failure.
#' @export
wb_target_execute_plan <- function(plan, execution_bundle_dir) {
  .wb_target_plan_assert_executable(plan)
  space_targets <- .wb_target_replay_space_targets(plan)
  destination <- .wb_target_preflight_execution_bundle(plan, execution_bundle_dir)
  bundle <- wb_open_bundle(destination, read_only = FALSE)
  on.exit(try(wb_close_bundle(bundle), silent = TRUE), add = TRUE)

  payload <- .wb_prov_payload_from_runs(
    plan$runs, plan$run_order, mode = "symbolic"
  )
  artifact_replay_map <- list()
  if (nrow(plan$artifact_sources)) {
    for (i in seq_len(nrow(plan$artifact_sources))) {
      artifact_replay_map[[as.character(plan$artifact_sources$artifact_id[i])]] <- list(
        run_id = as.character(plan$artifact_sources$run_id[i]),
        output = as.character(plan$artifact_sources$output_name[i])
      )
    }
  }
  replay_map <- list()
  run_rows <- list()
  session <- wb_session_new()
  completed <- FALSE
  on.exit(if (!isTRUE(completed)) try(wb_session_discard(session), silent = TRUE),
          add = TRUE)
  target_result <- NULL
  for (i in seq_along(plan$run_order)) {
    run_id <- as.character(plan$run_order[i])
    row <- plan$runs[i, , drop = FALSE]
    execution_inputs <- .wb_prov_replay_execution_inputs(
      payload[[run_id]]$inputs, payload[[run_id]]$params,
      run_id = run_id, op_name = as.character(row$op_name[1])
    )
    execution_inputs <- .wb_target_rewrite_refs(
      execution_inputs, replay_map = replay_map,
      artifact_replay_map = artifact_replay_map
    )
    dispatch <- function() {
      # The terminal table's recorded identity controls its representation.
      # Never substitute a different hash scheme or relax exact comparison.
      if (identical(run_id,as.character(plan$target$producing_run_id)[1])) {
        schemes <- plan$terminal_outputs$content_identity_scheme
        table_schemes <- .wb_content_identity_schemes()[c("table_sql","table_typed")]
        if (any(schemes %in% table_schemes)) {
          old <- options(scworkbench.native_tables=table_schemes[["table_sql"]] %in% schemes)
          on.exit(options(old))
        }
      }
      wb_session_run_op(
        session, bundle, as.character(row$op_name[1]),
        inputs = execution_inputs,
        notes = as.character(row$notes[1] %||% "")[1]
      )
    }
    if (is.null(space_targets[[run_id]])) result <- dispatch() else {
      staged <- .wb_session_stage_bundle(bundle, session)
      session <- staged$session
      connection <- staged$bundle$con
      previous <- connection@ref$wb_target_replay_space_targets
      connection@ref$wb_target_replay_space_targets <- space_targets[[run_id]]
      result <- tryCatch({
        value <- dispatch()
        .wb_assert(!length(connection@ref$wb_target_replay_space_targets$targets),
          "Replay did not consume its exact recorded logical space targets.")
        value
      }, finally = connection@ref$wb_target_replay_space_targets <- previous)
    }
    expected_registry <- (plan$registry_requests %||% data.frame())[
      as.character((plan$registry_requests %||% data.frame())$run_id) == run_id,
      , drop = FALSE]
    .wb_operation_pack_v2_assert_registry_replay(
      expected_registry, result$run$operation_pack_registry_requests %||%
        list())
    session <- result$session
    replay_map[[run_id]] <- as.character(result$run$run_id)
    run_rows[[i]] <- data.frame(
      order = as.integer(i), original_run_id = run_id,
      replay_run_id = as.character(result$run$run_id),
      op_name = as.character(row$op_name[1]), status = "executed",
      stringsAsFactors = FALSE
    )
    if (identical(run_id, as.character(plan$target$producing_run_id)[1])) {
      target_result <- result
    }
  }
  .wb_assert(!is.null(target_result), "Target run was not replayed.")

  hook <- getOption("scworkbench.target_reproduction_test_hook")
  if (is.function(hook)) {
    replacement <- hook(
      event = "before_terminal_verification", plan = plan, bundle = bundle,
      session = session, target_result = target_result
    )
    if (!is.null(replacement)) target_result <- replacement
  }

  stage_bundle <- wb_session_view(session)
  preverified <- lapply(seq_len(nrow(plan$terminal_outputs)), function(i) {
    row <- plan$terminal_outputs[i, , drop = FALSE]
    output_name <- as.character(row$output_name[1])
    primitive <- target_result$run$outputs[[output_name]]
    .wb_assert(!is.null(primitive),
               paste0("Replayed target omitted terminal output: ", output_name))
    .wb_prov_verify_replay_output(
      bundle = stage_bundle,
      original_run_id = as.character(row$run_id[1]),
      original_output_name = output_name,
      expected_kind = as.character(row$primitive_kind[1]),
      expected_content_sha256 = as.character(row$content_sha256[1] %||% NA_character_),
      expected_content_identity_scheme = as.character(
        row$content_identity_scheme[1] %||% NA_character_
      ),
      replay_equivalence_policy = as.character(row$replay_equivalence_policy[1]),
      expected_reference = as.character(
        row$replay_equivalence_reference[1] %||% NA_character_
      ),
      replayed_prim = primitive,
      replay_run_id = replay_map[[as.character(row$run_id[1])]],
      replay_snapshot_id = "prepromotion",
      replay_artifact_id = NA_character_, persist = FALSE
    )
  })

  selections <- lapply(seq_len(nrow(plan$promotion_outputs)), function(i) {
    row <- plan$promotion_outputs[i, , drop = FALSE]
    wb_ref_run(
      replay_map[[as.character(row$run_id[1])]],
      as.character(row$output_name[1])
    )
  })
  selected_by_run <- list()
  for (i in seq_along(selections)) {
    run_id <- as.character(selections[[i]]$run_id)
    selected_by_run[[run_id]] <- unique(c(
      selected_by_run[[run_id]] %||% character(),
      as.character(selections[[i]]$output)
    ))
  }
  output_heads <- names(selected_by_run)
  selected_outputs <- unique(unlist(selected_by_run, use.names = FALSE))
  # Replay publishes from its own private stage, just like ordinary promotion.
  attr(bundle, "session_writer") <- .wb_reservation_stage(session$staging_bundle, bundle)
  promotion <- .wb_with_bundle_writer_lock(
    bundle, operation = "atomic target reproduction promotion", code = {
      .wb_promote_analysis_locked(
        bundle = bundle, runs = session$runs, head_run_id = output_heads,
        outputs = selected_outputs, selected_by_run = selected_by_run,
        staging_bundle = session$staging_bundle %||% NULL,
        target_reproduction_receipts = do.call(rbind, preverified)
      )
    }
  )
  verification <- promotion$target_reproduction_verification
  session <- wb_session_discard(session)
  completed <- TRUE
  structure(list(
    schema_version = "scworkbench.target_reproduction_result.v1",
    status = "promoted_and_verified",
    execution_bundle_dir = destination,
    original_run_order = as.character(plan$run_order),
    run_map = do.call(rbind, run_rows),
    promotion = promotion,
    verification = verification,
    prepromotion_verification = do.call(rbind, preverified)
  ), class = c("wb_target_reproduction_result", "list"))
}
