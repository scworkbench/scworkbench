# Durable session checkpoints.  A session workspace is deliberately outside the
# bundle: it is an owned, lock-coordinated private overlay and is never a
# second mutation route for committed scientific state.

.wb_durable_session_abort <- function(code, message, evidence = list()) {
  code <- as.character(code)[1L]
  class <- if (identical(code, "DURABLE_SESSION_SOURCE_CHANGED")) {
    "scworkbench_durable_session_source_changed"
  } else {
    "scworkbench_durable_session_error"
  }
  stop(structure(
    c(list(message = paste0(code, ": ", message), call = NULL, code = code), evidence),
    class = unique(c(
      class, "scworkbench_durable_session_error", "scworkbench_error",
      "error", "condition"
    ))
  ))
}

.wb_session_workspace_root <- function() {
  root <- getOption("scworkbench.session_workspace", file.path(getwd(), "scworkbench_sessions"))
  root <- normalizePath(as.character(root)[1], winslash = "/", mustWork = FALSE)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  .wb_assert(dir.exists(root), paste0("Session workspace root is unavailable: ", root))
  root
}

.wb_session_safe_id <- function(session_id) {
  id <- as.character(session_id %||% "")[1]
  .wb_assert(nzchar(id) && identical(id, basename(id)) && !id %in% c(".", "..") &&
               !grepl("[/\\\\]", id) && !grepl("^[A-Za-z]:", id) && !grepl("^~", id),
             "DURABLE_SESSION_UNSAFE_ID: session_id must be one safe path component.")
  id
}

.wb_session_contained_path <- function(root, path, purpose = "session path") {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  .wb_assert(identical(path, root) || startsWith(path, paste0(root, "/")),
             paste0("DURABLE_SESSION_PATH_ESCAPE: ", purpose, " is outside workspace root."))
  path
}

.wb_session_source_forget <- function(con) {
  if (!is.null(con)) {
    con@ref$wb_session_source_observation <- NULL
    con@ref$wb_stage_copy_observation <- NULL
    con@ref$wb_schema_structure_observation <- NULL
    con@ref$wb_manifest_publication_witness <- NULL
    con@ref$wb_graph_retained_observation <- NULL
    con@ref$wb_retirement_tables <- NULL
    context <- .wb_current_mutation_context(con)
    if (!is.null(context) && is.environment(context$observations))
      context$observations$registry <- NULL
  }
  invisible(TRUE)
}

.wb_session_source_epoch <- function(con, read_snapshot = FALSE) {
  tryCatch({
    if (!DBI::dbIsValid(con) || (!read_snapshot && RSQLite::sqliteIsTransacting(con))) return(NULL)
    value <- list(
      changes = DBI::dbGetQuery(con, "SELECT total_changes();")[[1L]],
      data = DBI::dbGetQuery(con, "PRAGMA main.data_version;")[[1L]],
      schema = DBI::dbGetQuery(con, "PRAGMA main.schema_version;")[[1L]])
    if (all(vapply(value, function(x)
      is.numeric(x) && !is.object(x) && length(x) == 1L && !is.na(x) &&
        is.finite(x) && x >= 0 && x <= 2^53 - 1 && x == floor(x), logical(1)))) value
  }, error = function(e) NULL)
}

.wb_session_source_identity <- function(bundle, expected = NULL) {
  # Authentication observes committed state under exclusion; it does not
  # publish a mutation or refresh the durable manifest.
  source_lock <- .wb_bundle_writer_lock_acquire(bundle,
    operation = "durable session source identity", observe_source = TRUE)
  on.exit(.wb_bundle_writer_lock_release(source_lock), add = TRUE)
  {
    .wb_assert(!RSQLite::sqliteIsTransacting(bundle$con),
      "DURABLE_SESSION_SOURCE_TRANSACTION: committed source observation requires no active SQLite transaction.")
    directory <- normalizePath(bundle$dir, winslash = "/", mustWork = TRUE)
    before <- .wb_session_source_epoch(bundle$con)
    observed <- bundle$con@ref$wb_session_source_observation
    stable <- !is.null(before) && !is.null(observed) &&
      identical(observed$directory, directory) && identical(observed$epoch, before)
    # Only a full, unchanged writer epoch on both sides of the actual scan
    # qualifies a cold source observation for subsequent publication.
    publication_epoch <- function() tryCatch(.wb_manifest_publication_epoch(bundle),
      error = function(error) NULL)
    publication <- if (!stable && !is.null(before)) publication_epoch()
    state <- if (stable) observed$state else .wb_manifest_registry_snapshot(bundle$con)
    witnessed <- !is.null(publication) && identical(publication, publication_epoch())
    after <- .wb_session_source_epoch(bundle$con)
    if (!is.null(before) && identical(before, after)) {
      if (!stable) bundle$con@ref$wb_session_source_observation <- list(
        directory = directory, epoch = after, state = state,
        schemas = if (witnessed) publication$schemas,
        databases = if (witnessed) publication$databases)
    } else {
      .wb_session_source_forget(bundle$con)
      .wb_assert(is.null(before), "DURABLE_SESSION_SOURCE_CHANGED: source changed during committed observation.")
    }
    current <- list(schema = "scworkbench.session_source.v2", bundle_dir = directory,
      location_policy = "fixed_path", scientific_state_fingerprint = as.character(state$fingerprint)[1],
      scientific_state = state)
    if (!is.null(expected)) .wb_session_check_source(bundle, expected, current)
    current
  }
}

.wb_session_workspace_lock <- function(session, operation, code) {
  durable <- session$durable %||% list()
  workspace <- as.character(durable$workspace %||% "")[1]
  if (!nzchar(workspace)) return(force(code))
  .wb_with_bundle_writer_lock(workspace, operation = paste0("durable session: ", operation), code = force(code))
}

.wb_session_generation_root <- function(session) {
  file.path(session$durable$workspace, "checkpoints")
}

.wb_session_pointer_file <- function(workspace) file.path(workspace, "CURRENT.json")

.wb_session_fault <- function(boundary) {
  hook <- getOption("scworkbench.durable_session_fault_hook", NULL)
  if (is.function(hook)) hook(as.character(boundary)[1])
  invisible(NULL)
}

.wb_session_operation_marker <- function(session, op_name = NULL, run_id = NULL, clear = FALSE, writer_token = NULL) {
  if (is.null(session$durable)) return(invisible(NULL))
  .wb_session_workspace_lock(session, "operation marker", {
    .wb_session_assert_mutation_owner(session)
    path <- file.path(session$durable$workspace, "OPERATION.json")
    if (isTRUE(clear)) {
      if (file.exists(path)) unlink(path, force = TRUE)
      return(invisible(NULL))
    }
    .wb_session_atomic_json(list(phase = "executing", schema = "scworkbench.durable_session.operation.v1", writer_token = writer_token,
                                 op_name = as.character(op_name)[1],
                                 run_id = as.character(run_id)[1], started_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6%z")), path)
  })
  invisible(NULL)
}

.wb_session_phase <- function(session, phase) {
  path <- file.path(session$durable$workspace, "OPERATION.json")
  marker <- jsonlite::read_json(path, simplifyVector = TRUE)
  marker$phase <- phase
  marker$last_activity <- format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6%z")
  .wb_session_atomic_json(marker, path)
}

.wb_session_atomic_json <- function(value, path) {
  tmp <- paste0(path, ".tmp-", .wb_writer_lock_token())
  jsonlite::write_json(value, tmp, auto_unbox = TRUE, pretty = FALSE, null = "null")
  .wb_assert(file.rename(tmp, path), paste0("Could not atomically publish ", basename(path), "."))
  invisible(path)
}

.wb_session_pointer <- function(workspace) {
  path <- .wb_session_pointer_file(workspace)
  .wb_assert(file.exists(path), "DURABLE_SESSION_CORRUPT: current checkpoint pointer is missing.")
  x <- try(jsonlite::read_json(path, simplifyVector = TRUE), silent = TRUE)
  .wb_assert(!inherits(x, "try-error") && identical(as.character(x$schema %||% "")[1], "scworkbench.durable_session.pointer.v2"),
             "DURABLE_SESSION_CORRUPT: current checkpoint pointer is malformed.")
  gen <- .wb_session_safe_id(x$generation %||% "")
  meta <- file.path(workspace, "checkpoints", gen, "session.json")
  .wb_assert(file.exists(meta) && identical(as.character(x$metadata_sha256 %||% "")[1], .wb_prov_sha256_file(meta)),
             "DURABLE_SESSION_CORRUPT: checkpoint pointer/metadata binding failed.")
  list(generation = gen, metadata_path = meta, pointer = x)
}

.wb_session_validate_ownership <- function(session) {
  .wb_assert(!is.null(session$durable), "DURABLE_SESSION_OWNERSHIP: durable metadata is missing.")
  binding <- .wb_session_pointer(session$durable$workspace)
  meta <- try(jsonlite::read_json(binding$metadata_path, simplifyVector = TRUE), silent = TRUE)
  .wb_assert(!inherits(meta, "try-error") && identical(as.character(meta$ownership_token %||% "")[1],
               as.character(session$durable$ownership_token %||% "")[1]) &&
               nzchar(as.character(meta$ownership_token %||% "")[1]),
             "DURABLE_SESSION_OWNERSHIP: session does not own this workspace.")
  invisible(TRUE)
}

# A durable handle is an optimistic lease on one exact publication, not merely
# on a workspace.  The writer lock serializes publication, while this binding
# prevents a second process that opened an older graph from publishing over a
# newer one after it acquires that lock.
.wb_session_assert_current_generation <- function(session, allow_unbound = FALSE) {
  .wb_assert(!is.null(session$durable), "DURABLE_SESSION_OWNERSHIP: durable metadata is missing.")
  expected <- as.character(session$durable$checkpoint_generation %||% "")[1]
  if (!nzchar(expected)) {
    .wb_assert(isTRUE(allow_unbound), "DURABLE_SESSION_STALE_GENERATION: session is not bound to a current checkpoint generation.")
    return(invisible(TRUE))
  }
  binding <- .wb_session_pointer(session$durable$workspace)
  expected_meta <- as.character(session$durable$checkpoint_metadata_sha256 %||% "")[1]
  .wb_assert(identical(expected, binding$generation) &&
               (!nzchar(expected_meta) || identical(expected_meta, as.character(binding$pointer$metadata_sha256 %||% "")[1])),
             "DURABLE_SESSION_STALE_GENERATION: workspace current generation changed; reopen the session before mutating it.")
  invisible(TRUE)
}

.wb_session_assert_mutation_owner <- function(session, allow_unbound = FALSE) {
  if (!isTRUE(allow_unbound) || nzchar(as.character(session$durable$checkpoint_generation %||% "")[1])) {
    .wb_session_validate_ownership(session)
  }
  .wb_session_assert_current_generation(session, allow_unbound = allow_unbound)
  # An inspection handle may share the same generation as a live writer.
  # Check under the workspace lock before allowing cleanup or finalization.
  if (identical(session$durable$state, "active") && !is.null(session$staging_bundle)) {
    path <- session$durable$source_identity$bundle_dir
    if (!.wb_reservation_valid(session$staging_bundle$con@ref$wb_stage_reservation, path))
      .wb_reservation_available(path)
  }
  invisible(TRUE)
}

.wb_session_checkpoint_state_sha <- function(session) {
  # Deliberately hash only checkpointable semantic state. Connections, pointer
  # identities and timestamps are process/publication mechanics, not graph
  # state; including them would make a valid reopened handle look modified.
  durable <- session$durable %||% list()
  state <- list(source_index = durable$source_index, runs = session$runs, head_run_id = session$head_run_id,
                active = session$active, payload_identities = durable$payload_identities,
                lifecycle_state = durable$state, promotion_receipt = durable$promotion_receipt %||% NULL)
  if (!is.null(durable$committed_source)) state$committed_source <- durable$committed_source
  # Generations without a format tag bound the compressed RDS bytes.
  # Keep their verification exact until the next successful checkpoint.
  legacy <- is.null(durable$checkpoint_state_format)
  if (!legacy) {
    .wb_assert(identical(durable$checkpoint_state_format, "xdr-v3"),
               "DURABLE_SESSION_CORRUPT: unsupported checkpoint state format.")
    sink <- .wb_operation_pack_matrix_digest_open()
    if (!is.null(sink)) {
      on.exit(.Call(C_scwb_matrix_digest_close, sink), add = TRUE)
      .Call(C_scwb_checkpoint_digest_update, sink, state)
      return(.Call(C_scwb_matrix_digest_finish, sink))
    }
  }
  tmp <- tempfile("scwb_session_state_")
  on.exit(unlink(tmp, force = TRUE), add = TRUE)
  saveRDS(state, tmp, version = 3, compress = legacy)
  .wb_prov_sha256_file(tmp)
}

.wb_session_validate_checkpoint_state <- function(session) {
  expected <- as.character(session$durable$checkpoint_state_sha %||% "")[1]
  observed <- .wb_session_checkpoint_state_sha(session)
  .wb_assert(nzchar(expected) && identical(expected, observed),
             paste0("DURABLE_SESSION_UNCHECKPOINTED_STATE: in-memory session graph differs from its published checkpoint (expected=", expected, ", observed=", observed, ")."))
  invisible(TRUE)
}

.wb_session_checkpoint_file <- function(session) {
  p <- .wb_session_pointer(session$durable$workspace)
  file.path(dirname(p$metadata_path), "session.rds")
}

.wb_session_checkpoint <- function(session, state = "active", allow_uncheckpointed_state = FALSE) {
  if (is.null(session$durable)) return(session)
  .wb_session_workspace_lock(session, "checkpoint", {
    unbound <- !nzchar(as.character(session$durable$checkpoint_generation %||% "")[1])
    .wb_session_assert_mutation_owner(session, allow_unbound = unbound)
    if (!unbound && !isTRUE(allow_uncheckpointed_state)) .wb_session_validate_checkpoint_state(session)
    parent_generation <- as.character(session$durable$checkpoint_generation %||% "")[1]
    session$durable$state <- as.character(state)[1]
    session$durable$updated_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6%z")
    root <- .wb_session_generation_root(session)
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    generation <- paste0("g_", format(Sys.time(), "%Y%m%d%H%M%OS6"), "_", .wb_writer_lock_token())
    generation <- gsub("[^A-Za-z0-9_.-]", "", generation)
    dir <- .wb_session_contained_path(session$durable$workspace, file.path(root, generation), "checkpoint generation")
    dir.create(dir, recursive = FALSE, showWarnings = FALSE)
    # The serialized session is bound to the generation it is about to publish.
    # The metadata SHA is filled into the live handle after its own bytes exist.
    session$durable$checkpoint_generation <- generation
    session$durable$checkpoint_metadata_sha256 <- NULL
    session$durable$checkpoint_state_format <- "xdr-v3"
    session$durable$checkpoint_state_sha <- .wb_session_checkpoint_state_sha(session)
    # SQLite connections are process-local external pointers.  The stage itself
    # is durable; reopening it is part of resume rather than RDS restoration.
    persisted <- session
    persisted$staging_bundle <- NULL
    .wb_session_fault("before_serialization")
    rds <- file.path(dir, "session.rds")
    # The file hash below binds the actual compressed checkpoint separately.
    output <- gzfile(rds, open = "wb", compression = 1L)
    tryCatch(saveRDS(persisted, output, version = 3), finally = close(output))
    .wb_session_fault("after_serialized_bytes")
    meta <- list(schema = "scworkbench.durable_session.v2", generation = generation,
                 parent_generation = if (nzchar(parent_generation)) parent_generation else NULL,
                 session_id = session$session_id, state = session$durable$state,
                 updated_at = session$durable$updated_at, ownership_token = session$durable$ownership_token,
                 source_identity = .wb_save_source(session),
                 source_index = session$durable$source_index,
                 checkpoint_sha256 = .wb_prov_sha256_file(rds),
                 checkpoint_state_sha256 = session$durable$checkpoint_state_sha,
                 n_pending = sum(lengths(session$durable$payload_identities)) -
                   NROW(session$durable$promotion_receipt$bindings),
                 payload_identities = session$durable$payload_identities,
                 runtime_attestations = session$durable$runtime_attestations)
    jsonlite::write_json(meta, file.path(dir, "session.json"), auto_unbox = TRUE, pretty = FALSE, null = "null")
    .wb_session_fault("after_metadata")
    pointer <- list(schema = "scworkbench.durable_session.pointer.v2", generation = generation,
                    metadata_sha256 = .wb_prov_sha256_file(file.path(dir, "session.json")))
    .wb_session_fault("before_generation_publication")
    .wb_session_atomic_json(pointer, .wb_session_pointer_file(session$durable$workspace))
    session$durable$checkpoint_metadata_sha256 <- pointer$metadata_sha256
    .wb_session_fault("after_generation_publication")
  })
  session
}

.wb_session_record_payload_identities <- function(session, run) {
  if (is.null(session$durable) || is.null(session$staging_bundle)) return(session)
  ids <- lapply(run$outputs %||% list(), function(x) .wb_prov_payload_identity(session$staging_bundle, x))
  session$durable$payload_identities[[run$run_id]] <- ids
  session
}

.wb_session_validate_source <- function(session, bundle) {
  expected <- .wb_save_source(session)
  if (is.null(expected)) return(invisible(TRUE))
  .wb_session_source_identity(bundle, expected)
  invisible(TRUE)
}

# Run under the same writer lock as source observation. The private stage and
# its payload index stay bound to the exact original registry snapshot.
.wb_session_check_source <- function(bundle, expected, observed) {
  # Manifests are publication receipts and may be refreshed on a clean close
  # (including timestamps).  The authoritative committed registry bytes are
  # the compatibility boundary; comparing the manifest receipt would reject a
  # source that has not changed scientifically.
  fields <- c("bundle_dir", "scientific_state_fingerprint")
  bad <- fields[!vapply(fields, function(nm) identical(as.character(expected[[nm]]), as.character(observed[[nm]])), logical(1))]
  if (identical(bad, "scientific_state_fingerprint") &&
      .wb_session_capsule_append(bundle, expected, observed)) return(invisible(TRUE))
  if (length(bad)) .wb_durable_session_abort(
    "DURABLE_SESSION_SOURCE_CHANGED",
    paste0("source bundle no longer matches checkpoint (", paste(bad, collapse = ", "), ")."),
    evidence = list(changed_fields = bad)
  )
  invisible(TRUE)
}

# Capsules are terminal evidence, never operation inputs. A revision appends
# a new capsule and a relationship without changing the prior decision. Verify
# each original table prefix rather than excluding capsules from the manifest.
.wb_session_capsule_append <- function(bundle, expected, observed) {
  tables <- c("analysis_capsules", "analysis_capsule_inputs", "analysis_capsule_outputs",
              "analysis_capsule_relationships")
  before <- expected$scientific_state$tables
  after <- observed$scientific_state$tables
  if (!all(tables %in% names(before)) || !identical(names(before), names(after))) return(FALSE)
  other <- setdiff(names(before), tables)
  if (!identical(before[other], after[other]) ||
      after$analysis_capsules$row_count <= before$analysis_capsules$row_count) return(FALSE)

  con <- bundle$con
  observation <- con@ref$wb_session_source_observation
  # The connection-local observation is discarded on any database change
  # and on resume. Repeated operations need not rebuild the evidence DAG.
  if (!is.null(observation) &&
      identical(observation$capsule_base, expected$scientific_state_fingerprint)) return(TRUE)
  if (!identical(.wb_prov_sha256_object(before), expected$scientific_state_fingerprint)) return(FALSE)
  for (table in tables) {
    previous <- before[[table]]
    if (identical(previous, after[[table]])) next
    if (after[[table]]$row_count <= previous$row_count ||
        !identical(previous, .wb_manifest_table_identity_materialized(
          con, table, prefix_rows = previous$row_count))) return(FALSE)
    ids <- DBI::dbGetQuery(con, paste("SELECT capsule_id FROM", DBI::dbQuoteIdentifier(con, table),
      "ORDER BY rowid LIMIT -1 OFFSET ?"), params = list(previous$row_count))$capsule_id
    if (table == "analysis_capsules") added <- ids
    else if (!all(ids %in% added)) return(FALSE)
  }
  fail <- function(code, ..., message) .wb_durable_session_abort(
    "DURABLE_SESSION_SOURCE_CHANGED", paste("Invalid added capsule.", code, message))
  .wb_validate_analysis_capsules(bundle$dir, con, fail, .capsule_ids = added)
  if (!is.null(observation)) con@ref$wb_session_source_observation$capsule_base <-
    expected$scientific_state_fingerprint
  revised <- wb_capsules(bundle)
  prior <- revised$supersedes[revised$capsule_id %in% added & !is.na(revised$supersedes)]
  if (length(prior)) message("Decision superseded since this session began: ",
    paste(prior, collapse = ", "), ". Review the current decision. Staged results are unchanged.")
  TRUE
}

.wb_session_validate_payloads <- function(session, run_ids = NULL, .collect_tables = FALSE,
                                           .outputs = NULL, .recovered = NULL) {
  observations <- list(); observation_bytes <- 0; observation_count <- 0L
  if (is.null(session$durable) || !length(session$durable$payload_identities %||% list()))
    return(if (isTRUE(.collect_tables)) observations else invisible(TRUE))
  .wb_assert(!is.null(session$staging_bundle), "DURABLE_SESSION_CORRUPT: staged bundle is unavailable.")
  selected <- if (is.null(run_ids)) names(session$durable$payload_identities) else
    intersect(as.character(run_ids), names(session$durable$payload_identities))
  for (rid in selected) {
    run <- session$runs[[rid]]
    .wb_assert(!is.null(run), paste0("DURABLE_SESSION_CORRUPT: checkpoint references missing run ", rid))
    recorded <- session$durable$payload_identities[[rid]]
    output_names <- names(recorded)
    if (!is.null(.outputs[[rid]])) {
      .wb_assert(all(.outputs[[rid]] %in% output_names),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: consumed output has no checkpoint identity.")
      output_names <- output_names[output_names %in% .outputs[[rid]]]
    }
    for (nm in output_names) {
      borrowed <- NULL
      # Extract exactly once INSIDE the original error boundary, including for
      # unsupported outer run/output carriers with custom $ or [[ methods.
      actual <- try({
        prim <- run$outputs[[nm]]
        # Borrow before hashing; issue only AFTER the actual claim comparison.
        if (isTRUE(.collect_tables) && observation_count < 64L &&
            typeof(rid) == "character" && length(rid) == 1L && !is.object(rid) &&
            is.null(attributes(rid)) && !is.na(rid) && nzchar(rid) &&
            typeof(nm) == "character" && length(nm) == 1L && !is.object(nm) &&
            is.null(attributes(nm)) && !is.na(nm) && nzchar(nm) &&
            nchar(rid, type = "bytes") <= 256L && nchar(nm, type = "bytes") <= 256L &&
            .wb_promotion_table_observable(prim)) borrowed <- prim
        observed <- if (is.environment(.recovered)) .recovered$graphs[[rid]][[nm]]
        if (is.null(observed)) .wb_prov_payload_identity(session$staging_bundle, prim)
        else .wb_session_verified_graph(prim, observed)
      }, silent = TRUE)
      .wb_assert(!inherits(actual, "try-error") &&
                   identical(as.character(recorded[[nm]]$content_sha256), as.character(actual$content_sha256)) &&
                   identical(as.character(recorded[[nm]]$content_identity_scheme), as.character(actual$content_identity_scheme)) &&
                   identical(as.character(recorded[[nm]]$registry_binding_sha256 %||% NA_character_),
                             as.character(actual$registry_binding_sha256 %||% NA_character_)),
                 paste0("DURABLE_SESSION_PAYLOAD_CORRUPT: staged output ", rid, "/", nm, " no longer matches checkpoint identity."))
      if (!is.null(borrowed)) {
        charge <- as.numeric(utils::object.size(actual)) +
          nchar(rid, type = "bytes") + nchar(nm, type = "bytes") + 1024
        if (observation_bytes + charge <= 65536) {
          observations[[rid]][[nm]] <- list(primitive = borrowed, identity = actual)
          observation_bytes <- observation_bytes + charge
          observation_count <- observation_count + 1L
        }
      }
    }
  }
  if (isTRUE(.collect_tables)) observations else invisible(TRUE)
}

.wb_session_validate_dependencies <- function(session, resolved, parents, .bindings = NULL) {
  if (is.null(session$durable)) return(invisible(TRUE))
  selected <- as.character(parents)
  # Only the completed resolver path may narrow output scope. Direct helper
  # calls and missing/incomplete bindings retain the old whole-parent behavior.
  scoped <- is.list(.bindings) && identical(names(.bindings), names(resolved)) &&
    length(.bindings) == length(resolved) &&
    (!length(resolved) || (!is.null(names(resolved)) &&
      !anyNA(names(resolved)) && all(nzchar(names(resolved))) && !anyDuplicated(names(resolved)))) &&
    all(vapply(.bindings, is.list, logical(1)))
  outputs <- list(); whole <- character()
  for (input_index in seq_along(resolved)) {
    value <- resolved[[input_index]]
    if (!.wb_is_primitive(value)) next
    kind <- as.character(value$kind)[1L]
    binding <- if (scoped) .bindings[[input_index]] else list()
    refs <- list()
    if (length(binding)) {
      valid <- identical(sort(names(binding)), c("output", "run_id")) &&
        is.character(binding$run_id) && length(binding$run_id) == 1L &&
        !is.na(binding$run_id) && binding$run_id %in% parents &&
        is.character(binding$output) && length(binding$output) == 1L &&
        !is.na(binding$output) && binding$output %in%
          names(session$runs[[binding$run_id]]$outputs) &&
        identical(value, session$runs[[binding$run_id]]$outputs[[binding$output]])
      if (!isTRUE(valid)) scoped <- FALSE else refs <- list(binding)
    }
    if (kind %in% c("matrix", "space", "space_2d")) {
      id <- if (kind == "matrix") value$matrix_id else value$space_id
      refs <- .wb_session_output_refs_by_id(session, kind, id %||% "")
      .wb_assert(length(refs) <= 1L,
        "DURABLE_SESSION_PAYLOAD_CORRUPT: ambiguous stage-backed direct input.")
      selected <- unique(c(selected, vapply(refs, `[[`, character(1), "run_id")))
    } else if (kind %in% c("model_ref", "graph")) {
      known <- any(vapply(selected, function(rid) any(vapply(
        session$runs[[rid]]$outputs %||% list(), function(output)
          identical(value, output), logical(1))), logical(1)))
      if (!known) return(.wb_session_validate_payloads(session))
      # Associated model/graph closure is not established by one output name.
      whole <- unique(c(whole, selected))
    }
    if (scoped && !kind %in% c("model_ref", "graph")) {
      for (ref in refs) outputs[[ref$run_id]] <- unique(c(
        outputs[[ref$run_id]], ref$output))
    }
  }
  if (!scoped) return(.wb_session_validate_payloads(session, run_ids = selected))
  # Unexplained parents remain whole-parent. This map is merely a filter on
  # the ORIGINAL actual identity checks, not a claim or cached authentication.
  whole <- unique(c(whole, setdiff(selected, names(outputs))))
  outputs[intersect(names(outputs), whole)] <- NULL
  .wb_session_validate_payloads(session, run_ids = selected, .outputs = outputs)
}

#' Create A Durable, Resumable Analysis Session
#' @param bundle Writable source bundle.
#' @param workspace_root Durable workspace parent. Defaults to option
#'   `scworkbench.session_workspace` or `./scworkbench_sessions`.
#' @param session_id Optional stable session identifier.
#' @return A checkpointed `wb_session` with a private staged bundle snapshot.
#' @export
wb_session_create <- function(bundle, workspace_root = .wb_session_workspace_root(), session_id = NULL) {
  .wb_assert_bundle_writable(bundle, "durable session creation")
  root <- normalizePath(as.character(workspace_root)[1], winslash = "/", mustWork = FALSE)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  s <- wb_session_new()
  if (is.null(session_id)) {
    s$session_id <- .wb_allocate_identifier(
      "session_", 12L, purpose = "durable session",
      occupied = function(candidate) dir.exists(file.path(root, candidate)) ||
        file.exists(file.path(root, candidate))
    )
  } else {
    s$session_id <- .wb_session_safe_id(session_id)
    if (dir.exists(file.path(root, s$session_id)) || file.exists(file.path(root, s$session_id))) {
      .wb_identifier_error(
        "SCWORKBENCH_IDENTIFIER_CONFLICT",
        paste0("preallocated durable session identifier already exists: ", s$session_id),
        "durable session"
      )
    }
  }
  owner <- .wb_reservation_claim(bundle)
  ready <- FALSE
  on.exit(if (!ready) .wb_reservation_release(owner), add = TRUE)
  source <- .wb_session_source_identity(bundle)
  workspace <- .wb_session_contained_path(root, file.path(root, s$session_id), "workspace")
  dir.create(workspace, recursive = TRUE, showWarnings = FALSE)
  s$staging_dir <- .wb_session_contained_path(root, file.path(workspace, "stage"), "stage")
  s$durable <- list(workspace = normalizePath(workspace, winslash = "/", mustWork = TRUE),
                    source_identity = source, state = "creating",
                    ownership_token = .wb_writer_lock_token(), workspace_root = root,
                    payload_identities = list(), runtime_attestations = list(session = .wb_prov_runtime_fingerprint("session")),
                    checkpoint_generation = NULL, checkpoint_metadata_sha256 = NULL,
                    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6%z"))
  staged <- try(.wb_session_stage_bundle(bundle, s, owner), silent = TRUE)
  if (inherits(staged, "try-error")) { unlink(workspace, recursive = TRUE, force = TRUE); stop(staged) }
  s <- staged$session
  on.exit(if (!ready) wb_close_bundle(s$staging_bundle), add = TRUE)
  # Snapshot acquisition and identity observation use the same writer lock;
  # bind to coherent committed state without republishing the source manifest.
  .wb_session_validate_source(s, bundle)
  s <- .wb_session_checkpoint(s, "active")
  ready <- TRUE
  s
}

#' List Durable Session Workspaces
#' @param workspace_root Durable session workspace parent.
#' @param bundle Optional open bundle. Limit results to checkpoints for this
#'   bundle path and include n_outputs, the number of checkpointed outputs.
#'   Matching a path does not guarantee that the checkpoint will resume.
#' @return Data frame of discovered durable-session checkpoints.
#' @export
wb_session_list <- function(workspace_root = .wb_session_workspace_root(), bundle = NULL) {
  fields <- c("workspace", "session_id", "state", "updated_at")
  if (is.null(bundle)) return(wb_session_status(workspace_root)[fields])
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "Expected an open bundle.")
  path <- normalizePath(bundle$dir, winslash = "/", mustWork = TRUE)
  rows <- .wb_session_status(workspace_root, path)
  rows[!is.na(rows$n_outputs), c(fields, "n_outputs"), drop = FALSE]
}

.wb_session_inspect <- function(d, source = NULL, bundle_path = NULL) {
  row <- data.frame(workspace = d, session_id = NA_character_, state = "corrupt",
                    updated_at = NA_character_, op_name = NA_character_, run_id = NA_character_,
                    started_at = NA_character_, elapsed_seconds = NA_real_, owner_status = NA_character_,
                    phase = NA_character_, last_activity = NA_character_,
                    stringsAsFactors = FALSE)
  if (!is.null(bundle_path)) row$n_outputs <- NA_integer_
  if (isTRUE(nzchar(Sys.readlink(d), keepNA = TRUE))) return(row)
  pointer <- try(.wb_session_pointer(d), silent = TRUE)
  if (inherits(pointer, "try-error")) {
    if (!file.exists(.wb_session_pointer_file(d))) {
      row$state <- if (dir.exists(file.path(d, "checkpoints"))) "partial" else "abandoned"
    }
    return(row)
  }
  read_json <- function(path) {
    if (isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) return(NULL)
    tryCatch(suppressWarnings(jsonlite::read_json(path, simplifyVector = TRUE)),
             error = function(e) NULL)
  }
  valid <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  x <- read_json(pointer$metadata_path)
  if (!is.list(x) || !valid(x$session_id) || !valid(x$state) || !valid(x$updated_at)) return(row)
  if (!is.null(source)) {
    identity <- x$source_identity
    if (!is.list(identity) || !identical(identity$bundle_dir, source$bundle_dir) ||
        !identical(identity$scientific_state_fingerprint, source$scientific_state_fingerprint)) return(row)
  }
  if (!is.null(bundle_path)) {
    if (!identical(x$source_identity$bundle_dir, bundle_path)) return(row)
    row$n_outputs <- x$n_pending %||% sum(lengths(x$payload_identities))
  }
  row$session_id <- x$session_id
  row$last_activity <- row$updated_at <- x$updated_at
  row$state <- x$state
  if (x$state != "active") return(row)

  # An operation holds the workspace lock before writing its marker and
  # through checkpoint publication. Never open the staging or source SQLite DB.
  lock <- tryCatch(wb_bundle_writer_lock_info(d), error = function(e) NULL)
  if (is.null(lock)) {
    row$state <- row$owner_status <- "unknown"
    return(row)
  }
  row$owner_status <- lock$owner_status
  path <- file.path(d, "OPERATION.json")
  if (!file.exists(path)) {
    if (lock$locked && (is.null(lock$owner) ||
        identical(lock$owner$operation, "durable session operation"))) {
      row$state <- if (lock$owner_status == "live") "running" else "unknown"
    }
    return(row)
  }
  marker <- read_json(path)
  row$state <- "unknown"
  if (!is.list(marker) || !valid(marker$op_name) || !valid(marker$started_at) ||
      !valid(marker$run_id)) return(row)
  row$op_name <- marker$op_name
  row$run_id <- marker$run_id
  row$started_at <- marker$started_at
  row$phase <- if (valid(marker$phase)) marker$phase else "executing"
  row$last_activity <- if (valid(marker$last_activity)) marker$last_activity else marker$started_at
  # A released operation lock with a remaining marker is an unfinished
  # operation. Reject inconsistent snapshots across release or reacquisition.
  if (!lock$locked) {
    if (!dir.exists(lock$lock_path) && file.exists(path)) row$state <- "interrupted"
  } else if (identical(lock$owner$operation, "durable session operation") &&
             (is.null(marker$writer_token) || identical(marker$writer_token, lock$owner$owner_token))) {
    row$state <- switch(lock$owner_status, live = "running", dead = "interrupted", "unknown")
  }
  if (row$state == "running") {
    started <- as.POSIXct(marker$started_at, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
    row$elapsed_seconds <- max(0, as.numeric(difftime(Sys.time(), started, units = "secs")))
  }
  row
}

#' Inspect durable sessions without opening a bundle
#'
#' Reads checkpoint metadata and operation and owner records only. Observation
#' never claims a lock, opens a SQLite connection or attempts recovery.
#' A running session has a verified live operation writer. An interrupted
#' operation has an unfinished marker and a dead or absent writer. Unknown
#' means the owner or marker could not be verified, including remote writers.
#' Active is the checkpoint state between operations. It does not certify
#' that any particular result was retained. Check the result history separately.
#'
#' @param workspace_root Durable session workspace parent.
#' @return One row per workspace with workspace, session_id, state, updated_at,
#'   op_name, run_id, started_at, elapsed_seconds, owner_status, phase and last_activity. Operation
#'   fields are missing when unavailable. Elapsed time is reported while running.
#'   Last activity is the latest operation phase transition or checkpoint, not a periodic heartbeat.
#' @export
wb_session_status <- function(workspace_root) .wb_session_status(workspace_root)

.wb_session_status <- function(workspace_root, bundle_path = NULL) {
  root <- normalizePath(workspace_root, winslash = "/", mustWork = FALSE)
  dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  dirs <- dirs[!grepl("^[.].+[.]scworkbench-writer-lock([.]|$)", basename(dirs))]
  if (!length(dirs)) {
    empty <- data.frame(workspace = character(), session_id = character(), state = character(),
                      updated_at = character(), op_name = character(), run_id = character(),
                      started_at = character(), elapsed_seconds = numeric(), owner_status = character(),
                      phase = character(), last_activity = character(),
                      stringsAsFactors = FALSE)
    if (!is.null(bundle_path)) empty$n_outputs <- integer()
    return(empty)
  }
  do.call(rbind, lapply(dirs, .wb_session_inspect, bundle_path = bundle_path))
}

#' Wait for a durable session operation to stop
#'
#' Polls [wb_session_status()] while the selected session is running or
#' unknown. Call after observing the operation start. This is a snapshot
#' of one session, not a guarantee of success or of future inactivity.
#'
#' @param workspace_root Durable session workspace parent.
#' @param session_id Unique identifier of the session to observe.
#' @param timeout Maximum waiting time in seconds, zero for one check.
#' @param poll Positive interval in seconds between checks.
#' @return One status row with an additional logical timed_out column.
#'   A missing or ambiguous session raises an error.
#' @export
wb_session_wait <- function(workspace_root, session_id, timeout = 60, poll = 1) {
  id <- .wb_session_safe_id(session_id)
  .wb_assert(is.numeric(timeout) && length(timeout) == 1L && is.finite(timeout) && timeout >= 0,
             "timeout must be a non-negative finite number of seconds.")
  .wb_assert(is.numeric(poll) && length(poll) == 1L && is.finite(poll) && poll > 0,
             "poll must be a positive finite number of seconds.")
  deadline <- proc.time()[["elapsed"]] + timeout
  repeat {
    rows <- wb_session_status(workspace_root)
    row <- rows[which(rows$session_id == id), , drop = FALSE]
    .wb_assert(nrow(row) == 1L, "Expected exactly one matching durable session.")
    row$timed_out <- row$state %in% c("running", "unknown")
    left <- deadline - proc.time()[["elapsed"]]
    if (!row$timed_out || left <= 0) return(row)
    Sys.sleep(min(poll, left))
  }
}

#' Open A Durable Session Checkpoint
#' @param workspace Durable session workspace directory.
#' @return An inspectable session. Fully published sessions retain the run record
#' and receipt. Other sessions reopen their private staging bundle.
#' @export
wb_session_open <- function(workspace) {
  .wb_session_open(workspace)
}

.wb_session_open <- function(workspace, source_bundle = NULL, .recovered = NULL) {
  workspace <- normalizePath(as.character(workspace)[1], winslash = "/", mustWork = TRUE)
  lock <- .wb_bundle_writer_lock_acquire(workspace, operation = "durable session open")
  on.exit(.wb_bundle_writer_lock_release(lock), add = TRUE)
  binding <- .wb_session_pointer(workspace)
  meta <- try(jsonlite::read_json(binding$metadata_path, simplifyVector = TRUE), silent = TRUE)
  .wb_assert(!inherits(meta, "try-error") && identical(as.character(meta$schema %||% "")[1], "scworkbench.durable_session.v2"),
             "DURABLE_SESSION_CORRUPT: checkpoint metadata is malformed.")
  path <- file.path(dirname(binding$metadata_path), "session.rds")
  .wb_assert(file.exists(path) && identical(as.character(meta$checkpoint_sha256 %||% "")[1], .wb_prov_sha256_file(path)),
             "DURABLE_SESSION_CORRUPT: checkpoint serialized-byte binding failed.")
  s <- try(readRDS(path), silent = TRUE)
  .wb_assert(!inherits(s, "try-error") && wb_is_session(s) && !is.null(s$durable), "DURABLE_SESSION_CORRUPT: checkpoint cannot be read.")
  .wb_assert(identical(normalizePath(s$durable$workspace, winslash="/", mustWork=TRUE), workspace), "DURABLE_SESSION_CORRUPT: workspace identity mismatch.")
  .wb_session_contained_path(as.character(s$durable$workspace_root %||% "")[1], workspace,
                             "opened workspace")
  .wb_assert(identical(as.character(s$session_id)[1], as.character(meta$session_id)[1]) &&
               identical(as.character(s$durable$ownership_token %||% "")[1], as.character(meta$ownership_token %||% "")[1]) &&
               nzchar(as.character(meta$ownership_token %||% "")[1]), "DURABLE_SESSION_CORRUPT: checkpoint ownership binding failed.")
  .wb_assert(as.character(s$durable$state) %in% c("active", "finalized", "promoted"), "DURABLE_SESSION_INCOMPLETE: checkpoint was not completed.")
  .wb_assert(identical(as.character(meta$checkpoint_state_sha256 %||% "")[1],
                       .wb_session_checkpoint_state_sha(s)),
             "DURABLE_SESSION_CORRUPT: checkpoint graph-state binding failed.")
  .wb_assert(identical(s$durable$source_index, meta$source_index), "DURABLE_SESSION_CORRUPT: index binding changed.")
  s$durable$checkpoint_generation <- binding$generation
  s$durable$checkpoint_metadata_sha256 <- as.character(binding$pointer$metadata_sha256)[1]
  s$durable$checkpoint_state_sha <- as.character(meta$checkpoint_state_sha256)[1]
  pending <- if (!is.null(source_bundle)) .wb_save_recover(source_bundle,s)
  if (isTRUE(pending$ack)) {
    s <- .wb_save_ack(s)
    if (identical(s$durable$state,"promoted")) return(s)
  }
  if (!is.null(pending$source)) s$durable$committed_source <- pending$source
  # A resume must authenticate the real source before any overlay recovery or
  # graph import. Inspection has no live source handle and makes no currentness
  # assertion; retain only the path authenticated by the checkpoint bytes.
  if (!is.null(source_bundle)) {
    .wb_assert(identical(as.character(s$durable$state), "active"),
      paste0("DURABLE_SESSION_", toupper(as.character(s$durable$state)),
        ": terminal sessions are inspectable but cannot resume execution. Start a new session with wb_session_create(bundle), or wb_session_new() for bounded work, and reference retained outputs."))
    .wb_session_validate_source(s, source_bundle)
  }
  if (identical(s$durable$state, "promoted") &&
      identical(s$durable$promotion_receipt$view, "receipt_only")) return(s)
  stage_dir <- as.character(s$staging_dir %||% "")[1L]
  .wb_assert(!is.na(stage_dir) && nzchar(stage_dir), "DURABLE_SESSION_STAGE_UNAVAILABLE: recorded stage path is absent.")
  .wb_session_contained_path(workspace, stage_dir, "opened stage")
  .wb_assert(file.exists(file.path(stage_dir, "manifest.json")),
    "DURABLE_SESSION_STAGE_UNAVAILABLE: recorded stage bundle is missing; it cannot be recreated from the source.")
  source_dir <- as.character(s$staging_source_dir %||% "")[1L]
  .wb_assert(!is.na(source_dir) && nzchar(source_dir) &&
    identical(source_dir, as.character(s$durable$source_identity$bundle_dir)[1L]),
    "DURABLE_SESSION_SOURCE_UNAVAILABLE: recorded source association is absent or inconsistent.")
  .wb_assert(dir.exists(source_dir), "DURABLE_SESSION_SOURCE_UNAVAILABLE: recorded source directory is missing.")
  s$staging_bundle <- NULL
  staged <- .wb_session_stage_bundle(source_bundle, s)
  restored <- FALSE
  on.exit(if (!restored) try(wb_close_bundle(staged$bundle), silent = TRUE), add = TRUE)
  s <- staged$session
  if (!is.null(source_bundle)) {
    .wb_assert(identical(as.character(s$durable$state), "active"),
      paste0("DURABLE_SESSION_", toupper(as.character(s$durable$state)), ": terminal sessions are inspectable but cannot resume execution. Start a new session with wb_session_create(bundle), or wb_session_new() for bounded work, and reference retained outputs."))
    .wb_session_validate_source(s, source_bundle)
    # Only the private resume route supplies this freshly authenticated source.
    # Its live cache is included in every following graph import admission.
    s$staging_bundle$staging_source_bundle <- source_bundle
  }
  s <- .wb_session_rehydrate_graph_outputs(s, .recovered)
  if (!is.null(pending$rows)) {
    .wb_session_validate_payloads(s,.recovered=.recovered)
    s <- .wb_save_finish(source_bundle,s,pending$intent,pending$rows,recovery=TRUE)
  }
  restored <- TRUE
  s
}

# Reuse only identities measured during this import, with an immutable
# connection and fresh byte/file/policy guard at each original comparison.
.wb_session_verified_graph <- function(prim, observed) {
  stage <- attr(prim, "graph_stage", exact = TRUE)
  .wb_assert(!is.null(observed$guard) && identical(stage, observed$stage) &&
    isTRUE(stage$finished) && identical(prim$kind, "graph") && is.null(prim$artifact_id) &&
    identical(stage$budgets, observed$budgets) &&
    identical(observed$guard, .wb_operation_pack_v4_graph_stage_guard(stage)),
    "DURABLE_SESSION_PAYLOAD_CORRUPT: recovered graph changed during validation.")
  .wb_prov_graph_payload_identity(prim, observed$identity)
}

# Called only AFTER wb_session_open authenticated original checkpoint bytes,
# generation/metadata and the OLD checkpoint-state SHA. Never a generic repair
# of a caller-supplied mutable session or a persisted freshness claim.
.wb_session_rehydrate_graph_outputs <- function(session, .recovered = NULL) {
  owned <- list()
  complete <- FALSE
  on.exit(if (!complete) for (stage in owned)
    try(.wb_graph_stage_discard(stage), silent = TRUE), add = TRUE)
  changed <- FALSE
  for (run_id in names(session$runs %||% list())) {
    run <- session$runs[[run_id]]
    for (name in names(run$outputs %||% list())) {
      original <- run$outputs[[name]]
      if (!.wb_is_primitive(original) || !identical(original$kind, "graph") ||
          is.null(attr(original, "graph_stage", exact = TRUE))) next
      .wb_assert(.wb_pack_current(run$operation_pack),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: graph lacks its current producer.")
      recovery <- NULL
      if (is.environment(.recovered) && length(owned) < 64L && is.null(original$artifact_id)) {
        recovery <- new.env(parent = emptyenv())
        recovery$name <- name
        recovery$workspace <- session$durable$workspace
        previous <- attr(original, "graph_stage", exact = TRUE)
        recovery$observations <- previous$observations
      }
      checked <- .wb_operation_pack_record_validate(
        .wb_pack_call_path(session$staging_bundle, run_id), load_payloads = TRUE,
        .recovery = recovery)
      .wb_assert(isTRUE(checked$ok) && identical(checked$ledger$completion, "complete") &&
        identical(checked$ledger$run_id, run_id) && identical(checked$ledger$operation, run$op_name),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: graph producer is incomplete or differs.")
      value <- checked$retained_payloads[[name]]
      for (other in setdiff(names(checked$retained_payloads), name)) {
        other_stage <- attr(checked$retained_payloads[[other]], "graph_stage", exact = TRUE)
        if (is.environment(other_stage)) .wb_graph_stage_discard(other_stage)
      }
      stage <- attr(value, "graph_stage", exact = TRUE)
      .wb_assert(is.environment(stage),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: graph import returned no owned stage.")
      owned[[length(owned) + 1L]] <- stage
      .wb_assert(!isTRUE(stage$closed) && !is.null(stage$con) && DBI::dbIsValid(stage$con),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: graph import returned a retired stage.")
      old_data <- original; attr(old_data, "graph_stage") <- NULL
      new_data <- value; attr(new_data, "graph_stage") <- NULL
      .wb_assert(identical(old_data, new_data, attrib.as.set = FALSE),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: recovered graph primitive differs from checkpoint.")
      expected <- session$durable$payload_identities[[run_id]][[name]]
      if (is.null(recovery)) {
        observed <- .wb_prov_payload_identity(session$staging_bundle, value)
      } else {
        observed <- .wb_session_verified_graph(value, recovery$observation)
        .recovered$graphs[[run_id]][[name]] <- recovery$observation
      }
      .wb_assert(!is.null(expected) && identical(expected, observed),
        "DURABLE_SESSION_PAYLOAD_CORRUPT: recovered graph content or bindings differ from checkpoint.")
      # Preserve every original data field/attribute; replace ONLY the dead
      # process-mechanical stage. Ownership passes to the existing session
      # discard/promotion lifecycle only after ALL graphs are authenticated.
      attr(original, "graph_stage") <- stage
      session$runs[[run_id]]$outputs[[name]] <- original
      changed <- TRUE
    }
  }
  if (changed) session$durable$checkpoint_state_sha <- .wb_session_checkpoint_state_sha(session)
  complete <- TRUE
  session
}

#' Resume A Durable Analysis Session
#'
#' A checkpoint can resume after new analysis or decision capsules are
#' registered against retained evidence. Core verifies the additions and
#' preserves the original computation and evidence bindings. Review any
#' superseded decisions before continuing. Changes to computational inputs
#' or edits to capsule records present at the checkpoint prevent resumption.
#' @param bundle Writable source bundle.
#' @param workspace Durable session workspace directory.
#' @return A validated active `wb_session`.
#' @export
wb_session_resume <- function(bundle, workspace) {
  .wb_session_source_forget(bundle$con)
  recovered <- new.env(parent = emptyenv())
  s <- .wb_session_open(workspace, source_bundle = bundle, .recovered = recovered)
  if (identical(s$durable$state,"promoted")) return(s)
  validated <- FALSE
  on.exit({
    if (!validated && !is.null(s$staging_bundle) && inherits(s$staging_bundle, "scworkbench_bundle")) {
      for (run in s$runs %||% list()) for (value in run$outputs %||% list()) {
        graph_stage <- attr(value, "graph_stage", exact = TRUE)
        if (is.environment(graph_stage)) try(.wb_graph_stage_discard(graph_stage), silent = TRUE)
      }
      try(wb_close_bundle(s$staging_bundle), silent = TRUE)
    }
  }, add = TRUE)
  .wb_session_validate_payloads(s, .recovered = recovered)
  validated <- TRUE
  s
}

#' Finalize A Durable Session
#'
#' Seal an active durable checkpoint without promoting its results. Finalized
#' and promoted sessions are terminal: inspect them with [wb_session_open()],
#' but start a new session for execution. This does not discard the workspace
#' or finalize a recipient bundle; [wb_finalize_recipient_bundle()] is separate.
#'
#' @param session The current durable session handle.
#' @return Checkpointed finalized session. An already finalized or promoted
#'   handle is returned unchanged (an idempotent no-op).
#' @export
wb_session_finalize <- function(session) {
  .wb_assert(wb_is_session(session), "session must be wb_session")
  if (as.character(session$durable$state %||% "") %in% c("finalized", "promoted")) return(session)
  session <- .wb_session_checkpoint(session, "finalized")
  if (!is.null(session$staging_bundle))
    .wb_reservation_release(session$staging_bundle$con@ref$wb_stage_reservation)
  session
}

#' Clean Durable Session Checkpoint Retention
#'
#' Removes only unpublished checkpoint generations below an owned workspace.
#' Active/finalized checkpoints and their stage are retained; this function
#' never traverses staging links or source-bundle payload paths.
#' @param session Durable session handle.
#' @return Session handle invisibly.
#' @export
wb_session_cleanup <- function(session) {
  .wb_assert(wb_is_session(session) && !is.null(session$durable), "session must be a durable wb_session")
  workspace <- session$durable$workspace
  root <- session$durable$workspace_root
  .wb_session_contained_path(root, workspace, "cleanup workspace")
  .wb_session_workspace_lock(session, "cleanup", {
    .wb_session_assert_mutation_owner(session)
    current <- .wb_session_pointer(workspace)$generation
    # Faulted atomic pointer publications and incomplete generations are never
    # current state.  Retention only visits direct checkpoint children.
    tmp_pointers <- list.files(workspace, pattern = "^CURRENT\\.json\\.tmp-", full.names = TRUE)
    if (length(tmp_pointers)) unlink(tmp_pointers, force = TRUE)
    generations <- list.dirs(.wb_session_generation_root(session), recursive = FALSE, full.names = TRUE)
    for (dir in generations) {
      dir <- .wb_session_contained_path(workspace, dir, "cleanup generation")
      if (identical(basename(dir), current) || nzchar(Sys.readlink(dir))) next
      meta_path <- file.path(dir, "session.json")
      rds_path <- file.path(dir, "session.rds")
      meta <- try(jsonlite::read_json(meta_path, simplifyVector = TRUE), silent = TRUE)
      complete <- !inherits(meta, "try-error") &&
        identical(as.character(meta$schema %||% "")[1], "scworkbench.durable_session.v2") &&
        identical(as.character(meta$generation %||% "")[1], basename(dir)) &&
        file.exists(rds_path) &&
        identical(as.character(meta$checkpoint_sha256 %||% "")[1], .wb_prov_sha256_file(rds_path))
      # Historical complete generations are audit/recovery records.  Only an
      # incomplete, unpublished child is eligible for deletion.
      if (!complete) unlink(dir, recursive = TRUE, force = TRUE)
    }
  })
  invisible(session)
}
