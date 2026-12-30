# Commit-private payload workspace for observable-atomic promotion.

.wb_promotion_workspace_new <- function(bundle, commit_id) {
  pending_root <- file.path(bundle$dir, "provenance", ".pending", as.character(commit_id))
  .wb_assert(!dir.exists(pending_root), paste0("Promotion workspace already exists: ", pending_root))
  .wb_assert(dir.create(pending_root, recursive = TRUE, showWarnings = FALSE),
    "Cannot create a private promotion workspace.")
  # Establish ownership before writing payloads. An interrupted preparation
  # lacks a sealed inventory, so preserve it separately on writable reopen.
  writeLines(basename(pending_root), file.path(pending_root, ".preparing"))
  workspace <- new.env(parent = emptyenv())
  workspace$bundle <- bundle
  workspace$commit_id <- as.character(commit_id)
  workspace$pending_root <- pending_root
  workspace$mappings <- list()
  workspace$published <- character(0)
  workspace$retire_after_commit <- character(0)
  class(workspace) <- "wb_promotion_workspace"
  workspace
}

.wb_promotion_workspace_retire_after_commit <- function(workspace, path) {
  .wb_assert(inherits(workspace, "wb_promotion_workspace"), "workspace must be wb_promotion_workspace")
  status <- .wb_path_status(workspace$bundle$dir, path, expected_type = "either",
                            must_exist = FALSE, purpose = "superseded promotion payload")
  .wb_assert(isTRUE(status$ok), paste0(status$code, ": unsafe retirement payload path"))
  workspace$retire_after_commit <- unique(c(workspace$retire_after_commit, status$absolute))
  invisible(workspace)
}

.wb_promotion_transaction_fault <- function(event, ...) {
  hook <- getOption("scworkbench.promotion_transaction_test_hook", NULL)
  if (is.function(hook)) hook(event = event, ...)
  invisible(TRUE)
}

.wb_promotion_retirement_reference <- function(output) {
  reference <- list(name = output$name, kind = output$kind)
  if (!is.null(output$space_id)) reference$space_id <- output$space_id
  if (!is.null(output$family_identity)) reference$family_identity <- output$family_identity
  reference
}

# Absence of payload.rds alone is not completed retirement: its ledger entry,
# graph sidecars and authenticated model read copies may still need work.
.wb_promotion_retirement_pending <- function(call, result) {
  present <- function(path) {
    link <- Sys.readlink(path)
    file.exists(path) || dir.exists(path) || (!is.na(link) && nzchar(link))
  }
  if (present(file.path(call, "model_payload_reads"))) return(TRUE)
  all_published <- all(vapply(result$ledger$outputs, `[[`, character(1), "name") %in% result$published_outputs)
  for (output in result$ledger$outputs) {
    if (!output$name %in% result$published_outputs) next
    if (!identical(output, .wb_promotion_retirement_reference(output)) ||
        present(file.path(call, "outputs", output$name, "payload.rds"))) return(TRUE)
    if (output$kind == "cell_vector_family" &&
        present(file.path(call, "outputs", output$name, "values.h5"))) return(TRUE)
    if (all_published && output$kind == "graph" &&
        any(vapply(file.path(call, "outputs", output$name,
          c("graph.h5", "payload.json")), present, logical(1)))) return(TRUE)
    if (all_published && output$kind == "model_ref" &&
        present(file.path(call, "outputs", output$name, "model_tree"))) return(TRUE)
  }
  FALSE
}

.wb_promotion_workspace_retire <- function(workspace) {
  paths <- unique(workspace$retire_after_commit)
  calls <- vapply(paths, function(path) {
    call <- dirname(dirname(dirname(path)))
    if (identical(basename(path), "payload.rds") &&
        identical(basename(dirname(dirname(path))), "outputs") &&
        file.exists(file.path(call, "invocation.json"))) call else ""
  }, character(1))
  # Recovery has just validated this one record. It may hand that observation
  # directly to retirement, but it never survives a ledger/payload mutation.
  observed <- workspace$validated_record
  # One owned read connection retains the existing bounded graph observation
  # across ledger retirement. Each lookup still freshly checks headers,
  # certificates and SQLite epochs; a DB mutation invalidates that observation.
  read_connection <- .wb_sqlite_aux_read_connect(workspace$bundle$con)
  on.exit(DBI::dbDisconnect(read_connection), add = TRUE)
  read_connection@ref$wb_publication_objects <- workspace$object_observations
  read_connection@ref$wb_retirement_tables <- new.env(parent = emptyenv())
  if (length(workspace$graph_connections)) {
    restore <- .wb_graph_aggregate_connection_budget(
      c(workspace$graph_connections, list(read_connection)),
      .wb_graph_effective_budgets(workspace$bundle$con))
    on.exit(restore(), add = TRUE, after = FALSE)
  }
  for (call in unique(c(calls[nzchar(calls)], observed$path))) {
    result <- if (!is.null(observed) && identical(observed$path, call))
      observed$result else .wb_operation_pack_record_validate(call, bundle = workspace$bundle,
        .read_connection = read_connection)
    .wb_operation_pack_assert(isTRUE(result$ok), "PRIMITIVE_OUTPUT_INVALID", "Committed table retirement validation failed.")
    if (!.wb_promotion_retirement_pending(call, result)) next
    selected <- paths[calls == call]
    selected <- selected[basename(dirname(selected)) %in% result$published_outputs]
    ledger <- result$ledger
    selected_names <- basename(dirname(selected))
    ledger$outputs <- lapply(ledger$outputs, function(output) {
      if (output$name %in% selected_names) .wb_promotion_retirement_reference(output) else output
    })
    if (!identical(ledger, result$ledger)) .wb_pack_write_ledger(ledger, call)
    for (path in selected) {
      .wb_promotion_transaction_fault("before_retire_payload", workspace = workspace, path = path)
      if (file.exists(path) || dir.exists(path)) {
        unlink(path, recursive = TRUE, force = TRUE)
      }
      .wb_promotion_transaction_fault("after_retire_payload", workspace = workspace, path = path)
    }
    # Re-observe after publication/deletion and fault hooks, even if a payload
    # was already absent. Never reuse the pre-mutation invocation observation.
    checked <- .wb_operation_pack_record_validate(call, bundle = workspace$bundle,
        .read_connection = read_connection)
    .wb_operation_pack_assert(isTRUE(checked$ok), "PRIMITIVE_OUTPUT_INVALID", "Committed retirement changed invocation validity.")
    # Numerical staging copies retire only here, after exact invocation/output
    # publication has been authenticated by the ordinary receipt owner. A
    # retained source path supplied to another promotion is never a candidate.
    for (output in checked$ledger$outputs) if (output$kind == "cell_vector_family" &&
        output$name %in% checked$published_outputs) {
      candidate <- file.path(call, "outputs", output$name, "values.h5")
      if (!file.exists(candidate)) next
      native <- .wb_pack_published_primitive(workspace$bundle, checked$ledger$run_id,
        output$name, .read_connection = read_connection)$value
      .wb_operation_pack_assert(.wb_family_rectangular(native) && !.wb_family_owned(native),
        "PRIMITIVE_OUTPUT_INVALID", "Family staging copy has no exact retained compact primary.")
      primary <- .wb_family_payload_file(workspace$bundle, native, verify = TRUE)
      primary <- normalizePath(primary, winslash = "/", mustWork = TRUE)
      .wb_operation_pack_assert(!.wb_path_inside(primary, call) &&
        identical(.wb_prov_sha256_file(candidate), native$rectangular$payload$sha256),
        "PRIMITIVE_OUTPUT_INVALID", "Family staging copy differs from its authenticated retained primary.")
      .wb_promotion_transaction_fault("before_retire_payload", workspace = workspace, path = candidate)
      unlink(candidate, force = TRUE)
      .wb_promotion_transaction_fault("after_retire_payload", workspace = workspace, path = candidate)
    }
    # A matrix may keep its sole primary fragments in the invocation. That
    # does not make an authenticated duplicate input-model tree primary.
    reads <- file.path(call, "model_payload_reads")
    if (isTRUE(checked$ok) && dir.exists(reads) &&
        isTRUE(.wb_pack_published_primitive(workspace$bundle, checked$ledger$run_id)$committed)) {
      model_inputs <- Filter(function(input) identical(input$kind, "model_ref"), checked$ledger$inputs)
      authorities <- lapply(model_inputs, function(input) {
        reference <- input$source$reference %||% ""
        if (startsWith(reference, "artifact:")) {
          model <- wb_art_load(workspace$bundle, sub("^artifact:", "", reference), expected_kind = "model_ref")
        } else {
          # Staged ancestry remains the exact recorded run/output occurrence.
          # Authenticate its committed output; equal bytes are not authority.
          parts <- strsplit(sub("^run:", "", reference), "/", fixed = TRUE)[[1L]]
          .wb_operation_pack_assert(startsWith(reference, "run:") && length(parts) == 2L &&
            all(nzchar(parts)), "PRIMITIVE_OUTPUT_INVALID", "Input-model source reference is unavailable.")
          retained <- .wb_pack_published_primitive(workspace$bundle, parts[[1L]], parts[[2L]])
          if (isTRUE(retained$published)) model <- retained$value else {
            # An unselected ancestor is a committed invocation output, not a
            # public artifact. Resolve that exact occurrence before using its
            # primary tree as authority for retiring a duplicate read tree.
            producer <- .wb_pack_call_path(workspace$bundle, parts[[1L]])
            checked_source <- .wb_operation_pack_record_validate(producer,
              load_payloads = TRUE, bundle = workspace$bundle)
            verification_stages <- Filter(is.environment, lapply(
              checked_source$retained_payloads, function(value) attr(value, "graph_stage", exact = TRUE)))
            on.exit(for (stage in verification_stages) .wb_graph_stage_discard(stage), add = TRUE)
            model <- checked_source$retained_payloads[[parts[[2L]]]]
            occurrence <- input$source$producer_occurrence
            .wb_operation_pack_assert(isTRUE(retained$committed) && isTRUE(checked_source$ok) &&
              identical(checked_source$ledger$completion, "complete") &&
              identical(checked_source$ledger$run_id, parts[[1L]]) &&
              identical(model$kind, "model_ref") &&
              identical(occurrence$run_id, parts[[1L]]) && identical(occurrence$output, parts[[2L]]),
              "PRIMITIVE_OUTPUT_INVALID", "Internal input-model source differs from its exact committed invocation output.")
            rows <- DBI::dbGetQuery(workspace$bundle$con, paste0(
              "SELECT o.primitive_kind,o.content_sha256,o.content_identity_scheme FROM prov_run_outputs o ",
              "JOIN prov_heads h ON h.snapshot_id=o.snapshot_id JOIN prov_commits c ON c.commit_id=h.commit_id ",
              "WHERE o.run_id=? AND o.output_name=? AND c.state='complete';"), params = as.list(parts))
            identity <- .wb_prov_payload_identity(workspace$bundle, model)
            .wb_operation_pack_assert(nrow(rows) > 0L && all(rows$primitive_kind == "model_ref") &&
              all(rows$content_sha256 == identity$content_sha256) &&
              all(rows$content_identity_scheme == identity$content_identity_scheme) &&
              identical(input$source$content_identity$sha256, identity$content_sha256) &&
              identical(input$source$content_identity$scheme, identity$content_identity_scheme),
              "PRIMITIVE_OUTPUT_INVALID", "Internal input-model identity differs from its committed output or consumer occurrence.")
          }
          .wb_operation_pack_assert(identical(model$kind, "model_ref"),
            "PRIMITIVE_OUTPUT_INVALID", "Input-model source has no authenticated retained output.")
        }
        primary <- model$model_tree_root %||% model$model_path
        if (!.wb_path_is_absolute(primary)) primary <- file.path(workspace$bundle$dir, primary)
        primary <- normalizePath(primary, winslash = "/", mustWork = TRUE)
        .wb_operation_pack_assert(!.wb_path_inside(primary, reads), "PRIMITIVE_OUTPUT_INVALID",
          "Input-model read tree is still an authoritative primary and is preserved.")
        source <- .wb_operation_pack_v3_model_tree_source(workspace$bundle, model, model$engine, model$model_type)
        manifest <- source$manifest
        if (isTRUE(source$temporary)) unlink(source$root, recursive = TRUE, force = TRUE)
        manifest
      })
      copies <- file.path(list.dirs(reads, recursive = FALSE, full.names = TRUE), "tree")
      for (copy in copies) {
        matches <- vapply(authorities, function(manifest) isTRUE(tryCatch(
          identical(.wb_operation_pack_v3_model_tree_manifest(copy, manifest$engine,
            manifest$model_type, manifest$primary_path), manifest), error = function(e) FALSE)), logical(1))
        .wb_operation_pack_assert(any(matches), "PRIMITIVE_OUTPUT_INVALID",
          "Input-model read tree has no equal authenticated retained primary and is preserved.")
      }
      for (copy in copies) {
        unlink(copy, recursive = TRUE, force = TRUE)
        if (!length(list.files(dirname(copy), all.files = TRUE, no.. = TRUE))) unlink(dirname(copy), recursive = TRUE)
      }
      if (!length(list.files(reads, all.files = TRUE, no.. = TRUE))) unlink(reads, recursive = TRUE)
    }
    if (isTRUE(checked$ok) && all(vapply(checked$ledger$outputs, `[[`, character(1), "name") %in% checked$published_outputs)) {
      for (output in checked$ledger$outputs) if (output$kind == "graph") {
        unlink(file.path(call, "outputs", output$name, "graph.h5"), force = TRUE)
        unlink(file.path(call, "outputs", output$name, "payload.json"), force = TRUE)
      }
      for (output in checked$ledger$outputs) if (output$kind == "model_ref") {
        native <- .wb_pack_published_primitive(workspace$bundle, checked$ledger$run_id, output$name)$value
        primary <- normalizePath(native$model_tree_root, winslash = "/", mustWork = TRUE)
        .wb_operation_pack_assert(!.wb_path_inside(primary, call), "PRIMITIVE_OUTPUT_INVALID", "Primary managed model must be outside its invocation before retirement.")
        unlink(file.path(call, "outputs", output$name, "model_tree"), recursive = TRUE, force = TRUE)
      }
      unlink(file.path(call, "model_payload_reads"), recursive = TRUE, force = TRUE)
    }
  }
  for (path in paths[!nzchar(calls)]) {
    .wb_promotion_transaction_fault("before_retire_payload", workspace = workspace, path = path)
    if (file.exists(path) || dir.exists(path)) unlink(path, recursive = TRUE, force = TRUE)
    .wb_promotion_transaction_fault("after_retire_payload", workspace = workspace, path = path)
  }
  invisible(TRUE)
}

.wb_promotion_workspace_path <- function(workspace, final_rel) {
  .wb_assert(inherits(workspace, "wb_promotion_workspace"), "workspace must be wb_promotion_workspace")
  final_rel <- as.character(final_rel)[1]
  status <- .wb_path_status(workspace$bundle$dir,final_rel,expected_type="either",must_exist=FALSE,
                            purpose="promotion final payload")
  .wb_assert(isTRUE(status$ok),paste0(status$code,": final_rel must be bundle-relative and contained"))
  final_rel <- status$relative
  final_abs <- status$absolute
  .wb_assert(!file.exists(final_abs) && !dir.exists(final_abs), paste0("Promotion final path already exists: ", final_rel))
  pending_abs <- file.path(workspace$pending_root, final_rel)
  dir.create(dirname(pending_abs), recursive = TRUE, showWarnings = FALSE)
  workspace$mappings[[final_rel]] <- list(pending = pending_abs, final = final_abs)
  pending_abs
}

# SQLite rolls back the commit row on process exit. Seal the exact private
# generation while all external outputs are staged. Invalidate this evidence
# before the first move, so a partially published tree cannot qualify.
.wb_promotion_private_digest <- function(root, preparing = FALSE) {
  paths <- as.character(fs::dir_ls(root, all = TRUE, recurse = TRUE, follow = FALSE))
  types <- as.character(fs::file_info(paths, follow = FALSE)$type)
  .wb_assert(all(types %in% c("file", "directory")), "Unsafe private promotion entry preserved.")
  relative <- substring(paths, nchar(root) + 2L)
  indices <- order(relative, method = "radix")
  if (preparing) indices <- indices[relative[indices] != ".preparing"]
  inventory <- lapply(indices[relative[indices] != ".unpublished"], function(i)
    list(path = relative[i], type = types[i],
      sha256 = if (types[i] == "file") .wb_prov_sha256_file(paths[i])))
  .wb_prov_sha256_object(list(version = 1L, commit = basename(root), inventory = inventory))
}

.wb_promotion_preparing <- function(bundle, entry) {
  id <- basename(entry)
  marker <- file.path(entry, ".preparing")
  seal <- file.path(entry, ".unpublished")
  if (!grepl("^commit_[0-9]{8}_[0-9]{6}_[a-zA-Z0-9]{8}$", id) ||
      file.exists(seal) || !is.na(Sys.readlink(seal)) ||
      !identical(as.character(fs::file_info(marker, follow = FALSE, fail = FALSE)$type), "file") ||
      !identical(readBin(marker, "raw", nchar(id) + 2L), charToRaw(paste0(id, "\n"))))
    return(FALSE)
  paths <- fs::dir_ls(entry, all = TRUE, recurse = TRUE, follow = FALSE)
  all(fs::file_info(paths, follow = FALSE)$type %in% c("file", "directory")) &&
    !nrow(DBI::dbGetQuery(bundle$con, "SELECT 1 FROM prov_heads WHERE commit_id=? LIMIT 1",
      params = list(id)))
}

.wb_promotion_end_preparation <- function(workspace) {
  .wb_assert(file.remove(file.path(workspace$pending_root, ".preparing")),
    "Could not close private promotion preparation.")
}

.wb_promotion_seal_private <- function(workspace) {
  root <- workspace$pending_root
  marker <- file.path(root, ".unpublished")
  .wb_assert(!file.exists(marker) && is.na(Sys.readlink(marker)),
    "Unexpected private promotion marker.")
  seal <- .wb_promotion_private_digest(root, preparing = TRUE)
  .wb_promotion_end_preparation(workspace)
  writeLines(seal, marker)
  workspace$seal <- marker
}

.wb_promotion_private_rollback <- function(bundle, entry) {
  id <- basename(entry)
  marker <- file.path(entry, ".unpublished")
  if (!grepl("^commit_[0-9]{8}_[0-9]{6}_[a-zA-Z0-9]{8}$", id) ||
      !identical(as.character(fs::file_info(marker, follow = FALSE, fail = FALSE)$type), "file") ||
      !isTRUE(file.size(marker) == 65L)) return(FALSE)
  heads <- DBI::dbGetQuery(bundle$con, "SELECT 1 FROM prov_heads WHERE commit_id=? LIMIT 1",
    params = list(id))
  !nrow(heads) && identical(readBin(marker, "raw", 65L),
    charToRaw(paste0(.wb_promotion_private_digest(entry), "\n")))
}

.wb_promotion_workspace_publish <- function(workspace) {
  if (is.null(workspace$seal)) .wb_promotion_end_preparation(workspace)
  if (!is.null(workspace$seal))
    .wb_assert(file.remove(workspace$seal), "Could not invalidate private promotion marker.")
  final_paths <- names(workspace$mappings)
  for (i in seq_along(final_paths)) {
    final_rel <- final_paths[i]
    m <- workspace$mappings[[final_rel]]
    .wb_assert(file.exists(m$pending) || dir.exists(m$pending), paste0("Missing pending payload: ", m$pending))
    dir.create(dirname(m$final), recursive = TRUE, showWarnings = FALSE)
    .wb_assert(!file.exists(m$final) && !dir.exists(m$final), paste0("Promotion final path already exists: ", m$final))
    if (isTRUE(workspace$target_reproduction_atomicity)) {
      .wb_target_reproduction_atomicity_hook(
        "during_payload_publication", workspace = workspace,
        final_rel = final_rel, publication_index = i
      )
    }
    hook <- getOption("scworkbench.promotion_workspace_publish_hook", NULL)
    if (is.function(hook)) hook(workspace, final_rel)
    ok <- file.rename(m$pending, m$final)
    .wb_assert(isTRUE(ok), paste0("Failed to publish promotion payload: ", m$final))
    workspace$published <- c(workspace$published, m$final)
  }
  workspace
}

.wb_promotion_workspace_cleanup <- function(workspace) {
  if (!is.null(workspace$move_marker)) {
    # Never infer rollback from an error alone. The receipt may have reached
    # SQLite or a destination may no longer be the file we just moved.
    plan <- .wb_save_move_check(workspace$bundle, workspace$pending_root)
    .wb_assert(!is.null(plan) && !plan$committed &&
      setequal(vapply(plan$moved, `[[`, character(1), "final"), workspace$published),
      "Could not verify an interrupted save. Files preserved.")
  }
  if (dir.exists(workspace$pending_root)) unlink(workspace$pending_root, recursive = TRUE, force = TRUE)
  for (path in workspace$published) if (file.exists(path) || dir.exists(path)) unlink(path, recursive = TRUE, force = TRUE)
  invisible(TRUE)
}

.wb_promotion_workspace_final_rel_for_source <- function(workspace, source_path) {
  raw <- gsub("\\\\", "/", as.character(source_path %||% "")[1])
  if (!nzchar(raw)) return(NULL)
  source_path <- normalizePath(raw, winslash = "/", mustWork = FALSE)
  for (final_rel in names(workspace$mappings)) {
    mapped <- as.character(workspace$mappings[[final_rel]]$source %||% "")[1]
    if (!.wb_path_is_absolute(raw) && nzchar(mapped) &&
        endsWith(gsub("\\\\", "/", mapped), paste0("/", raw)))
      return(final_rel)
    if (nzchar(mapped) && identical(mapped, source_path)) return(final_rel)
    if (nzchar(mapped) && dir.exists(mapped) &&
        startsWith(source_path, paste0(mapped, "/"))) {
      suffix <- substring(source_path, nchar(mapped) + 2L)
      return(file.path(final_rel, suffix))
    }
  }
  NULL
}

# A rename changes ctime and the absolute path. Bind the unchanged physical
# identity and relative tree instead. Recovery only quarantines these copies,
# and never promotes or deletes bytes on the strength of the stamp.
.wb_save_move_stamp <- function(root) {
  paths <- if (dir.exists(root)) c(root, sort(as.character(fs::dir_ls(root,
    all = TRUE, recurse = TRUE, follow = FALSE)), method = "radix")) else root
  info <- fs::file_info(paths, follow=FALSE)
  type <- as.character(info$type)
  .wb_assert(all(type %in% c("file","directory")) &&
    all(info$hard_links[type == "file"] == 1), "Unsafe save payload.")
  digest::digest(list(substring(paths, nchar(root) + 1L), type, as.numeric(info$size),
    as.numeric(info$device_id), as.numeric(info$inode), as.numeric(info$modification_time)),
    algo = "sha256")
}

.wb_save_move_begin <- function(workspace, intent) {
  moves <- lapply(names(workspace$mappings), function(path)
    list(path=path, stamp=.wb_save_move_stamp(workspace$mappings[[path]]$pending)))
  # This is control metadata only. The original, sealed stage stays intact.
  marker <- file.path(workspace$pending_root, ".moving")
  .wb_session_atomic_json(list(commit_id=intent$commit_id, token=intent$token,
    moves=moves, seal=digest::digest(list(intent$commit_id, intent$token, moves),
      algo="sha256")), marker)
  workspace$move_marker <- marker
}

.wb_save_move_check <- function(bundle, entry) {
  marker <- file.path(entry, ".moving")
  if (!file.exists(marker)) return(NULL)
  id <- basename(entry)
  .wb_assert(grepl("^commit_[0-9]{8}_[0-9]{6}_[a-zA-Z0-9]{8}$", id) &&
    isTRUE(.wb_path_status(bundle$dir, file.path("provenance",".pending",id,".moving"),
      expected_type="file", must_exist=TRUE, purpose="save journal")$ok) &&
    !nzchar(Sys.readlink(entry)) && !nzchar(Sys.readlink(marker)), "Unsafe save journal.")
  x <- jsonlite::read_json(marker, simplifyVector=FALSE)
  .wb_assert(identical(x$commit_id, id) && is.character(x$token) &&
    length(x$token)==1L && nzchar(x$token) && is.list(x$moves) &&
    identical(x$seal, digest::digest(list(id, x$token, x$moves), algo="sha256")),
    "Invalid save journal. Unresolved files preserved.")
  state <- DBI::dbGetQuery(bundle$con, "SELECT state FROM prov_commits WHERE commit_id=?", params=list(id))
  if (nrow(state)) {
    .wb_assert(identical(state$state, "complete") &&
      !is.null(.wb_save_receipt(bundle$con, id, x$token)), "Incomplete save receipt.")
    return(list(committed=TRUE, marker=marker))
  }
  .wb_assert(!nrow(DBI::dbGetQuery(bundle$con, "SELECT 1 FROM prov_heads WHERE commit_id=? LIMIT 1",
    params=list(id))), "Inconsistent save history.")
  protected <- .wb_stage_payload_paths(bundle$con)
  moved <- list()
  for (m in x$moves) {
    rel <- m$path
    .wb_assert(is.character(rel) && length(rel)==1L &&
      grepl("^(operation_calls|mat|artifact_payloads|artifact_models|space_payloads|models)/.+", rel) &&
      !grepl("(^|/)[.]pending(/|$)", rel) &&
      !any(protected == rel | startsWith(protected, paste0(rel, "/")) |
        startsWith(rel, paste0(protected, "/"))), "Save journal overlaps existing storage.")
    stage <- .wb_path_status(entry, rel, expected_type="either", must_exist=FALSE, purpose="save rollback")
    final <- .wb_path_status(bundle$dir, rel, expected_type="either", must_exist=FALSE, purpose="save rollback")
    .wb_assert(isTRUE(stage$ok) && isTRUE(final$ok) && identical(final$relative,rel) &&
      xor(stage$exists,final$exists), "Missing or conflicting save payload. Files preserved.")
    root <- .wb_transition_exact_path(if (final$exists) bundle$dir else entry, rel, "either")
    .wb_assert(identical(.wb_save_move_stamp(root),m$stamp),
      "Interrupted save payload changed. Files preserved.")
    if (startsWith(rel,"operation_calls/")) {
      .wb_assert(identical(dirname(rel), "operation_calls"), "Unsafe invocation root.")
      run <- jsonlite::read_json(file.path(root,"invocation.json"))$run_id
      .wb_assert(is.character(run) && length(run)==1L && !.wb_run_is_committed(bundle,run),
        "Preserving an already published invocation.")
    }
    if (final$exists) {
      .wb_transition_exact_path(entry, dirname(rel), "directory")
      moved[[rel]] <- list(final=final$absolute,pending=stage$absolute)
    }
  }
  list(committed=FALSE, marker=marker, moved=moved)
}

.wb_save_move_preserve <- function(plan) {
  if (isTRUE(plan$committed)) {
    .wb_assert(file.remove(plan$marker), "Could not retire completed save journal.")
  } else for (m in plan$moved) {
    .wb_assert(!file.exists(m$pending) && file.rename(m$final,m$pending),
      "Could not return incomplete save to quarantine. Files preserved.")
  }
}
