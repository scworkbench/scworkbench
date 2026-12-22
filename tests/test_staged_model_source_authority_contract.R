source(if (dir.exists("tests/fixtures")) "tests/fixtures/matrix_model_support.R" else
  "fixtures/matrix_model_support.R", local = TRUE)

# Keep the explicit fixture route for external qualification. The standalone
# route uses the deterministic matrix model fixture and its two provenance heads.
test_staged_model_source_authority_contract <- function(source_dir = NULL,
    artifact_id = NULL, output_root = tempfile("model-authority-")) {
  if (is.null(source_dir) && is.null(artifact_id)) {
    f <- .matrix_model_case("retained")
    on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
    on.exit(wb_session_discard(f$fit$session), add = TRUE, after = FALSE)
    kept <- wb_session_promote_current(f$bundle, f$fit$session, outputs = "model")
    artifact_id <- kept$promoted$artifact_id[kept$promoted$output == "model"]
    source_dir <- f$bundle$dir
    wb_close_bundle(f$bundle)
  }
  stopifnot(length(source_dir) == 1L, length(artifact_id) == 1L)
  dir.create(output_root, recursive = TRUE)
  path <- file.path(output_root, "source.bundle")
  fs::dir_copy(source_dir, path)
  files <- function(root) {
    paths <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = TRUE, no.. = TRUE)
    paths <- paths[!file.info(paths)$isdir]
    setNames(vapply(paths, function(f) digest::digest(file = f, algo = "sha256"), character(1)),
      substring(paths, nchar(root) + 2L))
  }
  before <- files(path); b <- wb_open_bundle(path); sessions <- list()
  on.exit({for (s in sessions) try(wb_session_discard(s), silent = TRUE);
    try(wb_close_bundle(b), silent = TRUE)}, add = TRUE)
  original <- wb_art_load(b, artifact_id, expected_kind = "model_ref")
  model_before <- files(original$model_tree_root)
  stored <- DBI::dbGetQuery(b$con, "SELECT model_path FROM artifact_model_ref WHERE artifact_id=?;",
    params = list(artifact_id))$model_path[[1L]]
  cases <- list()
  for (fault in c("none", "path_only", "wrong_kind", "missing_model_row", "model_metadata",
      "producer_anchor", "link_same_bytes_elsewhere", "dangling_link", "private_corruption",
      "mixed_private_and_links")) {
    cat("MODEL_AUTHORITY_CASE", fault, "\n"); flush.console()
    staged <- .wb_session_stage_bundle(b, wb_session_new()); sessions[[length(sessions)+1L]] <- staged$session
    stage <- staged$bundle; root <- file.path(stage$dir, stored)
    entries <- vapply(original$model_tree_manifest$entries, `[[`, character(1), "path")
    leaf <- file.path(root, entries[[1L]])
    owner <- .wb_read_owner(stage, stored, "directory")
    stopifnot(identical(owner$scope, "committed"), identical(owner$absolute, original$model_tree_root),
      !file.exists(root), is.na(Sys.readlink(root)))
    if (fault %in% c("link_same_bytes_elsewhere", "dangling_link", "private_corruption", "mixed_private_and_links"))
      stopifnot(dir.create(dirname(leaf), recursive = TRUE))
    if (fault == "path_only") stage$staging_source_bundle <- NULL
    if (fault == "wrong_kind") DBI::dbExecute(stage$con,
      "UPDATE artifacts SET type='obs_table' WHERE artifact_id=?;", params = list(artifact_id))
    if (fault == "missing_model_row") DBI::dbExecute(stage$con,
      "DELETE FROM artifact_model_ref WHERE artifact_id=?;", params = list(artifact_id))
    if (fault == "model_metadata") DBI::dbExecute(stage$con,
      "UPDATE artifact_model_ref SET in_space_id='different_source' WHERE artifact_id=?;", params = list(artifact_id))
    if (fault == "producer_anchor") {
      other <- DBI::dbGetQuery(stage$con, "SELECT snapshot_id FROM prov_heads WHERE snapshot_id!=(SELECT provenance_snapshot_id FROM artifacts WHERE artifact_id=?) LIMIT 1;",
        params = list(artifact_id))$snapshot_id
      stopifnot(length(other) == 1L)
      DBI::dbExecute(stage$con, "UPDATE artifacts SET provenance_snapshot_id=? WHERE artifact_id=?;",
        params = list(other, artifact_id))
    }
    if (fault == "link_same_bytes_elsewhere") {
      copy <- file.path(output_root, "same-bytes-unrelated");file.copy(file.path(original$model_tree_root, entries[[1L]]), copy)
      unlink(leaf);stopifnot(file.symlink(copy, leaf))
    }
    if (fault == "dangling_link") stopifnot(file.symlink(file.path(output_root,"missing"), leaf))
    if (fault %in% c("private_corruption", "mixed_private_and_links")) {
      unlink(leaf);stopifnot(file.copy(file.path(original$model_tree_root, entries[[1L]]), leaf))
      Sys.chmod(leaf, "0644")
      if (fault == "private_corruption") {
        raw <- readBin(leaf, "raw", file.info(leaf)$size);raw[[1L]] <- as.raw(bitwXor(as.integer(raw[[1L]]), 1L));writeBin(raw, leaf)
      } else {
        stopifnot(file.symlink(file.path(original$model_tree_root, entries[[1L]]),
          file.path(root, "unexpected-link")))
      }
    }
    t <- system.time(value <- tryCatch(wb_art_load(stage, artifact_id,
      expected_kind = "model_ref"), error = identity))
    if (fault %in% c("none", "path_only")) {
      stopifnot(!inherits(value, "error"), identical(value$model_tree_manifest, original$model_tree_manifest),
        identical(value$model_payload_manifest_identity, original$model_payload_manifest_identity),
        identical(value$model_tree_root, original$model_tree_root), !file.exists(root), is.na(Sys.readlink(root)))
      # A new staged sibling cannot write through directory links into source.
      sibling <- file.path(dirname(root), "owned-cow-sibling")
      dir.create(dirname(sibling), recursive = TRUE, showWarnings = FALSE)
      writeBin(as.raw(1:3), sibling)
      stopifnot(!file.exists(file.path(dirname(original$model_tree_root), "owned-cow-sibling")))
      private <- file.path(output_root, paste0("read-copy-", fault))
      .wb_operation_pack_v3_copy_model_tree(value$model_tree_root, value$model_tree_manifest, private)
      target <- file.path(private, entries[[1L]]);Sys.chmod(target, "0644");writeBin(as.raw(1:3), target)
      stopifnot(identical(model_before, files(original$model_tree_root)))
      cases[[fault]] <- list(status = "PASS", elapsed = unname(t[["elapsed"]]),
        projected_model_bytes_copied = 0L, stage_payload_absent = TRUE, private_COW = TRUE)
    } else {
      stopifnot(inherits(value, "error"))
      cases[[fault]] <- list(status = "PASS_REJECTED", message = conditionMessage(value),
        code = value$code, elapsed = unname(t[["elapsed"]]))
    }
    wb_session_discard(staged$session);sessions <- list()
  }
  # Missing artifact row remains the separate, legitimate recorded-source path.
  empty <- wb_init_bundle(file.path(output_root, "empty.overlay"))
  empty$staging_source_dir <- b$dir; empty$staging_source_bundle <- b
  stopifnot(identical(wb_art_load(empty, artifact_id, expected_kind = "model_ref")$model_tree_manifest,
    original$model_tree_manifest));wb_close_bundle(empty)
  wb_close_bundle(b);b <- NULL
  stopifnot(identical(before, files(path)))
  for (fault in c("source_producer_content", "source_producer_missing", "source_bytes")) {
    cat("MODEL_AUTHORITY_CASE", fault, "\n"); flush.console()
    control <- file.path(output_root, paste0(fault, ".bundle"))
    fs::dir_copy(source_dir, control); source <- wb_open_bundle(control)
    staged <- .wb_session_stage_bundle(source, wb_session_new())
    if (fault == "source_producer_content") DBI::dbExecute(source$con,
      "UPDATE prov_run_outputs SET content_sha256=? WHERE artifact_id=?;",
      params = list(strrep("0", 64L), artifact_id))
    if (fault == "source_producer_missing") DBI::dbExecute(source$con,
      "DELETE FROM prov_run_outputs WHERE artifact_id=?;", params = list(artifact_id))
    if (fault == "source_bytes") {
      leaf <- file.path(control, stored, original$model_primary_path)
      Sys.chmod(leaf, "0644");raw <- readBin(leaf, "raw", file.info(leaf)$size)
      raw[[1L]] <- as.raw(bitwXor(as.integer(raw[[1L]]), 1L));writeBin(raw, leaf)
    }
    value <- tryCatch(wb_art_load(staged$bundle, artifact_id, expected_kind = "model_ref"), error = identity)
    stopifnot(inherits(value, "error"))
    cases[[fault]] <- list(status = "PASS_REJECTED", message = conditionMessage(value), code = value$code)
    wb_session_discard(staged$session);wb_close_bundle(source)
  }
  jsonlite::write_json(list(status = "PASS_STAGED_MODEL_SOURCE_AUTHORITY", cases = cases,
    source_all_file_hashes_unchanged = TRUE, model_callbacks = 0L, new_fits = 0L),
    file.path(output_root, "RESULT.json"), pretty = TRUE, auto_unbox = TRUE)
  TRUE
}
