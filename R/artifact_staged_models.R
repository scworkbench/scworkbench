# A core session snapshot projects immutable model leaves as links. This is not
# a contained model tree and must never be admitted by the strict tree validator.
# Only this exact projection may read its authenticated committed source instead.
.wb_art_staged_model_root <- function(bundle, artifact_id, stored_path,
    stage_root, value, manifest) {
  source_dir <- as.character(bundle$staging_source_dir %||% "")[1L]
  if (is.na(source_dir) || !nzchar(source_dir)) return(NULL)
  paths <- as.character(fs::dir_ls(stage_root, recurse = TRUE, all = TRUE, follow = FALSE))
  links <- Sys.readlink(paths)
  linked <- !is.na(links) & nzchar(links)
  if (!any(linked)) return(NULL) # Real private COW bytes use the normal validator.
  fail <- function(message) .wb_operation_pack_v3_error(
    "PYBENCH_INPUT_IDENTITY_MISMATCH", message, "resolution")
  stage <- .wb_bundle_root(bundle)
  expected_stage <- file.path(stage, stored_path)
  if (.wb_path_is_absolute(stored_path) ||
      !identical(stage_root, expected_stage) ||
      nzchar(Sys.readlink(stage_root)))
    fail("Staged contained model is not its recorded private projection.")
  relative <- substring(paths, nchar(stage_root) + 2L)
  if (any(!vapply(relative, .wb_operation_pack_v3_safe_model_entry, logical(1))))
    fail("Staged model projection has an unsafe relative entry.")
  directories <- fs::is_dir(paths)
  if (any(linked[directories]) || any(!linked[!directories]) ||
      !setequal(relative[!directories], vapply(manifest$entries, `[[`, character(1), "path")))
    fail("Staged model projection has changed, missing, or unbound entries.")
  .wb_art_staging_source_observe(bundle, source_dir, function(source) {
    # Durability/occurrence evidence comes from a committed reader, never from
    # uncommitted rows in either the overlay or a caller's source transaction.
    reader <- source; reader$con <- .wb_sqlite_aux_read_connect(source$con)
    reader$read_only <- TRUE
    on.exit(DBI::dbDisconnect(reader$con), add = TRUE)
    for (table in c("artifacts", "artifact_model_ref")) {
      query <- paste0("SELECT * FROM ", table, " WHERE artifact_id=?;")
      staged <- DBI::dbGetQuery(bundle$con, query, params = list(artifact_id))
      native <- DBI::dbGetQuery(reader$con, query, params = list(artifact_id))
      if (nrow(staged) != 1L || !identical(staged, native))
        fail("Staged model registry differs from its exact committed source artifact.")
    }
    staged_producer <- .wb_certificate_producer(bundle$con, "artifact", artifact_id)
    producer <- .wb_certificate_producer(reader$con, "artifact", artifact_id)
    occurrence <- function(x) list(status = x$status, run_id = x$run_id,
      snapshot_id = x$snapshot_id, output = x$output)
    if (!identical(producer$status, "available") ||
        !identical(occurrence(staged_producer), occurrence(producer)))
      fail("Staged model differs from its exact native producer occurrence.")
    completed <- DBI::dbGetQuery(reader$con, paste0(
      "SELECT 1 FROM prov_run_outputs o JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
      "JOIN prov_commits c ON c.commit_id=h.commit_id WHERE o.artifact_id=? ",
      "AND o.snapshot_id=? AND o.run_id=? AND o.output_name=? ",
      "AND o.primitive_kind='model_ref' AND c.state='complete';"),
      params = list(artifact_id, producer$snapshot_id, producer$run_id,
        producer$output$output_name))
    if (nrow(completed) != 1L) fail("Staged model lacks its actual completed native producer.")
    root <- .wb_bundle_path_require(reader, stored_path, expected_type = "directory",
      must_exist = TRUE, purpose = "committed staged model source")
    expected <- file.path(root, relative[!directories])
    if (!identical(unname(links[!directories]), unname(expected)))
      fail("Staged model link is not its exact recorded source entry.")
    # This existing owner validates strict regular source bytes, the manifest,
    # and the model's actual producer content identity. Equal bytes elsewhere
    # are never an alternative source, and no model tree is copied here.
    source_value <- value
    source_value$model_path <- root; source_value$model_tree_root <- root
    source_value$model_tree_manifest <- manifest
    checked <- .wb_operation_pack_v3_model_tree_source(reader, source_value,
      value$engine, value$model_type)
    if (!identical(checked$root, root) || !identical(checked$manifest, manifest))
      fail("Staged model source differs from its authenticated contained tree.")
    root
  })
}
