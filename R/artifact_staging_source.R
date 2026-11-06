# Missing-row fallback belongs to the artifact getter, not an exception handler
# around arbitrary decoding/type errors. The recorded source occurrence is the
# only admissible source; no alternate bundle or equal-content lookup is tried.
.wb_art_staging_source_load <- function(bundle, source_dir, artifact_id,
    expected_kind, allow_untrusted_deserialization) {
  .wb_art_staging_source_observe(bundle, source_dir, function(source)
    wb_art_load(source, artifact_id, expected_kind,
      allow_untrusted_deserialization = allow_untrusted_deserialization))
}

# Shared only by the two artifact getter paths that observe the recorded source.
# The callback cannot outlive an owned reader; borrowed live handles stay open.
.wb_art_staging_source_observe <- function(bundle, source_dir, read) {
  root <- normalizePath(source_dir, winslash = "/", mustWork = TRUE)
  source <- bundle$staging_source_bundle
  if (inherits(source, "scworkbench_bundle")) {
    .wb_assert(identical(normalizePath(source$dir, winslash = "/", mustWork = TRUE), root),
      "Staging artifact source handle differs from its recorded source directory.")
    if (!is.null(source$con) && DBI::dbIsValid(source$con))
      return(read(source))
  }
  # A persisted overlay may have no live source handle. Observe its explicitly
  # recorded current source without opening a writer or running recovery. Use
  # the existing immutable reader only when there are no WAL sidecars; otherwise
  # SQLITE_RO must see committed WAL frames, never silently ignore them.
  manifest_path <- .wb_bundle_path_require(root, "manifest.json",
    expected_type = "file", purpose = "staging source manifest")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
  path <- .wb_bundle_path_require(root, manifest$storage$sqlite$path,
    expected_type = "file", purpose = "staging source SQLite database")
  con <- if (!file.exists(paste0(path, "-wal")) && !file.exists(paste0(path, "-shm")))
    .wb_sqlite_connect_immutable(path) else
    DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  status <- .wb_schema_status(con)
  .wb_assert(identical(status$status, "current"),
    paste0("BUNDLE_SCHEMA_UPGRADE_REQUIRED: ", status$message))
  source <- structure(list(dir = root, manifest = manifest, con = con,
    read_only = TRUE), class = "scworkbench_bundle")
  read(source)
}
