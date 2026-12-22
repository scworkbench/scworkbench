# The ordinary registry is separate from the invocation ledger. Snapshot
# exact payload roots only, never a search path into the source directory.
.wb_stage_payload_paths <- function(con) {
  paths <- function(table, column = "path") {
    if (!.wb_table_exists(con, table)) return(character())
    DBI::dbGetQuery(con, paste("SELECT DISTINCT", column, "FROM", table))[[1L]]
  }
  selected <- c(paths("matrix_fragments"), paths("matrices"), paths("space_payloads"),
    paths("artifact_model_ref","model_path"), paths("artifact_umap_model","model_path"),
    paths("space_models","model_path"), paths("analysis_capsules","manifest_path"),
    paths("analysis_capsules","script_path"), paths("analysis_capsule_outputs"))
  if (.wb_table_exists(con,"artifacts")) {
    ids <- DBI::dbGetQuery(con, paste("SELECT artifact_id,type FROM artifacts",
      "WHERE type IN ('graph','cell_vector_family');"))
    for (i in seq_len(nrow(ids))) {
      id <- ids$artifact_id[[i]]
      if (ids$type[[i]] == "graph") selected <- c(selected,
        file.path("artifact_payloads",paste0(id,".h5"))) else selected <- c(selected,
          file.path("artifact_payloads",id,c("payload.rds","values.h5")))
    }
  }
  # Absolute legacy paths are inventory-only. No grant to the database,
  # manifest, unrelated files, pending writes or arbitrary bundle roots.
  unique(selected[!is.na(selected) & grepl(
    "^(mat|models|artifact_models|artifact_payloads|space_payloads|analysis/capsules)/.+",
    selected)])
}

# Bind the physical version (including leaf names, device/inode and ctime)
# without reading scientific bytes during snapshot. Scientific content hashes
# are still checked by the respective payload readers and provenance validators.
.wb_stage_payload_stamp <- function(path) {
  files <- if (dir.exists(path)) c(path, sort(as.character(fs::dir_ls(path,
    all=TRUE, recurse=TRUE, follow=FALSE)), method="radix")) else path
  info <- fs::file_info(files, follow=FALSE, fail=FALSE)
  type <- as.character(info$type)
  .wb_assert(all(type %in% c("file","directory")) &&
    all(info$hard_links[type == "file"] == 1), "Unsafe inherited payload entry.")
  digest::digest(list(files, type, as.numeric(info$size), as.numeric(info$device_id),
    as.numeric(info$inode), as.numeric(info$modification_time),
    as.numeric(info$change_time)), algo="sha256")
}

.wb_stage_payload_capture <- function(bundle) {
  paths <- .wb_stage_payload_paths(bundle$con)
  stamps <- lapply(paths, function(rel) {
    status <- .wb_path_status(bundle$dir, rel, must_exist=FALSE, purpose="snapshot payload")
    .wb_assert(isTRUE(status$ok) && !grepl("(^|/)\\.pending(/|$)",rel),
               "Unsafe payload in source registry.")
    # Retired rows and older inline artifacts may lack a physical file.
    # Record absence as well, so future files cannot acquire this identity.
    if (!status$exists) return(NA_character_)
    .wb_stage_payload_stamp(.wb_transition_exact_path(bundle$dir,rel,"either"))
  })
  names(stamps) <- paths
  stamps
}

.wb_stage_payload_owner <- function(bundle, rel, expected_type) {
  index <- .wb_stage_index(bundle)
  if (is.null(index)) return(NULL)
  seal <- index$payloads[[rel]]
  if (is.null(seal)) return(NULL)
  .wb_assert(!is.na(seal), "Source payload absent at snapshot.")
  shadow <- file.path(bundle$dir, rel)
  .wb_assert(!file.exists(shadow) && is.na(Sys.readlink(shadow)),
             "Private file shadows an inherited payload.")
  root <- index$source
  .wb_assert(identical(root, normalizePath(root, mustWork=TRUE)),
             "STAGE_SOURCE_CHANGED: snapshot owner changed.")
  path <- .wb_transition_exact_path(root, rel, expected_type)
  .wb_assert(identical(seal, .wb_stage_payload_stamp(path)),
             "STAGE_SOURCE_CHANGED: inherited payload changed since snapshot.")
  list(scope="committed", root=root, relative=rel, absolute=path,
       transition_id=NULL, seal=seal)
}

# Validate before reopening SQLite or allowing recovery to touch a private path.
# The same test applies under both writer locks immediately before publication.
.wb_stage_payload_check <- function(stage_dir, index) {
  if (is.null(index)) return(invisible(TRUE))
  stage <- list(dir=stage_dir,stage_index=index)
  entries <- fs::dir_ls(stage_dir, all=TRUE, recurse=TRUE, follow=FALSE)
  info <- fs::file_info(entries, follow=FALSE, fail=FALSE)
  type <- as.character(info$type)
  .wb_assert(all(type %in% c("file","directory")) &&
             all(info$hard_links[type=="file"] == 1),
             "Unsafe link or special file in private stage.")
  for (rel in names(index$payloads)) {
    if (!is.na(index$payloads[[rel]])) .wb_stage_payload_owner(stage,rel,"either")
  }
  invisible(TRUE)
}
