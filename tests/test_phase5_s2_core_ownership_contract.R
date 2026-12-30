test_phase5_s2_core_ownership_contract <- function() {
  legacy <- c(
    "trajectory_de", "trajectory_smooth", "trajectory_signature_smooth",
    "trajectory_geneset_dynamics", "trajectory_vector_smooth",
    "trajectory_signal_dynamics"
  )
  explicit <- c("trajectory_geneset_dynamics_explicit", "trajectory_signal_dynamics_explicit")
  available <- wb_list_ops()
  stopifnot(!any(c(legacy, explicit) %in% available))
  for (name in legacy) {
    err <- try(wb_op_interface(name), silent = TRUE)
    stopifnot(inherits(err, "try-error"))
  }

  inventory <- file.path("tests", "fixtures", "phase5_s2_exact_name_ownership_inventory.jsonl")
  rows <- lapply(readLines(inventory, warn = FALSE), jsonlite::fromJSON)
  header <- rows[[1L]]
  rows <- rows[-1L]
  stopifnot(
    identical(as.character(header$schema), "scworkbench.phase5_s2.exact_name_inventory.v1"),
    identical(as.character(header$source_core_commit), "b8d53a55d9403e1fae813d08fba69125f22fbae6"),
    identical(as.character(header$accepted_pack_commit), "d4fd81a524d6104fa526b4960d5e1498242ad60e"),
    identical(as.character(header$pack_migration_candidate_commit), "ddc3eb7e8582d40418f260df521b86e223d3ebe4"),
    identical(as.integer(header$reference_count), length(rows)),
    setequal(as.character(header$operation_names), legacy),
    setequal(vapply(rows, `[[`, character(1), "operation"), legacy),
    all(vapply(rows, function(x) x$ownership_class %in% c(
      "pack_owned_scientific", "core_owned_synthetic_conformance",
      "pinned_composite", "archival_migration_evidence"
    ), logical(1))),
    all(vapply(rows, function(x) x$disposition %in% c(
      "move", "retain_core", "replace_with_conformance",
      "retain_composite", "archive_migration_evidence"
    ), logical(1))),
    all(vapply(rows, function(x) nzchar(x$destination_path) && nzchar(x$justification), logical(1)))
  )

  # This archive was promoted by the accepted pre-migration core. The current
  # core must inspect its historical source names and terminal values as-is.
  retained <- tempfile("scwb_s2_retained_")
  dir.create(retained)
  on.exit(unlink(retained, recursive = TRUE, force = TRUE), add = TRUE)
  archive <- file.path("tests", "fixtures", "phase5_s2_retained_old_core_bundle.tar.gz")
  stopifnot(identical(digest::digest(archive, file = TRUE, algo = "sha256",
                                  serialize = FALSE),
                      "e6b2a277b2ff614d44f04ab8bbb80fbd3339f82886df8b0168d437733d67051b"))
  utils::untar(archive, exdir = retained)
  root <- file.path(retained, "forge1-s2-retained-bundle")
  db_path <- file.path(root, "db", "app.sqlite")
  before <- digest::digest(db_path, file = TRUE, algo = "sha256")
  refused <- tryCatch(wb_open_bundle(root, read_only = TRUE),
    error = base::identity)
  stopifnot(inherits(refused, "error"),
    grepl("BUNDLE_SCHEMA_UPGRADE_REQUIRED", conditionMessage(refused),
      fixed = TRUE),
    identical(before, digest::digest(db_path, file = TRUE, algo = "sha256")))
  # Exercise the actual upgrade transaction on private copies. A conflicting
  # last table must leave all eight original producer records and ledger intact.
  check_upgrade <- function(change, reject = TRUE) {
    copy <- tempfile(tmpdir = retained)
    stopifnot(file.copy(db_path, copy))
    con <- DBI::dbConnect(RSQLite::SQLite(), copy)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    read_rows <- function() DBI::dbGetQuery(con,
      "SELECT artifact_id, provenance_json FROM artifacts ORDER BY artifact_id;")
    id <- tail(read_rows()$artifact_id, 1L)
    stopifnot(DBI::dbExecute(con, change, params = list(id)) == 1L)
    before_rows <- read_rows()
    result <- tryCatch(scworkbench:::.wb_schema_migrate_connection(con), error = identity)
    if (reject) {
      stopifnot(inherits(result, "error"),
        grepl("unique committed v9 table output", conditionMessage(result), fixed = TRUE),
        identical(read_rows(), before_rows),
        DBI::dbGetQuery(con, "SELECT max(version) FROM bundle_schema_migrations")[[1L]] == 9L)
    } else {
      stopifnot(isTRUE(result$changed),
        identical(tail(read_rows(), 1L), tail(before_rows, 1L)))
      # Reopening an already current schema must never heal missing slots.
      DBI::dbExecute(con, "UPDATE artifacts SET provenance_json=json_remove(provenance_json,'$.output_name');")
      current <- read_rows()
      stopifnot(!scworkbench:::.wb_schema_migrate_connection(con)$changed,
        identical(read_rows(), current))
    }
  }
  check_upgrade("DELETE FROM prov_run_entity_bindings WHERE entity_id=? AND relationship_type='PRODUCES';")
  check_upgrade("UPDATE prov_run_entity_bindings SET binding_name='wrong' WHERE entity_id=? AND relationship_type='PRODUCES';")
  check_upgrade("INSERT INTO prov_run_entity_bindings
    (snapshot_id, commit_id, run_id, direction, binding_name, entity_kind, entity_id, relationship_type, source)
    SELECT snapshot_id, commit_id, run_id, direction, binding_name, entity_kind, 'other', relationship_type, source
    FROM prov_run_entity_bindings WHERE entity_id=? AND relationship_type='PRODUCES';")
  check_upgrade("UPDATE artifacts SET source_op='wrong' WHERE artifact_id=?;")
  check_upgrade("UPDATE artifacts SET provenance_json=json_set(provenance_json,'$.run_id','wrong') WHERE artifact_id=?;")
  check_upgrade("UPDATE prov_run_outputs SET primitive_kind='matrix' WHERE artifact_id=?;")
  check_upgrade("UPDATE prov_run_entity_bindings SET content_hash='wrong' WHERE entity_id=? AND relationship_type='PRODUCES';")
  check_upgrade("UPDATE artifacts SET provenance_json=json_set(provenance_json,'$.output_name','wrong') WHERE artifact_id=?;",
    reject = FALSE)
  check_upgrade("UPDATE artifacts SET provenance_json=json_set(provenance_json,'$.output_name',NULL) WHERE artifact_id=?;",
    reject = FALSE)
  original <- local({
    con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
    values <- DBI::dbGetQuery(con,
      "SELECT artifact_id, provenance_json FROM artifacts ORDER BY artifact_id;")
    DBI::dbDisconnect(con)
    values
  })
  # Upgrade only the extracted copy; the frozen archive retains its v9 bytes.
  writable <- wb_open_bundle(root)
  wb_migrate_bundle(writable)
  wb_close_bundle(writable)
  upgraded <- digest::digest(db_path, file = TRUE, algo = "sha256")
  b <- wb_open_bundle(root, read_only = TRUE)
  on.exit(wb_close_bundle(b), add = TRUE)
  restored <- DBI::dbGetQuery(b$con, "
    SELECT a.artifact_id, a.provenance_json, o.output_name
    FROM artifacts a JOIN prov_run_outputs o ON a.artifact_id=o.artifact_id
    ORDER BY a.artifact_id;")
  stopifnot(nrow(restored) == 8L, identical(original$artifact_id, restored$artifact_id))
  for (i in seq_len(nrow(restored))) {
    expected <- jsonlite::fromJSON(original$provenance_json[[i]], simplifyVector = FALSE)
    stopifnot(!"output_name" %in% names(expected))
    expected$output_name <- restored$output_name[[i]]
    stopifnot(identical(expected,
      jsonlite::fromJSON(restored$provenance_json[[i]], simplifyVector = FALSE)))
  }
  arts <- wb_art_list(b)
  stopifnot(all(legacy[c(1L, 2L, 4L, 6L)] %in% arts$source_op))
  tbls <- DBI::dbGetQuery(b$con, "SELECT artifact_id, table_type FROM artifact_tables")
  stopifnot(all(legacy[c(1L, 2L, 4L, 6L)] %in% tbls$table_type))
  de_id <- tbls$artifact_id[tbls$table_type == "trajectory_de"][[1L]]
  de <- wb_art_load(b, de_id, expected_kind = "feature_table")
  stopifnot(
    identical(as.character(de$table_type), "trajectory_de"),
    identical(as.character(de$table$feature_id), paste0("g", 1:4)),
    identical(as.character(de$table$lineage_id), rep("L1", 4L)),
    identical(upgraded, digest::digest(db_path, file = TRUE, algo = "sha256"))
  )
  stopifnot(!any(legacy %in% wb_list_ops()))
  TRUE
}
