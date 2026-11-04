# Existing scalar storage and closure owners; no scientific callback or executor.
test_nullable_scalar_migration_preserves_rows_and_constraints_contract <- function() {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  scworkbench:::.wb_sqlite_configure_connection(con, writable = TRUE)
  DBI::dbExecute(con, "CREATE TABLE artifacts(artifact_id TEXT PRIMARY KEY);")
  DBI::dbExecute(con, "CREATE TABLE cells(cell_id TEXT PRIMARY KEY);")
  DBI::dbExecute(con, "INSERT INTO artifacts VALUES('a');")
  DBI::dbExecute(con, "INSERT INTO cells VALUES('c3'),('c1'),('c2');")
  DBI::dbExecute(con, "CREATE TABLE artifact_labels(
    artifact_id TEXT NOT NULL,cell_id TEXT NOT NULL,label TEXT NOT NULL,
    value_type TEXT,value_num REAL,payload_ordinal INTEGER CHECK(payload_ordinal>=0),
    PRIMARY KEY(artifact_id,cell_id),
    FOREIGN KEY(artifact_id) REFERENCES artifacts(artifact_id) DEFERRABLE INITIALLY DEFERRED,
    FOREIGN KEY(cell_id) REFERENCES cells(cell_id) DEFERRABLE INITIALLY DEFERRED);")
  DBI::dbExecute(con, "CREATE UNIQUE INDEX scalar_test_order ON artifact_labels(artifact_id,payload_ordinal);")
  DBI::dbExecute(con, "CREATE INDEX scalar_test_label ON artifact_labels(label) WHERE label<>'';")
  DBI::dbExecute(con, "CREATE TRIGGER scalar_test_guard BEFORE INSERT ON artifact_labels
    WHEN NEW.cell_id IS NULL BEGIN SELECT RAISE(ABORT,'missing cell'); END;")
  DBI::dbExecute(con, "INSERT INTO artifact_labels(rowid,artifact_id,cell_id,label,value_type,value_num,payload_ordinal)
    VALUES(9,'a','c3','NA','categorical',NULL,0),(31,'a','c1','','categorical',NULL,1);")
  rows <- function() DBI::dbGetQuery(con, "SELECT rowid,* FROM artifact_labels ORDER BY rowid;")
  objects <- function() DBI::dbGetQuery(con, "SELECT type,name,sql FROM sqlite_schema
    WHERE tbl_name='artifact_labels' AND type IN ('index','trigger') ORDER BY type,name;")
  original <- list(rows = rows(), objects = objects(),
    columns = DBI::dbGetQuery(con, "PRAGMA table_info(artifact_labels);"),
    fks = DBI::dbGetQuery(con, "PRAGMA foreign_key_list(artifact_labels);"))
  # Transactional rollback preserves the old definition and every row/index/trigger.
  DBI::dbBegin(con)
  scworkbench:::.wb_schema_migration_012(con)
  DBI::dbRollback(con)
  stopifnot(identical(original$rows, rows()), identical(original$objects, objects()),
    identical(original$columns, DBI::dbGetQuery(con, "PRAGMA table_info(artifact_labels);")))
  DBI::dbWithTransaction(con, scworkbench:::.wb_schema_migration_012(con))
  after <- DBI::dbGetQuery(con, "PRAGMA table_info(artifact_labels);")
  expected_columns <- original$columns; expected_columns$notnull[expected_columns$name == "label"] <- 0L
  stopifnot(identical(original$rows, rows()), identical(original$objects, objects()),
    identical(expected_columns, after),
    identical(original$fks, DBI::dbGetQuery(con, "PRAGMA foreign_key_list(artifact_labels);")),
    !nrow(DBI::dbGetQuery(con, "PRAGMA foreign_key_check;")))
  DBI::dbExecute(con, "INSERT INTO artifact_labels VALUES('a','c2',NULL,'categorical',NULL,2);")
  stopifnot(is.na(tail(rows()$label, 1L)), identical(head(rows()$label, 2L), c("NA", "")))
  before <- rows(); scworkbench:::.wb_schema_migration_012(con)
  stopifnot(identical(before, rows()))
  TRUE
}

test_nullable_scalar_identity_roundtrip_and_tamper_contract <- function() {
  b <- wb_init_bundle(tempfile("nullable-scalar-"))
  on.exit(wb_close_bundle(b), add = TRUE)
  cells <- c("c3", "c1", "c6", "c2", "c5", "c4")
  wb_define_cells(b, cells)
  cases <- list(
    continuous = wb_prim_cell_vector(setNames(c(1.25, NA_real_, -2.5, 0, 3, NA_real_), cells), "continuous"),
    categorical = wb_prim_cell_vector(setNames(c("NA", NA_character_, "", "finite", "", "NA"), cells), "categorical"))
  for (kind in names(cases)) {
    primitive <- cases[[kind]]
    run <- wb_new_run("metadata_cell_vector", inputs = list(cell_set = "all", parents = character()),
      params = list(fixture = "nullable_scalar", kind = kind), outputs = list(vector = primitive))
    promotion <- wb_promote_analysis(b, setNames(list(run), run$run_id), run$run_id, outputs = "vector")
    id <- promotion$promoted$artifact_id[[1L]]
    stopifnot(identical(wb_art_load(b, id), primitive))
    rows <- DBI::dbGetQuery(b$con, "SELECT rowid,* FROM artifact_labels WHERE artifact_id=? ORDER BY payload_ordinal;", params = list(id))
    stopifnot(identical(rows$cell_id, cells),
      identical(is.na(rows$label), is.na(primitive$value)),
      identical(rows$label, primitive$value))
    standard <- scworkbench:::.wb_graph_object_closure(b$con, id)
    single <- scworkbench:::.wb_graph_budgets(list(partition_rows = 1L))
    stopifnot(identical(standard, scworkbench:::.wb_graph_object_closure(b$con, id, single)))
    # Change actual NULL to literal text without changing any authority.
    missing <- which(is.na(rows$label))[[1L]]
    DBI::dbExecute(b$con, "UPDATE artifact_labels SET label='NA' WHERE rowid=?;", params = list(rows$rowid[[missing]]))
    failure <- tryCatch(wb_art_load(b, id), error = identity)
    stopifnot(inherits(failure, "error"))
    DBI::dbExecute(b$con, "UPDATE artifact_labels SET label=NULL WHERE rowid=?;", params = list(rows$rowid[[missing]]))
    stopifnot(identical(wb_art_load(b, id), primitive))
    # Actual primary membership/ordering remains mandatory, including missing rows.
    DBI::dbExecute(b$con, "UPDATE artifact_labels SET payload_ordinal=99 WHERE rowid=?;", params = list(rows$rowid[[missing]]))
    failure <- tryCatch(wb_art_load(b, id), error = identity)
    stopifnot(inherits(failure, "error"))
    DBI::dbExecute(b$con, "UPDATE artifact_labels SET payload_ordinal=? WHERE rowid=?;",
      params = list(rows$payload_ordinal[[missing]], rows$rowid[[missing]]))
    stopifnot(identical(wb_art_load(b, id), primitive))
  }
  TRUE
}
