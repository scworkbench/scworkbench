# Test fixtures that lower the migration ledger must remove version-11 columns.
# Preserve every historical payload column, constraint and row; production
# migrations retain their exact historical-layout guard.
fixture_restore_pre_graph_payload_layout <- function(con) {
  fixture_restore_object_order_tokens(con)
  # artifacts_schema.R historically supports both string-only labels and the
  # additive typed-scalar value_type/value_num form. Preserve whichever exists.
  labels <- as.character(DBI::dbGetQuery(con, "PRAGMA table_info(artifact_labels);")$name)
  labels <- labels[labels != "payload_ordinal"]
  stopifnot(identical(labels, c("artifact_id", "cell_id", "label")) ||
    identical(labels, c("artifact_id", "cell_id", "label", "value_type", "value_num")))
  layouts <- list(artifact_labels = labels,
    artifact_pseudotime = c("artifact_id", "cell_id", "lineage_id", "pseudotime"))
  for (table in names(layouts)) {
    before <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", table, ");"))
    foreign <- DBI::dbGetQuery(con, paste0("PRAGMA foreign_key_list(", table, ");"))
    rows <- DBI::dbGetQuery(con, paste0("SELECT ", paste(layouts[[table]], collapse = ","),
      " FROM ", table, " ORDER BY rowid;"))
    if ("payload_ordinal" %in% before$name) {
      DBI::dbExecute(con, paste0("DROP INDEX IF EXISTS ", table, "_payload_order;"))
      DBI::dbExecute(con, paste0("ALTER TABLE ", table, " DROP COLUMN payload_ordinal;"))
    }
    after <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", table, ");"))
    stopifnot(identical(as.character(after$name), layouts[[table]]),
      identical(before[before$name != "payload_ordinal", c("name", "type", "notnull", "dflt_value", "pk")],
        after[, c("name", "type", "notnull", "dflt_value", "pk")]),
      identical(foreign, DBI::dbGetQuery(con, paste0("PRAGMA foreign_key_list(", table, ");"))),
      identical(rows, DBI::dbGetQuery(con, paste0("SELECT ", paste(layouts[[table]], collapse = ","),
        " FROM ", table, " ORDER BY rowid;"))))
  }
  invisible(TRUE)
}

# A pre-ordinal fixture must carry the original token array before removing
# physical ordering. No production migration synthesizes this evidence.
fixture_restore_object_order_tokens <- function(con) {
  if (!DBI::dbExistsTable(con, "artifacts")) return(invisible(NULL))
  items <- DBI::dbGetQuery(con, paste0(
    "SELECT artifact_id, type FROM artifacts WHERE type IN ('cell_vector','cell_vector_family') ",
    "AND json_extract(provenance_json,'$.primitive_payload.schema')=?;"),
    params = list(scworkbench:::.wb_ordinal_object_schema))
  for (i in seq_len(nrow(items))) {
    id <- items$artifact_id[[i]]
    sql <- if (items$type[[i]] == "cell_vector")
      "SELECT cell_id FROM artifact_labels WHERE artifact_id=? ORDER BY payload_ordinal;" else
      "SELECT lineage_id AS key, cell_id FROM artifact_pseudotime WHERE artifact_id=? ORDER BY payload_ordinal;"
    keys <- DBI::dbGetQuery(con, sql, params = list(id))
    tokens <- jsonlite::toJSON(scworkbench:::.wb_object_row_key_tokens(keys))
    DBI::dbExecute(con, paste0("UPDATE artifacts SET provenance_json=json_set(provenance_json,",
      "'$.primitive_payload.schema','scworkbench.artifact.object-payload.v1',",
      "'$.primitive_payload.row_order',json(?)) WHERE artifact_id=?;"),
      params = list(as.character(tokens), id))
  }
}
