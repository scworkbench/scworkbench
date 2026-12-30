# A private, process-local memo of the canonical table encoder. It contains
# only digests and row counts. Every lookup reads the entire ordered source.
# One slot per registry table bounds retained state across bundles.
.wb_manifest_encoded <- new.env(parent = emptyenv())

.wb_manifest_reuse_start <- function(con, resources, budgets, present) {
  if (is.null(resources) || !identical(budgets, .wb_graph_budgets()) ||
      !isTRUE(getOption("scworkbench.manifest_reuse", TRUE)) ||
      is.function(getOption("scworkbench.graph_storage_test_hook")) ||
      isTRUE(con@extended_types) || !is.function(resources$observer$registry)) return(NULL)
  if (any(!DBI::dbGetQuery(con, "PRAGMA database_list")$name %in% c("main","temp")) ||
      nrow(DBI::dbGetQuery(con, "SELECT 1 FROM temp.sqlite_master LIMIT 1"))) return(NULL)
  schema <- DBI::dbGetQuery(con, "SELECT name,sql FROM main.sqlite_master WHERE type='table'")
  ordinary <- schema$name[grepl("^CREATE TABLE ",schema$sql,ignore.case=TRUE)]
  if (!all(present %in% ordinary)) return(NULL)
  list(epoch = .wb_session_source_epoch(con), pending = new.env(parent=emptyenv()),
       settings = list(bigint=con@bigint, locale=Sys.getlocale(), digits=getOption("digits"),
                       scipen=getOption("scipen"), OutDec=getOption("OutDec")))
}

.wb_manifest_content_key <- function(con, table, observer, settings) {
  q <- as.character(DBI::dbQuoteIdentifier(con,table))
  fields <- DBI::dbGetQuery(con,paste0("PRAGMA main.table_xinfo(",q,")"))
  if (!nrow(fields) || nrow(fields)>32L || any(fields$hidden != 0L) ||
      any(tolower(fields$name) %in% c("rowid","_rowid_","oid"))) return(NULL)
  count <- DBI::dbGetQuery(con,paste0("SELECT count(*) FROM main.",q))[[1L]]
  if (count < 1000 && !table %in% c("artifacts","prov_runs","matrix_fragments",
                                     "prov_registry_mutations")) return(NULL)
  # Hash each block directly to avoid serializing its bytes through R. The
  # final block is hashed at its true length without padding the R vector.
  state <- digest::digest(list(table, fields, count, settings), algo="sha256")
  consume <- function(bytes) {
    state <<- digest::digest(list(state, openssl::sha256(bytes)), algo = "sha256")
    invisible(NULL)
  }
  seen <- observer$registry(table,fields$name,consume)
  if (!is.null(seen) && isTRUE(seen == count)) state
}
