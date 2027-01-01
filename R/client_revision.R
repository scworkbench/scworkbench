# A revision belongs to one open connection. total_changes covers local DML,
# including rolled-back DML. data_version observes other connections, and the
# schema cookie covers local DDL. Decline reuse when name resolution could be
# changed by an attached database, a temporary table or a caller transaction.
.wb_registry_revision <- function(bundle, read_snapshot = FALSE) {
  con <- bundle$con
  tryCatch({
    epoch <- .wb_session_source_epoch(con, read_snapshot)
    if (is.null(epoch) ||
        any(!DBI::dbGetQuery(con, "PRAGMA database_list;")$name %in% c("main","temp")) ||
        nrow(DBI::dbGetQuery(con, "SELECT 1 FROM sqlite_temp_schema LIMIT 1;"))) return(NULL)
    stamp <- list(epoch = epoch, pid = Sys.getpid(), dir = bundle$dir)
    last <- con@ref$wb_registry_revision
    if (!identical(last$stamp, stamp)) {
      last <- list(stamp = stamp, token = new.env(parent = emptyenv()))
      con@ref$wb_registry_revision <- last
    }
    last$token
  }, error = function(e) NULL)
}

#' Detect changes to a retained result catalogue
#'
#' @param bundle Open scworkbench bundle.
#' @return An opaque connection-local token to compare with identical(), or NULL
#'   when the caller must read again. Use only for retained registry metadata.
#'   Never persist tokens or use them to validate external files or staged data.
#' @export
wb_client_revision <- function(bundle) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "Expected an open bundle.")
  .wb_registry_revision(bundle)
}
