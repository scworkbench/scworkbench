test_engine_publication_schema_lookup_contract <- function() {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  exists_table <- scworkbench:::.wb_table_exists
  DBI::dbExecute(con, "CREATE TABLE main.t (x TEXT)")
  DBI::dbExecute(con, "CREATE TEMP VIEW v AS SELECT * FROM t")
  names <- c("t", "v", "T", "absent", "' OR 1=1", NA_character_)
  stopifnot(identical(unname(vapply(names, function(n) exists_table(con,n), logical(1))),
                      names %in% DBI::dbListTables(con)))
  DBI::dbBegin(con)
  DBI::dbExecute(con, "DROP VIEW v")
  stopifnot(!exists_table(con, "v"))
  DBI::dbRollback(con)
  stopifnot(exists_table(con, "v"))
  TRUE
}

test_engine_publication_retirement_epoch_contract <- function() {
  path <- tempfile(fileext = ".sqlite")
  writer <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(writer, "CREATE TABLE t(x INTEGER)")
  DBI::dbExecute(writer, "INSERT INTO t VALUES (1)")
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit({DBI::dbDisconnect(con); DBI::dbDisconnect(writer); unlink(path)})
  env <- new.env(parent = asNamespace("scworkbench"))
  calls <- 0L
  env$.wb_sql_table_scan <- function(con, id, load) {
    calls <<- calls + 1L
    DBI::dbGetQuery(con, "SELECT x FROM t")
  }
  load <- scworkbench:::.wb_load_published_table
  environment(load) <- env
  get_table <- function() {
    DBI::dbBegin(con)
    on.exit(DBI::dbRollback(con))
    load(con, "id")$x
  }
  stopifnot(get_table()==1, get_table()==1, calls==2)
  con@ref$wb_retirement_tables <- new.env(parent=emptyenv())
  stopifnot(get_table()==1, get_table()==1, calls==3)
  DBI::dbExecute(writer, "UPDATE t SET x=2")
  stopifnot(get_table()==2, calls==4)
  TRUE
}

test_engine_publication_scoped_refs_contract <- function() {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE artifacts(provenance_json TEXT)")
  json <- '{"parent_artifacts":["a"],"inputs":{"provenance_refs":[]}}'
  DBI::dbExecute(con, "INSERT INTO artifacts VALUES (?)", params=list(json))
  env <- new.env(parent=asNamespace("scworkbench"))
  env$.wb_getter_artifact_provenance_refs <- function(...) "slow"
  read <- scworkbench:::.wb_art_dependency_refs
  environment(read) <- env
  b <- scworkbench:::.wb_graph_budgets()
  con@ref$wb_graph_policy <- b
  stopifnot(identical(read(con,1,nchar(json),b), "a"))
  # A large payload with tiny references can project in SQLite. An oversized
  # reference list or record must still take the bounded streaming path.
  add <- function(text) {
    DBI::dbExecute(con, "INSERT INTO artifacts VALUES (?)", params=list(text))
    id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid()")[[1L]]
    read(con,id,nchar(text, type="bytes"),b)
  }
  padded <- function(n) paste0('{"pad":"',strrep("x",n),'",',substring(json,2L))
  stopifnot(identical(add(padded(3*b$partition_bytes)), "a"),
            identical(add(padded(4*b$partition_bytes)), "slow"),
            identical(add(sub('"a"',paste0('"',strrep("x",4097L),'"'),json)), "slow"))
  con@ref$wb_graph_policy$partition_bytes <- b$partition_bytes / 2
  stopifnot(identical(read(con,1,nchar(json),b), "slow"))
  TRUE
}

test_engine_publication_registry_reuse_contract <- function() {
  path <- tempfile()
  b <- wb_init_bundle(path)
  on.exit({wb_close_bundle(b); unlink(path, recursive=TRUE)})
  con <- b$con
  lock <- scworkbench:::.wb_bundle_writer_lock_acquire(b, operation="publication test")
  on.exit(scworkbench:::.wb_bundle_writer_lock_release(lock), add=TRUE, after=FALSE)
  epoch <- scworkbench:::.wb_manifest_publication_epoch(b)
  state <- scworkbench:::.wb_manifest_registry_snapshot(con)
  con@ref$wb_session_source_observation <- list(directory=normalizePath(path),
    schemas=epoch$schemas, databases=epoch$databases,
    epoch=scworkbench:::.wb_session_source_epoch(con),state=state)
  build <- scworkbench:::.wb_bundle_build_manifest
  env <- new.env(parent=environment(build))
  calls <- 0L
  env$.wb_manifest_registry_snapshot <- function(con) {
    calls <<- calls + 1L
    scworkbench:::.wb_manifest_registry_snapshot(con)
  }
  environment(build) <- env
  get_state <- function(e) build(path,con,"id","name","now",publication_epoch=e)$current_state
  stopifnot(identical(get_state(epoch),state),calls==0L,
            identical(get_state(NULL),state),calls==1L)
  DBI::dbExecute(con, "CREATE TEMP TABLE extra (x TEXT)")
  # A fresh scan may reject TEMP objects under the sorter resource policy.
  temp <- try(get_state(scworkbench:::.wb_manifest_publication_epoch(b)), silent=TRUE)
  if (inherits(temp,"try-error")) stopifnot(grepl("sorter policy",temp,fixed=TRUE))
  stopifnot(calls==2L)
  DBI::dbExecute(con, "DROP TABLE extra")
  scworkbench:::.wb_bundle_ensure_default_cell_set_style(con, "reuse_test")
  actual <- get_state(epoch)
  stopifnot(calls==3L,identical(actual,scworkbench:::.wb_manifest_registry_snapshot(con)))
  TRUE
}

test_engine_publication_cold_source_contract <- function() {
  path <- tempfile()
  b <- wb_init_bundle(path)
  on.exit({wb_close_bundle(b); unlink(path, recursive=TRUE)})
  ns <- asNamespace("scworkbench")
  ns$.wb_session_source_forget(b$con)
  observed <- ns$.wb_session_source_identity(b)
  calls <- 0L
  env <- new.env(parent=ns)
  env$.wb_manifest_registry_snapshot <- function(con) {
    calls <<- calls + 1L
    ns$.wb_manifest_registry_snapshot(con)
  }
  build <- ns$.wb_bundle_build_manifest
  environment(build) <- env
  current <- function() build(path,b$con,"id","name","now",
    publication_epoch=ns$.wb_manifest_publication_epoch(b))$current_state
  stopifnot(identical(current(),observed$scientific_state),calls==0L)
  ns$.wb_bundle_ensure_default_cell_set_style(b$con,"changed")
  actual <- current()
  stopifnot(calls==1L,!identical(actual,observed$scientific_state),
    identical(actual,ns$.wb_manifest_registry_snapshot(b$con,fresh=TRUE)))
  TRUE
}
