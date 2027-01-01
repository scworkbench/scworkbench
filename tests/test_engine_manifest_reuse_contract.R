test_engine_manifest_reuse_content_contract <- function() {
  ns <- asNamespace("scworkbench")
  path <- tempfile(fileext=".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  other <- DBI::dbConnect(RSQLite::SQLite(), path)
  old <- options(scworkbench.manifest_reuse=TRUE)
  on.exit({options(old); DBI::dbDisconnect(other); DBI::dbDisconnect(con); unlink(path)})
  DBI::dbExecute(con, "CREATE TABLE features(id INTEGER, value TEXT, score REAL)")
  DBI::dbExecute(con, "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i+1 FROM n WHERE i<5001)
    INSERT INTO features SELECT i, 'gene'||i, i*0.1 FROM n")
  DBI::dbExecute(con, "CREATE TABLE artifacts(name TEXT, payload TEXT)")
  long <- strrep("x", 524300L)
  DBI::dbExecute(con, "INSERT INTO artifacts VALUES('a',?)",params=list(long))
  env <- new.env(parent=ns)
  encoded <- character()
  env$.wb_manifest_table_identity <- function(con, table, ...) {
    encoded <<- c(encoded,table)
    ns$.wb_manifest_table_identity(con,table,...)
  }
  snapshot <- ns$.wb_manifest_registry_snapshot
  environment(snapshot) <- env
  check <- function(expect) {
    encoded <<- character()
    x <- snapshot(con)
    stopifnot(setequal(encoded,expect),
              identical(x,ns$.wb_manifest_registry_snapshot(con,fresh=TRUE)))
    x
  }
  baseline <- snapshot(con)
  stopifnot(identical(check(character()),baseline))
  DBI::dbExecute(other,"UPDATE features SET value='geneX' WHERE id=5001")
  second <- check("features")
  stopifnot(!identical(second$fingerprint,baseline$fingerprint))
  DBI::dbExecute(con,"UPDATE artifacts SET payload=?",params=list(paste0(substr(long,1L,524299L),"y")))
  third <- check("artifacts")
  stopifnot(!identical(third$fingerprint,second$fingerprint))
  DBI::dbBegin(con)
  DBI::dbExecute(con,"UPDATE features SET value=NULL WHERE id=3")
  DBI::dbRollback(con)
  stopifnot(identical(third,check(character())))
  DBI::dbExecute(con,"ALTER TABLE features ADD COLUMN flag INTEGER")
  check("features")
  options(scworkbench.manifest_reuse=FALSE)
  check(c("features","artifacts"))
  TRUE
}

test_engine_manifest_reuse_stream_contract <- function() {
  ns <- asNamespace("scworkbench")
  path <- tempfile(fileext=".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(),path)
  on.exit({DBI::dbDisconnect(con); unlink(path)})
  DBI::dbExecute(con,"CREATE TABLE artifacts(a,b)")
  key <- function(sql,fail=FALSE) {
    DBI::dbExecute(con,"DELETE FROM artifacts")
    DBI::dbExecute(con,paste0("INSERT INTO artifacts VALUES(",sql,")"))
    obs <- ns$.wb_matrix_native_byte_observer(con)
    on.exit(obs$close())
    if (fail) obs$registry("artifacts",c("a","b"),function(x) stop("consumer failure"))
    result <- ns$.wb_manifest_content_key(con,"artifacts",obs,list())
    obs$finish()
    result
  }
  inputs <- c("1,2","1.0,2","'1',2","'12',NULL","'12',''","'1','2'",
    "X'31',2","X'',2","NULL,2","zeroblob(524289),2","zeroblob(524288),2")
  keys <- vapply(inputs,key,"")
  stopifnot(!anyDuplicated(keys),
    inherits(try(key("zeroblob(524289),2",TRUE),silent=TRUE),"try-error"),
    identical(key(inputs[1L]),unname(keys[1L])))
  TRUE
}

test_engine_manifest_deferred_ascii_contract <- function() {
  ns <- asNamespace("scworkbench")
  ascii <- function(bytes) .Call(ns$C_scwb_manifest_ascii_json, bytes)
  alphabet <- intToUtf8(setdiff(32:126, 60L))
  for (text in c(alphabet, strrep('"',65536L), strrep("\\",65536L))) {
    oracle <- as.character(jsonlite::toJSON(text, auto_unbox = TRUE))
    stopifnot(identical(ascii(charToRaw(text)),substr(oracle,2L,nchar(oracle)-1L)))
  }
  for (bytes in list(raw(65537L), charToRaw("</"), charToRaw("é"),
                     charToRaw("\t"), as.raw(0), as.raw(255)))
    stopifnot(is.null(ascii(bytes)))

  path <- tempfile(fileext = ".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit({DBI::dbDisconnect(con); unlink(path)})
  DBI::dbExecute(con, "CREATE TABLE artifacts(label TEXT, score INTEGER, payload TEXT)")
  prefix <- strrep("x",65536L)
  DBI::dbAppendTable(con, "artifacts", data.frame(
    label = c(NA_character_, "", "日本語", "</", "a\tb", "\\\""),
    score = c(NA_integer_, 0L, -1L, -2147483647L, 3L, 2147483647L),
    payload = c(prefix, paste0(prefix, alphabet), paste0(prefix,"é\n"),
      paste0(prefix, strrep("x",4095L),"😀"), paste0(prefix,"</script>"),
      paste0(prefix, strrep('"',65536L)))))
  fast <- ns$.wb_manifest_table_identity
  fallback <- fast
  environment(fallback) <- list2env(list(.wb_literal_json_runtime_supported =
    function(...) FALSE),parent=ns)
  check <- function() {
    a <- fast(con,"artifacts")
    stopifnot(identical(a,fallback(con,"artifacts")))
    a
  }
  original <- check()
  stopifnot(identical(original,ns$.wb_manifest_table_identity_materialized(con,"artifacts")))
  # The v1 deferred encoder passes every 4096-byte piece separately to jsonlite.
  # Preserve that behavior when a contextual escape straddles the boundary.
  DBI::dbExecute(con,"UPDATE artifacts SET payload=? WHERE rowid=1",
    params=list(paste0(prefix,strrep("x",4095L),"</script>")))
  stopifnot(!identical(check(),original))
  for (bad in c("00","ff")) {
    DBI::dbExecute(con,paste0("UPDATE artifacts SET payload=? || X'",bad,"' WHERE rowid=1"),
      params=list(prefix))
    stopifnot(inherits(try(fast(con,"artifacts"),silent=TRUE),"try-error"))
  }
  TRUE
}

test_engine_manifest_short_text_contract <- function() {
  path <- tempfile(fileext = ".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit({DBI::dbDisconnect(con); unlink(path)})
  DBI::dbExecute(con, "CREATE TABLE cells(id INTEGER, note TEXT)")
  values <- rep(c(strrep("a",257L),strrep("b",1024L),
    paste0(strrep("z",300L),"</x>\\\""),NA_character_),25L)
  DBI::dbAppendTable(con,"cells",data.frame(id=seq_along(values),note=values))
  DBI::dbExecute(con,"UPDATE cells SET rowid=rowid+9007199254740992")
  admitted <- 0L
  old <- options(scworkbench.graph_storage_test_hook=function(event,state) {
    if (event=="manifest_short_text") {
      stopifnot(state$reservation_bytes <= as.numeric(state$budgets$memory_bytes))
      admitted <<- admitted + 1L
    }
  })
  on.exit(options(old),add=TRUE)
  ns <- asNamespace("scworkbench")
  identity <- function() ns$.wb_manifest_table_identity(con,"cells")
  check <- function() stopifnot(identical(identity(),
    ns$.wb_manifest_table_identity_materialized(con,"cells")))
  check()
  stopifnot(admitted==1L)
  for (value in c(strrep("x",1025L),strrep("é",300L),paste0(strrep("x",300L),"\n"))) {
    DBI::dbExecute(con,"UPDATE cells SET note=? WHERE id=99",params=list(value))
    check()
    stopifnot(admitted==1L)
  }
  for (bad in c("00","ff")) {
    DBI::dbExecute(con,paste0("UPDATE cells SET note=? || X'",bad,"' WHERE id=99"),
      params=list(strrep("x",300L)))
    stopifnot(inherits(try(identity(),silent=TRUE),"try-error"),admitted==1L)
  }
  TRUE
}
