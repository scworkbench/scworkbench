# Private selective projection. Walk/validate the complete raw JSON, but
# collect only admitted reference-bearing subtrees before invoking the existing
# recursive reference semantics. Huge primitive row_order strings are ignored.
.wb_getter_artifact_provenance_refs <- function(con,rowid,budgets) {
  targets <- list(c('parent_artifacts'),c('inputs','provenance_refs'))
  selected <- list();active <- NULL;pieces <- character();bytes <- 0;frames <- list()
  input_starts <- 0L;accept_input <- FALSE
  append <- function(text) {
    bytes <<- bytes+nchar(text,type='bytes')
    .wb_graph_require(bytes<=budgets$partition_bytes &&
      bytes+1024*(length(pieces)+1L)<=8*budgets$partition_bytes,"GRAPH_RESOURCE_EXCEEDED","Reference projection exceeds decoded carrier admission.")
    pieces[[length(pieces)+1L]] <<- text
  }
  before_value <- function(path) {
    if(!length(frames))return(invisible(NULL))
    n <- length(frames);frame <- frames[[n]]
    if(!frame$first)append(',')
    if(frame$type=='object') {
      append(as.character(jsonlite::toJSON(utils::tail(path,1L),auto_unbox=TRUE)));append(':')
    }
    frames[[n]]$first <<- FALSE
  }
  finish <- function() {
    key <- paste(active,collapse='/')
    # jsonlite accepts duplicate fields; its old $ lookup selects the first.
    if(is.null(selected[[key]]))selected[[key]] <<- paste0(pieces,collapse='')
    active <<- NULL;pieces <<- character();bytes <<- 0;frames <<- list()
  }
  callback <- function(event,path,value) {
    if(event %in% c('key_start','key_part','key_end')) {
      if(!is.null(active) && event=='key_end').wb_graph_require(!is.null(value),
        'GRAPH_RESOURCE_EXCEEDED','Selected reference key exceeds decoder admission.')
      return(invisible(NULL))
    }
    if(identical(path,c('inputs')) && event %in% c('open','string_start','scalar')) {
      input_starts <<- input_starts+1L;accept_input <<- input_starts==1L
    }
    if(is.null(active)) {
      if(identical(path,c('inputs','provenance_refs')) && !accept_input)return(invisible(NULL))
      if(!any(vapply(targets,function(target)identical(path,target),logical(1))) ||
          !(event %in% c('open','string_start','scalar')))return(invisible(NULL))
      active <<- path
    }
    stopifnot(!anyNA(path),length(path)>=length(active),identical(head(path,length(active)),active))
    if(event %in% c('open','string_start','scalar'))before_value(path)
    if(event=='open') {append(if(value=='object')'{' else '[');frames[[length(frames)+1L]] <<- list(type=value,first=TRUE)}
    if(event=='close') {append(if(value=='object')'}' else ']');frames[[length(frames)]] <<- NULL}
    if(event=='scalar')append(value)
    if(event=='string_start')append('"')
    if(event=='string_part') {
      encoded <- as.character(jsonlite::toJSON(value,auto_unbox=TRUE))
      append(substr(encoded,2L,nchar(encoded)-1L))
    }
    if(event=='string_end')append('"')
    if(identical(path,active) && event %in% c('close','string_end','scalar'))finish()
    invisible(NULL)
  }
  valid <- tryCatch({.wb_getter_sqlite_json_walk(con,rowid,'provenance_json','artifacts',callback,budgets);TRUE},scwb_json_syntax=function(error)FALSE)
  if(!valid)return(character())
  stopifnot(is.null(active))
  # Preserve old JSON parsing and recursive reference order/types exactly.
  text <- paste0('{"parent_artifacts":',selected[['parent_artifacts']] %||% 'null',
    ',"inputs":{"provenance_refs":',selected[['inputs/provenance_refs']] %||% 'null','}}')
  .wb_art_refs_from_prov_json(text)
}

.wb_getter_provenance_artifact_registry <- function(bundle) {
  DBI::dbGetQuery(bundle$con,paste0("SELECT artifact_id,name,type,provenance_snapshot_id,",
    "source_op,created_at,lineage_status FROM artifacts ORDER BY created_at DESC;"))
}

.wb_getter_artifact_dependency_registry <- function(bundle) {
  DBI::dbGetQuery(bundle$con,paste0("SELECT artifact_id,CAST(rowid AS TEXT) source_rowid,",
    "typeof(provenance_json) source_type,octet_length(provenance_json) provenance_length ",
    "FROM artifacts ORDER BY created_at DESC;"))
}

# Project the two reference fields in SQLite for modest, ordinary records.
# Keep the streaming reader for constrained sessions, noncanonical keys,
# large records and projections, and SQLite builds without JSON support.
.wb_art_dependency_refs <- function(con, rowid, size, budgets) {
  if (size <= 4 * budgets$partition_bytes &&
      identical(budgets, .wb_graph_budgets()) &&
      identical(.wb_graph_effective_budgets(con, budgets), budgets)) {
    pair <- tryCatch(DBI::dbGetQuery(con, paste0(
      "WITH projection AS MATERIALIZED (",
      "SELECT CASE WHEN json_valid(provenance_json) AND instr(provenance_json, char(92)||'u')=0 ",
      "THEN json_extract(provenance_json,'$.parent_artifacts','$.inputs.provenance_refs') END AS refs ",
      "FROM artifacts WHERE rowid=? AND typeof(provenance_json)='text' ",
      "AND octet_length(provenance_json)<=?) ",
      "SELECT refs FROM projection WHERE octet_length(refs)<=4096"),
      params=list(rowid, 4 * budgets$partition_bytes))$refs,
      error=function(e) NULL)
    if (length(pair)==1L && !is.na(pair) && nchar(pair, type="bytes") <= 4096L) {
      fields <- jsonlite::parse_json(pair, simplifyVector=FALSE)
      return(.wb_art_refs_from_prov_object(list(parent_artifacts=fields[[1L]],
        inputs=list(provenance_refs=fields[[2L]]))))
    }
  }
  .wb_getter_artifact_provenance_refs(con, rowid, budgets)
}
