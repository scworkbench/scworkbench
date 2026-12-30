# Default scalar SQLite storage. Old JSON envelopes and their digests are unchanged.
.wb_sql_table_format <- "scworkbench.table.sql.v1"
.wb_sql_table_native <- function(p) identical(p$table_storage$format,.wb_sql_table_format)
.wb_sql_table_name <- function(id)
  paste0("scwb_tab_",digest::digest(enc2utf8(id),algo="sha256",serialize=FALSE))

# Only the outer envelope and column declaration are JSON. The versioned
# metadata field is opaque and part of the existing SQL digest preimage.
.wb_table_envelope <- function(format,storage,meta,codec) {
  header <- list(storage_format=format,columns=storage)
  if (is.null(codec)) return(c(header,list(meta=.wb_json_sanitize(meta))))
  .wb_assert(identical(codec,"r_v1"),"Unsupported table metadata codec")
  c(header,list(meta_r_v1=.scwb_metadata_encode(meta)))
}

.wb_sql_table_meta <- function(storage,meta,codec=NULL) as.character(jsonlite::toJSON(
  .wb_table_envelope(.wb_sql_table_format,storage,meta,codec),
  auto_unbox=TRUE,null="null",na="null",digits=17))

# Physical labels match the historical projection. Input validation still sees
# the original R columns and their attributed types, never integer factor codes.
.wb_sql_table_storage <- function(storage,table) {
  attributed <- storage$types=="legacy"
  if (!any(attributed)) return(storage)
  supported <- vapply(table[attributed],function(x)
    identical(class(x),"factor") || identical(class(x),c("ordered","factor")) ||
      identical(class(x),"Date") || (identical(class(x),"json") && is.character(x)),logical(1))
  .wb_assert(nrow(table)>0L && all(supported),paste0("Unsupported native table columns (",
    paste(names(table)[attributed],collapse=", "),"). Convert explicitly to scalar columns."))
  storage$types[attributed] <- "character"
  storage
}

# A one-element JSON array is not a scalar. Keep the ordinary simplified
# representation only when encoding it reproduces the complete envelope.
.wb_table_read_envelope <- function(text) {
  envelope <- jsonlite::fromJSON(text,simplifyVector=TRUE)
  if (is.list(envelope) && "meta" %in% names(envelope) && identical(envelope$storage_format,.wb_sql_table_format) &&
      !identical(text,.wb_sql_table_meta(envelope$columns,envelope$meta)))
    envelope$meta <- jsonlite::fromJSON(text,simplifyVector=FALSE)$meta
  envelope
}

.wb_sql_table_declaration <- function(table,meta) {
  d <- .wb_table_storage_declaration(table)
  d$metadata_codec <- "r_v1"
  if (identical(getOption("scworkbench.native_tables"),FALSE)) return(d)
  .wb_assert(!any(vapply(table,function(x) is.list(x) || !is.null(dim(x)),logical(1))),
    "List/matrix table columns have no supported scalar round-trip contract")
  .wb_assert(ncol(table)>0L && ncol(table)<=400L && !anyDuplicated(names(table)) &&
    !anyNA(names(table)) && all(nzchar(names(table))),
    "Native tables require 1\u2013400 uniquely named columns")
  storage <- .wb_sql_table_storage(d$columns,table)
  text <- .wb_sql_table_meta(storage,meta,d$metadata_codec)
  back <- .wb_table_decode_meta(.wb_table_read_envelope(text),TRUE)$meta
  .wb_assert(identical(meta,back,num.eq=FALSE),
    "Native table metadata must round-trip without changes")
  d$format <- .wb_sql_table_format
  d
}

# One generated name per artifact. No user identifiers in SQL. Tags encode
# double exceptions which SQLite itself cannot distinguish (NA, NaN and -0).
.wb_sql_table_ddl <- function(id,storage) {
  types <- storage$types
  .wb_assert(length(types)>0L && length(types)<=400L && !any(types=="legacy"),
    "Unsupported native table columns")
  sql <- c(integer="INTEGER", double="REAL", logical="INTEGER", character="TEXT")
  fields <- c("ord INTEGER PRIMARY KEY",paste0("v",seq_along(types)," ",sql[types]),
    if (any(types=="double")) paste0("v",which(types=="double"),"_tag INTEGER NOT NULL"))
  paste0("CREATE TABLE ",.wb_sql_table_name(id),"(",paste(fields,collapse=","),") STRICT")
}

.wb_sql_table_pack <- function(x,idx) {
  b <- x[idx,,drop=FALSE]
  names(b) <- paste0("v",seq_along(b))
  for (key in names(b)) {
    v <- b[[key]]
    if (is.object(v)) v <- as.character(v)
    if (is.logical(v)) b[[key]] <- as.integer(v)
    if (is.character(v)) {
      .wb_assert(all(is.na(v) | validUTF8(enc2utf8(v))),"Invalid UTF-8 table text")
      b[[key]] <- enc2utf8(v)
    }
    if (!is.double(v)) next
    tag <- integer(length(v))
    tag[is.nan(v)] <- 1L
    tag[v %in% Inf] <- 2L
    tag[v %in% -Inf] <- 3L
    tag[which(v==0 & 1/v < 0)] <- 4L
    v[tag!=0L] <- NA_real_
    b[[key]] <- v
    b[[paste0(key,"_tag")]] <- tag
  }
  data.frame(ord=idx,b,check.names=FALSE)
}

.wb_sql_table_unpack <- function(b,storage) {
  out <- b[seq_along(storage$types)+1L]
  for (j in seq_along(out)) {
    v <- out[[j]]
    type <- storage$types[j]
    if (type=="character") .wb_assert(all(is.na(v) | validUTF8(v)),"Invalid UTF-8 table text")
    if (type=="logical") {
      .wb_assert(is.integer(v) && all(is.na(v) | v %in% 0:1),"Invalid logical in SQL table")
      v <- as.logical(v)
    }
    .wb_assert(identical(typeof(v),type),"Invalid SQL column type")
    if (type=="double") {
      tag <- b[[paste0("v",j,"_tag")]]
      .wb_assert(is.integer(tag) && all(tag %in% 0:4) && all(is.na(v[tag!=0L])) &&
        all(is.na(v) | is.finite(v)),"Invalid SQL double tag")
      v[tag!=0L] <- c(NaN,Inf,-Inf,-0.0)[tag[tag!=0L]]
    }
    out[[j]] <- v
  }
  names(out) <- storage$names
  out
}

.wb_sql_table_hash <- function(bytes) digest::digest(bytes,algo="sha256",serialize=FALSE,raw=TRUE)
.wb_sql_table_strings <- function(v) writeBin(enc2utf8(v),raw(),useBytes=TRUE)
.wb_sql_table_start <- function(kind,type,entity,text) {
  .wb_sql_table_hash(.wb_sql_table_strings(c(.wb_sql_table_format,kind,type,entity,text)))
}
.wb_sql_table_step <- function(state,b) {
  # Typed, column-major frames. The canonical page width is independent of
  # caller fetch sizes. ord is implicit, and independently checked on input.
  bytes <- lapply(b[-1L],function(v) {
    if (is.character(v)) {
      missing <- is.na(v)
      v[missing] <- ""
      return(c(as.raw(missing),.wb_sql_table_strings(v)))
    }
    if (is.double(v)) {
      missing <- is.na(v)
      v[missing] <- 0
      return(c(as.raw(missing),writeBin(v,raw(),size=8L,endian="little")))
    }
    writeBin(v,raw(),size=4L,endian="little")
  })
  .wb_sql_table_hash(c(state,writeBin(nrow(b),raw(),size=4L,endian="little"),
    do.call(c,unname(bytes))))
}
.wb_sql_table_finish <- function(state) paste(sprintf("%02x",as.integer(state)),collapse="")
.wb_sql_table_content <- function(p) {
  storage <- .wb_sql_table_storage(.wb_table_storage(p),p$table)
  .wb_sql_table_ddl("check",storage)
  text <- .wb_sql_table_meta(storage,p$meta,p$table_storage$metadata_codec)
  state <- .wb_sql_table_start(p$kind,p$table_type,p$entity_kind %||% "feature",text)
  if (nrow(p$table)) for (i in seq.int(1L,nrow(p$table),1000L))
    state <- .wb_sql_table_step(state,.wb_sql_table_pack(p$table,i:min(i+999L,nrow(p$table))))
  .wb_sql_table_finish(state)
}

.wb_sql_table_write <- function(con,id,p,storage) {
  DBI::dbExecute(con,.wb_sql_table_ddl(id,storage))
  if (nrow(p$table)) for (i in seq.int(1L,nrow(p$table),1000L))
    DBI::dbAppendTable(con,.wb_sql_table_name(id),
      .wb_sql_table_pack(p$table,i:min(i+999L,nrow(p$table))))
  invisible(TRUE)
}

# Reuse only native SQL payloads on the private, read-only retirement
# connection. Each pass still verifies the ledger and producer independently.
.wb_load_published_table <- function(con, id) {
  cache <- con@ref$wb_retirement_tables
  if (!is.environment(cache) || !RSQLite::sqliteIsTransacting(con))
    return(.wb_sql_table_scan(con, id, load = TRUE))
  before <- .wb_session_source_epoch(con, read_snapshot = TRUE)
  if (is.null(before) || !identical(before, cache$epoch)) {
    cache$tables <- list()
    cache$bytes <- 0
    cache$epoch <- before
  }
  if (!is.null(cache$tables[[id]])) return(cache$tables[[id]])
  value <- .wb_sql_table_scan(con, id, load = TRUE)
  if (!is.null(before) && identical(before, .wb_session_source_epoch(con, read_snapshot = TRUE))) {
    size <- as.numeric(utils::object.size(value))
    if (size + cache$bytes <= 64 * 1024^2) {
      cache$tables[[id]] <- value
      cache$bytes <- cache$bytes + size
    }
  }
  value
}

.wb_sql_table_scan <- function(con,id,load=FALSE,observe_only=FALSE) {
  h <- DBI::dbGetQuery(con,paste0("SELECT a.type,a.provenance_json,t.table_type,t.entity_kind,t.meta_json ",
    "FROM artifacts a JOIN artifact_tables t ON t.artifact_id=a.artifact_id WHERE a.artifact_id=?"),params=list(id))
  .wb_assert(nrow(h)==1L,"Missing SQL table header")
  prov <- jsonlite::fromJSON(h$provenance_json,simplifyVector=FALSE)
  meta <- jsonlite::fromJSON(h$meta_json,simplifyVector=TRUE)
  .wb_assert(identical(prov$table_storage,.wb_sql_table_format) &&
    identical(meta$storage_format,.wb_sql_table_format),"Inconsistent SQL table declaration")
  storage <- .wb_table_decode_meta(meta,TRUE)$storage
  name <- .wb_sql_table_name(id)
  ddl <- DBI::dbGetQuery(con,"SELECT sql FROM main.sqlite_master WHERE type='table' AND name=?",
    params=list(name))$sql
  .wb_assert(identical(ddl,.wb_sql_table_ddl(id,storage)) &&
    !nrow(DBI::dbGetQuery(con,"SELECT 1 FROM artifact_table_rows WHERE artifact_id=? LIMIT 1",params=list(id))),
    "Missing, incompatible or mixed SQL table storage")
  # Compare existing producer evidence independently of the artifact envelope.
  evidence <- DBI::dbGetQuery(con,paste0("SELECT content_sha256,content_identity_scheme ",
    "FROM prov_run_outputs WHERE artifact_id=?"),params=list(id))
  .wb_assert(nrow(evidence)>0L &&
    isTRUE(all(evidence$content_sha256==prov$table_sql_sha256 &
      evidence$content_identity_scheme==.wb_content_identity_schemes()[["table_sql"]])),
    "Missing or inconsistent SQL table producer identity")
  # SQLite integers can exceed R's range. Embedded NUL can also be silently
  # truncated by a driver. Reject invalid representations before conversion.
  invalid <- vapply(seq_along(storage$types),function(j) {
    key <- paste0("v",j)
    switch(storage$types[j],
      character=paste0("instr(CAST(",key," AS BLOB),X'00')>0"),
      integer=paste0(key," NOT BETWEEN -2147483647 AND 2147483647"),
      logical=paste0(key," NOT IN (0,1)"),
      double=paste0(key,"_tag NOT BETWEEN 0 AND 4"))
  },character(1))
  .wb_assert(!nrow(DBI::dbGetQuery(con,paste0("SELECT 1 FROM main.",name," WHERE ",
    paste(invalid,collapse=" OR ")," LIMIT 1"))),"Invalid native table encoding")
  state <- .wb_sql_table_start(h$type,h$table_type,h$entity_kind,h$meta_json)
  pieces <- list()
  last <- 0L
  r <- DBI::dbSendQuery(con,paste0("SELECT * FROM main.",name," ORDER BY ord"))
  on.exit(DBI::dbClearResult(r))
  repeat {
    b <- DBI::dbFetch(r,n=1000L)
    if (!nrow(b)) {
      if (!last && load) pieces[[1L]] <- .wb_sql_table_unpack(b,storage)
      break
    }
    .wb_assert(identical(b$ord,last+seq_len(nrow(b))),"Noncontiguous SQL table ordinal")
    last <- last+nrow(b)
    block <- .wb_sql_table_unpack(b,storage)
    if (load) pieces[[length(pieces)+1L]] <- block
    state <- .wb_sql_table_step(state,b)
  }
  observed <- .wb_sql_table_finish(state)
  # Audit callers need the observed hash to distinguish corruption from missing data.
  if (!load && isTRUE(observe_only)) return(observed)
  .wb_assert(identical(observed,prov$table_sql_sha256),"SQL table content mismatch")
  if (!load) return(observed)
  x <- do.call(rbind,pieces)
  rownames(x) <- NULL
  x
}

.wb_sql_table_member <- function(storage,nm) {
  j <- match(nm,storage$names)
  .wb_assert(!is.na(j),"Unknown SQL table column")
  key <- paste0("v",j)
  if (storage$types[j]!="double") return(paste0("+",key))
  paste0("(CASE ",key,"_tag WHEN 0 THEN ",key," WHEN 1 THEN 'NaN' WHEN 2 THEN 'Inf'",
    " WHEN 3 THEN '-Inf' WHEN 4 THEN 0.0 END)")
}
.wb_sql_table_query <- function(con,id,storage,filters,lim,column=NULL) {
  # The verified rows and filtered result must come from the same snapshot.
  if (!RSQLite::sqliteIsTransacting(con)) {
    DBI::dbBegin(con)
    on.exit(DBI::dbRollback(con))
  }
  .wb_sql_table_scan(con,id)
  where <- character()
  params <- list()
  for (nm in names(filters)) {
    v <- as.vector(filters[[nm]])
    v <- v[!is.na(v)]
    where <- c(where,if (!length(v)) "0" else paste0(.wb_sql_table_member(storage,nm),
      " IN (",paste(rep("?",length(v)),collapse=","),")"))
    bound <- as.list(v)
    if (is.double(v)) for (i in which(is.infinite(v))) bound[[i]] <- as.character(v[i])
    params <- c(params,bound)
  }
  projection <- "*"
  order <- " ORDER BY ord"
  if (!is.null(column)) {
    projection <- paste0("DISTINCT ",.wb_sql_table_member(storage,column)," AS value")
    order <- " ORDER BY value"
    j <- match(column,storage$names)
    if (storage$types[j]=="double") {
      # Keep numbers and labels separate. RSQLite fixes a column's type on
      # the first non-null result, which would discard later special values.
      key <- paste0("v",j)
      projection <- paste0("DISTINCT CASE WHEN ",key,"_tag=4 THEN 0.0 ELSE ",key,
        " END AS value, CASE ",key,"_tag WHEN 1 THEN 'NaN' WHEN 2 THEN 'Inf'",
        " WHEN 3 THEN '-Inf' END AS special")
      order <- " ORDER BY special,value"
    }
  }
  sql <- paste0("SELECT ",projection,
    " FROM main.",.wb_sql_table_name(id),
    if (length(where)) paste0(" WHERE ",paste(where,collapse=" AND ")),
    order,
    if (is.finite(lim) && lim>0L) paste0(" LIMIT ",lim))
  b <- if (length(params)) DBI::dbGetQuery(con,sql,params=params) else DBI::dbGetQuery(con,sql)
  if (is.null(column)) return(.wb_sql_table_unpack(b,storage))
  out <- as.character(b$value)
  if ("special" %in% names(b)) out[!is.na(b$special)] <- b$special[!is.na(b$special)]
  unique(out[!is.na(out) & nzchar(out)])
}
.wb_sql_table_info <- function(info) {
  text <- as.character(info$meta_json[[1L]])
  if (is.na(text) || !nzchar(text)) return(FALSE)
  x <- jsonlite::fromJSON(text,simplifyVector=FALSE)
  is.list(x) && identical(x$storage_format,.wb_sql_table_format)
}
