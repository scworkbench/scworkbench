# SCG1 has a little-endian uint31 payload length followed by NUL-terminated
# UTF-8 fields, column-major in .wb_graph_columns order. NUL is excluded by
# the primitive contract. Attribute values use N/T/F/S prefixes; exact
# int64_decimal_string and float64_le_hex are the primitive's canonical scalars.
.wb_graph_frame_write <- function(part, con) {
  keys <- .wb_graph_columns[[part$component]]
  rows <- .wb_graph_native_rows(part$component,part$rows)
  if (part$component == "attribute_values")
    rows$value <- ifelse(!is.na(rows$value_bool), ifelse(rows$value_bool,"T","F"),
                         ifelse(is.na(rows$value),"N",paste0("S",rows$value)))
  if ("ordinal" %in% keys) rows$ordinal <- sprintf("%.0f",rows$ordinal)
  words <- enc2utf8(c("SCG1",part$component,part$first_ordinal,part$row_count,
    part$partition_identity$sha256,unlist(rows[keys],use.names=FALSE)))
  .wb_graph_require(!anyNA(words) && all(validUTF8(words)), "GRAPH_PAYLOAD_INVALID",
    "Invalid native graph frame.")
  payload <- writeBin(words,raw(),useBytes=TRUE)
  writeBin(length(payload),con,endian="little")
  writeBin(payload,con)
}

.wb_graph_frame_reader <- function(path, budgets) {
  con <- file(path,"rb")
  closed <- FALSE
  retire <- function() {if (!closed) close(con); closed <<- TRUE; invisible(TRUE)}
  check <- function(ok) .wb_graph_require(isTRUE(ok),"GRAPH_PAYLOAD_INVALID","Invalid native graph frame.")
  next_frame <- function() {
    .wb_graph_require(!closed,"GRAPH_READER_RETIRED","Transport reader retired.")
    prefix <- readBin(con,"raw",4L)
    if (!length(prefix)) {retire(); return(NULL)}
    .wb_graph_require(length(prefix)==4L,"GRAPH_READER_INCOMPLETE","Truncated frame prefix.")
    size <- readBin(prefix,integer(),1L,endian="little")
    .wb_graph_require(!is.na(size) && size>0 && size<=budgets$partition_bytes,
      "GRAPH_RESOURCE_EXCEEDED","Invalid graph frame size.")
    data <- readBin(con,"raw",size)
    .wb_graph_require(length(data)==size,"GRAPH_READER_INCOMPLETE","Truncated graph frame.")
    # 0xff cannot occur in UTF-8; bound token allocations before splitting.
    check(data[size]==as.raw(0) && !any(data==as.raw(255)))
    .wb_graph_require(
      sum(data==as.raw(0))<=5+7*budgets$partition_rows,"GRAPH_PART_ORDER_INVALID","Too many graph fields.")
    data[data==as.raw(0)] <- as.raw(255)
    words <- strsplit(rawToChar(data),rawToChar(as.raw(255)),fixed=TRUE,useBytes=TRUE)[[1]]
    Encoding(words) <- "UTF-8"
    check(length(words)>=6 && all(validUTF8(words)) && words[1]=="SCG1")
    component <- words[2]
    keys <- .wb_graph_columns[[component]]
    check(length(keys)>0 && grepl("^[1-9][0-9]{0,8}$",words[4]))
    n <- as.integer(words[4])
    .wb_graph_require(n<=budgets$partition_rows,"GRAPH_PART_ORDER_INVALID","Oversized frame row count.")
    check(length(words)==5+n*length(keys))
    cols <- lapply(seq_along(keys),function(j) {
      key <- keys[j]
      x <- words[5+(j-1)*n+seq_len(n)]
      if (key %in% .wb_graph_descriptors) return(lapply(x,function(text) {
        .wb_operation_pack_v2_assert_strict_json(text)
        val <- .wb_graph_parse(text)
        check(identical(.wb_operation_pack_canonical_json(val),text))
        val
      }))
      if (key=="nullable") {check(all(x %in% c("0","1")));return(x=="1")}
      if (key=="ordinal") {
        check(all(grepl("^(0|[1-9][0-9]{0,14})$",x)))
        return(as.numeric(x))
      }
      if (key=="value") return(lapply(x,function(s) {
        if (startsWith(s,"S")) return(substring(s,2L))
        check(s %in% c("T","F","N"))
        if (s!="N") s=="T"
      }))
      x
    })
    names(cols) <- keys
    rows <- lapply(seq_len(n),function(i) lapply(cols,`[[`,i))
    list(schema="scworkbench.graph.component_partition.v1",component=component,
      first_ordinal=words[3],row_count=words[4],rows=rows,
      partition_identity=list(scheme="scworkbench.graph.partition.v1",sha256=words[5]))
  }
  list(next_frame=next_frame,close=retire)
}
