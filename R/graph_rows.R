# Fast subset of existing graph component rows, local to a bounded part.
# Native helpers prove the complete closed ASCII/canonical-integer shape before
# allocating. All unfamiliar/escaped/Unicode/classed cases retain old behavior.
.wb_graph_rows_json <- function(component, rows, bytes = .Machine$integer.max) {
  if (!exists("C_scwb_graph_rows_encode", inherits = TRUE)) return(NULL)
  .Call(C_scwb_graph_rows_encode, component, rows, as.double(bytes), TRUE)
}
.wb_graph_rows_validate <- function(component, rows, bytes) {
  fast <- if (exists("C_scwb_graph_rows_encode", inherits = TRUE))
    .Call(C_scwb_graph_rows_encode, component, rows, as.double(bytes), FALSE) else NULL
  if (is.null(fast)) for (row in rows) .wb_graph_row_validate(component, row)
  invisible(TRUE)
}
.wb_graph_json_rows_valid <- function(component, json, bytes) {
  if (!exists("C_scwb_graph_rows_decode", inherits = TRUE)) return(FALSE)
  isTRUE(.Call(C_scwb_graph_rows_decode, component, json, as.double(bytes), FALSE))
}
.wb_graph_parse_rows <- function(component, json, bytes = .Machine$integer.max) {
  fast <- if (exists("C_scwb_graph_rows_decode", inherits = TRUE))
    .Call(C_scwb_graph_rows_decode, component, json, as.double(bytes), TRUE) else NULL
  if (is.null(fast)) lapply(json, .wb_graph_parse) else fast
}
.wb_graph_partition_json <- function(value, bytes = .Machine$integer.max) {
  required <- c("schema","component","first_ordinal","row_count","rows")
  if (!is.list(value) || is.object(value) ||
      !identical(names(attributes(value)), "names") || is.null(names(value)) || anyDuplicated(names(value)) ||
      !setequal(names(value), c(required, if ("partition_identity" %in% names(value)) "partition_identity")) ||
      !identical(value$schema,"scworkbench.graph.component_partition.v1") ||
      !all(vapply(value[setdiff(required,"rows")], function(x)
        is.character(x) && length(x)==1L && !is.na(x) && is.null(attributes(x)), logical(1)))) return(NULL)
  if ("partition_identity" %in% names(value)) {
    id<-value$partition_identity
    if (!is.list(id) || is.object(id) || !identical(names(attributes(id)), "names") || !setequal(names(id),c("scheme","sha256")) || anyDuplicated(names(id)) ||
        !identical(id$scheme,"scworkbench.graph.partition.v1") ||
        !is.character(id$sha256) || !is.null(attributes(id$sha256)) || length(id$sha256)!=1L || is.na(id$sha256) ||
        !grepl("^[0-9a-f]{64}$",id$sha256)) return(NULL)
  }
  rows<-.wb_graph_rows_json(value$component,value$rows,bytes)
  if(is.null(rows))return(NULL)
  keys<-sort(names(value),method="radix")
  fields<-vapply(keys,function(key)if(key=="rows")'"rows":' else paste0(
    .wb_operation_pack_canonical_json(key),":",.wb_operation_pack_canonical_json(value[[key]])),character(1))
  needed<-2+length(fields)-1+sum(nchar(fields,type="bytes"))+2+
    max(0,length(rows)-1)+sum(nchar(rows,type="bytes"))
  if(needed>bytes)return(NULL)
  fields[keys=="rows"]<-paste0('"rows":[',paste(rows,collapse=","),"]")
  paste0("{",paste(fields,collapse=","),"}")
}
.wb_graph_partition_encode <- function(value) {
  fast<-.wb_graph_partition_json(value)
  if(is.null(fast)).wb_operation_pack_canonical_json(value) else fast
}
.wb_graph_parse_partition <- function(text, bytes) {
  # Equality with the existing canonical preimage proves numeric lexemes too;
  # a merely parseable or rounded JSON value is never admitted by this path.
  eligible <- exists("C_scwb_graph_partition_canonical", inherits = TRUE) &&
    isTRUE(.Call(C_scwb_graph_partition_canonical, text, as.double(bytes)))
  if (eligible) {
    plain<-jsonlite::fromJSON(text,simplifyVector=FALSE)
    fast<-.wb_graph_partition_json(plain,bytes)
    if(!is.null(fast) && identical(enc2utf8(text),fast)) return(plain)
    rm(plain,fast);gc(FALSE)
  }
  .wb_operation_pack_v2_assert_strict_json(text)
  .wb_graph_parse(text)
}
