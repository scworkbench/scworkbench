# Ordered ordinary graph contract. No bundle-axis inference.
.wb_graph_error <- function(code, message) {
  stop(structure(list(message = paste0(code, ": ", message), call = NULL,
    code = code), class = c("wb_graph_error", "error", "condition")))
}

.wb_graph_require <- function(ok, code, message) {
  if (!isTRUE(ok)) .wb_graph_error(code, message)
  invisible(TRUE)
}

.wb_graph_closed <- function(x, fields, where) {
  .wb_graph_require(is.list(x) && !is.null(names(x)) &&
    !anyDuplicated(names(x)) && setequal(names(x), fields),
    "GRAPH_FIELDS_INVALID", paste0(where, " must contain exactly: ",
      paste(fields, collapse = ", ")))
}

.wb_graph_string <- function(x, maximum = 256, empty = FALSE) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    (empty || nzchar(x)) && !is.na(iconv(x, from = "UTF-8", to = "UTF-8")) &&
    nchar(x, type = "bytes") <= maximum
}

.wb_graph_records <- function(x) {
  if (is.data.frame(x)) {
    .wb_graph_require(!anyDuplicated(names(x)) &&
      !any(vapply(x, is.factor, logical(1))), "GRAPH_FIELDS_INVALID",
      "Data-frame fields must be unique and explicitly typed, not factors.")
    return(lapply(seq_len(nrow(x)), function(i)
      lapply(x, function(column) column[[i]])))
  }
  .wb_graph_require(is.list(x) && is.null(names(x)), "GRAPH_ARRAY_INVALID",
    "Records must be an ordered array or a data frame.")
  x
}

.wb_graph_int64 <- function(x) {
  if (!.wb_graph_string(x, 20) ||
      !grepl("^(0|[1-9][0-9]*|-[1-9][0-9]*)$", x)) return(FALSE)
  negative <- startsWith(x, "-")
  digits <- if (negative) substring(x, 2) else x
  bound <- if (negative) "9223372036854775808" else "9223372036854775807"
  nchar(digits) < nchar(bound) ||
    (nchar(digits) == nchar(bound) && digits <= bound)
}

.wb_graph_identity <- function(scheme, preimage) {
  bytes <- .wb_operation_pack_canonical_json(preimage)
  list(scheme = scheme, sha256 = digest::digest(charToRaw(bytes),
    algo = "sha256", serialize = FALSE))
}

.wb_graph_ids <- function(v) {
  is.character(v) && is.null(attributes(v)) && !anyNA(v) && all(validUTF8(v)) &&
    !anyDuplicated(v) && all(nzchar(v)) && all(nchar(v,type="bytes")<=256L)
}

.wb_graph_validate_content <- function(x) {
  .wb_graph_closed(x,c("schema","direction_mode","nodes","edges","src","dst","attributes"),"graph")
  .wb_graph_require(identical(x$schema,"scworkbench.graph.content.v2") &&
    .wb_graph_string(x$direction_mode) && x$direction_mode %in% c("directed","undirected"),
    "GRAPH_DIRECTION_INVALID","Choose one direction for the graph.")
  .wb_graph_require(.wb_graph_ids(x$nodes) && .wb_graph_ids(x$edges),"GRAPH_ID_INVALID",
    "Expected unique, nonempty UTF-8 node and edge IDs.")
  n <- length(x$nodes); m <- length(x$edges)
  for (v in list(x$src,x$dst)) .wb_graph_require(is.integer(v) && is.null(attributes(v)) &&
    length(v)==m && !anyNA(v) && all(v>=1L & v<=n),"GRAPH_ENDPOINT_INVALID",
    "Supply two complete one-based integer endpoint columns.")
  sizes <- c(graph=1L,node=n,edge=m)
  .wb_graph_closed(x$attributes,names(sizes),"attribute scopes")
  for (scope in names(sizes)) {
    fields <- x$attributes[[scope]]
    .wb_graph_require(is.list(fields) && is.null(attributes(fields)),"GRAPH_ATTRIBUTE_INVALID","Ordered fields required.")
    for (f in fields) {
      .wb_graph_closed(f,c("name","type","nullable","values"),scope)
      v <- f$values
      .wb_graph_require(.wb_graph_string(f$name) && .wb_graph_string(f$type) &&
        is.logical(f$nullable) && length(f$nullable)==1L && !is.na(f$nullable) &&
        length(v)==sizes[[scope]] && is.null(attributes(v)) && (f$nullable || !anyNA(v)) &&
        switch(f$type, bool=is.logical(v), float64=is.double(v) && !any(is.nan(v)|is.infinite(v)),
          utf8=is.character(v) && all(validUTF8(v[!is.na(v)])),
          int64_decimal_string=is.character(v) && all(vapply(v[!is.na(v)],.wb_graph_int64,logical(1))),
          FALSE), "GRAPH_ATTRIBUTE_INVALID","Invalid typed field.")
    }
    .wb_graph_require(!anyDuplicated(vapply(fields,`[[`,character(1),"name")),
      "GRAPH_ATTRIBUTE_DUPLICATE","Repeated field name.")
  }
  invisible(TRUE)
}

#' Construct an ordered ordinary graph
#' @param nodes,edges Unique UTF-8 identifiers in semantic order.
#' @param src,dst One-based integer endpoint indices into nodes.
#' @param direction_mode One of directed or undirected.
#' @param graph_attributes,node_attributes,edge_attributes Ordered lists of fields with name, type, nullable and values.
#' @param associations Ordered validated axis bindings.
#' @export
wb_prim_graph <- function(nodes,edges,src,dst,direction_mode,
    graph_attributes=list(),node_attributes=list(),edge_attributes=list(),associations=list()) {
  content <- list(schema="scworkbench.graph.content.v2",direction_mode=direction_mode,
    nodes=nodes,edges=edges,src=src,dst=dst,
    attributes=list(graph=graph_attributes,node=node_attributes,edge=edge_attributes))
  graph <- structure(list(kind="graph",content=content,associations=associations),class="wb_primitive")
  wb_graph_validate(graph)
  graph
}

#' Validate a materialized ordinary graph
#' @param graph Graph primitive.
#' @export
wb_graph_validate <- function(graph) {
  .wb_assert_kind(graph,"graph")
  .wb_graph_closed(graph,c("kind","content","associations"),"graph primitive")
  .wb_graph_validate_content(graph$content)
  .wb_graph_require(is.list(graph$associations) && is.null(attributes(graph$associations)),
    "GRAPH_BINDINGS_INVALID","Bindings must be an ordered list.")
  .wb_graph_bindings_validate(graph$associations,graph$content$nodes)
}
