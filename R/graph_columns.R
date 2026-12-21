# Compact physical subset of graph.content.v1. Direction, generated IDs,
# roles, incidence order and field declarations are fixed by this profile.
.wb_graph_column_counts <- function(n, m) {
  stats::setNames(sprintf("%.0f", c(n,m,2*m,2,2*m,0,0)), .wb_graph_components())
}

.wb_graph_column_validate <- function(x) {
  .wb_graph_closed(x, c("nodes","src","dst","weight","distance"), "graph columns")
  n <- length(x$nodes); m <- length(x$src)
  .wb_graph_require(n > 0 && n <= 999999999 && m > 0 && m <= 999999999 &&
    all(vapply(x, function(v) is.null(attributes(v)), logical(1))) &&
    is.character(x$nodes) && !anyNA(x$nodes) && !anyDuplicated(x$nodes) &&
    all(validUTF8(x$nodes)) && all(nzchar(x$nodes)) &&
    all(nchar(x$nodes, type="bytes") <= 256) && !any(grepl("[[:cntrl:]]", x$nodes)) &&
    all(vapply(x[c("src","dst")], function(v) is.integer(v) && length(v)==m &&
      !anyNA(v) && min(v)>=1L && max(v)<=n, logical(1))) &&
    all(vapply(x[c("weight","distance")], function(v) is.double(v) && length(v)==m &&
      all(is.finite(v)), logical(1))), "GRAPH_PAYLOAD_INVALID", "Invalid typed graph columns.")
  invisible(TRUE)
}

.wb_graph_column_content <- function(x, budgets) {
  sink <- .wb_operation_pack_matrix_digest_open()
  path <- con <- NULL
  on.exit({
    if (!is.null(sink)) .Call(C_scwb_matrix_digest_close, sink)
    if (!is.null(con)) try(close(con), silent=TRUE)
    if (!is.null(path)) unlink(path)
  })
  if (is.null(sink)) {
    path <- tempfile("scwb_graph_tokens_")
    con <- file(path, "wb")
  }
  total <- 0
  emit <- function(b) {
    if (is.character(b)) b <- charToRaw(b)
    total <<- total + length(b)
    if (is.null(sink)) {
      .wb_graph_require(total <= as.numeric(budgets$token_bytes), "GRAPH_RESOURCE_EXCEEDED", "Graph digest spill.")
      writeBin(b, con)
    } else .Call(C_scwb_matrix_digest_update, sink, b)
  }
  column <- function(k, v=x$weight) {
    for (i in seq.int(0L, length(if (k==3L) x$nodes else v)-1L, by=1024L))
      emit(.Call(C_scwb_graph_column_bytes,k,i,x$nodes,x$src,x$dst,v))
  }
  emit('{"attributes":{"edge":[{"name":"weight","nullable":false,"type":"float64_le_hex","values":[')
  column(0L)
  emit(']},{"name":"distance","nullable":false,"type":"float64_le_hex","values":[')
  column(0L, x$distance)
  emit(']}],"graph":[],"incidence":[],"node":[]},"direction_mode":"undirected","edges":[')
  column(1L)
  emit('],"incidences":[')
  column(2L)
  emit('],"nodes":[')
  column(3L)
  emit('],"schema":"scworkbench.graph.content.v1"}')
  sha <- if (is.null(sink)) {
    close(con); con <- NULL
    .wb_graph_spill_admit(budgets)
    .wb_prov_sha256_file(path)
  } else .Call(C_scwb_matrix_digest_finish, sink)
  list(identity=list(scheme="scworkbench.graph.content.canonical-json.v1",sha256=sha),
    canonical_bytes=sprintf("%.0f",total))
}

.wb_graph_column_meta <- function(con, id) {
  r <- DBI::dbGetQuery(con, paste("SELECT profile,direction_mode FROM artifact_graph_meta",
    "WHERE artifact_id=? AND profile LIKE 'graph_hdf5%' AND length(profile)<=128"), params=list(id))
  if (!nrow(r)) return(NULL)
  p <- strsplit(r$profile, ":", fixed=TRUE)[[1]]
  .wb_graph_require(length(p)==4L && p[1]=="graph_hdf5_v1" && grepl("^[0-9a-f]{64}$",p[2]) &&
    all(grepl("^[1-9][0-9]{0,8}$",p[3:4])) && r$direction_mode=="undirected",
    "GRAPH_PAYLOAD_INVALID", "Invalid graph storage descriptor.")
  list(sha=p[2],counts=.wb_graph_column_counts(as.numeric(p[3]),as.numeric(p[4])))
}

.wb_graph_column_path <- function(con,id) {
  db <- .wb_sqlite_aux_read_target(con)$path
  if (identical(id,"staged") && isTRUE(attr(con,"wb_graph_owned_stage"))) return(paste0(db,".h5"))
  relative <- file.path("artifact_payloads",paste0(id,".h5"))
  pending <- con@ref$wb_payload_workspace$mappings[[relative]]$pending
  if (!is.null(pending) && RSQLite::sqliteIsTransacting(con) && file.exists(pending)) return(pending)
  owner <- structure(list(dir=dirname(dirname(db)), staging_source_dir=con@ref$wb_staging_source_dir),
    class="scworkbench_bundle")
  .wb_bundle_path_require(owner,relative,
    expected_type="file", must_exist=TRUE, purpose="graph payload")
}

.wb_graph_column_check <- function(path,sha) {
  .wb_graph_require(file.exists(path) && !nzchar(Sys.readlink(path)) &&
    identical(.wb_prov_sha256_file(path),sha),"GRAPH_SEAL_MISMATCH","Graph HDF5 bytes disagree with seal.")
  sha
}

.wb_graph_column_read <- function(path, meta, budgets) {
  n <- as.numeric(meta$counts["nodes"]); m <- as.numeric(meta$counts["edges"])
  .wb_graph_require(file.size(path)<=as.numeric(budgets$storage_bytes) &&
    n*128 + m*48 + 3e6 <= as.numeric(budgets$memory_bytes),
    "GRAPH_RESOURCE_EXCEEDED","Graph column budget exceeded.")
  .wb_graph_column_check(path,meta$sha)
  keys <- c("nodes","src","dst","weight","distance")
  info <- rhdf5::h5ls(path,recursive=FALSE,all=TRUE)
  .wb_graph_require(nrow(info)==length(keys) && setequal(keys,info$name),
    "GRAPH_PAYLOAD_INVALID","Unexpected HDF5 graph datasets.")
  info <- info[match(keys, info$name),]
  sizes <- as.numeric(info$dim)
  .wb_graph_require(nrow(info)==5 && all(info$ltype=="H5L_TYPE_HARD") &&
    all(info$rank==1L) && identical(info$dtype,c("H5T_STD_U8LE",rep("H5T_STD_I32LE",2),rep("H5T_IEEE_F64LE",2))) &&
    sizes[1] >= n && sizes[1] <= n*257 && all(sizes[-1]==m) &&
    sizes[1]*3+n*128+m*48+3e6 <= as.numeric(budgets$memory_bytes),
    "GRAPH_PAYLOAD_INVALID","Unexpected HDF5 graph layout or size.")
  x <- stats::setNames(lapply(keys,function(k) as.vector(rhdf5::h5read(path,k))),keys)
  ids <- rawToChar(x$nodes); Encoding(ids) <- "UTF-8"
  x$nodes <- strsplit(ids,"\n",fixed=TRUE)[[1L]]
  .wb_graph_require(length(x$nodes)==n && !endsWith(ids,"\n"),"GRAPH_PAYLOAD_INVALID","Node count mismatch.")
  .wb_graph_column_validate(x)
  .wb_graph_column_check(path,meta$sha)
  x
}

.wb_graph_column_attach <- function(stage,meta) {
  path <- paste0(stage$path,".h5")
  .wb_graph_spill_admit(stage$budgets,path)
  .wb_graph_require(file.size(path)+file.size(stage$path)<=as.numeric(stage$budgets$storage_bytes),
    "GRAPH_RESOURCE_EXCEEDED","Combined graph stage exceeds budget.")
  stage$counts <- meta$counts
  profile <- paste("graph_hdf5_v1",meta$sha,meta$counts["nodes"],meta$counts["edges"],sep=":")
  DBI::dbExecute(stage$con,"UPDATE artifact_graph_meta SET profile=? WHERE artifact_id='staged'",params=list(profile))
}

.wb_graph_column_write <- function(stage,x) {
  .wb_graph_column_validate(x)
  n <- length(x$nodes); m <- length(x$src)
  estimate <- sum(nchar(x$nodes,type="bytes")+1)*3 + n*128 + m*48 + 3e6
  # The writer can decline before taking ownership. The original row stream
  # remains available for graphs larger than the default reader reservation.
  if (estimate > min(as.numeric(stage$budgets$memory_bytes),
                     as.numeric(.wb_graph_budgets()$memory_bytes))) return(FALSE)
  path <- paste0(stage$path,".h5")
  .wb_graph_require(!file.exists(path) && rhdf5::h5createFile(path),"GRAPH_PAYLOAD_INVALID","Graph destination exists.")
  x$nodes <- charToRaw(paste(enc2utf8(x$nodes),collapse="\n"))
  for (k in names(x)) rhdf5::h5write(x[[k]],path,k,level=0)
  .wb_graph_column_attach(stage,list(sha=.wb_prov_sha256_file(path),counts=.wb_graph_column_counts(n,m)))
  invisible(TRUE)
}

.wb_graph_column_observations <- function(meta) {
  counts <- c(header="1",meta$counts)
  lapply(counts, function(n) list(rows=n,partitions=if(n=="0") "0" else "1",
    chain_identity=list(scheme="scworkbench.graph.hdf5.v1",sha256=meta$sha)))
}

.wb_graph_column_guard <- function(stage) {
  meta <- .wb_graph_column_meta(stage$con,"staged")
  if (!is.null(meta)) .wb_graph_column_check(paste0(stage$path,".h5"),meta$sha)
}

.wb_graph_column_rows <- function(x,component,offset,limit,bytes) {
  m <- length(x$src)
  n <- as.numeric(.wb_graph_column_counts(length(x$nodes),m)[[component]])
  if (as.numeric(offset)>=n) return(list())
  at <- as.integer(offset)+seq_len(min(limit,n-as.integer(offset)))
  edge <- function(i) sprintf("edge.%09d",i)
  rows <- lapply(at,function(i) switch(component,
    nodes=list(node_id=x$nodes[i]),
    edges=list(direction="undirected",edge_id=edge(i),kind="ordinary"),
    incidences={
      j <- (i+1L)%/%2L
      list(edge_id=edge(j),incidence_id=sprintf("incidence.%09d",i),
        node_id=x$nodes[if(i%%2L) x$src[j] else x$dst[j]],ordinal=(i-1)%%2,role="member")
    },
    attribute_fields=list(field_ordinal=as.character(i-1L),name=c("weight","distance")[i],
      nullable=FALSE,scope="edge",type="float64_le_hex"),
    attribute_values={
      j <- (i-1L)%%m
      list(entity_ordinal=as.character(j),field_ordinal=if(i<=m) "0" else "1",scope="edge",
        value=wb_graph_encode_finite_f64(if(i<=m) x$weight[j+1L] else x$distance[j+1L])[[1]])
    }))
  size <- vapply(rows,function(r) nchar(.wb_operation_pack_canonical_json(r),type="bytes"),integer(1))
  .wb_graph_require(size[1]<=bytes,"GRAPH_RESOURCE_EXCEEDED","Graph row exceeds page.")
  rows[cumsum(size)<=bytes]
}
