# The column codec is shared with pybench.graph_columns. Every array has one
# final zero sentinel, so an empty column has a real, typed HDF5 dataset.
.wb_graph_text <- function(v) {
  v <- gsub("\002","\002b",enc2utf8(v),fixed=TRUE)
  v <- gsub("\001","\002a",v,fixed=TRUE)
  charToRaw(paste(c(v,""),collapse="\001"))
}
.wb_graph_strings <- function(bytes) {
  s <- rawToChar(bytes)
  Encoding(s) <- "UTF-8"
  v <- strsplit(s,"\001",fixed=TRUE)[[1]]
  gsub("\002b","\002",gsub("\002a","\001",v,fixed=TRUE),fixed=TRUE)
}

.wb_graph_arrays <- function(graph) {
  wb_graph_validate(graph)
  x <- graph$content
  z <- list(format=.wb_graph_text(c(x$schema,x$direction_mode)), nodes=.wb_graph_text(x$nodes),
    edges=.wb_graph_text(x$edges),src=x$src,dst=x$dst)
  scopes <- c("graph","node","edge")
  z$counts <- c(vapply(x$attributes[scopes],length,integer(1)),length(graph$associations))
  for (scope in scopes) for (j in seq_along(x$attributes[[scope]])) {
    f <- x$attributes[[scope]][[j]]
    key <- paste0(scope,j)
    z[[paste0(key,"_field")]] <- .wb_graph_text(c(f$name,f$type,if(f$nullable)"1" else "0"))
    v <- f$values; missing <- is.na(v)
    z[[paste0(key,"_valid")]] <- as.raw(!missing)
    v[missing] <- switch(f$type,bool=FALSE,float64=0,"")
    z[[key]] <- switch(f$type,bool=as.raw(v),float64=v,.wb_graph_text(v))
  }
  for (j in seq_along(graph$associations)) {
    b <- graph$associations[[j]]
    key <- paste0("binding",j)
    z[[key]] <- .wb_graph_text(c(b$binding_id,b$axis_kind,b$source_ref$kind,b$source_ref$source_id,
      b$source_snapshot_identity$scheme,b$source_snapshot_identity$sha256,
      b$axis_content_identity$scheme,b$axis_content_identity$sha256,
      b$axis_order_identity$scheme,b$axis_order_identity$sha256))
    for (field in c("node_id","axis_id")) z[[paste0(key,"_",field)]] <-
      .wb_graph_text(vapply(b$mapping,`[[`,character(1),field))
  }
  lapply(z,function(v) c(unname(v),switch(typeof(v),integer=0L,double=0,raw=as.raw(0))))
}

.wb_graph_from_arrays <- function(arrays) {
  z <- lapply(arrays,function(v) v[-length(v)])
  strings <- function(k) .wb_graph_strings(z[[k]])
  fmt <- strings("format")
  sizes <- z$counts
  .wb_graph_require(length(fmt)==2L && fmt[1]=="scworkbench.graph.content.v2" &&
    length(sizes)==4L && all(sizes>=0) && sum(sizes)*3+6==length(z),
    "GRAPH_PAYLOAD_INVALID","Unexpected graph format or counts.")
  fields <- function(scope,n) lapply(seq_len(n),function(j) {
    key <- paste0(scope,j)
    d <- strings(paste0(key,"_field"))
    v <- switch(d[2],bool=as.logical(z[[key]]),float64=z[[key]],strings(key))
    mask <- z[[paste0(key,"_valid")]]
    .wb_graph_require(length(mask)==length(v),"GRAPH_PAYLOAD_INVALID","Invalid validity length.")
    v[mask==as.raw(0)] <- NA
    list(name=d[1],type=d[2],nullable=d[3]=="1",values=v)
  })
  bindings <- lapply(seq_len(sizes[4]),function(j) {
    key <- paste0("binding",j); d <- strings(key)
    id <- function(k) list(scheme=d[k],sha256=d[k+1])
    nodes <- strings(paste0(key,"_node_id")); axis <- strings(paste0(key,"_axis_id"))
    .wb_graph_require(length(nodes)==length(axis),"GRAPH_BINDINGS_INVALID","Mapping lengths differ.")
    list(binding_id=d[1],axis_kind=d[2],source_ref=list(kind=d[3],source_id=d[4]),
      source_snapshot_identity=id(5),axis_content_identity=id(7),axis_order_identity=id(9),
      mapping=lapply(seq_along(nodes),function(i) list(node_id=nodes[i],axis_id=axis[i])))
  })
  graph <- wb_prim_graph(strings("nodes"),strings("edges"),z$src,z$dst,fmt[2],
    fields("graph",sizes[1]),fields("node",sizes[2]),fields("edge",sizes[3]),bindings)
  canonical <- .wb_graph_arrays(graph)
  .wb_graph_require(setequal(names(canonical),names(arrays)) &&
    identical(canonical,arrays[names(canonical)],num.eq=FALSE),"GRAPH_PAYLOAD_INVALID","Noncanonical graph columns.")
  graph
}

.wb_graph_column_counts <- function(graph) {
  x <- graph$content
  fields <- unlist(x$attributes,recursive=FALSE)
  stats::setNames(sprintf("%.0f",c(length(x$nodes),length(x$edges),length(fields),
    sum(vapply(fields,function(f) length(f$values),numeric(1))),length(graph$associations),
    sum(vapply(graph$associations,function(b) length(b$mapping),numeric(1))))),.wb_graph_components())
}

.wb_graph_column_identity <- function(graph) {
  arrays <- .wb_graph_arrays(graph)
  sha <- function(v) digest::digest(v,algo="sha256",serialize=FALSE)
  total <- 0
  lines <- vapply(names(arrays),function(key) {
    v <- arrays[[key]]
    # Axis declarations belong to the binding root, independently of topology.
    if (key=="counts") v[4] <- 0L
    bytes <- if(is.raw(v)) v else writeBin(v,raw(),endian="little")
    total <<- total+length(bytes)
    paste(key,typeof(v),length(v),sha(bytes),sep=":")
  },character(1))
  root <- function(scheme,records) list(scheme=scheme,sha256=sha(charToRaw(
    paste(c(scheme,records,""),collapse="\n"))))
  binding <- startsWith(names(lines),"binding")
  content <- root("scworkbench.graph.columns.v2",lines[!binding])
  axes <- root("scworkbench.graph.axes.v2",c(content$sha256,lines[binding]))
  descriptor <- list(schema="scworkbench.graph.descriptor.v2",content_identity=content,
    binding_identity=axes,binding_count=length(graph$associations))
  list(content_identity=content,binding_identity=axes,descriptor=descriptor,
    descriptor_identity=root("scworkbench.graph.descriptor.v2",c(content$sha256,axes$sha256)),
    canonical_bytes=sprintf("%.0f",total))
}

#' Compute graph content, axis and descriptor roots
#' @param graph Materialized graph.
#' @export
wb_graph_identity <- function(graph) {
  x <- .wb_graph_column_identity(graph); x$canonical_bytes <- NULL; x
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

.wb_graph_column_meta <- function(con,id) {
  r <- DBI::dbGetQuery(con,"SELECT profile,direction_mode FROM artifact_graph_meta WHERE artifact_id=? AND length(profile)<=256",params=list(id))
  .wb_graph_require(nrow(r)==1L,"GRAPH_PAYLOAD_INVALID","Missing graph header.")
  if (r$profile=="empty" && identical(id,"staged")) return(NULL)
  p <- strsplit(r$profile,":",fixed=TRUE)[[1]]
  .wb_graph_require(length(p)==8L && p[1]=="graph_hdf5_v2" && grepl("^[0-9a-f]{64}$",p[2]) &&
    all(grepl("^(0|[1-9][0-9]{0,14})$",p[3:8])) && r$direction_mode %in% c("directed","undirected"),
    "GRAPH_PAYLOAD_INVALID","Invalid graph metadata.")
  list(sha=p[2],counts=stats::setNames(p[3:8],.wb_graph_components()),direction=r$direction_mode)
}

.wb_graph_column_read <- function(path,meta,budgets) {
  .wb_graph_require(file.size(path)<=as.numeric(budgets$storage_bytes),"GRAPH_RESOURCE_EXCEEDED","Graph storage budget.")
  .wb_graph_column_check(path,meta$sha)
  info <- rhdf5::h5ls(path,recursive=FALSE,all=TRUE)
  sizes <- as.numeric(info$dim)
  widths <- c(H5T_STD_U8LE=1,H5T_STD_I32LE=4,H5T_IEEE_F64LE=8)[info$dtype]
  .wb_graph_require(all(info$ltype=="H5L_TYPE_HARD") && all(info$rank==1L) &&
    all(sizes>0) && all(info$dtype %in% names(widths)) &&
    sum(sizes*widths)*3+sum(as.numeric(meta$counts[c("nodes","edges")]))*64 <= as.numeric(budgets$memory_bytes),
    "GRAPH_RESOURCE_EXCEEDED","Unexpected graph column layout or memory budget.")
  z <- stats::setNames(lapply(info$name,function(k) as.vector(rhdf5::h5read(path,k))),info$name)
  graph <- .wb_graph_from_arrays(z)
  .wb_graph_require(identical(meta$counts,.wb_graph_column_counts(graph)) &&
    identical(meta$direction,graph$content$direction_mode),"GRAPH_PAYLOAD_INVALID","Graph header mismatch.")
  .wb_graph_column_check(path,meta$sha)
  graph
}

.wb_graph_read <- function(con,id,budgets=.wb_graph_effective_budgets(con)) {
  .wb_graph_column_read(.wb_graph_column_path(con,id),.wb_graph_column_meta(con,id),budgets)
}

.wb_graph_column_attach <- function(stage,meta) {
  path <- paste0(stage$path,".h5")
  .wb_graph_spill_admit(stage$budgets,path)
  .wb_graph_require(file.size(path)+file.size(stage$path)<=as.numeric(stage$budgets$storage_bytes),
    "GRAPH_RESOURCE_EXCEEDED","Combined graph stage exceeds budget.")
  stage$counts <- meta$counts
  profile <- paste(c("graph_hdf5_v2",meta$sha,meta$counts),collapse=":")
  DBI::dbExecute(stage$con,"UPDATE artifact_graph_meta SET profile=? WHERE artifact_id='staged'",params=list(profile))
}

.wb_graph_column_write <- function(stage,graph) {
  z <- .wb_graph_arrays(graph)
  path <- paste0(stage$path,".h5")
  .wb_graph_require(!file.exists(path) && rhdf5::h5createFile(path),"GRAPH_PAYLOAD_INVALID","Graph destination exists.")
  for (k in names(z)) rhdf5::h5write(z[[k]],path,k,level=0)
  .wb_graph_column_attach(stage,list(sha=.wb_prov_sha256_file(path),counts=.wb_graph_column_counts(graph)))
  invisible(TRUE)
}

.wb_graph_column_observations <- function(meta) {
  counts <- c(header="1",meta$counts)
  lapply(counts,function(n) list(rows=n,partitions=if(n=="0") "0" else "1",
    chain_identity=list(scheme="scworkbench.graph.hdf5.v2",sha256=meta$sha)))
}

.wb_graph_column_guard <- function(stage) {
  meta <- .wb_graph_column_meta(stage$con,"staged")
  if (!is.null(meta)) .wb_graph_column_check(paste0(stage$path,".h5"),meta$sha)
}

.wb_graph_count <- function(con,artifact_id,component) .wb_graph_column_meta(con,artifact_id)$counts[[component]]

.wb_graph_payload_identities <- function(con,artifact_id,budgets=.wb_graph_budgets()) {
  budgets <- .wb_graph_effective_budgets(con,budgets)
  .wb_graph_storage_fault("identity_budget",list(con=con,artifact_id=artifact_id,budgets=budgets))
  .wb_graph_column_identity(.wb_graph_read(con,artifact_id,budgets))
}

.wb_graph_stage_small <- function(graph,budgets=list(),cache_kib=NULL) {
  wb_graph_validate(graph)
  stage <- .wb_graph_stage_new(graph$content$direction_mode,budgets,cache_kib)
  ok <- FALSE
  on.exit(if(!ok) .wb_graph_stage_discard(stage))
  .wb_graph_column_write(stage,graph)
  ok <- TRUE
  stage
}

.wb_graph_column_rows <- function(graph,component,offset,limit,bytes) {
  count <- as.numeric(.wb_graph_column_counts(graph)[[component]])
  if (as.numeric(offset)>=count) return(list())
  x <- graph$content
  at <- as.numeric(offset)+seq_len(min(limit,count-as.numeric(offset)))
  bindings <- graph$associations
  fields <- list()
  for (scope in names(x$attributes)) for (j in seq_along(x$attributes[[scope]])) {
    f <- x$attributes[[scope]][[j]]; f$scope <- scope; f$field_ordinal <- as.character(j-1L)
    fields[[length(fields)+1L]] <- f
  }
  positions <- function(v) c(0,cumsum(v))
  a <- positions(vapply(fields,function(f) length(f$values),numeric(1)))
  b <- positions(vapply(bindings,function(d) length(d$mapping),numeric(1)))
  result <- list()
  for (i in at) {
    row <- switch(component,
      nodes=list(node_id=x$nodes[i]),
      edges=list(edge_id=x$edges[i],source=x$nodes[x$src[i]],target=x$nodes[x$dst[i]],direction=x$direction_mode),
      attribute_fields={f <- fields[[i]]; f$values <- NULL; f},
      attribute_values={
        j <- findInterval(i-1,a); f <- fields[[j]]; k <- i-a[j]; v <- f$values[k]
        list(field_ordinal=f$field_ordinal,scope=f$scope,entity_ordinal=sprintf("%.0f",k-1),value=if(!is.na(v)) v)
      },
      bindings={d <- bindings[[i]]; d$mapping <- NULL; d$binding_ordinal <- as.character(i-1); d},
      binding_mappings={
        j <- findInterval(i-1,b); k <- i-b[j]; d <- bindings[[j]]
        c(list(binding_id=d$binding_id,mapping_ordinal=as.character(k-1)),d$mapping[[k]])
      })
    bytes <- bytes-as.numeric(utils::object.size(row))
    if (bytes<0) {
      .wb_graph_require(length(result)>0,"GRAPH_RESOURCE_EXCEEDED","Row exceeds partition budget.")
      break
    }
    result[[length(result)+1L]] <- row
  }
  result
}
