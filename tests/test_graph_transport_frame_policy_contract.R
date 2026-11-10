# A producer frame is distinct from a consumer's bounded SQL page. Complete
# semantic identities/transport chains must survive heterogeneous graph grants.
.gtf_fixture <- function(value = 'snow 雪') {
  graph <- wb_prim_graph(lapply(sprintf('n%02d',1:36),function(id)list(node_id=id)),
    list(),list(),node_attributes=list(list(name='label',type='utf8',nullable=FALSE,
      values=rep(list(value),36))),direction_mode='undirected')
  source <- .wb_graph_stage_small(graph,list(partition_rows=2048L),cache_kib=8192L)
  source$seal <- .wb_graph_sql_identities(source$con,'staged',source$budgets)
  source$finished <- TRUE
  path <- tempfile('mixed_frame_')
  observations <- .wb_graph_export_parts(source$con,'staged',path,source$budgets)
  expected <- c(source$seal,list(component_counts=c(list(header='1'),
    setNames(lapply(.wb_graph_components(),function(component)
      .wb_graph_count(source$con,'staged',component)),.wb_graph_components())),
    component_observations=observations))
  .wb_operation_pack_v8_stage_readonly(source)
  small <- .wb_graph_stage_small(wb_prim_graph(list(list(node_id='other')),list(),list()),
    list(partition_rows=16L,partition_bytes=65536L),cache_kib=8192L)
  list(source=source,small=small,path=path,expected=expected)
}
.gtf_close <- function(x) {
  .wb_graph_stage_discard(x$source);.wb_graph_stage_discard(x$small);unlink(x$path)
}
test_graph_transport_heterogeneous_frame_and_sql_page_contract <- function() {
  x <- .gtf_fixture();on.exit(.gtf_close(x),add=TRUE)
  restore <- .wb_graph_aggregate_connection_budget(list(x$source$con,x$small$con),x$small$budgets,extra=1L)
  on.exit(restore(),add=TRUE,after=FALSE)
  ns <- asNamespace('scworkbench'); original <- get('.wb_graph_page',ns); seen <- list()
  replacement <- function(con,artifact_id,component,after,page,bytes,...) {
    result <- original(con,artifact_id,component,after,page,bytes,...)
    seen[[length(seen)+1L]] <<- list(component=component,after=after,page=page,bytes=bytes,rows=nrow(result))
    result
  }
  unlockBinding('.wb_graph_page',ns);assign('.wb_graph_page',replacement,ns);lockBinding('.wb_graph_page',ns)
  on.exit({unlockBinding('.wb_graph_page',ns);assign('.wb_graph_page',original,ns);lockBinding('.wb_graph_page',ns)},add=TRUE,after=FALSE)
  result <- .wb_graph_import_parts(x$path,x$source$budgets,expected=x$expected,
    connections=list(x$source$con,x$small$con),.compare_stage=x$source)
  stopifnot(identical(result$identity,x$source$seal),
    all(vapply(seen,function(p)p$page<=16L&&p$bytes<=65536&&p$rows<=16L,logical(1))),
    any(vapply(seen,function(p)p$component=='attribute_values'&&p$after=='32'&&p$rows==4L,logical(1))))
  # The actual comparison source also supplies effective policy when callers
  # do not redundantly list it among the other live connections.
  seen <- list()
  source_only <- .wb_graph_import_parts(x$path,x$source$budgets,expected=x$expected,
    .compare_stage=x$source)
  stopifnot(identical(source_only$identity,x$source$seal),
    all(vapply(seen,function(p)p$page<=16L&&p$bytes<=65536&&p$rows<=16L,logical(1))))
  imported <- .wb_graph_import_parts(x$path,x$source$budgets,expected=x$expected,
    connections=list(x$source$con,x$small$con))
  on.exit(.wb_graph_stage_discard(imported),add=TRUE,after=FALSE)
  stopifnot(identical(imported$seal,x$source$seal),
    identical(imported$observations,x$expected$component_observations),
    identical(imported$counts[['attribute_values']],'36'),identical(imported$budgets$partition_rows,16L))
  # A producer actually limited to 16 rows cannot issue this 36-row frame.
  denied <- x$source$budgets;denied$partition_rows<-16L
  for(compare in list(NULL,x$source)) {
    failed <- tryCatch(.wb_graph_import_parts(x$path,denied,expected=x$expected,
      connections=list(x$source$con,x$small$con),.compare_stage=compare),error=identity)
    stopifnot(inherits(failed,'wb_graph_error'),identical(failed$code,'GRAPH_PART_ORDER_INVALID'))
  }
  TRUE
}
test_graph_transport_aggregate_frame_memory_rejection_contract <- function() {
  x <- .gtf_fixture(paste(rep('x',20000),collapse=''));on.exit(.gtf_close(x),add=TRUE)
  # Producer byte admission is also independent and remains a hard ceiling.
  denied <- x$source$budgets;denied$partition_bytes<-131072L
  for(compare in list(NULL,x$source)) {
    failed <- tryCatch(.wb_graph_import_parts(x$path,denied,expected=x$expected,
      connections=list(x$source$con,x$small$con),.compare_stage=compare),error=identity)
    stopifnot(inherits(failed,'wb_graph_error'),identical(failed$code,'GRAPH_RESOURCE_EXCEEDED'))
  }
  budget <- .wb_graph_budgets(list(partition_rows=16L,partition_bytes=65536L,
    memory_bytes='10485760',collect_bytes=1048576L))
  restore <- .wb_graph_aggregate_connection_budget(list(x$source$con,x$small$con),budget,extra=1L)
  on.exit(restore(),add=TRUE,after=FALSE)
  for(compare in list(NULL,x$source)) {
    failed <- tryCatch(.wb_graph_import_parts(x$path,x$source$budgets,expected=x$expected,
      connections=list(x$source$con,x$small$con),.compare_stage=compare),error=identity)
    stopifnot(inherits(failed,'wb_graph_error'),identical(failed$code,'GRAPH_RESOURCE_EXCEEDED'),
      DBI::dbIsValid(x$source$con),file.exists(x$source$path))
  }
  failed <- tryCatch(.wb_graph_import_parts(x$path,x$source$budgets,expected=x$expected,
    .compare_stage=x$source),error=identity)
  stopifnot(inherits(failed,'wb_graph_error'),identical(failed$code,'GRAPH_RESOURCE_EXCEEDED'))
  TRUE
}
