test_current_graph_table_admission_contract <- function() {
  normalize <- getFromNamespace(".wb_pack_normalize", "scworkbench")
  budget <- list(max_nodes="16", max_edges="16",
    max_attribute_fields="64",max_staged_bytes="1048576",max_published_bytes="1048576",
    max_wal_bytes="8388608",max_spill_bytes="1048576",max_memory_bytes="16777216",
    max_collect_bytes="1048576",partition_limits=list(max_rows="16",max_decoded_bytes="65536"))
  table <- function(name,required=TRUE)list(name=name,kind="obs_table",participation="reference",
    required=required,reference_policy="current_provenance_bound_v1")
  graph <- function(name)list(name=name,kind="graph",participation="reference",
    source_policy="completed_staged_or_retained_v1",binding_policy="forbidden")
  op <- list(name="import",qualified_name="tablegraphcontract::import",runner=".run",
    title="Table graph admission",description="Existing primitive owner composition",
    inputs=list(table("edges"),table("nodes",FALSE)),
    outputs=list(list(name="result",kind="graph",binding_policy="forbidden",axis_sources=list(),resource_budgets=budget)),
    params_schema=list(type="object",properties=structure(list(),names=character()),additionalProperties=FALSE))
  m <- list(schema_version="scworkbench.operation_pack.current",namespace="tablegraphcontract",
    package=list(name="scwbTableGraphContract",version="0.0.1"),backend="R",
    entry_point="scwbTableGraphContract::register_operation_pack",operations=list(op))
  stopifnot(identical(normalize(m),m))
  n<-m;n$operations[[1L]]$inputs<-list(graph("source"),table("annotations"))
  stopifnot(identical(normalize(n),n))
  bad<-function(n){e<-tryCatch(normalize(n),error=identity);stopifnot(inherits(e,"error"),identical(e$code,"OPERATION_PACK_MANIFEST_SEMANTICS_INVALID"))}
  n<-m;n$operations[[1L]]$inputs[[1L]]$kind<-"feature_table";bad(n)
  n<-m;n$operations[[1L]]$inputs<-list(graph("one"),graph("two"));bad(n)
  n<-m;n$operations[[1L]]$outputs[[2L]]<-n$operations[[1L]]$outputs[[1L]]
  n$operations[[1L]]$outputs[[2L]]$name<-"other";bad(n)
  # Document public edge rows separately from accepted input table requirements.
  column <- list(name = "weight", type = "double", description = "Edge weight",
                 when = "weighted graph")
  documented <- m
  documented$operations[[1]]$public_interface <- list(
    intent = list("graph"), inputs = list(), parameters = list(),
    outputs = list(list(name = "result", description = "Graph edges", columns = list(column))))
  stopifnot(identical(normalize(documented), documented))
  repeated <- documented
  repeated$operations[[1]]$public_interface$outputs[[1]]$columns[[2]] <- column
  bad(repeated)
  invalid <- documented
  invalid$operations[[1]]$public_interface$outputs[[1]]$columns[[1]]$type <- "guess"
  stopifnot(inherits(try(normalize(invalid), silent = TRUE), "try-error"))
  # Schema and direct contract are additive. Preserve the unqualified cases above.
  spec <- list(type = "weighted_edges",
    columns = list(node = "character", rank = "integer", weight = "numeric", keep = "logical"))
  scoped <- m
  scoped$operations[[1L]]$inputs[[1L]]$table_contract <- spec
  stopifnot(identical(normalize(scoped), scoped))
  for (invalid in list(list("bad"), list(type = "edges"), list(columns = spec$columns),
      list(type = "", columns = spec$columns), list(type = "edges", columns = list()),
      list(type = "edges", columns = list(node = "factor")),
      list(type = "edges", columns = list("character")),
      list(type = "edges", columns = list(node = "character", node = "integer")),
      list(type = "edges", columns = list(" " = "character")),
      c(spec, list(unexpected = TRUE)))) {
    trial <- scoped
    trial$operations[[1L]]$inputs[[1L]]$table_contract <- invalid
    stopifnot(inherits(tryCatch(normalize(trial), error = identity), "error"))
  }
  trial <- scoped
  trial$operations[[1L]]$inputs[[1L]]$kind <- "feature_table"
  failure <- tryCatch(normalize(trial), error = identity)
  stopifnot(identical(failure$code, "OPERATION_PACK_MANIFEST_SCHEMA_INVALID"))

  check <- getFromNamespace(".wb_pack_table_contract_errors", "scworkbench")
  rows <- data.frame(extra = "ok", node = "a", weight = 1L, keep = TRUE, rank = 1L)
  accepted <- wb_prim_obs_table(rows, table_type = spec$type)
  stopifnot(!length(check(spec, accepted)))
  rows$weight <- 0.5
  stopifnot(!length(check(spec, wb_prim_obs_table(rows, table_type = spec$type))))
  for (value in list(wb_prim_obs_table(rows, table_type = "diagnostics"),
      wb_prim_obs_table(rows[-2L], table_type = spec$type),
      wb_prim_obs_table(transform(rows, rank = 1), table_type = spec$type),
      wb_prim_obs_table(transform(rows, weight = "3"), table_type = spec$type)))
    stopifnot(length(check(spec, value)) > 0L)
  TRUE
}
