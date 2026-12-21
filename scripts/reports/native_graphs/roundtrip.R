# R -> HDF5 -> PyBench -> HDF5 -> R under a shared descriptor identity.
library(scworkbench)
args <- commandArgs(TRUE)
stopifnot(args[1] %in% c("write","read"),dir.exists(args[2]))
  f <- function(name, type, values) list(name=name,type=type,values=values,nullable=TRUE)
  h <- function(scheme) list(scheme=scheme,sha256=strrep("2",64))
  axis <- list(binding_id="ax",axis_kind="cell",source_ref=list(kind="matrix",source_id="raw"),
    source_snapshot_identity=h("scworkbench.provenance.snapshot_head.v1"),
    axis_content_identity=h("scworkbench.graph.source-axis-content.canonical-json.v1"),
    axis_order_identity=h("scworkbench.cell_order.v1"),mapping=list(list(node_id="雪",axis_id="a")))
  g <- wb_prim_graph(c("a","雪","z"),c("id","again","x"),c(1L,1L,2L),rep(2L,3),"directed",
    list(f("title","utf8","a\001b\002c")),
    list(f("code","int64_decimal_string",c("-9223372036854775808",NA,"9223372036854775807"))),
    list(f("score","float64",c(-as.numeric("0"),NA_real_,2.1)),f("used","bool",c(FALSE,TRUE,NA)),
         f("label","utf8",c("",NA_character_,"雪"))),list(axis))
ns <- asNamespace("scworkbench")
expected <- wb_graph_identity(g)$descriptor_identity$sha256
if (args[1]=="write") {
  stage <- ns$.wb_graph_stage_small(g)
  tryCatch({
    path <- file.path(args[2],"r.h5")
    stopifnot(file.copy(paste0(stage$path,".h5"),path))
    writeLines(c(ns$.wb_prov_sha256_file(path),expected),paste0(path,".seal"))
  },finally=ns$.wb_graph_stage_discard(stage))
} else {
  path <- file.path(args[2],"python.h5")
  meta <- list(direction="directed",sha=readLines(paste0(path,".seal")),
               counts=ns$.wb_graph_column_counts(g))
  graph <- ns$.wb_graph_column_read(path,meta,ns$.wb_graph_budgets())
  stopifnot(identical(wb_graph_identity(graph)$descriptor_identity$sha256,expected))
}
cat("PASS",args[1],expected,"\n")
