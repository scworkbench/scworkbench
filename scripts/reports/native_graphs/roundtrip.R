# R -> SCG1 -> PyBench -> SCG1 -> R, pinning the canonical identities
# independently in each runtime. Pass "write" or "read" and a private folder.
library(scworkbench)
args <- commandArgs(TRUE)
stopifnot(args[1] %in% c("write","read"),dir.exists(args[2]))
load_cases <- function(name) {
  path <- system.file(paste0("protocol/fixtures/graph-v1/",name,".json"),package="scworkbench")
  scworkbench:::.wb_graph_parse(paste(readLines(path,encoding="UTF-8"),collapse="\n"))$positive
}
cases <- c(load_cases("content-identities"),load_cases("binding-descriptor-identities"))
for (i in seq_along(cases)) {
  content <- cases[[i]]$content
  attrs <- content$attributes
  bindings <- cases[[i]]$claimed_projections$binding_preimage$bindings
  graph <- wb_prim_graph(content$nodes,content$edges,content$incidences,
    attrs$graph,attrs$node,attrs$edge,attrs$incidence,
    associations=if(is.null(bindings)) list() else bindings,
    direction_mode=content$direction_mode)
  prefix <- file.path(args[2],i)
  if (args[1]=="write") {
    stage <- scworkbench:::.wb_graph_stage_small(graph)
    tryCatch(scworkbench:::.wb_graph_export_parts(stage$con,"staged",paste0(prefix,".r.scg")),
      finally=scworkbench:::.wb_graph_stage_discard(stage))
  } else {
    stage <- scworkbench:::.wb_graph_import_parts(paste0(prefix,".py.scg"))
    expected <- wb_graph_identity(graph)
    tryCatch({
      for (key in c("content_identity","binding_identity","descriptor_identity"))
        stopifnot(identical(stage$seal[[key]],expected[[key]]))
    },finally=scworkbench:::.wb_graph_stage_discard(stage))
  }
}
cat("PASS",args[1],length(cases),"SCG1 graph fixtures\n")
