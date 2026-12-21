test_graph_columns_contract <- function() {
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
  ids <- wb_graph_identity(g)
  stopifnot(ids$descriptor_identity$sha256=="fa09e08597bc18e4b2c211906230f2336b55a9b6de901daa5487844143800351")
  x <- g; x$associations <- list()
  stopifnot(identical(ids$content_identity,wb_graph_identity(x)$content_identity),
            !identical(ids$binding_identity,wb_graph_identity(x)$binding_identity))
  ns <- asNamespace("scworkbench")
  stage <- ns$.wb_graph_stage_small(g)
  on.exit(ns$.wb_graph_stage_discard(stage))
  stopifnot(identical(ids,wb_graph_identity(ns$.wb_graph_read(stage$con,"staged"))),
            !"artifact_graph_rows" %in% DBI::dbListTables(stage$con))
  rejects <- function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),"try-error"))
  x <- g; x$content$incidences <- list(); rejects(wb_graph_validate(x))
  x <- g; x$content$direction_mode <- "mixed"; rejects(wb_graph_validate(x))
  x <- g; x$content$attributes$incidence <- list(); rejects(wb_graph_validate(x))
  x <- g; x$content$src[1] <- 4L; rejects(wb_graph_validate(x))
  x <- g; x$content$edges[1] <- "x"; rejects(wb_graph_validate(x))
  x <- g; x$content$attributes$edge[[1]]$values[1] <- Inf; rejects(wb_graph_validate(x))
  x <- g; x$content$attributes$edge[[1]]$nullable <- FALSE; rejects(wb_graph_validate(x))
  x <- g; x$associations[[1]]$mapping[[1]]$node_id <- "unknown"; rejects(wb_graph_validate(x))
  file <- file(paste0(stage$path,".h5"),"ab")
  writeBin(as.raw(0),file); close(file)
  rejects(ns$.wb_graph_read(stage$con,"staged"))
  TRUE
}
