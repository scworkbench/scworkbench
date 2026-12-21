test_graph_factory_failure_cleanup_contract <- function() {
  captured <- NULL
  prior <- options(scworkbench.graph_storage_test_hook = function(event, state) {
    if (event == "connected") {captured <<- state; stop("injected setup failure")}
  })
  on.exit(options(prior), add = TRUE)
  error <- tryCatch(scworkbench:::.wb_graph_stage_new("undirected"), error = identity)
  stopifnot(inherits(error, "error"), identical(conditionMessage(error), "injected setup failure"),
    !is.null(captured), isTRUE(captured$closed), !DBI::dbIsValid(captured$con),
    !file.exists(captured$path), !file.exists(paste0(captured$path, "-journal")))
  TRUE
}

test_graph_igraph_lossless_boundary_contract <- function() {
  for (mode in c("directed","undirected")) {
    g <- wb_prim_graph(c("雪","a","isolate"),c("id","parallel","loop"),
      c(2L,2L,1L),rep(1L,3),mode,
      graph_attributes=list(list(name="title",type="utf8",nullable=TRUE,values=NA_character_)),
      edge_attributes=list(list(name="weight",type="float64",nullable=TRUE,values=c(-0,NA_real_,2.1))))
    ig <- wb_graph_to_igraph(g)
    stopifnot(identical(wb_graph_from_igraph(ig),g,num.eq=FALSE))
    bad <- igraph::set_edge_attr(ig,"weight",value=c(3,NA_real_,2.1))
    stopifnot(inherits(try(wb_graph_from_igraph(bad),silent=TRUE),"try-error"))
    bad <- igraph::delete_edges(ig,1L)
    stopifnot(inherits(try(wb_graph_from_igraph(bad),silent=TRUE),"try-error"))
  }
  TRUE
}
