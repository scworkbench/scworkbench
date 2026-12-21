test_graph_column_identity_and_validation_contract <- function() {
  x <- list(nodes=c("雪","a/b","x\\y",'a"b',"isolated"),src=c(1L,2L,2L,4L),
    dst=c(1L,3L,3L,1L),weight=c(0,-0,1.2,0.2),distance=c(1e-300,3,-4.5,0))
  rows <- lapply(.wb_graph_components(),function(k) .wb_graph_column_rows(x,k,"0",512,1000000))
  names(rows) <- .wb_graph_components()
  graph <- .wb_graph_records_to_primitive("undirected",rows)
  expected <- wb_graph_identity(graph)
  stage <- .wb_graph_stage_new("undirected")
  on.exit(.wb_graph_stage_discard(stage))
  .wb_graph_column_write(stage,x)
  observed <- .wb_graph_sql_identities(stage$con,"staged")
  stopifnot(isTRUE(all.equal(expected,observed[names(expected)])),
    identical(expected$content_identity$sha256,"be18d918d60713846b60c6e7c9eb828bf22a23e5d8cb711adb102affc3af3ae9"),
    !nrow(DBI::dbGetQuery(stage$con,"SELECT * FROM artifact_graph_rows")),
    identical(.wb_graph_column_rows(x,"incidences","3",2,10000),rows$incidences[4:5]),
    identical(.wb_graph_column_rows(x,"attribute_values","3",2,10000),rows$attribute_values[4:5]))
  fails <- function(expr) inherits(try(force(expr),silent=TRUE),"try-error")
  for (bad in list(list(src=as.numeric(x$src)),list(dst=c(0L,2L,2L,1L)),
      list(nodes=rep("same",5)),list(weight=1:4),list(distance=c(1,2,3,Inf)),
      list(weight=c(NA_real_,1,2,3)),list(other=1)))
    stopifnot(fails(.wb_graph_column_validate(utils::modifyList(x,bad))))
  path <- paste0(stage$path,".h5")
  f <- file(path,"ab"); writeBin(as.raw(0),f); close(f)
  stopifnot(fails(.wb_graph_sql_identities(stage$con,"staged")))
  TRUE
}
