test_vector_input_contract <- function() {
  contract <- list(role="any",value_kinds=list("continuous"))
  op <- list(name="summarize",qualified_name="vectorfixture::summarize",runner=".run",
    title="Signal summary",description="Generic signal input",
    inputs=list(list(name="signal",kind="cell_vector",participation="selected",vector_contract=contract)),
    outputs=list(list(name="summary",kind="obs_table",table_type="summary",entity_kind="item")),
    params_schema=list(type="object",properties=structure(list(),names=character()),additionalProperties=FALSE))
  m <- list(schema_version="scworkbench.operation_pack.current",namespace="vectorfixture",
    package=list(name="scwbVectorFixture",version="0.0.1"),backend="R",
    entry_point="scwbVectorFixture::register_operation_pack",operations=list(op))
  normalize <- getFromNamespace(".wb_pack_normalize","scworkbench")
  accepts <- getFromNamespace(".wb_vector_accepts","scworkbench")
  stopifnot(identical(normalize(m),m),accepts(contract,"continuous"),
    !accepts(contract,"categorical"),!accepts(NULL,"continuous"))
  for (candidate in list(list(value_kinds=list("continuous")),list(role="any"),
      list(role="any",value_kinds=list("numeric")),list(role="any",value_kinds=list()),
      list(role="pseudotime",value_kinds=list("continuous")))) {
    n <- m
    n$operations[[1L]]$inputs[[1L]]$vector_contract <- candidate
    stopifnot(inherits(tryCatch(normalize(n),error=identity),"error"))
  }
  specific <- m
  input <- specific$operations[[1L]]$inputs[[1L]]
  input$vector_contract <- NULL
  input$vector_selection <- list(role="pseudotime",value_kind="continuous")
  specific$operations[[1L]]$inputs[[1L]] <- input
  stopifnot(identical(normalize(specific),specific))
  for (field in c("role", "value_kind")) {
    n <- specific
    n$operations[[1L]]$inputs[[1L]]$vector_selection[[field]] <- "bad role"
    stopifnot(inherits(tryCatch(normalize(n),error=identity),"error"))
  }
  third <- specific
  third$operations[[1L]]$outputs <- list(list(name="signal_out",kind="cell_vector",
    vector_role="example.signal_strength",axis_source="signal",value_kind="continuous"))
  third$operations[[1L]]$inputs[[1L]]$vector_selection <- list(
    role="other.measurement",additional_roles=list("example.signal_strength"),value_kind="continuous")
  stopifnot(identical(normalize(third),third))
  third$operations[[1L]]$inputs[[1L]]$vector_selection$role <- "example.signal_strength"
  stopifnot(inherits(tryCatch(normalize(third),error=identity),"error"))
  specific$operations[[1L]]$inputs[[1L]]$vector_contract <- contract
  stopifnot(inherits(tryCatch(normalize(specific),error=identity),"error"))
  TRUE
}
