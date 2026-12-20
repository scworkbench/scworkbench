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
  TRUE
}
