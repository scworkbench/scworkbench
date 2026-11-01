# Finite public methods live in the fixture; core assertions own authority,
# invocation lifetime, dependency closure, rollback and portable inspection.
test_staged_graph_public_source_contract <- function() {
 result <- wb_operation_pack_check('tests/fixtures/staged-graph',level='contract',trusted=TRUE,lib.loc=.libPaths())
 cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
 stopifnot(result$qualified,result$tests$executed==8L,result$tests$passed==8L,
   result$tests$failed==0L,result$tests$skipped==0L)
 TRUE
}
