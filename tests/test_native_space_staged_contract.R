test_native_space_staged_public_contract <- function() {
  result <- wb_operation_pack_check('tests/fixtures/native-space-staged',
    level='contract', trusted=TRUE, lib.loc=.libPaths())
  cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(result$qualified,result$tests$executed==4L,
    result$tests$passed==4L,result$tests$failed==0L,result$tests$skipped==0L)
  TRUE
}
test_native_space_owned_constructor_contract <- function() {
  x <- matrix(as.double(1:6),3,dimnames=list(c('c3','c1','c2'),c('PC3','PC1')))
  valid <- wb_prim_space_2d_values(x)
  stopifnot(identical(valid$values,x),is.null(valid$space_id))
  bad <- list(x,x,x,x)
  bad[[1]][1,1] <- Inf
  rownames(bad[[2]]) <- c('same','same','other')
  colnames(bad[[3]]) <- c('same','same')
  bad[[4]] <- x[,1,drop=FALSE]
  for (value in bad) stopifnot(inherits(try(wb_prim_space_2d_values(value),silent=TRUE),'try-error'))
  TRUE
}
