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

test_native_mixed_owning_routes_contract <- function() {
  result <- wb_operation_pack_check('tests/fixtures/native-mixed-owners',
    level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(result$qualified,result$tests$executed==1L,
    result$tests$passed==1L,result$tests$failed==0L,result$tests$skipped==0L)
  TRUE
}

test_native_space_sdk_discovery_contract <- function() {
  capabilities <- wb_operation_pack_capabilities(pack_abi_version='7')
  stopifnot(identical(capabilities$minimum_scworkbench,'0.1.3'),
    identical(unlist(capabilities$operation_abis,use.names=FALSE),c('3','4','5','7')))
  path<-tempfile('native_space_sdk_')
  result<-wb_operation_pack_scaffold(path,'scwbNativeDiscovery','nativediscovery',
    'Public Author','author@example.org',template='native_space')
  on.exit(unlink(path,recursive=TRUE),add=TRUE)
  stopifnot(identical(result$pack_abi_version,'7'),
    wb_operation_pack_check(path,level='static')$qualified)
  docs<-readLines(system.file('sdk','operation-packs','REFERENCE_CONTEXT.md',package='scworkbench'))
  stopifnot(all(vapply(c('producer_occurrence','verified_staged','source_receipt_identity',
    'source_associations','current_provenance_bound_v1'),function(field)any(grepl(field,docs,fixed=TRUE)),logical(1))))
  TRUE
}
