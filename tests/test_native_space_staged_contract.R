# Core-owned generic primitive authority, delivery and lifetime conformance.
# Scientific arithmetic belongs only to the tiny public fixture packages.
test_native_space_staged_public_contract <- function() {
  result <- wb_operation_pack_check('tests/fixtures/native-space-staged',
    level='contract', trusted=TRUE, lib.loc=.libPaths())
  cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(result$qualified,result$tests$executed==5L,
    result$tests$passed==5L,result$tests$failed==0L,result$tests$skipped==0L)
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


test_native_space_original_source_guard_contract <- function() {
  root<-tempfile('native_space_original_');b<-wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)},add=TRUE)
  cells<-c('c3','c1','c2');wb_define_cells(b,cells)
  values<-matrix(as.double(1:9),3,dimnames=list(cells,c('d3','d1','d2')))
  wb_add_space(b,'answer',values)
  result<-.wb_operation_pack_v7_materialized_outputs(b,list(outputs=list(result=structure(
    list(kind='space',space_id='answer',cell_id=cells,dimensions=c(3L,3L)),class='wb_primitive'))))
  original<-result$outputs$result
  stopifnot(identical(.wb_operation_pack_v7_bind_space(b,original)$cell_id,cells))
  immutable<-try(wb_add_space(b,'answer',values+100,overwrite=TRUE),silent=TRUE)
  stopifnot(inherits(immutable,'try-error'))
  wb_add_space(b,'new_answer',values+100)
  redirected<-original;redirected$space_id<-'new_answer'
  error<-tryCatch(.wb_operation_pack_v7_bind_space(b,redirected),error=identity)
  stopifnot(inherits(error,'error'),identical(error$code,'PRIMITIVE_SOURCE_STALE'))
  wb_entity_supersede(b,'space','new_answer','answer',reason='fixture explicit successor')
  old<-wb_entity_lifecycle(b,'space','answer')
  stopifnot(identical(old$lifecycle_state,'superseded'),
    identical(.wb_operation_pack_v7_bind_space(b,original)$space_id,'answer'),
    identical(as.numeric(wb_space(b,'answer')),as.double(1:9)),
    identical(as.numeric(wb_space(b,'new_answer')),as.double(1:9)+100))
  TRUE
}

test_native_payload_file_identity_contract <- function() {
  # Literal preimage oracle from the unchanged ABI2 seal at core1ccc098.
  # It includes relative role/path and byte size, never an absolute bundle path.
  payload<-tempfile('native_payload_');copy<-tempfile('native_payload_copy_')
  on.exit(unlink(c(payload,copy)),add=TRUE)
  writeBin(as.raw(c(0,255,1,127)),payload)
  expected<-list(scheme='scworkbench.operation_pack.payload_manifest.v2',
    sha256='fb939edae2d7f5eac3ccfda1b4a68f9fa033263e4e471a89b9a50d6b9541c7d5')
  actual<-.wb_operation_pack_v2_payload_file_identity(payload,'outputs/result/payload.rds')
  stopifnot(identical(actual,expected),file.copy(payload,copy),
    identical(.wb_operation_pack_v2_payload_file_identity(copy,'outputs/result/payload.rds'),expected),
    !identical(.wb_operation_pack_v2_payload_file_identity(payload,'outputs/other/payload.rds'),expected))
  writeBin(as.raw(c(0,255,2,127)),payload)
  stopifnot(!identical(.wb_operation_pack_v2_payload_file_identity(payload,'outputs/result/payload.rds'),expected))
  TRUE
}
