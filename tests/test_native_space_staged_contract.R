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
  for (kind in c("space", "space_2d")) {
    caps <- wb_operation_pack_capabilities("R", kind)
    stopifnot(length(caps$capabilities) == 1L, caps$capabilities[[1L]]$id == kind,
      caps$contract == "scworkbench.operation_pack.current")
  }
  stopifnot(wb_operation_pack_check("tests/fixtures/native-space-staged", level="static")$qualified)
  docs<-readLines(system.file('sdk','operation-packs','REFERENCE_CONTEXT.md',package='scworkbench'))
  stopifnot(all(vapply(c('source_run_id','verified_staged','source_receipt_identity',
    'source_scope_identity','current_provenance_bound_v1'),function(field)any(grepl(field,docs,fixed=TRUE)),logical(1))))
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

source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_graph_support.R" else
  "fixtures/current_graph_support.R", local = TRUE)

test_native_payload_file_identity_contract <- function() {
  .pg_fixture(function(x) {
    record <- .wb_pack_call_path(wb_session_view(x$session), x$run$run_id)
    copy <- tempfile("relocated_record_")
    on.exit(unlink(copy, recursive = TRUE), add = TRUE)
    fs::dir_copy(record, copy)
    check <- function() .wb_operation_pack_record_validate(copy)
    original <- check()
    output <- original$ledger$outputs[[1L]]
    payload <- file.path(copy, "outputs", "result", "payload.rds")
    stopifnot(isTRUE(original$ok), identical(output$path, "outputs/result/payload.rds"),
      identical(output$payload_sha256, digest::digest(file = payload, algo = "sha256")))
    changed <- original$ledger
    changed$outputs[[1L]]$path <- "outputs/other/payload.rds"
    .wb_pack_write_ledger(changed, copy)
    stopifnot(identical(check()$code, "invalid_output_reference"))
    .wb_pack_write_ledger(original$ledger, copy)
    stopifnot(isTRUE(check()$ok))
    bytes <- readBin(payload, "raw", file.size(payload))
    bytes[1L] <- as.raw(bitwXor(as.integer(bytes[1L]), 1L))
    writeBin(bytes, payload)
    stopifnot(identical(check()$code, "output_payload_mismatch"))
  })
}
