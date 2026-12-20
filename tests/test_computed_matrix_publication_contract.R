.computed_pack <- function() {
  lib <- tempfile("computed-library-"); dir.create(lib)
  log <- tempfile(fileext=".log")
  status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
    paste0("--library=", shQuote(lib)),
    shQuote(file.path(getwd(), "tests/fixtures/computed-matrix-publication"))),
    stdout=log, stderr=log)
  if (status != 0L) stop(paste(readLines(log), collapse="\n"))
  old <- .libPaths(); .libPaths(c(lib,old))
  wb_operation_pack_load("scwbComputedMatrixFixture", lib.loc=lib)
  function() {
    try(wb_operation_pack_unload("scwbcomputedmatrixfixture"),silent=TRUE)
    registry<-.wb_operation_pack_registry
    pack<-registry$packs$scwbcomputedmatrixfixture
    for(name in pack$operation_names %||% character())registry$operations[[name]]<-NULL
    registry$packs$scwbcomputedmatrixfixture<-NULL
    if ("scwbComputedMatrixFixture" %in% loadedNamespaces())
      unloadNamespace("scwbComputedMatrixFixture")
    .libPaths(old); unlink(lib,recursive=TRUE)
  }
}

.computed_fixture <- function(scoped=FALSE) {
  b <- wb_init_bundle(tempfile("computed-bundle-"))
  cells <- c("c4","c1","c6","c2","c5","c3")
  features <- c("f3","f1","f4","f2")
  x <- matrix(as.double(c(2,0,5,1,8,3,0,4,1,9,2,6,7,1,3,0,4,2,8,1,0,7,5,3)),
    4,dimnames=list(features,cells))
  reference<-if(scoped)c("reference_2","reference_1","reference_3") else character()
  wb_define_cells(b,c(reference,cells))
  if(scoped) {
    reference_values<-x[,1:3,drop=FALSE];colnames(reference_values)<-reference
    wb_attach_matrix(b,"reference",Matrix::Matrix(reference_values,
      sparse=TRUE),feature_type="gene",cell_ids=reference)
  }
  wb_attach_matrix(b,"source",Matrix::Matrix(x,sparse=TRUE),feature_type="gene",
    cell_ids=cells)
  list(bundle=b,x=x)
}
.computed_close <- function(f, session=NULL) {
  if (!is.null(session)) try(wb_session_discard(session),silent=TRUE)
  try(wb_close_bundle(f$bundle),silent=TRUE)
  unlink(f$bundle$dir,recursive=TRUE)
}
.computed_run <- function(b, target="computed", session=wb_session_new(),
    matrix="source", cell_set="all", ...) {
  wb_session_run_op(session,b,"scwbcomputedmatrixfixture::computed",
    inputs=c(list(matrix=matrix,output_matrix_id=target,chunk_size=2L,
      min_cells=1L,cell_set=cell_set),list(...)))
}
.computed_error <- function(expr, pattern=NULL) {
  error <- tryCatch({force(expr); NULL},error=identity)
  stopifnot(inherits(error,"error"))
  if (!is.null(pattern)) stopifnot(grepl(pattern,conditionMessage(error),ignore.case=TRUE))
  invisible(error)
}

test_computed_matrix_publication_lifecycle <- function() {
  cleanup <- .computed_pack(); on.exit(cleanup(),add=TRUE)
  f <- .computed_fixture(); b<-f$bundle; s<-NULL
  on.exit(.computed_close(f,s),add=TRUE)
  first <- .computed_run(b); s<-first$session
  stopifnot(identical(as.matrix(wb_slice(s$staging_bundle,"computed")),f$x*.25-.5))
  second <- .computed_run(b,"second",s,matrix="computed",layer="second_scores")
  s <- second$session
  p <- wb_session_promote_current(b,s,outputs="summary")
  stopifnot(all(p$promoted$status %in% c("ok","skipped")),
    sum(p$promoted$status=="ok" & !is.na(p$promoted$artifact_id))==1L,
    all(c("matrix", "summary") %in% p$promoted$output[p$promoted$status=="ok"]),
    identical(as.matrix(wb_slice(b,"second")),(f$x*.25-.5)*.25-.5),
    identical(wb_matrix_info(b,"computed")$layer[[1]],"continuous_scores"),
    identical(wb_matrix_info(b,"second")$layer[[1]],"second_scores"),
    identical(wb_matrix_info(b,"second")$feature_type[[1]],"gene"),
    identical(as.matrix(wb_slice(b,"source")),f$x))
  annotations <- wb_features(b,"source"); inherited<-wb_features(b,"second")
  annotations$matrix_id<-NULL;inherited$matrix_id<-NULL
  stopifnot(identical(annotations,inherited))
  bindings<-DBI::dbGetQuery(b$con,paste0("SELECT direction,entity_id FROM ",
    "prov_run_entity_bindings WHERE run_id=? AND entity_kind='matrix'"),
    params=list(second$run$run_id))
  stopifnot("computed" %in% bindings$entity_id[bindings$direction=="input"],
    "second" %in% bindings$entity_id[bindings$direction=="output"])
  invisible(wb_session_discard(s));s<-NULL
  third <- .computed_run(b,"reused",matrix="second",layer="reused_scores")
  s<-third$session
  wb_session_promote_current(b,s,outputs="summary")
  stopifnot(identical(as.matrix(wb_slice(b,"reused")),((f$x*.25-.5)*.25-.5)*.25-.5))
  invisible(wb_session_discard(s));s<-NULL
  relative <- .computed_run(b,"relative",transform="relative",layer="relative_expression")
  s<-relative$session;wb_session_promote_current(b,s,outputs="summary")
  values<-as.matrix(wb_slice(b,"relative"))
  stopifnot(identical(values,sweep(f$x,2,colSums(f$x),"/")),
    max(abs(colSums(values)-1))<1e-14,all(values>=0),
    identical(wb_matrix_info(b,"relative")$layer[[1]],"relative_expression"))
  invisible(wb_session_discard(s));s<-NULL
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  TRUE
}

test_computed_matrix_declaration_rejection <- function() {
  for(value in list(NULL,NA_character_,"","  ","a\nb",c("a","b"),1))
    .computed_error(wb_matrix_layer_semantics(value))
  good<-wb_matrix_layer_semantics("relative_expression")
  .computed_error(.wb_matrix_layer_checked(c(good,list(extra=TRUE))))
  .computed_error(.wb_matrix_layer_checked(list(schema="v0",layer="x")))
  path<-file.path(getwd(),"tests/fixtures/computed_matrix_layer_admission.json")
  manifest<-jsonlite::read_json(path)
  operation<-manifest$operation
  stopifnot(isTRUE(.wb_operation_pack_v3_matrix_layer_admission(manifest,operation)))
  for(case in c("probe","optional","duplicate","ordinary","backend","version")) {
    m<-manifest;o<-operation
    if(case=="probe")o$dependencies<-Filter(function(x)!identical(x$name,"scworkbench"),o$dependencies)
    if(case=="optional")o$retained_parameters[[3]]$required<-FALSE
    if(case=="duplicate")o$retained_parameters<-c(o$retained_parameters,o$retained_parameters[3])
    if(case=="ordinary")o$outputs[[1]]$storage_profile<-"matrix_ordinary_v1"
    if(case=="backend")m$backend<-"Python"
    if(case=="version")m$compatibility$scworkbench$minimum<-"0.1.0"
    .computed_error(.wb_operation_pack_v3_matrix_layer_admission(m,o))
  }
  TRUE
}

test_computed_matrix_atomic_rejection_and_retry <- function() {
  cleanup<-.computed_pack();on.exit(cleanup(),add=TRUE)
  f<-.computed_fixture();b<-f$bundle;s<-NULL
  on.exit(.computed_close(f,s),add=TRUE)
  before<-wb_art_list(b)$artifact_id
  .computed_error(.computed_run(b,wrong_axes=TRUE))
  .computed_error(.computed_run(b,incomplete=TRUE),"incomplete")
  .computed_error(.computed_run(b,declared=FALSE))
  old<-options(scworkbench.operation_pack_v2_test_hook=function(event,...) {
    if(identical(event,"published"))stop("injected publication failure")
  });on.exit(options(old),add=TRUE)
  .computed_error(.computed_run(b),"publication")
  options(old)
  stopifnot(identical(wb_art_list(b)$artifact_id,before),
    identical(as.matrix(wb_slice(b,"source")),f$x),
    !"computed" %in% wb_matrices(b)$matrix_id)
  r<-.computed_run(b);s<-r$session
  wb_session_promote_current(b,s,outputs="summary")
  invisible(wb_session_discard(s));s<-NULL
  .computed_error(.computed_run(b),"exist|conflict|overwrite")
  stopifnot(identical(as.matrix(wb_slice(b,"computed")),f$x*.25-.5))
  # An authorized replacement retires the old producer without reinterpreting
  # its immutable semantic metadata as the new occurrence's layer.
  r<-.computed_run(b,overwrite=TRUE,layer="replacement_scores");s<-r$session
  wb_session_promote_current(b,s,outputs="summary")
  invisible(wb_session_discard(s));s<-NULL
  stopifnot(identical(wb_matrix_info(b,"computed")$layer[[1]],"replacement_scores"),
    wb_finalize_recipient_bundle(b)$ready)
  TRUE
}

test_computed_matrix_selected_axis_and_retention <- function() {
  cleanup<-.computed_pack();on.exit(cleanup(),add=TRUE)
  f<-.computed_fixture(scoped=TRUE);b<-f$bundle;s<-NULL
  on.exit(.computed_close(f,s),add=TRUE)
  selected<-colnames(f$x)[c(5,2,4)]
  wb_set_create(b,"selected",selected)
  replacement<-colnames(f$x)[c(6,3)]
  wb_set_create(b,"replacement",replacement)
  r<-.computed_run(b,cell_set="set:selected");s<-r$session
  # Effective selectors preserve the authenticated bundle cell order.
  expected<-f$x[,colnames(f$x) %in% selected,drop=FALSE]*.25-.5
  stopifnot(identical(as.matrix(wb_slice(s$staging_bundle,"computed")),expected),
    identical(r$run$params$matrix_layer,wb_matrix_layer_semantics("continuous_scores")))
  membership<-function(bundle,id)as.character(DBI::dbGetQuery(bundle$con,
    paste0("SELECT mc.cell_id FROM matrix_cells mc JOIN cells c ON c.cell_id=mc.cell_id ",
      "WHERE mc.matrix_id=? ORDER BY c.rowid"),params=list(id))$cell_id)
  stopifnot(identical(membership(s$staging_bundle,"computed"),colnames(expected)),
    identical(membership(b,"source"),colnames(f$x)))
  wb_session_promote_current(b,s,outputs="summary")
  stopifnot(identical(as.matrix(wb_slice(b,"computed")),expected),
    identical(membership(b,"computed"),colnames(expected)))
  query<-DBI::dbGetQuery(b$con,paste0("EXPLAIN QUERY PLAN SELECT 1 FROM ",
    "prov_run_entity_bindings WHERE run_id=? AND direction='output' ",
    "AND entity_kind='matrix' AND entity_id=? LIMIT 1"),
    params=list(r$run$run_id,"computed"))
  stopifnot(any(grepl("idx_prov_entity_bindings_run_output",query$detail)))
  invisible(wb_session_discard(s));s<-NULL
  # Fail after replacement has deleted the old registry rows and inserted the
  # new matrix row. Existing transaction boundaries must restore membership.
  stage<-.wb_session_stage_bundle(b,wb_session_new());s<-stage$session
  snapshot<-function(bundle)list(matrices=wb_matrices(bundle),
    members=DBI::dbGetQuery(bundle$con,"SELECT * FROM matrix_cells ORDER BY matrix_id,cell_id"),
    fragments=DBI::dbGetQuery(bundle$con,"SELECT * FROM matrix_fragments ORDER BY fragment_id"),
    artifacts=wb_art_list(bundle)$artifact_id,
    files=sort(list.files(file.path(bundle$dir,"operation_calls"),recursive=TRUE)))
  before<-snapshot(stage$bundle)
  DBI::dbExecute(stage$bundle$con,paste0("CREATE TRIGGER computed_membership_fault ",
    "BEFORE INSERT ON matrix_cells WHEN NEW.matrix_id='computed' BEGIN ",
    "SELECT RAISE(ABORT,'injected membership publication failure'); END"))
  .computed_error(.computed_run(b,session=s,cell_set="set:replacement",overwrite=TRUE),
    "injected membership publication failure")
  stopifnot(identical(snapshot(stage$bundle),before))
  DBI::dbExecute(stage$bundle$con,"DROP TRIGGER computed_membership_fault")
  replacement_run<-.computed_run(b,session=s,cell_set="set:replacement",overwrite=TRUE)
  s<-replacement_run$session
  replacement_expected<-f$x[,colnames(f$x) %in% replacement,drop=FALSE]*.25-.5
  stopifnot(identical(membership(s$staging_bundle,"computed"),colnames(replacement_expected)))
  durable_before<-snapshot(b)
  DBI::dbExecute(b$con,paste0("CREATE TRIGGER computed_promotion_membership_fault ",
    "BEFORE INSERT ON matrix_cells WHEN NEW.matrix_id='computed' BEGIN ",
    "SELECT RAISE(ABORT,'injected membership promotion failure'); END"))
  .computed_error(wb_session_promote_current(b,s,outputs="summary"),
    "injected membership promotion failure")
  stopifnot(identical(snapshot(b),durable_before))
  DBI::dbExecute(b$con,"DROP TRIGGER computed_promotion_membership_fault")
  wb_session_promote_current(b,s,outputs="summary")
  stopifnot(identical(membership(b,"computed"),colnames(replacement_expected)),
    identical(as.matrix(wb_slice(b,"computed")),replacement_expected),
    identical(as.matrix(wb_slice(b,"source")),f$x))
  invisible(wb_session_discard(s));s<-NULL
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  wb_close_bundle(b)
  report<-wb_bundle_validation_report(b$dir,"recipient")
  if(!report$ok)print(report$diagnostics)
  stopifnot(report$ok)
  TRUE
}

test_computed_matrix_semantic_tamper_rejection <- function() {
  cleanup<-.computed_pack();on.exit(cleanup(),add=TRUE)
  f<-.computed_fixture();b<-f$bundle;s<-NULL
  on.exit(.computed_close(f,s),add=TRUE)
  r<-.computed_run(b);s<-r$session
  DBI::dbExecute(s$staging_bundle$con,"UPDATE matrices SET layer='wrong' WHERE matrix_id='computed'")
  before<-wb_art_list(b)$artifact_id
  .computed_error(wb_session_promote_current(b,s,outputs="summary"),"layer")
  stopifnot(identical(wb_art_list(b)$artifact_id,before),!"computed" %in% wb_matrices(b)$matrix_id)
  DBI::dbExecute(s$staging_bundle$con,"UPDATE matrices SET layer='continuous_scores' WHERE matrix_id='computed'")
  wb_session_promote_current(b,s,outputs="summary")
  invisible(wb_session_discard(s));s<-NULL
  DBI::dbExecute(b$con,"UPDATE matrices SET layer='wrong' WHERE matrix_id='computed'")
  .computed_error(.wb_operation_pack_v2_assert_recipient(b),"layer")
  DBI::dbExecute(b$con,"UPDATE matrices SET layer='continuous_scores' WHERE matrix_id='computed'")
  records<-list.dirs(file.path(b$dir,"operation_calls"),recursive=FALSE)
  record<-records[file.exists(file.path(records,"outputs/matrix/payload.rds"))][[1]]
  payload<-file.path(record,"outputs/matrix/payload.rds")
  value<-readRDS(payload);value$meta$matrix_layer_semantics_v1<-NULL
  saveRDS(value,payload,version=3L,compress=FALSE)
  stopifnot(!isTRUE(.wb_operation_pack_record_validate(record,load_payloads=FALSE)$ok))
  .computed_error(.wb_operation_pack_v2_assert_recipient(b))
  TRUE
}

test_computed_matrix_permuted_subset_contract <- function() {
  cleanup <- .computed_pack()
  on.exit(cleanup(), add = TRUE)
  f <- .computed_fixture(scoped = TRUE)
  b <- f$bundle
  s <- NULL
  on.exit(.computed_close(f, s), add = TRUE)

  # A noncanonical row order and a reversed, incomplete cell axis expose
  # implementations that only relabel columns or reorder both dimensions.
  cells <- colnames(f$x)[c(1, 3, 4, 6)]
  raw <- f$x[c(3, 1, 4, 2), rev(cells), drop = FALSE]
  wb_attach_matrix(b, "permuted", Matrix::Matrix(raw, sparse = TRUE),
    feature_type = "gene", cell_ids = colnames(raw))
  stopifnot(identical(wb_cells_with_matrix(b, "permuted"), rev(cells)))
  explicit <- cells[c(3, 1, 4)]
  wb_set_create(b, "part", cells[c(4, 2, 1)])
  orders <- list(implicit = cells, explicit = explicit, named = cells[c(1, 2, 4)])
  for (target in names(orders)) {
    run <- .computed_run(b, target = target, matrix = "permuted",
      cell_set = if (target == "named") "set:part" else "all",
      cell_ids = if (target == "explicit") explicit else NULL)
    s <- run$session
    axis <- orders[[target]]
    expected <- raw[, axis, drop = FALSE] * .25 - .5
    stopifnot(identical(wb_cells_with_matrix(s$staging_bundle, target), axis),
      identical(as.matrix(wb_slice(s$staging_bundle, target)), expected))
    wb_session_promote_current(b, s, outputs = "summary")
    wb_session_discard(s)
    s <- NULL
  }
  path <- b$dir
  wb_close_bundle(b)
  f$bundle <- b <- wb_open_bundle(path, read_only = TRUE)
  stopifnot(identical(wb_cells_with_matrix(b, "permuted"), rev(cells)),
    identical(as.matrix(wb_slice(b, "permuted")), raw))
  for (target in names(orders)) {
    axis <- orders[[target]]
    stopifnot(identical(wb_cells_with_matrix(b, target), axis),
      identical(as.matrix(wb_slice(b, target)), raw[, axis, drop = FALSE] * .25 - .5))
  }
  TRUE
}
