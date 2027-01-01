.cp_fixture <- function() {
  b <- wb_init_bundle(tempfile("capsule-pass-"))
  wb_import_table(b, wb_prim_obs_table(data.frame(id=c("a","b"), value=c(.2,.4))),
    "ground", list(inputs=list(wb_source_input(source_id="capsule_pass",
      role="ground_table", format="wb_primitive", scope="in_memory"))), "id")
  b
}
.cp_error <- function(expr) {
  error <- tryCatch({force(expr);NULL},error=identity)
  stopifnot(inherits(error,"error")); error
}

test_capsule_provenance_pass_contract <- function() {
  b <- .cp_fixture()
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(b$dir,recursive=TRUE)},add=TRUE)
  refs <- setNames(rep(list(wb_ref_entity("artifact","ground")),188L),paste0("input",1:188))
  before <- .wb_capsule_input_identity(b,refs[[1L]])
  counts <- new.env(); counts$dag <- 0L; counts$cert <- 0L
  ns <- asNamespace("scworkbench")
  trace("wb_prov_bundle_dag",where=ns,print=FALSE,tracer=function()counts$dag<-counts$dag+1L)
  trace(".wb_entity_certificate",where=ns,print=FALSE,tracer=function()counts$cert<-counts$cert+1L)
  on.exit({untrace("wb_prov_bundle_dag",where=ns);untrace(".wb_entity_certificate",where=ns)},add=TRUE)
  rows <- .wb_capsule_inputs_prepare(b,refs)
  stopifnot(counts$dag==1L,counts$cert==1L,length(rows)==188L,
    identical(vapply(rows,`[[`,character(1),"name"),names(refs)))
  for (row in rows) stopifnot(identical(row$content_sha256,before$content_sha256),
    identical(row$content_identity_scheme,before$content_identity_scheme),
    identical(row$observed_identity,before$observed))
  # The next invocation must observe committed and current-connection writes.
  t <- .wb_sql_table_name("ground")
  native <- DBI::dbExistsTable(b$con,t)
  select <- if (native) paste0("SELECT v2 FROM ",t," WHERE ord=1") else
    "SELECT row_json FROM artifact_table_rows WHERE artifact_id='ground' ORDER BY row_idx LIMIT 1"
  original <- DBI::dbGetQuery(b$con,select)[[1L]]
  stopifnot(length(original)==1L)
  mutate <- function(con, value=if(native) 9 else '{"id":"a","value":9}') {
    sql <- if (native) paste0("UPDATE ",t," SET v2=? WHERE ord=1") else
      "UPDATE artifact_table_rows SET row_json=? WHERE artifact_id='ground' AND row_idx=1"
    stopifnot(DBI::dbExecute(con,sql,params=list(value))==1L)
  }
  for (transaction in c(FALSE,TRUE)) {
    if (transaction) DBI::dbBegin(b$con)
    mutate(b$con)
    err <- .cp_error(.wb_capsule_inputs_prepare(b,refs[1:2]))
    stopifnot(grepl("CAPSULE_INPUT_CORRUPT",conditionMessage(err),fixed=TRUE))
    if (transaction) {
      stopifnot(RSQLite::sqliteIsTransacting(b$con)); DBI::dbRollback(b$con)
    } else mutate(b$con,original)
    stopifnot(identical(.wb_capsule_inputs_prepare(b,refs[1L])[[1L]]$content_sha256,before$content_sha256))
  }
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con,"DELETE FROM prov_run_outputs WHERE artifact_id='ground';")
  .cp_error(.wb_capsule_inputs_prepare(b,refs[1L]))
  stopifnot(RSQLite::sqliteIsTransacting(b$con));DBI::dbRollback(b$con)
  .wb_entity_lifecycle_upsert(b$con,"artifact","ground")
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET lifecycle_state='retracted' WHERE entity_kind='artifact' AND entity_id='ground';")
  stopifnot(grepl("CAPSULE_INPUT_NOT_CURRENT",conditionMessage(.cp_error(.wb_capsule_inputs_prepare(b,refs[1L]))),fixed=TRUE))
  DBI::dbRollback(b$con)
  .cp_error(.wb_capsule_inputs_prepare(b,list(absent=wb_ref_entity("artifact","absent"))))
  # No graph survives a pass, even when writes occur through a second handle.
  other <- DBI::dbConnect(RSQLite::SQLite(),file.path(b$dir,b$manifest$storage$sqlite$path))
  mutate(other)
  DBI::dbDisconnect(other)
  .cp_error(.wb_capsule_inputs_prepare(b,refs[1L]))
  mutate(b$con,original)
  stopifnot(identical(.wb_capsule_inputs_prepare(b,refs[1L])[[1L]]$content_sha256,before$content_sha256))
  # Mutation during a pass cannot publish mixed-state observations.
  DBI::dbExecute(b$con,"UPDATE artifacts SET name=name WHERE artifact_id='ground';") # invalidate the verified hit
  done <- FALSE
  trace(".wb_capsule_input_identity",where=ns,print=FALSE,tracer=function() {
    if (!done) {done <<- TRUE;DBI::dbExecute(b$con,"UPDATE artifacts SET name=name || ' changed' WHERE artifact_id='ground';")}
  })
  error <- .cp_error(.wb_capsule_inputs_prepare(b,refs[1L]))
  untrace(".wb_capsule_input_identity",where=ns)
  stopifnot(grepl("CAPSULE_INPUT_STATE_CHANGED",conditionMessage(error),fixed=TRUE),
    identical(.wb_capsule_inputs_prepare(b,refs[1L])[[1L]]$content_sha256,before$content_sha256))
  wb_close_bundle(b)
  files <- function() {
    paths <- sort(list.files(b$dir,recursive=TRUE,all.files=TRUE,full.names=TRUE,no..=TRUE))
    paths <- paths[!file.info(paths)$isdir]
    setNames(vapply(paths,.wb_prov_sha256_file,character(1)),substring(paths,nchar(b$dir)+2L))
  }
  disk <- files(); b <- wb_open_bundle(b$dir,read_only=TRUE)
  stopifnot(identical(.wb_capsule_inputs_prepare(b,refs[1L])[[1L]]$content_sha256,before$content_sha256))
  wb_close_bundle(b);stopifnot(identical(disk,files()))
  TRUE
}

test_capsule_source_file_changes_contract <- function() {
  b <- wb_init_bundle(tempfile("capsule-source-"))
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(b$dir,recursive=TRUE)},add=TRUE)
  wb_define_cells(b,c("a","b"))
  wb_attach_space(b,"owned",data.frame(cell_id=c("a","b"),x=c(1,2),y=c(3,4)))
  refs <- list(x=wb_ref_entity("space","owned"))
  before <- .wb_capsule_inputs_prepare(b,refs)
  path <- DBI::dbGetQuery(b$con,"SELECT path FROM space_payloads WHERE space_id='owned';")$path
  stopifnot(length(path)==1L);path <- file.path(b$dir,path)
  bytes <- readBin(path,"raw",file.info(path)$size)
  writeBin(as.raw(1:8),path)
  .cp_error(.wb_capsule_inputs_prepare(b,refs))
  writeBin(bytes,path)
  stopifnot(identical(.wb_capsule_inputs_prepare(b,refs),before))
  TRUE
}


.cp_published_fixture <- function() {
  b <- .cp_fixture(); wb_operation_pack_load("scwbStatistics")
  ref <- wb_ref_artifact("ground","source_table")
  x <- wb_session_run_op(wb_session_new(),b,"scwbstatistics::keyed_numeric_compare",
    inputs=list(a=ref,b=ref,a_keys="id",b_keys="id",a_values="value",b_values="value",compare_space="raw"))
  promoted <- wb_session_promote_current(b,x$session,outputs=names(x$run$outputs))
  wb_session_discard(x$session)
  ids <- promoted$promoted$artifact_id[promoted$promoted$status=="ok"]
  ids <- ids[vapply(ids,function(id)nrow(wb_art_load(b,id)$table)>1L,logical(1))]
  stopifnot(length(ids)>0L)
  list(bundle=b,id=ids[[1L]])
}

# Mutate the physical rows actually consumed by the getter. A successful
# SQL statement against an empty compatibility table is not a fault injection.
.cp_alter_row <- function(con,id,remove=FALSE) {
  t <- .wb_sql_table_name(id)
  affected <- if (DBI::dbExistsTable(con,t)) {
    action <- if (remove) paste0("DELETE FROM ",t) else paste0("UPDATE ",t," SET v1=NULL")
    DBI::dbExecute(con,paste0(action," WHERE ord=1"))
  } else {
    action <- if (remove) "DELETE FROM artifact_table_rows" else "UPDATE artifact_table_rows SET row_json='{}'"
    DBI::dbExecute(con,paste0(action," WHERE artifact_id=? AND row_idx=1"),params=list(id))
  }
  stopifnot(affected==1L)
}

test_recovery_stored_table_identity_contract <- function() {
  f <- .cp_published_fixture(); b <- f$bundle; id <- f$id
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(b$dir,recursive=TRUE)},add=TRUE)
  value <- wb_art_load(b,id)
  expected <- .wb_prov_payload_identity(b,value)
  stopifnot(identical(expected$content_sha256,.wb_prov_stored_table_content_sha256(b$con,id)),
    identical(expected$content_identity_scheme,.wb_table_stored_identity_scheme(b$con,id)))
  producer <- .wb_certificate_producer(b$con,"artifact",id)
  published <- .wb_pack_published_primitive(b,producer$run_id,producer$output$output_name)
  stopifnot(isTRUE(published$published),identical(published$value,value))
  .cp_alter_row(b$con,id)
  .cp_error(.wb_pack_published_primitive(b,producer$run_id,producer$output$output_name))
  TRUE
}

test_recovery_table_payload_claims_contract <- function() {
  for (fault in c("row","header","meta","order","missing")) {
    cat("TABLE_PAYLOAD_FAULT",fault,"\n");flush.console()
    f <- .cp_published_fixture(); b <- f$bundle; id <- f$id
    tryCatch({
      expected <- .wb_prov_stored_table_content_sha256(b$con,id)
      producer <- .wb_certificate_producer(b$con,"artifact",id)
      check <- function() .wb_pack_published_primitive(b,producer$run_id,producer$output$output_name)
      stopifnot(isTRUE(check()$published))
      DBI::dbBegin(b$con)
      if (fault=="row") .cp_alter_row(b$con,id)
      if (fault=="header") DBI::dbExecute(b$con,"UPDATE artifact_tables SET table_type='changed' WHERE artifact_id=?;",params=list(id))
      if (fault=="meta") DBI::dbExecute(b$con,"UPDATE artifact_tables SET meta_json=json_set(meta_json,'$.repair_corruption','changed') WHERE artifact_id=?;",params=list(id))
      if (fault=="order" && DBI::dbExistsTable(b$con,.wb_sql_table_name(id))) {
        t <- .wb_sql_table_name(id)
        n <- DBI::dbGetQuery(b$con,paste0("SELECT COUNT(*) FROM ",t))[[1L]]
        stopifnot(n>1L,
          DBI::dbExecute(b$con,paste0("UPDATE ",t," SET ord=-ord"))==n,
          DBI::dbExecute(b$con,paste0("UPDATE ",t," SET ord=?+ord"),params=list(n+1L))==n)
      } else if (fault=="order") {
        idx <- DBI::dbGetQuery(b$con,"SELECT MIN(row_idx)+MAX(row_idx) n FROM artifact_table_rows WHERE artifact_id=?;",params=list(id))$n
        DBI::dbExecute(b$con,"UPDATE artifact_table_rows SET row_idx=row_idx+1000 WHERE artifact_id=?;",params=list(id))
        DBI::dbExecute(b$con,"UPDATE artifact_table_rows SET row_idx=?-row_idx WHERE artifact_id=?;",params=list(idx+1000L,id))
      }
      if (fault=="missing") .cp_alter_row(b$con,id,remove=TRUE)
      actual <- tryCatch(.wb_prov_stored_table_content_sha256(b$con,id),error=identity)
      stopifnot(inherits(actual,"error") || !identical(actual,expected))
      # Published authority intentionally reads committed state. The direct
      # stored owner above independently sees the caller's uncommitted writes.
      stopifnot(isTRUE(check()$published))
      DBI::dbCommit(b$con)
      .cp_error(check())
    },finally={try(wb_close_bundle(b),silent=TRUE);unlink(b$dir,recursive=TRUE)})
  }
  TRUE
}


test_provenance_group_folding_conflicts_contract <- function() {
  a <- .wb_prov_bundle_node(id="artifact:owned",node_type="artifact",label="owned",snapshot_id="s1")
  b <- a; b$snapshot_id <- "s2"; b$snapshot_ids <- .wb_prov_snapshot_ids_json("s2")
  folded <- .wb_prov_canonicalize_nodes(rbind(a,b,a))
  stopifnot(nrow(folded)==1L,identical(.wb_prov_snapshot_ids(folded$snapshot_id,folded$snapshot_ids),c("s1","s2")))
  b$label <- "conflict"
  stopifnot(identical(.cp_error(.wb_prov_canonicalize_nodes(rbind(a,b)))$code,"PROVENANCE_NODE_CONFLICT"))
  a <- .wb_prov_bundle_edge(from="artifact:owned",to="run:owned",edge_type="CONSUMES",label="input",run_id="r1",snapshot_id="s1")
  b <- a; b$snapshot_id <- "s2"; b$snapshot_ids <- .wb_prov_snapshot_ids_json("s2")
  folded <- .wb_prov_canonicalize_edges(rbind(a,b,a))
  stopifnot(nrow(folded)==1L,identical(.wb_prov_snapshot_ids(folded$snapshot_id,folded$snapshot_ids),c("s1","s2")))
  b$run_id <- "conflict"
  stopifnot(identical(.cp_error(.wb_prov_canonicalize_edges(rbind(a,b)))$code,"PROVENANCE_EDGE_CONFLICT"))
  TRUE
}


test_capsule_validation_shared_pass_contract <- function() {
  b <- .cp_fixture(); external <- tempfile("capsule-validation-");dir.create(external)
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(b$dir,recursive=TRUE);unlink(external,recursive=TRUE)},add=TRUE)
  for (id in c("changed","absent","retracted")) wb_import_table(b,
    wb_prim_obs_table(data.frame(id=c("a","b"),value=c(.3,.6))),id,
    list(inputs=list(wb_source_input(source_id=paste0("validation_",id),role="ground_table",format="wb_primitive",scope="in_memory"))),"id")
  refs <- lapply(c("ground","ground","changed","absent","retracted"),function(id)wb_ref_entity("artifact",id))
  names(refs) <- c("good","duplicate","changed","absent","retracted")
  script <- file.path(external,"report.R");writeLines("# owned terminal report",script)
  output <- file.path(external,"report.txt");writeLines("retained evidence",output)
  for (name in c("one","two")) wb_capsule_register(b,name,inputs=refs,script=script,
    outputs=list(report=list(path=output,role="report",media_type="text/plain")),
    purpose="custom_terminal_summary",rationale="owned validator regression",
    catalog_review=list(catalog_identity="test",catalog_version="1",reviewed_at="2026-11-07",decision="retain_as_capsule"))
  ns <- asNamespace("scworkbench");counts<-new.env();counts$dag<-0L;counts$cert<-0L;counts$fail<-FALSE
  trace("wb_prov_bundle_dag",where=ns,print=FALSE,tracer=function(){
    counts$dag<-counts$dag+1L;if(counts$fail)stop("OWNED_DAG_FAULT")
  })
  trace(".wb_entity_certificate",where=ns,print=FALSE,tracer=function()counts$cert<-counts$cert+1L)
  on.exit({untrace("wb_prov_bundle_dag",where=ns);untrace(".wb_entity_certificate",where=ns)},add=TRUE)
  validate <- function() {
    counts$dag<-0L;counts$cert<-0L;diagnostics<-list()
    .wb_validate_analysis_capsules(b$dir,b$con,function(code,...) {
      diagnostics[[length(diagnostics)+1L]]<<-c(list(code=code),list(...))
    })
    stopifnot(counts$dag==1L)
    diagnostics
  }
  stopifnot(!length(validate()),counts$cert==10L)

  .wb_entity_lifecycle_upsert(b$con,"artifact","retracted")
  DBI::dbBegin(b$con)
  .cp_alter_row(b$con,"changed")
  DBI::dbExecute(b$con,"UPDATE analysis_capsule_inputs SET entity_id='absent_now' WHERE input_name='absent';")
  DBI::dbExecute(b$con,"UPDATE entity_lifecycle SET lifecycle_state='retracted' WHERE entity_kind='artifact' AND entity_id='retracted';")
  diagnostics <- validate()
  invalid <- Filter(function(x)x$code=="CAPSULE_INPUT_ENTITY_INVALID",diagnostics)
  stopifnot(length(invalid)==6L,RSQLite::sqliteIsTransacting(b$con))
  messages <- vapply(invalid,`[[`,character(1),"message")
  for (id in c("changed","absent_now","retracted"))stopifnot(sum(grepl(id,messages,fixed=TRUE))==2L)
  DBI::dbRollback(b$con);stopifnot(!length(validate()))
  DBI::dbBegin(b$con)
  DBI::dbExecute(b$con,"DELETE FROM prov_run_outputs WHERE artifact_id='changed';")
  stopifnot(sum(vapply(validate(),function(x)x$code=="CAPSULE_INPUT_ENTITY_INVALID",logical(1)))==2L)
  DBI::dbRollback(b$con);stopifnot(!length(validate()))
  # A graph failure remains explicit for every affected input; no result is
  # accepted from a failed audit, and retry builds a fresh observation.
  counts$fail<-TRUE
  stopifnot(sum(vapply(validate(),function(x)x$code=="CAPSULE_INPUT_ENTITY_INVALID",logical(1)))==10L)
  counts$fail<-FALSE;stopifnot(!length(validate()))
  wb_finalize_recipient_bundle(b);wb_close_bundle(b)
  files <- function() {
    paths <- sort(list.files(b$dir,recursive=TRUE,full.names=TRUE,all.files=TRUE,no..=TRUE));paths<-paths[!file.info(paths)$isdir]
    list(info=file.info(paths)[,c("size","mode","mtime")],sha=vapply(paths,.wb_prov_sha256_file,character(1)))
  }
  disk <- files();b<-wb_open_bundle(b$dir,read_only=TRUE)
  stopifnot(!length(validate()),counts$cert==10L)
  wb_close_bundle(b);stopifnot(identical(disk,files()))
  TRUE
}

test_capsule_verified_append_contract <- function() {
  b <- .cp_fixture()
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(b$dir,recursive=TRUE)},add=TRUE)
  h <- new.env(parent=environment())
  sys.source("tests/test_analysis_capsule_registration_contract.R",envir=h)
  inputs <- list(input=wb_ref_entity("artifact","ground"))
  register <- function(name) {
    fixture <- h$.capsule_register_fixture(list(bundle=b),name,inputs_override=inputs)
    unlink(fixture$work,recursive=TRUE)
  }
  revision <- function() wb_client_revision(b)
  old <- revision()
  stopifnot(!is.null(old), identical(old,revision()))
  register("first")
  current <- revision()
  stopifnot(!identical(old,current),
    identical(b$con@ref$wb_verified_capsule_inputs$revision,current))
  counts <- new.env(); counts$n <- 0L
  ns <- asNamespace("scworkbench")
  trace(".wb_entity_certificate",where=ns,print=FALSE,tracer=function()counts$n<-counts$n+1L)
  on.exit(untrace(".wb_entity_certificate",where=ns),add=TRUE)
  register("second")
  stopifnot(counts$n==0L, !identical(current,revision()))
  DBI::dbBegin(b$con)
  stopifnot(is.null(revision()))
  DBI::dbRollback(b$con)
  DBI::dbExecute(b$con,"CREATE TEMP TABLE scratch(x INTEGER)")
  stopifnot(is.null(revision()))
  DBI::dbExecute(b$con,"DROP TABLE scratch")
  DBI::dbExecute(b$con,"UPDATE artifacts SET name=name WHERE artifact_id='ground'")
  register("third")
  stopifnot(counts$n==1L)
  TRUE
}
