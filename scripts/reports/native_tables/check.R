library(scworkbench)
library(DBI)
internal <- function(s) getFromNamespace(paste0(".wb_",s),"scworkbench")
reject <- function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),"try-error"))
options(error=function(){traceback(6);quit(status=1)})
root <- commandArgs(TRUE)[1]
if (is.na(root)) root <- tempfile()
stopifnot(!dir.exists(root))
b <- wb_init_bundle(root)
publish <- function(p){
 run <- wb_new_run("metadata_cell_vector",outputs=list(vector=p))
 result <- wb_promote_analysis(b,setNames(list(run),run$run_id),head_run_id=run$run_id,outputs="vector")
 id <- result$promoted$artifact_id[1L]
 claim <- internal("prov_payload_identity")(b,p)
 stopifnot(identical(claim$content_sha256,internal("prov_stored_table_content_sha256")(b$con,id)),
   identical(claim$content_identity_scheme,internal("table_stored_identity_scheme")(b$con,id)))
 id
}
x <- data.frame(feature_id=c("Ω","a","a","","NA",NA,"\t雪"), val=c(1/7,NA,NaN,Inf,-Inf,-0,0),
 i=c(NA_integer_,1:6), flag=c(TRUE,FALSE,NA,TRUE,FALSE,TRUE,FALSE),
 missing_double=NA_real_,missing_integer=NA_integer_,missing_logical=NA,missing_text=NA_character_)
names(x)[3] <- 'v1"\\?'
x <- x[rep(seq_len(nrow(x)),151),];rownames(x) <- NULL
x$val[8:13] <- c(.Machine$double.xmax,.Machine$double.xmin,5e-324,pi,1e-300,0.05+.Machine$double.eps/8)
options(scworkbench.native_tables=FALSE)
old <- wb_prim_obs_table(data.frame(x=c(3,NA_real_)))
legacy <- publish(old)
options(scworkbench.native_tables=NULL)
stopifnot(identical(wb_art_load(b,legacy)$table_storage,old$table_storage))
projected <- wb_prim_obs_table(data.frame(f=factor(c("a",NA,"b")),
  day=as.Date(c("2024-01-01",NA,"2024-01-03"))),
  meta=list(selected_fields=list("sample"),sources=list(list(name="input",count=2L))))
stopifnot(is.factor(projected$table$f), internal("sql_table_native")(projected))
proj_id <- publish(projected)
loaded <- wb_art_load(b,proj_id)
stopifnot(identical(loaded$table$f,as.character(projected$table$f)),
  identical(loaded$table$day,as.character(projected$table$day)),
  identical(loaded$meta,projected$meta),
  identical(internal("sql_table_content")(loaded),internal("sql_table_content")(projected)))
reject(wb_prim_obs_table(data.frame(f=I(list(1,2)))))
p <- wb_prim_feature_table(x,meta=list(label="β"))
stopifnot(internal("sql_table_native")(p))
id <- publish(p)
empty <- publish(wb_prim_obs_table(x[0,]))
single <- publish(wb_prim_obs_table(data.frame(a=c(NA_integer_,3L))))
name <- internal("sql_table_name")(id)
stopifnot(identical(wb_art_load(b,id)$table,x,num.eq=FALSE),
 nrow(wb_art_table_slice(b,id,filters=list(feature_id="Ω"),limit=2L))==2L,
 identical(wb_art_table_slice(b,id,filters=list(feature_id=NA))$flag,logical()),
 all(c("Inf","-Inf","NaN","0") %in% wb_art_table_distinct(b,id,"val")),
 identical(wb_art_table_slice(b,id,filters=list(val=Inf),limit=1L)$val,Inf),
 setequal(wb_art_table_distinct(b,id,"feature_id"),c("\t雪","NA","a","Ω")))
for (query in c(paste0("UPDATE ",name," SET v1='other' WHERE ord=1"),
 paste0("UPDATE ",name," SET v1='Ω'||char(0)||'hidden' WHERE ord=1"),
 paste0("UPDATE ",name," SET v3=-2147483648 WHERE ord=1"),
 paste0("UPDATE ",name," SET v2_tag=9 WHERE ord=1"),
 paste0("UPDATE ",name," SET v4=3 WHERE ord=1"),
 paste0("DELETE FROM ",name," WHERE ord=1001"),
 paste0("UPDATE ",name," SET ord=-ord"),
 paste0("DROP TABLE ",name),
 sprintf("UPDATE prov_run_outputs SET content_sha256='bad' WHERE artifact_id='%s'",id),
 sprintf("DELETE FROM prov_run_outputs WHERE artifact_id='%s'",id),
 "UPDATE artifact_tables SET table_type='other'",
 "UPDATE artifacts SET provenance_json='{}'",
 sprintf("INSERT INTO artifact_table_rows VALUES('%s',1,'{}')",id))) {
 dbBegin(b$con)
 dbExecute(b$con,query)
 reject(wb_art_load(b,id))
 reject(internal("prov_stored_table_content_sha256")(b$con,id))
 dbRollback(b$con)
}
stopifnot(wb_finalize_recipient_bundle(b)$ready)
wb_close_bundle(b)
options(scworkbench.native_tables=FALSE)
b <- wb_open_bundle(root,read_only=TRUE)
stopifnot(identical(wb_art_load(b,id)$table,x,num.eq=FALSE),
 identical(wb_art_table_slice(b,id,limit=1L),x[1,,drop=FALSE],num.eq=FALSE),
 identical(wb_art_load(b,empty)$table,x[0,]),
 identical(wb_art_load(b,single)$table$a,c(NA_integer_,3L)),
 identical(wb_art_load(b,legacy)$table,old$table),
 identical(wb_entity_certificate(b,"artifact",id)$identity$content_sha256,
 internal("prov_table_content_sha256")(p)))
wb_close_bundle(b)
source <- list(inputs=list(wb_source_input(source_id="owned_ground",role="ground_table",
  format="wb_primitive",scope="in_memory")))
options(scworkbench.native_tables=TRUE)
b <- wb_init_bundle(tempfile())
options(scworkbench.source_table_import_test_hook=function(...) stop("failure injection"))
reject(wb_import_table(b,p,"design_a",source))
stopifnot(!dbExistsTable(b$con,internal("sql_table_name")("design_a")))
options(scworkbench.source_table_import_test_hook=NULL)
reference <- wb_import_table(b,p,"design_a",source)
stopifnot(identical(wb_art_load(b,"design_a")$table,x,num.eq=FALSE),
  identical(wb_import_table(b,p,"design_a",source,on_duplicate="reuse"),reference))
wb_close_bundle(b)
cat("PASS typed tables, promotion, tamper rejection and recipient reopen\n")
