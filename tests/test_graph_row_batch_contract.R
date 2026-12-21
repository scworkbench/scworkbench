test_graph_row_batch_preimage_fallback_and_budget_contract <- function() {
ns<-asNamespace('scworkbench');canon<-get('.wb_operation_pack_canonical_json',ns)
encode<-get('.wb_graph_rows_json',ns);decode<-get('.wb_graph_parse_rows',ns);parse<-get('.wb_graph_parse',ns)
fixtures<-list(nodes=list(list(node_id='a'),list(node_id='space id'),list(node_id='x/<>')),
 edges=list(list(edge_id='ab',kind='ordinary',direction='undirected'),list(edge_id='h',kind='hyper',direction='directed')),
 incidences=lapply(c(0,1,2,10,101,10001,2147483648,999999999999999),function(i)list(node_id='a',edge_id='ab',incidence_id=paste0('i',i),role='member',ordinal=i)))
stage <- scworkbench:::.wb_graph_stage_new("undirected",list())
on.exit(scworkbench:::.wb_graph_stage_discard(stage),add=TRUE)
scworkbench:::.wb_graph_append(stage,"incidences",fixtures$incidences)
projected <- DBI::dbGetQuery(stage$con,
  "SELECT record_json FROM artifact_graph_rows WHERE component='incidences' ORDER BY row_ordinal")$record_json
stopifnot(identical(projected,vapply(fixtures$incidences,canon,character(1))),
  scworkbench:::.wb_graph_json_rows_valid("incidences",projected,1048576))
for(component in names(fixtures)){
 rows<-fixtures[[component]];old<-vapply(rows,canon,character(1));new<-encode(component,rows)
 stopifnot(!is.null(new),identical(old,new))
 got<-decode(component,new);expected<-lapply(old,parse)
 stopifnot(identical(got,expected),identical(encode(component,got),old))
 part<-get('.wb_graph_partition',ns)(component,'0',got)
 stopifnot(identical(get('.wb_graph_partition_encode',ns)(part),canon(part)))
 size<-nchar(canon(part),type='bytes')
 stopifnot(identical(as.numeric(get('.wb_graph_materialization_admit',ns)(part,size)),as.numeric(size)))
 err<-tryCatch(get('.wb_graph_materialization_admit',ns)(part,size-1),error=identity)
 stopifnot(inherits(err,'error'),err$code=='GRAPH_RESOURCE_EXCEEDED')
}
for(id in c('雪','a"b','a\\b','a\nb')){
 rows<-list(list(node_id=id));stopifnot(is.null(encode('nodes',rows)))
 text<-vapply(rows,canon,character(1));stopifnot(identical(decode('nodes',text),lapply(text,parse)))
}
for(text in c('{"ordinal":1,"edge_id":"ab","incidence_id":"i","node_id":"a","role":"member"}',
 '{"edge_id":"ab","incidence_id":"i","node_id":"a","ordinal":1.0,"role":"member"}')){
 stopifnot(!get('.wb_graph_json_rows_valid',ns)('incidences',text,1048576),identical(decode('incidences',text),list(parse(text))))
}

# A late bad row must fall back before any output, then retain old diagnostics.
rows<-list(list(node_id='a'),list(node_id=NA_character_))
stopifnot(is.null(encode('nodes',rows)))
e<-tryCatch(get('.wb_graph_rows_validate',ns)('nodes',rows,1048576),error=identity)
stopifnot(inherits(e,'wb_graph_error'),e$code=='GRAPH_ID_INVALID')
# Exact canonical framing proves uniqueness; malformed/noncanonical input retains
# the original strict parser, including precision and duplicate-key failures.
part<-get('.wb_graph_partition',ns)('nodes','0',list(list(node_id='a')))
stopifnot(is.null(get(".wb_graph_partition_json",ns)(structure(part,class="unfamiliar_part"))))
text<-canon(part)
stopifnot(isTRUE(.Call(get("C_scwb_graph_partition_canonical",ns),text,1048576)))
# Deep/malformed input must go through the strict checker before JSON decoding.
deep<-paste0(strrep("[",150),"0",strrep("]",149))
parse_part<-get('.wb_graph_parse_partition',ns)
stopifnot(identical(canon(parse_part(text,1048576)),text))
old<-function(x){get('.wb_operation_pack_v2_assert_strict_json',ns)(x);parse(x)}
mutations<-c(deep,sub('"node_id":"a"','"node_id":"a","node_id":"b"',text,fixed=TRUE),
 sub('"rows":','"rows":[],"rows":',text,fixed=TRUE),paste0(text,'garbage'))
for(x in mutations){a<-tryCatch(old(x),error=identity);b<-tryCatch(parse_part(x,1048576),error=identity)
 stopifnot(inherits(a,'error'),inherits(b,'error'),identical(a$code,b$code),identical(conditionMessage(a),conditionMessage(b)))}
# Changing data while keeping a well-formed old identity must still fail.
changed<-sub('"node_id":"a"','"node_id":"b"',text,fixed=TRUE)
value<-parse_part(changed,1048576)
e<-tryCatch(get('.wb_graph_partition_validate',ns)(value,get('.wb_graph_budgets',ns)()),error=identity)
stopifnot(inherits(e,'wb_graph_error'),e$code=='GRAPH_CONTENT_IDENTITY_MISMATCH')
# Native allocation protection is checked with forced GC on a tiny batch.
on.exit(gctorture(FALSE),add=TRUE)
gctorture(TRUE)
protected<-decode('incidences',encode('incidences',fixtures$incidences[1:2]))
gctorture(FALSE)
stopifnot(identical(protected,lapply(vapply(fixtures$incidences[1:2],canon,character(1)),parse)))
TRUE

}

test_graph_float64_row_batch_contract <- function() {
  ns <- asNamespace("scworkbench")
  canon <- get(".wb_operation_pack_canonical_json", ns)
  encode <- get(".wb_graph_rows_json", ns)
  decode <- get(".wb_graph_parse_rows", ns)
  parse <- get(".wb_graph_parse", ns)
  component <- "attribute_values"
  values <- wb_graph_encode_finite_f64(c(-0, 0, -5e-324, .Machine$double.xmin,
    .Machine$double.xmax, -.Machine$double.xmax, 1.125))
  rows <- lapply(seq_along(values), function(i) list(scope = "node",
    field_ordinal = "0", entity_ordinal = sprintf("%d", i - 1L), value = values[[i]]))
  tokens <- vapply(rows, canon, character(1))
  stopifnot(identical(encode(component, rows), tokens),
    identical(decode(component, tokens), lapply(tokens, parse)),
    is.null(encode(component, rows, sum(nchar(tokens, type = "bytes")) - 1)))
  part <- get(".wb_graph_partition", ns)(component, "0", rows)
  text <- canon(part)
  stopifnot(identical(get(".wb_graph_partition_encode", ns)(part), text),
    isTRUE(.Call(get("C_scwb_graph_partition_canonical", ns), text, 1048576)),
    identical(get(".wb_graph_parse_partition", ns)(text, 1048576), parse(text)))

  # Other value types and malformed finite-hex candidates use the scalar path.
  for (value in list(NULL, TRUE, "雪", "000000000000f07f", "000000000000f0ff",
      "010000000000f87f", "000000000000F03F")) {
    unfamiliar <- rows[[1L]]
    unfamiliar["value"] <- list(value)
    token <- canon(unfamiliar)
    stopifnot(is.null(encode(component, list(unfamiliar))),
      !get(".wb_graph_json_rows_valid", ns)(component, token, 1048576),
      identical(decode(component, token), list(parse(token))))
  }
  for (ordinal in c("01", "-1", "9223372036854775808")) {
    unfamiliar <- rows[[1L]]
    unfamiliar$entity_ordinal <- ordinal
    stopifnot(is.null(encode(component, list(unfamiliar))))
  }

  nodes <- lapply(seq_along(values), function(i) list(node_id = paste0("n", i)))
  graph <- wb_prim_graph(nodes, list(), list(), node_attributes =
    list(list(name = "strength", type = "float64_le_hex", nullable = FALSE, values = values)))
  expected <- wb_graph_identity(graph)[c("content_identity", "binding_identity", "descriptor_identity")]
  stage <- get(".wb_graph_stage_small", ns)(graph, list(partition_rows = 2L))
  on.exit(get(".wb_graph_stage_discard", ns)(stage), add = TRUE)
  identities <- get(".wb_graph_sql_identities", ns)
  stopifnot(identical(identities(stage$con, "staged", stage$budgets)[names(expected)], expected))
  update <- function(row) DBI::dbExecute(stage$con, paste0(
    "UPDATE artifact_graph_rows SET entity_ordinal=?,value=? ",
    "WHERE component='attribute_values' AND row_ordinal=0;"), params = list(row$entity_ordinal,row$value))
  for (field in c("entity_ordinal", "value")) {
    damaged <- rows[[1L]]
    damaged[[field]] <- if (field == "value") "000000000000f07f" else "99"
    update(damaged)
    failure <- tryCatch(identities(stage$con, "staged", stage$budgets), error = identity)
    stopifnot(inherits(failure, "wb_graph_error"), failure$code == "GRAPH_ATTRIBUTE_INVALID")
    update(rows[[1L]])
  }
  stopifnot(identical(identities(stage$con, "staged", stage$budgets)[names(expected)], expected))
  TRUE
}
