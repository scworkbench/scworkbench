test_graph_row_batch_preimage_fallback_and_budget_contract <- function() {
ns<-asNamespace('scworkbench');canon<-get('.wb_operation_pack_canonical_json',ns)
encode<-get('.wb_graph_rows_json',ns);decode<-get('.wb_graph_parse_rows',ns);parse<-get('.wb_graph_parse',ns)
fixtures<-list(nodes=list(list(node_id='a'),list(node_id='space id'),list(node_id='x/<>')),
 edges=list(list(edge_id='ab',kind='ordinary',direction='undirected'),list(edge_id='h',kind='hyper',direction='directed')),
 incidences=lapply(c(0,1,2,10,101,10001,2147483648,999999999999999),function(i)list(node_id='a',edge_id='ab',incidence_id=paste0('i',i),role='member',ordinal=i)))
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
