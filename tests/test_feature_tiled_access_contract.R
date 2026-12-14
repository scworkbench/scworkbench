# Exact scalar identity bytes remain independent of the compiled writer.
test_canonical_string_compiled_escape_contract <- function() {
  legacy <- function(x) {
    points<-utf8ToInt(enc2utf8(x))
    encoded<-vapply(points,function(p) {
      if(p==34L)return('\\"');if(p==92L)return('\\\\')
      if(p==8L)return('\\b');if(p==9L)return('\\t');if(p==10L)return('\\n')
      if(p==12L)return('\\f');if(p==13L)return('\\r')
      if(p<32L)return(sprintf('\\u%04x',p));intToUtf8(p)
    },character(1),USE.NAMES=FALSE)
    paste0('"',paste0(encoded,collapse=''),'"')
  }
  set.seed(617)
  alphabet<-c(1:126,0x00e9,0x03bb,0x2028,0x2029,0x96ea,0x1f600)
  values<-c('',intToUtf8(1:31),'quote" slash/ backslash\\',
    replicate(100L,intToUtf8(sample(alphabet,80L,replace=TRUE))),
    as.character(jsonlite::toJSON(paste0('feature_',1:1024))))
  stopifnot(identical(vapply(values,legacy,character(1)),
    vapply(values,scworkbench:::.wb_operation_pack_canonical_string,character(1))))
  arrays<-list(character(),values,c('a',NA_character_,'quote"'),setNames(c('x','y'),c('a','b')))
  for(ids in arrays) {
    expected<-paste0('[',paste(vapply(ids,function(x)if(is.na(x))'null'else legacy(x),character(1)),collapse=','),']')
    stopifnot(identical(scworkbench:::.wb_operation_pack_canonical_string_array(ids),expected))
  }
  for(value in list(NA_character_,c('a','b')))stopifnot(inherits(tryCatch(
    scworkbench:::.wb_operation_pack_canonical_string(value),error=identity),
    'wb_operation_pack_identity_error'))
  invalid<-rawToChar(as.raw(c(0xc3,0x28)));Encoding(invalid)<-'UTF-8'
  for(ids in list(invalid,c('valid',invalid)))stopifnot(inherits(tryCatch(
    if(length(ids)==1L)scworkbench:::.wb_operation_pack_canonical_string(ids)else
      scworkbench:::.wb_operation_pack_canonical_string_array(ids),error=identity),
    'wb_operation_pack_identity_error'))
  TRUE
}

test_feature_tiled_native_access_contract <- function() {
  root<-tempfile('feature-access-');b<-wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)})
  features<-c('f3','f1','f2');cells<-c('c3','c1','c2','zero')
  x<-matrix(as.double(1:12),3L,dimnames=list(features,cells));x[,'zero']<-0
  wb_define_cells(b,cells);wb_attach_matrix(b,'m',Matrix::Matrix(x,sparse=TRUE))
  for(hint in list(NULL,'cell_tiled','feature_tiled')) {
    input<-list(name='input',kind='matrix',participation='reference',
      read_mode='indexed_multipass',block_size_parameter='width')
    if(!is.null(hint))input$access_pattern<-hint
    operation<-list(inputs=list(input),outputs=list());attr(operation,'primitive_contract')<-list(inputs=list(input))
    request<-list(inputs=list(list(name='input',descriptor=list(kind='matrix'))),
      input_contracts=list(list(name='input')),outputs=list(),params=list(width=2L))
    value<-list(kind='matrix',matrix_id='m',feature_id=features,cell_id=cells)
    state<-new.env();state$used<-FALSE;state$matrix_reader_plans<-state$native_readers<-list()
    adapter<-scworkbench:::.wb_operation_pack_v5_native_adapter(
      list(state=state,readers=list()),request,operation,list(input=value),b,tempfile())
    plan<-state$matrix_reader_plans$input
    tryCatch({
      stopifnot(length(list.dirs(plan$root,recursive=FALSE))==if(identical(hint,'feature_tiled'))1L else 0L)
      got<-adapter$readers$input(features=rev(features),cells=c('zero','c1'))
      stopifnot(identical(as.matrix(got$values),x[rev(features),c('zero','c1'),drop=FALSE]))
      for(args in list(list(features='foreign',cells='c1'),list(features='f1',cells=cells))) {
        error<-tryCatch(do.call(adapter$readers$input,args),error=identity)
        stopifnot(inherits(error,'error'),identical(error$code,'PRIMITIVE_SELECTION_INVALID'))
      }
      adapter$readers$input(features='f1',cells='c3')
      stopifnot(state$native_readers$input$completion()$call_count==2L)
    },finally=plan$close())
    stopifnot(!dir.exists(plan$root))
  }
  before<-list.dirs(tempdir(),recursive=FALSE)
  error<-tryCatch(scworkbench:::.wb_matrix_stream_reader(b,'m','features',
    index_admit=function(...)list(load_bytes=4194304L,sort_bytes=67108864L,
      verify=function(path)stop('injected index publication failure'))),error=identity)
  stopifnot(inherits(error,'error'),identical(before,list.dirs(tempdir(),recursive=FALSE)))
  TRUE
}
