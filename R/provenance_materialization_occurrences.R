# Read-only projection of retained call metadata. No scientific payload is read,
# copied or revalidated, and no verdict survives this DAG composition.
.wb_prov_historical_binding_projection <- function(bundle, bindings) {
  result <- vector('list',nrow(bindings))
  selected <- which(bindings$direction=='input' & bindings$entity_kind %in% c('matrix','space'))
  if(!length(selected))return(result)
  scalar <- function(x)if(is.null(x)||!length(x)||is.na(x[[1L]])||!nzchar(as.character(x[[1L]])))NULL else as.character(x[[1L]])
  normalize_kind <- function(x)if(identical(x,'space_2d'))'space'else x
  identity <- function(x)list(sha256=scalar(x$sha256),scheme=scalar(x$scheme))
  known <- function(x)!is.null(x$sha256)&&!is.null(x$scheme)
  same <- function(x,y)known(x)&&known(y)&&identical(x,y)
  con <- bundle$con
  # Include source occurrences outside a requested child-snapshot filter.
  outputs <- DBI::dbGetQuery(con,paste0('SELECT snapshot_id,run_id,output_name,primitive_kind,',
    .wb_prov_output_identity_select(con),' FROM prov_run_outputs;'))
  call_rows <- DBI::dbGetQuery(con,paste0('SELECT snapshot_id,run_id,op_name,inputs_json,params_json,symbolic_inputs_json,execution_inputs_json,run_hash,',
    .wb_prov_run_identity_select(con),' FROM prov_runs;'))
  read_call <- function(rows)tryCatch({
    if(!nrow(rows)||length(unique(rows$inputs_json))!=1L||length(unique(rows$params_json))!=1L)return(NULL)
    expected<-.wb_prov_run_hash(rows$op_name[[1L]],rows$params_json[[1L]],rows$inputs_json[[1L]],
      rows$symbolic_inputs_json[[1L]],rows$execution_inputs_json[[1L]],scheme=rows$run_hash_scheme[[1L]])
    if(!all(rows$run_hash==expected))return(NULL)
    jsonlite::fromJSON(rows$inputs_json[[1L]],simplifyVector=FALSE)
  },error=function(e)NULL)
  all_bindings <- DBI::dbGetQuery(con,"SELECT * FROM prov_run_entity_bindings WHERE direction='output' AND entity_kind IN ('matrix','space');")
  lifecycle <- if(.wb_table_exists(con,'entity_lifecycle'))DBI::dbGetQuery(con,"SELECT entity_kind,entity_id,identity_hash,identity_scheme FROM entity_lifecycle WHERE entity_kind IN ('matrix','space');") else
    data.frame(entity_kind=character(),entity_id=character(),identity_hash=character(),identity_scheme=character())
  requests <- list(); producers <- list(); replacement_targets <- character()
  root <- .wb_operation_pack_v2_store(bundle)
  paths <- if(dir.exists(root))list.dirs(root,recursive=FALSE,full.names=TRUE)else character()
  for(path in paths){
    if (file.exists(file.path(path, 'invocation.json'))) {
      # Current records contain actual invocation/output references. Project
      # these facts directly; do not synthesize request/receipt witnesses.
      ledger <- tryCatch({
        relative <- substring(path, nchar(bundle$dir) + 2L)
        safe <- .wb_bundle_path_require(bundle, relative, expected_type='directory', purpose='invocation metadata')
        jsonlite::read_json(file.path(safe, 'invocation.json'), simplifyVector=FALSE)
      }, error=function(e) NULL)
      if (is.null(ledger) || !identical(ledger$completion, 'complete')) next
      rid <- scalar(ledger$run_id)
      recorded <- call_rows[call_rows$run_id==rid,,drop=FALSE]
      if (is.null(read_call(recorded)) || !all(as.character(recorded$op_name)==ledger$operation)) next
      for (o in ledger$outputs) {
        kind <- normalize_kind(scalar(o$kind)); id <- scalar(o$matrix_id %||% o$space_id); name <- scalar(o$name)
        if (is.null(kind) || is.null(id) || is.null(name)) next
        hits <- outputs[outputs$run_id==rid & outputs$output_name==name &
          vapply(as.character(outputs$primitive_kind),normalize_kind,character(1))==kind,,drop=FALSE]
        keys <- unique(paste(hits$content_identity_scheme,hits$content_sha256,sep=':'))
        if (!nrow(hits) || length(keys)!=1L) next
        producers[[length(producers)+1L]] <- list(kind=kind,id=id,run_id=rid,output=name,
          snapshots=sort(unique(as.character(hits$snapshot_id))),
          identity=list(sha256=scalar(hits$content_sha256),scheme=scalar(hits$content_identity_scheme)))
      }
      next
    }
    # Only complete record directories are historical occurrences. A current
    # invocation may have a private pending directory while its callback runs.
    if (!all(file.exists(file.path(path, c("request.json", "receipt.json", "state.json"))))) next
    # Only contained, self-consistent JSON invocation records; never load RDS.
    header <- tryCatch({
      relative <- substring(path,nchar(bundle$dir)+2L)
      path <- .wb_bundle_path_require(bundle,relative,expected_type='directory',purpose='provenance transition metadata')
      request <- jsonlite::read_json(file.path(path,'request.json'),simplifyVector=FALSE)
      receipt <- jsonlite::read_json(file.path(path,'receipt.json'),simplifyVector=FALSE)
      state <- jsonlite::read_json(file.path(path,'state.json'),simplifyVector=FALSE)
      .wb_operation_pack_v3_assert_self_identity(request,'request_identity','PROVENANCE_REQUEST_INVALID','inspection')
      .wb_operation_pack_v3_assert_self_identity(receipt,'receipt_identity','PROVENANCE_RECEIPT_INVALID','inspection')
      if(!identical(state$state,'reopened') || !identical(receipt$request_identity,request$request_identity) ||
          !identical(state$receipt_identity,receipt$receipt_identity))stop('Incomplete transition metadata.')
      rid <- scalar(request$transition$run_id)
      recorded <- call_rows[call_rows$run_id==rid,,drop=FALSE]
      inputs <- read_call(recorded)
      if(is.null(inputs))stop('Unknown or mismatched immutable call owner.')
      owner <- inputs$operation_pack_transition
      operation <- request$operation %||% request$operation_authentication
      if(!identical(owner$transition_id,basename(path)) ||
          !identical(owner$transition_id,request$transition$transition_id) ||
          !identical(owner$receipt_identity,receipt$receipt_identity) ||
          !all(as.character(recorded$op_name)==operation$name))stop('Transition differs from its immutable call/receipt owner.')
      params <- jsonlite::fromJSON(recorded$params_json[[1L]],simplifyVector=FALSE)
      if(!all(names(request$params)%in%names(params)) ||
          !identical(.wb_operation_pack_canonical_json(request$params),
            .wb_operation_pack_canonical_json(params[names(request$params)])))stop('Transition parameters differ from their immutable call.')
      list(request=request,receipt=receipt)
    },error=function(e)NULL)
    if(is.null(header))next
    request <- header$request; rid <- scalar(request$transition$run_id)
    if(is.null(rid))next
    requests[[length(requests)+1L]] <- request
    for(o in request$outputs){
      kind <- normalize_kind(scalar(o$descriptor$kind));id<-scalar(o$allocated_id);name<-scalar(o$name)
      if(is.null(kind)||!kind%in%c('matrix','space')||is.null(id)||is.null(name))next
      grant <- o$descriptor$publication_grant
      target <- paste(kind,id,sep=':')
      if(identical(grant$mode,'replace'))replacement_targets<-c(replacement_targets,target)
      receipt_output <- Filter(function(z)identical(z$name,name)&&identical(z$allocated_id,id),header$receipt$outputs)
      if(length(receipt_output)!=1L)next
      hits <- outputs[outputs$run_id==rid & outputs$output_name==name &
        vapply(as.character(outputs$primitive_kind),normalize_kind,character(1))==kind,,drop=FALSE]
      if(!nrow(hits))next
      keys <- unique(paste(hits$content_identity_scheme,hits$content_sha256,sep=':'))
      if(length(keys)!=1L)next
      producers[[length(producers)+1L]] <- list(kind=kind,id=id,run_id=rid,output=name,
        snapshots=sort(unique(as.character(hits$snapshot_id))),
        identity=list(sha256=scalar(hits$content_sha256),scheme=scalar(hits$content_identity_scheme)))
    }
  }
  # An old corroborated output plus a different current binding also establishes
  # name reuse if a newer transition header is unavailable.
  for(p in producers){
    current<-all_bindings[all_bindings$entity_kind==p$kind & all_bindings$entity_id==p$id,,drop=FALSE]
    if(nrow(current)&&any(current$run_id!=p$run_id))replacement_targets<-c(replacement_targets,paste(p$kind,p$id,sep=':'))
  }
  for(i in selected){
    b<-bindings[i,,drop=FALSE];kind<-as.character(b$entity_kind);id<-as.character(b$entity_id)
    source_identity<-list(sha256=scalar(b$content_hash),scheme=scalar(b$content_identity_scheme))
    # ABI5 already records this input source in immutable invocation metadata.
    # It is distinct evidence from a NULL binding hash; never rewrite that row.
    recorded<-call_rows[call_rows$run_id==as.character(b$run_id),,drop=FALSE]
    recorded_inputs<-read_call(recorded) %||% list()
    facts<-recorded_inputs$primitive_source_occurrences %||% list()
    names_in<-names(facts)
    fact_indices<-which(vapply(seq_along(facts),function(j){
      fact<-facts[[j]];name<-names_in[[j]]
      identical(fact$kind,kind)&&identical(fact$entity_id,id)&&
        (identical(as.character(b$binding_name),name)||endsWith(as.character(b$binding_name),paste0('.',name)))
    },logical(1)))
    fact<-if(length(fact_indices)==1L)facts[[fact_indices]]else NULL
    if(!is.null(fact)){
      original<-identity(fact$content_identity)
      if(!known(source_identity))source_identity<-original else if(known(original)&&!same(source_identity,original))
        .wb_prov_composition_abort('PROVENANCE_SOURCE_CONFLICT','Recorded native source identity contradicts its historical binding.',list(run_id=as.character(b$run_id),binding=as.character(b$binding_name)))
    }
    if(!known(source_identity)&&nrow(recorded)&&length(unique(recorded$inputs_json))==1L){
      inputs<-recorded_inputs
      refs<-Filter(function(r)identical(r$run_id,as.character(b$run_id)) &&
        (identical(as.character(b$binding_name),r$input)||endsWith(as.character(b$binding_name),paste0('.',r$input))) &&
        identical(r$source$reference,paste(kind,id,sep=':')),inputs$primitive_input_references %||% list())
      if(length(refs)==1L)source_identity<-identity(refs[[1L]]$source$content_identity)
    }
    calls<-Filter(function(r)identical(r$transition$run_id,as.character(b$run_id)),requests)
    # Do not pick one of several contradictory retained calls by directory order.
    call_keys<-unique(vapply(calls,function(r)r$request_identity$sha256,character(1)))
    if(length(call_keys)==1L){
      records<-Filter(function(r){name<-scalar(r$name);reference<-scalar(r$reference)
        !is.null(name)&& (identical(as.character(b$binding_name),name)||endsWith(as.character(b$binding_name),paste0('.',name))) &&
          identical(reference,paste(kind,id,sep=':'))},calls[[1L]]$inputs)
      if(length(records)==1L){
        original<-identity(records[[1L]]$descriptor$source_reference$content_identity %||% records[[1L]]$descriptor$content_identity)
        if(!known(source_identity))source_identity<-original else if(known(original)&&!same(source_identity,original))
          source_identity<-list(sha256=NULL,scheme=NULL)
      }
    }
    life<-lifecycle[lifecycle$entity_kind==kind & lifecycle$entity_id==id,,drop=FALSE]
    current_identity<-if(nrow(life)==1L)list(sha256=scalar(life$identity_hash),scheme=scalar(life$identity_scheme))else list(sha256=NULL,scheme=NULL)
    reused<-paste(kind,id,sep=':')%in%replacement_targets
    # Older transport identities and registered foundation identities can use
    # different schemes. Scheme disparity alone is not changed source content.
    changed<-known(source_identity)&&known(current_identity)&&
      identical(source_identity$scheme,current_identity$scheme)&&!same(source_identity,current_identity)
    current<-all_bindings[all_bindings$entity_kind==kind & all_bindings$entity_id==id,,drop=FALSE]
    if(!is.null(fact)&&identical(fact$status,'recorded')&&nrow(current)==1L&&
        (!identical(fact$producer_occurrence$run_id,as.character(current$run_id))||
         !identical(fact$producer_occurrence$output,as.character(current$binding_name))))reused<-TRUE
    # An older call cannot inherit a newer recorded transition's current-name
    # authority when no consumed occurrence was recorded for that older call.
    # Keep that uncertainty even if the replacement's JSON header is absent.
    current_call<-if(nrow(current)==1L)read_call(call_rows[
      call_rows$run_id==as.character(current$run_id),,drop=FALSE])else NULL
    legacy_unknown<-is.null(fact)&&is.null(recorded_inputs$operation_pack_transition)&&
      !is.null(current_call$operation_pack_transition)
    explicit_unknown<-(!is.null(fact)&&!identical(fact$status,'recorded'))||legacy_unknown
    if(!reused&&!changed&&!explicit_unknown)next
    # A retained producer with matching content does not establish which
    # occurrence an older call consumed. In particular, a later equal-content
    # replacement must not become that legacy call's source by elimination.
    # Only the immutable consumed-source tuple below can select a producer.
    candidates<-list()
    if(!is.null(fact)){
      candidates<-list()
      occurrence<-fact$producer_occurrence
      if(identical(fact$status,'recorded')&&!is.null(occurrence)){
        hit<-outputs[outputs$snapshot_id==occurrence$snapshot_id & outputs$run_id==occurrence$run_id &
          outputs$output_name==occurrence$output,,drop=FALSE]
        source_run<-call_rows[call_rows$snapshot_id==occurrence$snapshot_id & call_rows$run_id==occurrence$run_id,,drop=FALSE]
        if(nrow(hit)==1L&&nrow(source_run)==1L&&!is.null(read_call(source_run))&&
            normalize_kind(as.character(hit$primitive_kind))==kind&&
            same(list(sha256=scalar(hit$content_sha256),scheme=scalar(hit$content_identity_scheme)),source_identity)&&
            identical(scalar(source_run$run_hash),scalar(fact$producer_run_identity$sha256))&&
            identical(scalar(source_run$run_hash_scheme),scalar(fact$producer_run_identity$scheme)))
          candidates<-list(list(kind=kind,id=id,run_id=occurrence$run_id,output=occurrence$output,
            snapshots=occurrence$snapshot_id,identity=source_identity))
      }
    }
    keys<-unique(vapply(candidates,function(p)paste(p$run_id,p$output,sep='/'),character(1)))
    if(length(keys)==1L&&nrow(current)==1L&&identical(candidates[[1L]]$run_id,as.character(current$run_id))&&same(source_identity,current_identity))next
    if(length(keys)==1L){
      p<-candidates[[1L]];sid<-if(length(p$snapshots)==1L)p$snapshots else NA_character_
      node_id<-paste0('materialization:',.wb_identifier_sha256(c(kind,id,p$run_id,p$output),'provenance_materialization_occurrence'))
      node<-.wb_prov_bundle_node(node_id,'materialization',label=id,title=paste('Historical',kind,id),
        primitive_kind=kind,entity_id=id,run_id=p$run_id,snapshot_id=sid,output_name=p$output,
        content_sha256=source_identity$sha256,content_identity_scheme=source_identity$scheme,
        status='historical_basis_not_current',canonical=FALSE,superseded=TRUE)
      node$snapshot_ids<-.wb_prov_snapshot_ids_json(p$snapshots)
      run<-DBI::dbGetQuery(con,'SELECT snapshot_id,op_name,created_at FROM prov_runs WHERE run_id=? ORDER BY snapshot_id;',params=list(p$run_id))
      producer<-.wb_prov_bundle_node(paste0('run:',p$run_id),'run',label=as.character(run$op_name[[1L]]),
        title=paste0(run$op_name[[1L]],' / ',p$run_id),run_id=p$run_id,snapshot_id=sid,
        op_name=as.character(run$op_name[[1L]]),created_at=as.character(run$created_at[[1L]]),status='persisted')
      producer$snapshot_ids<-.wb_prov_snapshot_ids_json(p$snapshots)
      edge<-.wb_prov_bundle_edge(producer$id,node_id,'MATERIALIZES',label=p$output,binding=p$output,run_id=p$run_id,snapshot_id=sid)
      edge$snapshot_ids<-.wb_prov_snapshot_ids_json(p$snapshots)
      result[[i]]<-list(node=node,producer=producer,producer_edge=edge)
    }else{
      node_id<-paste0('input_binding:',.wb_identifier_sha256(c(as.character(b$snapshot_id),as.character(b$run_id),as.character(b$binding_name),kind,id),'provenance_historical_input'))
      recorded_occurrence<-if(!is.null(fact)&&identical(fact$status,'recorded'))fact$producer_occurrence else NULL
      result[[i]]<-list(node=.wb_prov_bundle_node(node_id,'input_binding',label=id,
        title=paste('Recorded',kind,'input',id),primitive_kind=kind,entity_id=id,
        run_id=recorded_occurrence$run_id %||% NA_character_,output_name=recorded_occurrence$output %||% NA_character_,
        content_sha256=source_identity$sha256 %||% NA_character_,content_identity_scheme=source_identity$scheme %||% NA_character_,
        snapshot_id=recorded_occurrence$snapshot_id %||% as.character(b$snapshot_id),
        status=if(is.null(recorded_occurrence))'source_occurrence_unknown'else'recorded_source_occurrence_unverifiable',canonical=FALSE),producer=NULL)
    }
  }
  result
}

# Record the actual current native source occurrence once, while the issued
# source identity is still current. This reads metadata, never source values.
.wb_prov_native_source_occurrences <- function(bundle, records) {
  result<-list()
  for(record in records){
    kind<-record$descriptor$kind
    if(kind %in% c('cell_vector','cell_vector_family','feature_table','obs_table','relation_family','path_2d_family','space_path_family','model_ref','graph')) {
      source<-record$descriptor$source_reference
      result[[record$name]]<-list(kind=kind,entity_id=source$reference,
        content_identity=source$content_identity,
        status=if(is.null(source$producer_occurrence))'unknown'else'recorded',
        producer_occurrence=source$producer_occurrence)
      next
    }
    if(!kind %in% c('matrix','space','space_2d'))next
    if(kind=='space_2d')kind<-'space'
    source<-record$descriptor$source_reference
    prefix<-paste0(kind,':');reference<-as.character(source$reference %||% '')
    if(!startsWith(reference,prefix))next
    id<-substring(reference,nchar(prefix)+1L);identity<-source$content_identity
    fact<-list(kind=kind,entity_id=id,content_identity=identity,status='unknown',reason='no_unique_current_source_producer')
    # Preserve an issued staged occurrence even before it has a snapshot.
    if(!is.null(source$producer_occurrence)){
      fact$producer_occurrence<-source$producer_occurrence
      fact$status<-'recorded';fact$reason<-NULL
    }
    occurrence<-source$producer_occurrence
    exact<-!is.null(occurrence$snapshot_id)
    rows<-DBI::dbGetQuery(bundle$con,paste0("SELECT b.snapshot_id,b.run_id,b.binding_name,b.content_hash,b.content_identity_scheme,",
      "r.run_hash,r.run_hash_scheme,o.content_sha256 AS output_sha,o.content_identity_scheme AS output_scheme ",
      "FROM prov_run_entity_bindings b LEFT JOIN prov_runs r ON r.snapshot_id=b.snapshot_id AND r.run_id=b.run_id ",
      "LEFT JOIN prov_run_outputs o ON o.snapshot_id=b.snapshot_id AND o.run_id=b.run_id AND o.output_name=b.binding_name ",
      "WHERE b.direction='output' AND b.entity_kind=? AND b.entity_id=? ",
      if(exact)"AND b.snapshot_id=? AND b.run_id=? AND b.binding_name=? "else"", "LIMIT 2;"),
      params=if(exact)c(list(kind,id),unname(occurrence[c('snapshot_id','run_id','output')]))else list(kind,id))
    if((is.null(occurrence)||exact)&&nrow(rows)==1L&&!is.na(rows$run_hash[[1L]])&&
        identical(rows$content_hash[[1L]],identity$sha256)&&identical(rows$content_identity_scheme[[1L]],identity$scheme)&&
        identical(rows$output_sha[[1L]],identity$sha256)&&identical(rows$output_scheme[[1L]],identity$scheme)){
      fact$status<-'recorded';fact$reason<-NULL
      fact$producer_occurrence<-list(snapshot_id=rows$snapshot_id[[1L]],run_id=rows$run_id[[1L]],output=rows$binding_name[[1L]])
      fact$producer_run_identity<-list(scheme=rows$run_hash_scheme[[1L]],sha256=rows$run_hash[[1L]])
    }
    result[[record$name]]<-fact
  }
  result
}
