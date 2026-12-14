test_current_independent_reference_family_contract <- function(){
 root<-normalizePath(Sys.getenv('SCWORKBENCH_SOURCE_ROOT',unset='.'));lib<-tempfile();dir.create(lib)
 log<-tempfile();stopifnot(system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',lib),file.path(root,'tests/fixtures/current-reference-family')),stdout=log,stderr=log)==0L)
 wb_operation_pack_load('scwbReferenceFamilyTest',lib.loc=lib)
 b<-wb_init_bundle(tempfile('reference-family-'));wb_define_cells(b,c('h3','h1','h2','q2','q1'))
 current<-wb_session_new();on.exit({try(wb_session_discard(current),silent=TRUE);try(wb_close_bundle(b),silent=TRUE)})
 for(compact in c(FALSE,TRUE)){
  h<-if(compact)wb_prim_cell_vector_family('v',c('h3','h1','h2'),matrix(c(3,1,2),1),row_order='key_major')else wb_prim_cell_vector_family(rep('v',3),c('h3','h1','h2'),c(3,1,2))
  q<-wb_prim_cell_vector_family('v',c('q2','q1'),matrix(c(8,9),1),row_order='key_major')
  args<-list(reference=h,query=q,cell_ids=c('q2','q1'),min_cells=1L)
  r<-wb_session_run_op(current,b,'referencefamilytest::emit',inputs=args);current<-r$session
  stopifnot(r$run$outputs$summary$table$n_reference==3L,r$run$outputs$summary$table$n_query==2L,r$run$outputs$summary$table$total==6)
  # Verify the existing integrity owner is invoked once for alias ports in
  # one final pass, rather than once per key/chunk/alias/output.
  request<-list();attr(request,'current_operation')<-list(inputs=list(
    list(name='a',kind='cell_vector_family',participation='reference'),
    list(name='b',kind='cell_vector_family',participation='reference')))
  attr(request,'registry_inputs')<-list(a=r$run$outputs$copy,b=r$run$outputs$copy)
  counter<-new.env();counter$n<-0L
  tracer<-substitute(if(isTRUE(verify))assign('n',get('n',envir=ENV)+1L,envir=ENV),list(ENV=counter))
  trace('.wb_family_payload_file',tracer=tracer,where=asNamespace('scworkbench'),print=FALSE)
  guard_started<-proc.time()[['elapsed']]
  facts<-tryCatch(.wb_family_reference_sources_current(wb_session_view(current),request),finally=untrace('.wb_family_payload_file',where=asNamespace('scworkbench')))
  guard_seconds<-proc.time()[['elapsed']]-guard_started
  stopifnot(counter$n==1L,facts$verified_sources==1L,facts$verified_bytes>0)
  target<-Sys.getenv('SCWB_REFERENCE_GUARD_PROFILE')
  if(nzchar(target)){
   old<-if(file.exists(target))jsonlite::read_json(target)else list()
   old[[length(old)+1L]]<-list(source_carrier=if(compact)'compact'else'long',alias_ports=2L,distinct_backed_sources=facts$verified_sources,actual_verify_calls=counter$n,verified_bytes=facts$verified_bytes,seconds_with_trace=guard_seconds)
   jsonlite::write_json(old,target,pretty=TRUE,auto_unbox=TRUE)
  }
  args$reference<-wb_ref_run(r$run$run_id,'copy')
  good<-wb_session_run_op(current,b,'referencefamilytest::inspect',inputs=args);current<-good$session
  stopifnot(good$run$outputs$summary$table$total==6)
  bad<-wb_operation_pack_sdk_run(b,'referencefamilytest::selected',args,session=current)
  stopifnot(!bad$ok,bad$unchanged,bad$staging_unchanged)
  foreign<-wb_operation_pack_sdk_run(b,'referencefamilytest::foreign',args,session=current)
  stopifnot(!foreign$ok,foreign$unchanged,foreign$staging_unchanged)
  selected_args<-args;selected_args$reference<-wb_prim_cell_vector_family('v',c('h3','h1','h2','q2','q1'),matrix(as.double(1:5),1),row_order='key_major')
  selected<-wb_session_run_op(current,b,'referencefamilytest::selected_view',inputs=selected_args);current<-selected$session
  stopifnot(selected$run$outputs$summary$table$n_reference==2,selected$run$outputs$summary$table$total==9)
  bad<-wb_operation_pack_sdk_run(b,'referencefamilytest::inspect',args,session=current,fault='after_first_terminal')
  stopifnot(!bad$ok,bad$unchanged,bad$staging_unchanged)
 }
 kept<-wb_session_promote_current(b,current,outputs=list(wb_ref_run(r$run$run_id,'copy')))
 id<-kept$promoted$artifact_id[kept$promoted$output=='copy'];stopifnot(length(id)==1L)
 invisible(wb_session_discard(current));current<-wb_session_new();stopifnot(wb_finalize_recipient_bundle(b)$ready)
 path<-b$dir;wb_close_bundle(b);moved<-paste0(path,'-moved');stopifnot(file.rename(path,moved))
 b<-wb_open_bundle(moved,read_only=TRUE);stopifnot(sum(wb_primitive_to_table(wb_art_load(b,id))$value)==6);wb_close_bundle(b)
 b<-wb_open_bundle(moved);args$reference<-wb_ref_artifact(id,'copy')
 good<-wb_session_run_op(current,b,'referencefamilytest::inspect',inputs=args);current<-good$session
 stopifnot(good$run$outputs$summary$table$total==6)
 TRUE
}
