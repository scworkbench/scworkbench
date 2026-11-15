test_existing_matrix_genome_binding_contract <- function(bundle_dir = NULL) {
  root <- tempfile('existing_genome_');b <- wb_init_bundle(root)
  on.exit(try(wb_close_bundle(b), silent = TRUE), add = TRUE)
  cells <- c('c1','c2','c3');ids <- c('chr1-100-200','chr1-150-250')
  wb_define_cells(b,cells)
  counts <- Matrix::Matrix(matrix(c(1,0,3,2),2,dimnames=list(ids,c('c3','c1'))),sparse=TRUE)
  baseline <- Matrix::Matrix(matrix(1:3,1,dimnames=list('gene_A',cells)),sparse=TRUE)
  wb_attach_matrix(b,'existing_counts',counts,feature_type='peak')
  wb_attach_matrix(b,'baseline',baseline,feature_type='gene')
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b);b<-wb_open_bundle(root)
  reject <- function(expr, pattern=NULL) {
    err<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(err,'error'))
    if(!is.null(pattern))stopifnot(grepl(pattern,conditionMessage(err)))
    invisible(err)
  }
  spec<-list(organism='Mus musculus',genome_build='mm10',genome_provider='BSgenome.Mmusculus.UCSC.mm10',
    feature_type='peak',layer='counts',feature_intervals=data.frame(feature_id=rev(ids),chr='chr1',start=c(150L,100L),end=c(250L,200L)),coordinate_system='1-based-closed')
  snap <- function() list(matrices=wb_matrices(b),features=wb_features(b,'existing_counts'),
    fragments=wb_matrix_fragments(b,'existing_counts'),heads=wb_prov_list_heads(b),
    files=list.files(file.path(root,'mat')),artifacts=wb_art_list(b),source=wb_prov_source_identity(b,'existing_counts'))
  before<-snap();cert<-wb_entity_certificate(b,'matrix','existing_counts')
  old_runs<-DBI::dbGetQuery(b$con,'SELECT * FROM prov_runs ORDER BY snapshot_id,run_id;')
  old_outputs<-DBI::dbGetQuery(b$con,'SELECT * FROM prov_run_outputs ORDER BY snapshot_id,run_id,output_name;')
  rowids<-DBI::dbGetQuery(b$con,'SELECT rowid,feature_id FROM features WHERE matrix_id=? ORDER BY rowid;',params=list('existing_counts'))
  stopifnot(wb_attach_validate(b,matrices=list(existing_counts=spec))$valid,
    wb_attach_apply(b,matrices=list(existing_counts=spec),validate_only=TRUE)$validated,
    identical(before,snap()))
  reject(wb_attach_apply(b,matrices=list(existing_counts=spec),cell_ids='c3',validate_only=TRUE),'entire matrix cell axis')
  reject(wb_attach_apply(b,matrices=list(existing_counts=spec),apply_mode='best_effort'),'atomic')
  reject(wb_attach_apply(b,matrices=list(absent=spec),validate_only=TRUE),'existing current matrix')
  bad<-spec;bad$feature_intervals<-bad$feature_intervals[1,];reject(wb_attach_apply(b,matrices=list(existing_counts=bad),validate_only=TRUE),'exact matrix feature axis')
  bad<-spec;bad$feature_intervals$feature_id[1]<-'foreign';reject(wb_attach_apply(b,matrices=list(existing_counts=bad),validate_only=TRUE),'exact matrix feature axis')
  bad<-spec;bad$feature_intervals$start[1]<-NA_integer_;reject(wb_attach_apply(b,matrices=list(existing_counts=bad),validate_only=TRUE))
  bad<-spec;bad$description<-'change';reject(wb_attach_apply(b,matrices=list(existing_counts=bad),validate_only=TRUE),'description')
  reject(wb_matrix_set_genome(b,'existing_counts','mouse','mm10'),'cannot write directly')
  # A real failure occurs after metadata updates, while the next count payload
  # attempts to register overlapping cells. Owner rollback must restore both.
  reject(wb_attach_apply(b,matrices=list(existing_counts=spec,baseline=baseline)),'rolled back')
  stopifnot(identical(before,snap()))
  # Count payload tampering is detected before metadata publication.
  payload<-list.files(file.path(root,before$fragments$path[1]),recursive=TRUE,full.names=TRUE)
  payload<-payload[!file.info(payload)$isdir][1];bytes<-readBin(payload,'raw',n=file.info(payload)$size)
  con<-file(payload,'ab');writeBin(as.raw(0),con);close(con)
  reject(wb_attach_apply(b,matrices=list(existing_counts=spec)),'content-verified existing count producer')
  writeBin(bytes,payload);stopifnot(identical(before,snap()))
  # A corrupted feature registry cannot establish a new count axis.
  DBI::dbExecute(b$con,'UPDATE features SET feature_id=? WHERE matrix_id=? AND feature_id=?;',params=list('foreign','existing_counts',ids[1]))
  altered<-spec;altered$feature_intervals$feature_id[altered$feature_intervals$feature_id==ids[1]]<-'foreign'
  reject(wb_attach_apply(b,matrices=list(existing_counts=altered)),'authenticated fragment axis')
  DBI::dbExecute(b$con,'UPDATE features SET feature_id=? WHERE matrix_id=? AND feature_id=?;',params=list(ids[1],'existing_counts','foreign'))
  stopifnot(identical(before,snap()))
  DBI::dbExecute(b$con,'UPDATE matrices SET n_features=1 WHERE matrix_id=?;',params=list('existing_counts'))
  reject(wb_attach_apply(b,matrices=list(existing_counts=spec)),'feature cardinality')
  DBI::dbExecute(b$con,'UPDATE matrices SET n_features=2 WHERE matrix_id=?;',params=list('existing_counts'))
  stopifnot(identical(before,snap()))
  DBI::dbExecute(b$con,"CREATE TEMP TRIGGER genome_binding_fail BEFORE INSERT ON prov_runs BEGIN SELECT RAISE(ABORT,'GENOME_BINDING_ROLLBACK_TEST'); END;")
  tryCatch(reject(wb_attach_apply(b,matrices=list(existing_counts=spec)),'GENOME_BINDING_ROLLBACK_TEST'),
    finally=DBI::dbExecute(b$con,'DROP TRIGGER genome_binding_fail;'))
  stopifnot(identical(before,snap()))
  minimal<-spec;minimal$layer<-NULL;minimal$feature_type<-NULL
  result<-wb_attach_apply(b,matrices=list(existing_counts=minimal),source='owned existing-count genome declaration')
  stopifnot(result$matrices$existing_counts$metadata_only)
  aftercert<-wb_entity_certificate(b,'matrix','existing_counts')
  stopifnot(identical(cert$producer,aftercert$producer),identical(cert$identity,aftercert$identity),
    identical(before$fragments,wb_matrix_fragments(b,'existing_counts')),
    identical(before$files,list.files(file.path(root,'mat'))),
    identical(before$source,wb_prov_source_identity(b,'existing_counts')),
    identical(rowids,DBI::dbGetQuery(b$con,'SELECT rowid,feature_id FROM features WHERE matrix_id=? ORDER BY rowid;',params=list('existing_counts'))))
  rows<-wb_matrices(b);row<-rows[rows$matrix_id=='existing_counts',]
  stopifnot(row$genome_build=='mm10',row$organism=='Mus musculus',row$genome_provider=='BSgenome.Mmusculus.UCSC.mm10')
  peaks<-wb_features(b,'existing_counts');stopifnot(identical(peaks$feature_id,ids),identical(peaks$start,c(100L,150L)),identical(peaks$end,c(200L,250L)))
  stopifnot(identical(as.matrix(wb_matrix_read_features(b,'existing_counts',ids,colnames(counts))),as.matrix(counts)),all(is.na(wb_matrix_read_features(b,'existing_counts',ids,'c2',missing='NA'))))
  new_runs<-DBI::dbGetQuery(b$con,'SELECT * FROM prov_runs ORDER BY snapshot_id,run_id;')
  old<-new_runs[new_runs$run_id%in%old_runs$run_id,];rownames(old)<-NULL;stopifnot(identical(old_runs,old))
  new_outputs<-DBI::dbGetQuery(b$con,'SELECT * FROM prov_run_outputs ORDER BY snapshot_id,run_id,output_name;')
  old<-new_outputs[new_outputs$run_id%in%old_runs$run_id,];rownames(old)<-NULL;stopifnot(identical(old_outputs,old))
  added<-new_runs[!new_runs$run_id%in%old_runs$run_id,];stopifnot(nrow(added)==1)
  details<-wb_prov_run_details(b,added$run_id)
  stopifnot(grepl('matrix_genome_sources',added$inputs_json),grepl(cert$identity$content_sha256,added$inputs_json,fixed=TRUE),
    any(details$entity_bindings$entity_kind=='matrix' & details$entity_bindings$entity_id=='existing_counts' & details$entity_bindings$direction=='input'),
    !any(details$entity_bindings$entity_kind=='matrix' & details$entity_bindings$direction=='output'))
  declaration_row<-details$outputs[details$outputs$output_name=='genome_declarations',]
  stopifnot(nrow(declaration_row)==1L,!is.na(declaration_row$artifact_id))
  declaration<-wb_art_load(b,declaration_row$artifact_id,'obs_table')
  stopifnot(identical(declaration$table$feature_id,spec$feature_intervals$feature_id),
    all(declaration$table$coordinate_system=='1-based-closed'),
    identical(wb_entity_certificate(b,'artifact',declaration_row$artifact_id)$identity$verification_status,'content_verified'))
  bad<-spec;bad$genome_build<-'hg38';reject(wb_attach_apply(b,matrices=list(existing_counts=bad)),'cannot replace existing genome_build')
  bad<-spec;bad$feature_intervals$start[1]<-151L;reject(wb_attach_apply(b,matrices=list(existing_counts=bad)),'cannot replace existing feature coordinates')
  # Identical declarations record another annotation event, never a producer.
  wb_attach_apply(b,matrices=list(existing_counts=spec))
  stopifnot(identical(cert$producer,wb_entity_certificate(b,'matrix','existing_counts')$producer))
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  wb_close_bundle(b);moved<-paste0(root,'_relocated');stopifnot(file.rename(root,moved));b<-wb_open_bundle(moved,read_only=TRUE)
  stopifnot(identical(peaks,wb_features(b,'existing_counts')),identical(cert$producer,wb_entity_certificate(b,'matrix','existing_counts')$producer),
    identical(as.matrix(wb_matrix_read_features(b,'existing_counts',ids,colnames(counts))),as.matrix(counts)))
  reject(wb_attach_apply(b,matrices=list(existing_counts=spec)))
  TRUE
}
