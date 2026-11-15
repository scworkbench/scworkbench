# Actual installed JASPAR, public committed-bundle imports. No remote resources.
test_jaspar_query_contract <- function(result_dir = tempdir()) {
  dir.create(result_dir,recursive=TRUE,showWarnings=FALSE)
  root<-tempfile('jaspar_query_',tmpdir=result_dir);b<-wb_init_bundle(root)
  on.exit(try(wb_close_bundle(b),silent=TRUE),add=TRUE)
  wb_define_cells(b,c('c1','c2'));wb_attach_matrix(b,'counts',Matrix::Matrix(matrix(1:4,2,dimnames=list(c('g1','g2'),c('c1','c2'))),sparse=TRUE))
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b);b<-wb_open_bundle(root)
  reject<-function(expr,pattern=NULL){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,'error'));if(!is.null(pattern))stopifnot(grepl(pattern,conditionMessage(e)));invisible(e)}
  snap<-function()list(libs=wb_motif_libraries(b),motifs=wb_motifs(b),arts=wb_art_list(b),heads=wb_prov_list_heads(b),runs=DBI::dbGetQuery(b$con,'SELECT * FROM prov_runs ORDER BY snapshot_id,run_id;'))
  baseline<-snap()
  for(args in list(list(),list(species=character()),list(species=NA_character_),list(species=c('10090','10090')),list(species='10090',all_versions=c(TRUE,FALSE)),list(tax_group='vertebrates',collection=c('CORE','FAM')),list(tax_group="vertebrates'"),list(species='10090',key_namespace='bad::key'),list(species='10090',motif_ids=character()),list(tax_group='not_a_taxonomic_group'),list(species='999999999',tax_group='vertebrates'),list(species='10090',collection='INVALID'),list(tax_group='vertebrates',motif_ids='absent'))){suppressWarnings(reject(do.call(wb_motif_library_import_jaspar,c(list(bundle=b,motif_library='invalid'),args))));stopifnot(identical(baseline,snap()))}
  direct<-function(...)TFBSTools::getMatrixSet(JASPAR2020::JASPAR2020,list(...))
  mouse<-direct(species='10090',collection='CORE',all_versions=FALSE)
  verts<-direct(tax_group='vertebrates',collection='CORE',all_versions=FALSE)
  stopifnot(length(mouse)==107L,length(verts)==746L)
  compare<-function(lib,expected,namespace=NULL){tbl<-wb_motifs(b,lib);keys<-paste(vapply(expected,TFBSTools::ID,''),vapply(expected,TFBSTools::name,''),sep='_');if(!is.null(namespace))keys<-paste(namespace,keys,sep='::');stopifnot(setequal(tbl$motif_key,keys),setequal(tbl$motif_id,vapply(expected,TFBSTools::ID,'')))
    for(i in seq_along(expected)){m<-expected[[i]];row<-tbl[match(keys[i],tbl$motif_key),];stopifnot(identical(row$motif_id,TFBSTools::ID(m)),identical(row$motif_name,TFBSTools::name(m)),identical(row$payload_json,as.character(scworkbench:::.wb_motif_payload_to_json(m))));decoded<-scworkbench:::.wb_motif_from_payload_json(row$payload_json);stopifnot(isTRUE(all.equal(decoded@profileMatrix,m@profileMatrix,tolerance=0)),identical(jsonlite::fromJSON(row$metadata_json)$tags,jsonlite::fromJSON(jsonlite::toJSON(list(tags=as.list(m@tags)),auto_unbox=TRUE,null='null'))$tags))};invisible(tbl)}
  started<-Sys.time();wb_motif_library_import_jaspar(b,'mouse',species='10090',organism='Mus musculus',genome_build='mm10');old<-compare('mouse',mouse)
  cat('QUERY_STAGE MOUSE_EXACT\n');flush.console();old_lib<-wb_motif_libraries(b);old_runs<-DBI::dbGetQuery(b$con,'SELECT * FROM prov_runs ORDER BY snapshot_id,run_id;')
  snap_source<-function()scworkbench:::.wb_operation_pack_v3_motif_library(b,list(library_parameter='library'),list(library='mouse'))
  cat('QUERY_STAGE SNAPSHOT\n');flush.console();original_source<-snap_source();original<-snap()
  # An overlapping unnamespaced import must never silently move prior motifs.
  reject(wb_motif_library_import_jaspar(b,'collision',tax_group='vertebrates'),'already owned by another library');stopifnot(identical(original,snap()))
  cat('QUERY_STAGE COLLISION_REJECTED\n');flush.console();# Fault after some motif rows have been written proves actual transaction rollback.
  DBI::dbExecute(b$con,"CREATE TEMP TRIGGER jaspar_fail BEFORE INSERT ON motifs WHEN NEW.motif_library='vertebrates' AND (SELECT COUNT(*) FROM motifs WHERE motif_library='vertebrates')=10 BEGIN SELECT RAISE(ABORT,'JASPAR_PARTIAL_FAILURE'); END;")
  reject(wb_motif_library_import_jaspar(b,'vertebrates',tax_group='vertebrates',key_namespace='vertebrates'),'JASPAR_PARTIAL_FAILURE');DBI::dbExecute(b$con,'DROP TRIGGER jaspar_fail;');stopifnot(identical(original,snap()))
  cat('QUERY_STAGE POSITIVE_746\n');flush.console();wb_motif_library_import_jaspar(b,'vertebrates',tax_group='vertebrates',all_versions=FALSE,key_namespace='vertebrates',organism='Mus musculus',genome_build='mm10')
  cat('QUERY_STAGE COMPARE_746\n');flush.console();full<-compare('vertebrates',verts,'vertebrates');stopifnot(identical(old,wb_motifs(b,'mouse')),identical(original_source,snap_source()),identical(old_lib,wb_motif_libraries(b)[wb_motif_libraries(b)$motif_library=='mouse',,drop=FALSE]))
  runs<-DBI::dbGetQuery(b$con,'SELECT * FROM prov_runs ORDER BY snapshot_id,run_id;');prior<-runs[runs$run_id%in%old_runs$run_id,];rownames(prior)<-NULL;stopifnot(identical(old_runs,prior))
  critical<-c('EBF1','PAX5','MYC','MAX');stopifnot(all(critical%in%full$motif_name),any(grepl('^E2F',full$motif_name)))
  cat('QUERY_STAGE MANIFEST\n');flush.console();manifest<-wb_art_list(b); manifests<-lapply(manifest$artifact_id,function(id)wb_art_load(b,id));queries<-Filter(function(x)identical(x$table_type,'motif_library_import_manifest'),manifests);stopifnot(length(queries)==2L)
  full_query<-Filter(function(x)x$table$motif_library=='vertebrates',queries)[[1]];q<-jsonlite::fromJSON(full_query$table$query_json);stopifnot(is.null(q$options$species),q$options$tax_group=='vertebrates',identical(q$options$all_versions,FALSE),q$key_namespace=='vertebrates',q$jaspar_package_version==as.character(packageVersion('JASPAR2020')))
  for(id in manifest$artifact_id)stopifnot(wb_entity_certificate(b,'artifact',id)$identity$verification_status=='content_verified')
  # Combined species/taxonomic filters use the native intersection, including all versions.
  cat('QUERY_STAGE ALL_VERSIONS\n');flush.console();all_mouse<-direct(species='10090',tax_group='vertebrates',collection='CORE',all_versions=TRUE)
  wb_motif_library_import_jaspar(b,'mouse_all_versions',species='10090',tax_group='vertebrates',all_versions=TRUE,key_namespace='mouse_all_versions');compare('mouse_all_versions',all_mouse,'mouse_all_versions');stopifnot(length(all_mouse)>length(mouse))
  reject(wb_motif_library_import_jaspar(b,'multi_species',species=c('10090','9606'),tax_group='vertebrates',key_namespace='multi_species'),'must be one')
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b);moved<-paste0(root,'_relocated');stopifnot(file.rename(root,moved));b<-wb_open_bundle(moved,read_only=TRUE);stopifnot(identical(old,wb_motifs(b,'mouse')),identical(full,wb_motifs(b,'vertebrates')),identical(original_source,snap_source()))
  reject(wb_motif_library_import_jaspar(b,'readonly',tax_group='vertebrates',key_namespace='readonly'))
  report<-list(status='PASS',root=moved,source_versions=list(JASPAR2020=as.character(packageVersion('JASPAR2020')),TFBSTools=as.character(packageVersion('TFBSTools'))),mouse_motifs=length(mouse),vertebrate_motifs=length(verts),all_versions_mouse_motifs=length(all_mouse),exact_PFM_ID_tags=TRUE,same_bundle_libraries_and_prior_source_unchanged=TRUE,partial_failure_rollback_retry=TRUE,query_retained_content_verified=TRUE,relocated_readonly=TRUE,seconds=as.numeric(difftime(Sys.time(),started,units='secs')))
  jsonlite::write_json(report,file.path(result_dir,'JASPAR_PUBLIC.json'),pretty=TRUE,auto_unbox=TRUE);cat('JASPAR_PUBLIC_QUERY_CONTRACT_PASS\n');invisible(report)
}
