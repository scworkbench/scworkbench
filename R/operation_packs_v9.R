# ABI9 changes declared logical matrix feature selection only. Existing routes
# keep their own schemas/identities and share the same registry/executor owners.
.wb_operation_pack_v9_schema <- function(kind=c('manifest','request','receipt')) {
  kind<-match.arg(kind)
  name<-if(kind=='manifest')'operation-pack-v9.schema.json' else paste0('operation-pack-transition-',kind,'-v9.schema.json')
  path<-system.file('protocol',name,package='scworkbench')
  if(!nzchar(path))path<-file.path('inst','protocol',name)
  .wb_operation_pack_v2_read_schema(normalizePath(path,mustWork=TRUE))
}
.wb_operation_pack_v9_schema_assert <- function(value,kind,code='OPERATION_PACK_MANIFEST_SCHEMA_INVALID') {
  result<-.wb_json_schema_validate_2020(value,.wb_operation_pack_v9_schema(kind))
  if(!isTRUE(result$ok)).wb_operation_pack_v3_error(code,paste0('ABI9 ',kind,' failed at ',result$path,': ',result$message),'outer_schema')
  invisible(TRUE)
}
.wb_operation_pack_v9_native_normalize <- function(manifest,package=NULL,package_description=NULL) {
  schema<-.wb_operation_pack_v9_schema('manifest');schema$required<-setdiff(schema$required,'operation_abis')
  schema$properties$operations$items<-list(`$ref`='#/$defs/operation')
  result<-.wb_json_schema_validate_2020(manifest,schema)
  .wb_operation_pack_assert(isTRUE(result$ok),'OPERATION_PACK_MANIFEST_SCHEMA_INVALID',paste0('Native9 failed at ',result$path,': ',result$message))
  .wb_operation_pack_assert(utils::compareVersion(manifest$compatibility$scworkbench$minimum,'0.1.5')>=0L,
    'OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE','Native9 requires core0.1.5.')
  for(op in manifest$operations)for(input in op$inputs){
    key<-input$feature_selection_parameter;p<-op$params_schema$properties[[key]]
    .wb_operation_pack_assert(identical(p$type,'array') && identical(p$items$type,'string') &&
      (p$minItems %||% 0)>=1 && isTRUE(p$uniqueItems) && key%in%unlist(op$params_schema$required),
      'OPERATION_PACK_MANIFEST_SEMANTICS_INVALID','Feature selection must name a required nonempty unique string-array parameter.')
  }
  old<-manifest;old$schema_version<-'scworkbench.operation_pack.v5';old$pack_abi_version<-'5'
  old$compatibility$pack_abi<-list(minimum='5',maximum='5')
  old$operations<-lapply(old$operations,function(op){op$inputs<-lapply(op$inputs,function(x){x$feature_selection_parameter<-NULL;x});op})
  .wb_operation_pack_v5_normalize(old,package,package_description)
  manifest
}
.wb_operation_pack_v9_normalizer <- function(abi) {
  if(abi=='9').wb_operation_pack_v9_native_normalize else .wb_operation_pack_v8_normalizer(abi)
}
.wb_operation_pack_v9_normalize <- function(manifest,package=NULL,package_description=NULL) {
  .wb_operation_pack_v9_schema_assert(manifest,'manifest')
  names<-vapply(manifest$operations,`[[`,character(1),'qualified_name')
  .wb_operation_pack_assert(!anyDuplicated(names) && !anyDuplicated(names(manifest$operation_abis)) &&
    setequal(names,names(manifest$operation_abis)),'OPERATION_PACK_MANIFEST_SEMANTICS_INVALID','operation_abis must name every operation exactly once.')
  .wb_operation_pack_assert(utils::compareVersion(manifest$compatibility$scworkbench$minimum,'0.1.5')>=0L,
    'OPERATION_PACK_SCWORKBENCH_INCOMPATIBLE','Owning9 requires core0.1.5.')
  for(abi in unique(unlist(manifest$operation_abis,use.names=FALSE)))
    .wb_operation_pack_v9_normalizer(abi)(.wb_operation_pack_v6_project(manifest,abi),package,package_description)
  manifest
}
.wb_operation_pack_v9_native_identity <- function(manifest,source_sha256,pack_content_identity) {
  value<-.wb_operation_pack_v5_identity(manifest,source_sha256,pack_content_identity)
  defs<-setNames(lapply(manifest$operations,function(op).wb_operation_pack_v2_id('scworkbench.operation_pack.definition.v9',op)),
    vapply(manifest$operations,`[[`,character(1),'qualified_name'))
  defs<-defs[order(names(defs),method='radix')]
  value$pack_abi_version<-'9';value$operation_definition_identities<-defs;value$operation_definition_sha256<-lapply(defs,`[[`,'sha256')
  value$manifest_identity<-.wb_operation_pack_v2_id('scworkbench.operation_pack.manifest.v9',manifest)
  value$manifest_sha256<-value$manifest_identity$sha256
  value$pack_identity<-.wb_operation_pack_v2_id('scworkbench.operation_pack.pack.v9',list(manifest_identity=value$manifest_identity,
    distribution_identity=pack_content_identity,operation_definition_identities=defs))
  value$pack_sha256<-value$pack_identity$sha256;value
}
.wb_operation_pack_v9_identity_function <- function(abi) {
  if(abi=='9').wb_operation_pack_v9_native_identity else .wb_operation_pack_v8_identity_function(abi)
}
.wb_operation_pack_v9_identity <- function(manifest,source_sha256,pack_content_identity) {
  routes<-sort(unique(unlist(manifest$operation_abis,use.names=FALSE)),method='radix')
  ids<-setNames(lapply(routes,function(abi).wb_operation_pack_v9_identity_function(abi)(
    .wb_operation_pack_v6_project(manifest,abi),source_sha256,pack_content_identity)),routes)
  value<-.wb_operation_pack_v9_native_identity(manifest,source_sha256,pack_content_identity)
  defs<-setNames(lapply(manifest$operations,function(op)ids[[manifest$operation_abis[[op$qualified_name]]]]$
    operation_definition_identities[[op$qualified_name]]),vapply(manifest$operations,`[[`,character(1),'qualified_name'))
  value$operation_definition_identities<-defs[order(names(defs),method='radix')]
  value$operation_definition_sha256<-lapply(value$operation_definition_identities,`[[`,'sha256')
  value$operation_abis<-manifest$operation_abis;value$route_identities<-ids
  value$pack_identity<-.wb_operation_pack_v2_id('scworkbench.operation_pack.container.v9',list(manifest_identity=value$manifest_identity,
    distribution_identity=pack_content_identity,operation_abis=manifest$operation_abis,route_pack_identities=lapply(ids,`[[`,'pack_identity')))
  value$pack_sha256<-value$pack_identity$sha256;value
}
.wb_operation_pack_v9_catalog_definition <- function(op,manifest) {
  if(manifest$operation_abis[[op$qualified_name]]!='9')return(.wb_operation_pack_v8_catalog_definition(op,manifest))
  value<-.wb_operation_pack_v5_catalog_definition(op);value$pack_abi_version<-'9';value
}
