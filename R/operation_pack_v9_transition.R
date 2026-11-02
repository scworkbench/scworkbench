# The new envelope binds a declared feature axis once. Numerical delivery,
# completion, source guards, output sealing and publication remain native5 owners.
.wb_operation_pack_v9_selected_features <- function(value) {
  valid<-if(is.character(value) && !is.object(value) && is.null(names(value))) TRUE else
    is.list(value) && is.null(names(value)) && all(vapply(value,function(x)
      is.character(x) && !is.object(x) && length(x)==1L && is.null(names(x)),logical(1)))
  ids<-if(valid)unlist(value,use.names=FALSE)else NULL
  if(!valid || !length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids))
    .wb_operation_pack_v3_error('PRIMITIVE_SELECTION_INVALID','Declared feature selection must be a nonempty ordered unique string array.','resolution')
  ids
}
.wb_operation_pack_v9_input_contracts <- function(request,operation,inputs,bundle) {
  contracts<-.wb_operation_pack_v5_input_contracts(request,operation,inputs,bundle)
  declarations<-attr(operation,'primitive_contract',exact=TRUE)$inputs
  lapply(contracts,function(x){
    declaration<-Filter(function(d)identical(d$name,x$name),declarations)[[1L]]
    x$feature_selection<-list(parameter=declaration$feature_selection_parameter);x
  })
}
.wb_operation_pack_v9_selection_assert <- function(request,code='PYBENCH_CAPABILITY_MISMATCH') {
  fail<-function(message).wb_operation_pack_v3_error(code,message,'feature_selection')
  if(length(request$input_contracts)!=length(request$inputs) ||
      any(vapply(request$input_contracts,function(x)!identical(x$kind,'matrix'),logical(1))))fail('Native9 input closure must contain only matrices.')
  for(contract in request$input_contracts){
    records<-Filter(function(x)identical(x$name,contract$name),request$inputs)
    if(length(records)!=1L || !identical(records[[1L]]$descriptor$kind,'matrix'))fail('Selection does not identify exactly one matrix input.')
    descriptor<-records[[1L]]$descriptor
    key<-contract$feature_selection$parameter
    if(!is.character(key) || length(key)!=1L || is.na(key) || !nzchar(key))fail('Feature selection parameter is missing.')
    selected<-tryCatch(.wb_operation_pack_v9_selected_features(request$params[[key]]),error=function(e)NULL)
    if(is.null(selected) || length(selected)!=contract$feature_count ||
        !identical(.wb_operation_pack_v2_identity_plain('scworkbench.feature_order.v1',selected),contract$feature_order_identity) ||
        !identical(descriptor$feature_order_identity,contract$feature_order_identity) ||
        !identical(descriptor$cell_order_identity,contract$cell_order_identity) ||
        !identical(as.integer(unlist(descriptor$dimensions)),as.integer(c(contract$feature_count,contract$cell_count))))
      fail('Declared feature parameter differs from the bound matrix selection.')
  }
  for(output in request$outputs){
    grant<-output$descriptor$logical_matrix_grant
    if(is.null(grant))fail('Native9 outputs require logical matrix grants.')
    sources<-Filter(function(x)identical(x$name,grant$source_input),request$input_contracts)
    if(length(sources)!=1L)fail('Matrix output does not identify its bound source selection.')
    source<-sources[[1L]]
    if(!identical(grant$feature_order_identity,source$feature_order_identity) ||
        !identical(grant$cell_order_identity,source$cell_order_identity) ||
        !identical(as.integer(unlist(grant$dimensions)),as.integer(c(source$feature_count,source$cell_count))))
      fail('Matrix output axes differ from the declared source subset.')
  }
  invisible(TRUE)
}
.wb_operation_pack_v9_request <- function(bundle,registration,operation,inputs,params,transition_id,session_id,run_id,generation,preflight,stage_root,effective_cells=NULL,source_refs=list()) {
  request<-.wb_operation_pack_v5_request(bundle,registration,operation,inputs,params,transition_id,session_id,run_id,generation,preflight,stage_root,effective_cells,source_refs)
  request$input_contracts<-.wb_operation_pack_v9_input_contracts(request,operation,inputs,bundle)
  cap<-request$execution_capability
  cap$input_contracts_identity<-.wb_operation_pack_v2_identity_plain('scworkbench.operation_pack.input_contracts.v5',request$input_contracts)
  cap$capability_identity<-NULL
  cap$capability_identity<-.wb_operation_pack_v2_identity_scoped('scworkbench.operation_pack.capability.v5','capability excluding capability_identity',cap)
  request$execution_capability<-cap;request$schema<-'scworkbench.operation_pack.transition_request.v9';request$pack_abi_version<-'9'
  request$request_identity<-NULL
  request$request_identity<-.wb_operation_pack_v2_identity_scoped('scworkbench.operation_pack.transition_request.v9','request excluding request_identity',request)
  request
}
.wb_operation_pack_v9_request_audit <- function(request,registration,operation,bundle,inputs,params) {
  .wb_operation_pack_v3_request_audit(request,registration,operation,bundle,inputs,params)
  expected<-.wb_operation_pack_v9_input_contracts(request,operation,inputs,bundle)
  if(!identical(expected,request$input_contracts)).wb_operation_pack_v3_error('PYBENCH_CAPABILITY_MISMATCH','Declared selected inputs differ from the issued contracts.','staging')
  .wb_operation_pack_v5_contract_assert(request,values=attr(request,'operation_pack_v3_provenance_read_values') %||% list())
  .wb_operation_pack_v9_selection_assert(request)
}
.wb_operation_pack_v9_receipt <- function(request,registration,operation,writes,preflight,inputs,...) {
  receipt<-.wb_operation_pack_v5_receipt(request,registration,operation,writes,preflight,inputs,...)
  receipt$schema<-'scworkbench.operation_pack.transition_receipt.v9';receipt$pack_abi_version<-'9';receipt$receipt_identity<-NULL
  receipt$receipt_identity<-.wb_operation_pack_v2_identity_scoped('scworkbench.operation_pack.transition_receipt.v9','receipt excluding receipt_identity',receipt)
  receipt
}
.wb_operation_pack_v9_receipt_audit <- function(receipt,request,registration,operation,preflight) {
  .wb_operation_pack_v5_receipt_audit(receipt,request,registration,operation,preflight)
  .wb_operation_pack_v9_selection_assert(request,'PYBENCH_RECEIPT_MISMATCH')
}
.wb_operation_pack_v9_record_assert <- function(request,receipt,path) {
  .wb_operation_pack_v5_contract_assert(request,receipt,path=path,code='PYBENCH_REOPEN_VALIDATION_FAILED')
  .wb_operation_pack_v9_selection_assert(request,'PYBENCH_REOPEN_VALIDATION_FAILED')
}
