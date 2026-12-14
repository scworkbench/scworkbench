source(if (dir.exists("tests/fixtures")) "tests/fixtures/scoped_binding_support.R" else
  "fixtures/scoped_binding_support.R", local = TRUE)

test_computed_compact_family_axes <- function() {
  f <- .scoped_binding_case(); current <- f$h$session
  on.exit(.scoped_binding_close(f,current))
  result <- wb_session_run_op(current,f$bundle,'producerspacetest::compact',
    inputs=list(space='F',fault='none',min_cells=1L))
  current <- result$session
  compact <- result$run$outputs$scores
  stopifnot(.wb_family_rectangular(compact))
  policy <- list(output='scores',shape='cell_key_cartesian',row_order='key_major_then_cell_v1',
    missing_values='forbidden',cell_axis=list(source='effective_cells_v1',input='space'),
    key_axis=list(source='declared_keys_with_optional_prefix_v1',keys=list('a','b'),prefix_parameter='score_prefix'))
  grant <- .wb_operation_pack_v3_cardinality_grant(policy,list(name='scores',kind='cell_vector_family'),
    list(space=wb_prim_space_values(f$values)),list(),list(space=list(descriptor_identity=list())),rownames(f$values))
  long <- .wb_family_materialize(f$bundle,compact)
  stopifnot(identical(.wb_operation_pack_v3_observe_cardinality(compact,grant),
    .wb_operation_pack_v3_observe_cardinality(long,grant)))
  pairs <- unlist(lapply(compact$key,function(k) lapply(compact$cell_id,function(c)
    list(key=k,cell_id=c))),recursive=FALSE)
  stopifnot(identical(grant$row_order_identity,
    .wb_operation_pack_v2_identity_plain('scworkbench.row_order.v1',pairs)))
  for(fault in c('keys','cell_order','dimension','coverage','missing')) {
    bad <- wb_operation_pack_sdk_run(f$bundle,'producerspacetest::compact',
      list(space='F',fault=fault,min_cells=1L),session=current)
    stopifnot(!bad$ok,bad$unchanged,bad$staging_unchanged)
    if(fault!='dimension')stopifnot(grepl('Cartesian',bad$error$message,fixed=TRUE))
  }
  before <- wb_operation_pack_sdk_state(f$bundle)
  opts <- options(scworkbench.promotion_transaction_test_hook=function(event,...)
    if(event=='after_payload_move_before_database_commit')stop('COMPACT_COMPUTED_ROLLBACK'))
  failed <- tryCatch(wb_session_promote_current(f$bundle,current,
    outputs=list(wb_ref_run(result$run$run_id,'scores'))),error=identity,finally=options(opts))
  stopifnot(inherits(failed,'error'),grepl('COMPACT_COMPUTED_ROLLBACK',conditionMessage(failed),fixed=TRUE),
    identical(before,wb_operation_pack_sdk_state(f$bundle)))
  kept <- wb_session_promote_current(f$bundle,current,outputs=list(wb_ref_run(result$run$run_id,'scores')))
  stopifnot(nrow(kept$promoted)==2L)
  TRUE
}
