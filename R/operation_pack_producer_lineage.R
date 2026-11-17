# Current authenticated producer occurrence lineage for paired typed outputs.

.wb_operation_pack_v3_lineage_fail <- function(message, phase = "resolution")
  .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH", message,
    phase)

.wb_operation_pack_v3_lineage_identity <- function(row) list(
  scheme = .wb_operation_pack_v3_scalar_db(row$content_identity_scheme),
  sha256 = .wb_operation_pack_v3_scalar_db(row$content_sha256))

.wb_operation_pack_v3_producer_lineage <- function(bundle, declaration,
    inputs, source_refs, input_records, source_state_identity) {
  if (!identical(declaration$source_policy, "accepted_staged_or_retained_v1"))
    .wb_operation_pack_v3_lineage_fail("Unsupported completed producer lineage source policy.")
  if (identical(declaration$reader, "read_artifact_producer_input_binding"))
    return(.wb_completed_producer_input_binding(bundle, declaration, inputs,
      source_refs, input_records, source_state_identity))
  .wb_completed_producer_lineage(bundle, declaration, inputs,
    source_refs, input_records, source_state_identity)
}

.wb_operation_pack_v3_producer_lineage_records <- function(bundle,
    operation, inputs, source_refs, input_records, source_state_identity) {
  lapply(operation$producer_lineage_reads %||% list(), function(declaration)
    .wb_operation_pack_v3_producer_lineage(bundle, declaration, inputs,
      source_refs, input_records, source_state_identity))
}

.wb_operation_pack_v3_producer_lineage_assert_current <- function(bundle, operation, inputs, source_refs, request) {
    grants <- request$producer_lineage_grants %||% list()
    declarations <- operation$producer_lineage_reads %||% list()
    if (length(grants) != length(declarations))
        .wb_operation_pack_v3_lineage_fail("Producer lineage grants are not a bijection with declarations.", "audit")
    if (!length(grants))
        return(invisible(TRUE))
    records <- attr(request, "current_lineage_input_records")
    current_state <- request$execution_capability$source_state_identity
    for (i in seq_along(grants)) {
        grant <- grants[[i]]
        if (!identical(current_state, grant$source_state_identity))
            .wb_operation_pack_v3_lineage_fail("Producer lineage source state changed before publication.", "audit")
        observed <- .wb_operation_pack_v3_producer_lineage(bundle, declarations[[i]], inputs, source_refs, records, current_state)
        if (!identical(observed$grant_identity, grant$grant_identity))
            .wb_operation_pack_v3_lineage_fail("Producer lineage changed before publication.", "audit")
    }
    invisible(TRUE)
}
