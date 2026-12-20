# The same declarations govern invocation. Metadata-only readers lack a
# signature and stay explicit. Full fitted-axis and byte checks remain mandatory
# during execution. No fitted model is deserialized to select an output.
.wb_compat_model <- function(bundle, session, ref, input, op, slot) {
  unknown <- function(reason) .wb_compat_result("unknown", reason)
  if (!identical(slot$participation, "reference") ||
      length(setdiff(names(slot), c("name", "kind", "required", "participation"))))
    return(unknown("Unsupported model input requirements"))
  readers <- Filter(function(x) identical(x$input, input),
    c(op$contained_model_reads, op$self_linked_contained_model_reads))
  if (length(readers) != 1L) return(unknown("Missing unique model reader policy"))
  reader <- readers[[1L]]
  allowed <- reader$allowed_models %||% list(reader)
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unavailable model source"))
  if (!identical(source$kind, "model_ref"))
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  if (!is.null(source$run)) {
    if (is.null(.wb_compat_validate_staged(source, session, ref, input)))
      return(unknown("Missing completed model output"))
    model <- source$value
    linkage <- model$model_source_linkage %||% model$model_linkage
    tree <- model$model_tree_manifest
  } else {
    # wb_art_load can deserialize models. Only inspect the exact artifact
    # already anchored to its producer and output by .wb_compat_source.
    producer <- source$producer
    model <- DBI::dbGetQuery(bundle$con, "
      SELECT m.engine, m.model_type, m.model_path, m.linkage_json, m.model_tree_manifest_json
      FROM artifact_model_ref m
      JOIN prov_run_entity_bindings b ON b.entity_kind='model_ref'
        AND b.entity_id=m.engine || '|' || m.model_space_id || '|' || COALESCE(m.in_space_id,'')
        AND b.path=m.model_path AND b.direction='output' AND b.relationship_type='MATERIALIZES'
      JOIN entity_lifecycle l ON l.entity_kind=b.entity_kind AND l.entity_id=b.entity_id
        AND l.lifecycle_state='current'
      WHERE m.artifact_id=? AND b.snapshot_id=? AND b.run_id=? AND b.binding_name=?
        AND b.content_hash=? AND b.content_identity_scheme=?",
      params = list(ref$artifact_id, producer$snapshot_id, producer$run_id, ref$output,
                    producer$output$content_sha256, producer$output$content_identity_scheme))
    if (nrow(model) != 1L) return(unknown("Missing current model binding"))
    .wb_resolve_model_ref_path(bundle, model$model_path)
    linkage <- jsonlite::fromJSON(model$linkage_json, simplifyVector=FALSE)
    tree <- jsonlite::fromJSON(model$model_tree_manifest_json, simplifyVector=FALSE)
  }
  engine <- model$engine
  type <- model$model_type
  if (!.wb_compat_text(engine) || !.wb_compat_text(type) ||
      !identical(linkage$engine, engine) || !identical(linkage$model_type, type))
    return(unknown("Missing or inconsistent model signature"))
  .wb_operation_pack_v3_assert_model_tree_manifest(tree, engine, type)
  if (identical(linkage$linkage_identity$scheme, "scworkbench.operation_pack.model_linkage.v1")) {
    .wb_operation_pack_v3_assert_self_identity(linkage, "linkage_identity",
      "PYBENCH_INPUT_IDENTITY_MISMATCH", "resolution")
  } else .wb_operation_pack_v3_assert_model_source_linkage(linkage)
  matches <- vapply(allowed, function(pair)
    identical(pair$engine, engine) && identical(pair$model_type, type), logical(1))
  if (!any(matches))
    return(.wb_compat_result("incompatible", paste("Model outside reader policy:",engine,type)))
  if (sum(matches) != 1L) return(unknown("Multiple matching model reader policies"))
  .wb_compat_result("compatible", paste("Declared model signature matches",engine,type))
}

# Assemble the ordinary completed-invocation binding for the selected output.
.wb_compat_validate_staged <- function(source, session, ref, input, table_preflight = NULL) {
  run <- source$run
  stage <- session$staging_bundle
  binding <- list(session_id = session$session_id, run_id = run$run_id,
    operation = run$op_name, source_schema = run$operation_pack$schema_version,
    params = run$params, inputs = run$inputs, source_pack = run$operation_pack,
    output = ref$output)
  stage$pybench_session_binding <- list(session_id = session$session_id,
    source_runs = stats::setNames(list(binding), input))
  .wb_completed_invocation_source(stage, input, source$value, table_preflight)
}
