# Membership of a run in another snapshot does not constitute a second
# execution. Only explicit aliases of an original record can be combined.
.wb_publication_roots <- function(con, run_id = NULL) {
  alias <- .wb_db_has_column(con, "prov_runs", "original_snapshot_id")
  sql <- paste0("SELECT snapshot_id, run_id, ",
    if (alias) "original_snapshot_id" else "NULL AS original_snapshot_id",
    " FROM prov_runs", if (!is.null(run_id)) " WHERE run_id=?")
  if (is.null(run_id)) DBI::dbGetQuery(con, sql) else
    DBI::dbGetQuery(con, sql, params = list(run_id))
}

# Compare staged execution settings using the same serialization and identity
# schemes as the writer. Never infer reuse from parameters or payload alone.
.wb_publication_call <- function(run) {
  encode <- function(x) .wb_execution_settings_json(.wb_json_sanitize(x))
  params <- encode(run$params %||% list())
  inputs <- encode(run$inputs %||% list())
  symbolic <- encode(run$inputs$symbolic_inputs %||% run$inputs$user_inputs %||% list())
  resolved <- run$inputs$execution_inputs %||% list(
    effective_n = run$inputs$effective_n %||% NA_integer_, resolved = list())
  execution <- encode(resolved)
  run$inputs$execution_inputs <- resolved
  contract <- encode(.wb_prov_contract_snapshot(run))
  list(params = params, inputs = inputs, symbolic = symbolic, execution = execution,
       contract = contract, contract_hash = .wb_prov_contract_hash(contract),
       run_hash = .wb_prov_run_hash(run$op_name, params, inputs, symbolic, execution))
}

# Fast planning lookup. Source, checkpoint, and payload validation still run
# at their respective boundaries. A recorded but unavailable output is pending.
.wb_save_binding <- function(bundle, run, name) {
  con <- bundle$con
  rid <- if (is.character(run)) run else run$run_id
  if (!.wb_table_exists(con, "prov_runs")) return(NULL)
  calls <- DBI::dbGetQuery(con, paste0(
    "SELECT DISTINCT r.run_hash, r.contract_hash, r.run_hash_scheme, r.contract_hash_scheme ",
    "FROM prov_runs r JOIN prov_heads h ON h.snapshot_id=r.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id ",
    "WHERE r.run_id=? AND c.state='complete'"), params = list(rid))
  if (!nrow(calls)) return(NULL)
  .wb_assert(nrow(calls) == 1L, paste0("PROVENANCE_NODE_CONFLICT: ", rid))
  if (!is.character(run)) {
    expected <- .wb_publication_call(run)
    .wb_assert(identical(calls$run_hash, as.character(expected$run_hash)) &&
      identical(calls$contract_hash, as.character(expected$contract_hash)) &&
      identical(calls$run_hash_scheme, unname(.wb_identity_schemes()[["run"]])) &&
      identical(calls$contract_hash_scheme, unname(.wb_identity_schemes()[["contract"]])),
      paste0("PROVENANCE_NODE_CONFLICT: incompatible staged run ", rid, "."))
  }
  rows <- DBI::dbGetQuery(con, paste0(
    "SELECT o.snapshot_id,o.primitive_kind,o.content_sha256,o.content_identity_scheme,",
    "o.structural_fingerprint,o.structural_fingerprint_scheme,o.artifact_id,",
    "b.entity_kind,b.entity_id,b.content_hash,b.content_identity_scheme AS binding_scheme ",
    "FROM prov_run_outputs o JOIN prov_heads h ON h.snapshot_id=o.snapshot_id ",
    "JOIN prov_commits c ON c.commit_id=h.commit_id ",
    "LEFT JOIN prov_run_entity_bindings b ON b.snapshot_id=o.snapshot_id AND b.run_id=o.run_id ",
    "AND b.commit_id=c.commit_id AND b.direction='output' AND b.binding_name=o.output_name ",
    "AND b.entity_kind=CASE WHEN o.artifact_id IS NOT NULL THEN 'artifact' ",
    "WHEN o.primitive_kind='matrix' THEN 'matrix' WHEN o.primitive_kind IN ('space','space_2d') THEN 'space' END ",
    "WHERE o.run_id=? AND o.output_name=? AND c.state='complete'"),
    params = list(rid, name))
  .wb_assert(nrow(rows) > 0L && nrow(unique(rows[c("primitive_kind", "content_sha256",
    "content_identity_scheme", "structural_fingerprint", "structural_fingerprint_scheme")])) == 1L,
    paste0("PROVENANCE_EDGE_CONFLICT: missing or conflicting output ", rid, "/", name))
  if (!is.character(run)) {
    prim <- run$outputs[[name]]
    .wb_assert(identical(prim$kind, rows$primitive_kind[[1L]]),
               paste0("PROVENANCE_EDGE_CONFLICT: staged kind differs for ", rid, "/", name))
  }
  bound <- rows[!is.na(rows$artifact_id) | rows$primitive_kind %in% c("matrix", "space", "space_2d"), , drop = FALSE]
  if (!nrow(bound)) return(NULL)
  .wb_assert(nrow(bound)==1L && !is.na(bound$entity_id) && nzchar(bound$entity_id) &&
    (is.na(bound$artifact_id) || identical(bound$entity_id, bound$artifact_id)) &&
    identical(bound$binding_scheme, bound$content_identity_scheme) &&
    identical(bound$content_hash, bound$content_sha256),
    paste0("PROVENANCE_EDGE_CONFLICT: invalid producer binding ", rid, "/", name))
  as.list(bound[1L, c("snapshot_id","artifact_id","entity_kind","entity_id",
                        "content_sha256","content_identity_scheme"), drop = FALSE])
}

# Use the actual publication occurrence, never snapshot order. Repeated
# unbound rows are not evidence of publication. A second artifact is ambiguous.
.wb_publication_outputs <- function(rows) {
  if (!nrow(rows)) return(rows)
  keys <- paste(rows$run_id, rows$output_name, sep = "\034")
  if (!anyDuplicated(keys)) return(rows)
  published <- !is.na(rows$artifact_id) & nzchar(rows$artifact_id)
  .wb_assert(!anyDuplicated(keys[published]), "PROVENANCE_EDGE_CONFLICT: multiple output bindings.")
  rows[which(published | (!keys %in% keys[published] & !duplicated(keys))), , drop = FALSE]
}

.wb_publication_resolve_run <- function(con, rid, sid) {
  combined <- FALSE
  if (!nzchar(sid)) {
    matches <- .wb_publication_roots(con, rid)
    original <- matches$snapshot_id[is.na(matches$original_snapshot_id)]
    if (length(original) == 1L && nrow(matches) > 1L &&
        all(is.na(matches$original_snapshot_id) | matches$original_snapshot_id == original)) {
      # Never conflate independent or inconsistent historical producers.
      .wb_certificate_run(con, rid, consistency_only = TRUE)
      matches <- matches[is.na(matches$original_snapshot_id), , drop = FALSE]
      combined <- TRUE
    }
    if (!nrow(matches)) {
      .wb_prov_lookup_abort(
        "PROVENANCE_RUN_NOT_FOUND",
        paste0("Run not found in any provenance snapshot: ", rid),
        list(run_id = rid, snapshot_ids = character(0))
      )
    }
    if (nrow(matches) > 1L) {
      candidates <- sort(as.character(matches$snapshot_id))
      .wb_prov_lookup_abort(
        "PROVENANCE_RUN_AMBIGUOUS",
        paste0("Run appears in multiple provenance snapshots; supply snapshot_id: ", rid),
        list(run_id = rid, snapshot_ids = candidates)
      )
    }
    sid <- as.character(matches$snapshot_id[[1L]])
  }

  list(snapshot_id = sid, combined = combined)
}
