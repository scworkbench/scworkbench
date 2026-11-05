#' Admit A Typed Ground Table And Return Its Durable Reference
#'
#' Stores an externally supplied native table once using ordinary typed table
#' storage. The content-verified producer is an ingestion record, not a registered
#' scientific operation. Upstream derivation is not engine-verified. No cells or
#' feature-set registry is needed, including for a feature table.
#'
#' @param bundle Writable bundle.
#' @param table A typed [wb_prim_obs_table()] or [wb_prim_feature_table()] with
#'   ordinary integer, double, logical and character scalar columns.
#' @param artifact_id Caller-chosen stable, nonempty artifact ID (up to 256 bytes, no control characters).
#'   Reuse this ID when publicly preparing a source-only replay destination.
#' @param source_identity Nonempty source declaration accepted by
#'   [wb_source_preflight()]. Local/in-memory sources need no invented accession.
#' @param key_columns Optional ordered unique key columns. Missing or duplicate
#'   keys are rejected; rows are never sorted or aggregated. Feature tables must
#'   contain feature_id but need not have unique feature_id unless declared a key.
#' @param on_duplicate Default error. Explicit reuse requires identical content,
#'   source attribution and keys, and revalidates the stored content. No overwrite.
#' @param created_by Optional importing actor.
#' @return A public [wb_ref_artifact()] referencing output `source_table`.
#' @details Prepare replay ground data by importing available typed values under
#'   the recorded artifact IDs. Replay never reconstructs missing rows from hashes.
#'   Payload and producer publication share one SQL transaction. Manifest refresh
#'   follows commit under the same writer lock, as for other ingestion routes; if
#'   that refresh fails, explicit identical reuse refreshes it without rewriting rows.
#' @export
wb_import_table <- function(bundle, table, artifact_id, source_identity,
                            key_columns = character(),
                            on_duplicate = c("error", "reuse"), created_by = NULL) {
  .wb_assert_bundle_writable(bundle, "source table import")
  on_duplicate <- match.arg(on_duplicate)
  .wb_assert(.wb_is_primitive(table) && table$kind %in% c("obs_table", "feature_table") &&
    is.data.frame(table$table), "table must be a native typed obs_table or feature_table.")
  storage <- .wb_table_storage(table)
  .wb_assert(!is.null(storage) && all(storage$types %in%
    c("integer", "double", "logical", "character")),
    "Source table admission requires ordinary typed scalar columns; construct a new typed primitive.")
  if (identical(table$kind, "feature_table")) .wb_assert(
    "feature_id" %in% names(table$table), "feature_table requires feature_id.")
  .wb_assert(is.character(artifact_id) && length(artifact_id) == 1L &&
    !is.na(artifact_id) && nzchar(trimws(artifact_id)) &&
    nchar(artifact_id, type = "bytes") <= 256L && !grepl("[[:cntrl:]]", artifact_id),
    "artifact_id must be one nonempty stable ID of at most 256 bytes, without control characters.")
  .wb_assert(is.character(key_columns) && !anyNA(key_columns) &&
    !anyDuplicated(key_columns) && all(key_columns %in% names(table$table)),
    "key_columns must name unique existing table columns.")
  if (length(key_columns)) {
    keys <- table$table[, key_columns, drop = FALSE]
    .wb_assert(!anyNA(keys) && !anyDuplicated(keys),
      "Source table keys must be nonmissing and unique; no rows were imported.")
  }
  source <- wb_source_preflight(source_identity, strict = TRUE)$source_identity
  .wb_assert(length(source$inputs) > 0L, "source_identity requires at least one honest source input.")
  identity <- .wb_prov_payload_identity(bundle, table)
  admission <- list(source_identity = source, key_columns = key_columns,
    assurance = list(values = "externally_supplied", upstream_derivation = "not_engine_observed"))
  .wb_with_mutation_context(bundle = bundle, route = "ingestion", code = {
    .wb_with_bundle_writer_lock(bundle, operation = "source table import", code = {
      wb_source_preflight(source, strict = TRUE)
      row <- DBI::dbGetQuery(bundle$con,
        "SELECT source_op,provenance_json FROM artifacts WHERE artifact_id=?;",
        params = list(artifact_id))
      if (nrow(row)) {
        .wb_assert(identical(on_duplicate, "reuse"),
          paste0("Source artifact ID already exists: ", artifact_id, ". Use another ID or explicit identical reuse."))
        recorded <- jsonlite::fromJSON(row$provenance_json[[1L]], simplifyVector = FALSE)
        same_admission <- identical(as.character(.wb_execution_settings_json(recorded$params)),
          as.character(.wb_execution_settings_json(.wb_json_sanitize(admission))))
        certificate <- wb_entity_certificate(bundle, "artifact", artifact_id)
        .wb_assert(identical(row$source_op[[1L]], "source_table_import") && same_admission &&
          identical(certificate$identity$verification_status, "content_verified") &&
          identical(certificate$identity$content_sha256, identity$content_sha256) &&
          identical(certificate$identity$content_identity_scheme, identity$content_identity_scheme),
          "Source artifact conflict: content, source attribution or keys differ, or stored content is altered.")
      } else {
        DBI::dbWithTransaction(bundle$con, {
          run <- wb_new_run("source_table_import", inputs = list(parents = character(),
            provenance_refs = list(), user_inputs = list(artifact_id = artifact_id)),
            params = admission, outputs = list(source_table = table),
            notes = "Typed ground-table admission; externally supplied, not a scientific computation")
          .wb_promote_tabular_common(bundle, run, "source_table", table,
            artifact_type = table$kind, entity_kind = table$entity_kind %||% "feature",
            name = artifact_id, created_by = created_by, artifact_id = artifact_id)
          promoted <- data.frame(run_id = run$run_id, output = "source_table",
            artifact_id = artifact_id, status = "ok", stringsAsFactors = FALSE)
          sid <- .wb_prov_write_snapshot(bundle, setNames(list(run), run$run_id),
            run$run_id, run$run_id, promoted, name_prefix = "ingestion",
            description = "Typed ground-table source admission", created_by = created_by,
            transaction_open = TRUE)
          .wb_prov_record_source_inputs(bundle, sid, run$run_id, source)
          .wb_artifacts_apply_lineage_status(bundle,
            .wb_artifact_lineage_statuses(bundle, promoted, sid), sid)
          hook <- getOption("scworkbench.source_table_import_test_hook")
          if (is.function(hook)) hook("before_commit", artifact_id = artifact_id)
        })
      }
      .wb_refresh_manifest_committed(bundle, reuse_publication = TRUE)
      wb_ref_artifact(artifact_id, "source_table")
    })
  })
}
