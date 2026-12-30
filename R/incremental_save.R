# The unit of retention is a named output of one invocation. A recorded run
# with no public binding does not prove that the output has been saved.
.wb_save_empty <- function() {
  data.frame(run_id = character(), op_name = character(), output = character(),
    kind = character(), artifact_id = character(), entity_kind = character(),
    entity_id = character(), status = character(), error = character(),
    snapshot_id = character(), requested = logical(), disposition = character(),
    stringsAsFactors = FALSE)
}

.wb_save_plan <- function(bundle, runs, selected_by_run = NULL) {
  outstanding <- is.null(selected_by_run)
  if (outstanding) {
    selected_by_run <- lapply(runs, function(run) {
      intersect(names(run$outputs), .wb_get_op(run$op_name)$promotable)
    })
  }
  if (!length(selected_by_run)) return(.wb_save_empty())
  ids <- names(selected_by_run)
  .wb_assert(!is.null(ids) && all(nzchar(ids)) && !anyDuplicated(ids) &&
               all(ids %in% names(runs)), "Select outputs by a unique session run ID.")
  # A native matrix or space is materialized even when it is upstream
  # of the requested result. Preview and publish its mandatory companions
  # in that same transaction. Ordinary ancestor tables remain unselected.
  explicit <- selected_by_run
  if (!outstanding) {
    visit <- ids
    while (length(visit)) {
      parents <- unique(unlist(lapply(runs[visit], function(r) r$inputs$parents),
                               use.names = FALSE))
      visit <- setdiff(intersect(parents, names(runs)), ids)
      ids <- c(ids, visit)
    }
    for (rid in ids) {
      run <- runs[[rid]]
      definition <- .wb_operation_pack_registry$operations[[run$op_name]]$definition
      direct <- intersect(.wb_get_op(run$op_name)$promotable, names(run$outputs))
      direct <- Filter(function(n) .wb_operation_pack_direct_materialization(
        definition, n, run$outputs[[n]]$kind), direct)
      if (length(direct)) selected_by_run[[rid]] <- union(selected_by_run[[rid]], direct)
    }
  }
  rows <- list()
  for (rid in ids) {
    run <- runs[[rid]]
    .wb_assert(identical(run$run_id, rid), "Run ID differs from its session key.")
    request <- unique(as.character(selected_by_run[[rid]]))
    if (!length(request)) next
    op <- .wb_get_op(run$op_name)
    promotable <- intersect(op$promotable, names(run$outputs))
    .wb_assert(all(request %in% promotable), paste0("Cannot save ",
      paste(setdiff(request, promotable), collapse = ", "), " from ", rid,
      ". Select from ", paste(promotable, collapse = ", "), "."))
    definition <- .wb_operation_pack_registry$operations[[run$op_name]]$definition
    declaration <- definition$current_definition
    selected <- request
    if (!is.null(declaration)) {
      closure <- unlist(declaration$promotion_closure[request], use.names = FALSE)
      if (length(.wb_operation_pack_v3_rfk_policies(declaration)))
        closure <- union(closure, vapply(declaration$outputs, `[[`, character(1), "name"))
      selected <- union(request, intersect(closure, op$promotable))
      .wb_assert(all(selected %in% promotable), paste0("Missing companion output for ", rid, "."))
    }
    for (name in selected) {
      primitive <- run$outputs[[name]]
      .wb_assert(.wb_is_primitive(primitive), paste0("Not a primitive: ", rid, "/", name))
      binding <- .wb_save_binding(bundle, run, name)
      pending <- is.null(binding)
      if (outstanding && !pending) next
      native <- .wb_operation_pack_direct_materialization(definition, name, primitive$kind)
      storage <- if (!native) "artifact" else if (primitive$kind == "matrix") "matrix" else "space"
      id <- switch(storage, matrix = primitive$matrix_id, space = primitive$space_id, NA_character_)
      if (!pending) {
        .wb_assert(identical(binding$entity_kind, storage) &&
          (!native || identical(binding$entity_id, id)),
          paste0("Conflicting saved result for ", rid, "/", name, "."))
      }
      rows[[length(rows) + 1L]] <- data.frame(
        run_id = rid, op_name = run$op_name, output = name, kind = primitive$kind,
        artifact_id = binding$artifact_id %||% NA_character_, entity_kind = storage,
        entity_id = binding$entity_id %||% id, status = if (pending) "pending" else "skipped",
        error = NA_character_, snapshot_id = binding$snapshot_id %||% NA_character_,
        requested = name %in% explicit[[rid]], disposition = if (pending) "pending" else "reused",
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(.wb_save_empty())
  plan <- do.call(rbind, rows)
  rownames(plan) <- NULL
  plan
}

# Resolve only the pending portion. Keep the original snapshot of each
# already-bound output even when other selections were published today.
.wb_save_complete <- function(plan, written) {
  for (i in which(plan$status == "pending")) {
    at <- which(written$run_id == plan$run_id[i] & written$output == plan$output[i] &
      written$status == "ok")
    .wb_assert(length(at) == 1L, "Incomplete or duplicate save result.")
    plan$snapshot_id[i] <- written$snapshot_id[at]
    if (plan$entity_kind[i] == "artifact") {
      plan$entity_id[i] <- plan$artifact_id[i] <- written$artifact_id[at]
    }
    plan$status[i] <- "ok"
    plan$disposition[i] <- "saved"
  }
  .wb_assert(all(!is.na(plan$entity_id) & nzchar(plan$entity_id)) &&
    all(!is.na(plan$snapshot_id) & nzchar(plan$snapshot_id)),
    "Missing exact binding in save result.")
  plan
}

# Inserted inside the same transaction as the committed run/output bindings.
# The receipt is operational metadata, outside the scientific fingerprint.
.wb_save_record <- function(con, intent, receipt) {
  DBI::dbExecute(con, paste(
    "CREATE TABLE IF NOT EXISTS wb_save_receipts (",
    "commit_id TEXT PRIMARY KEY REFERENCES prov_commits(commit_id),",
    "token TEXT NOT NULL, receipt BLOB NOT NULL);"))
  attr(receipt, "scientific_fingerprint") <- .wb_manifest_registry_snapshot(con, fresh = TRUE)$fingerprint
  DBI::dbExecute(con,
    "INSERT INTO wb_save_receipts(commit_id, token, receipt) VALUES (?, ?, ?);",
    params = list(intent$commit_id, intent$token, list(serialize(receipt, NULL, version = 3L))))
  receipt
}

.wb_save_receipt <- function(con, commit_id, token) {
  if (!.wb_table_exists(con, "wb_save_receipts")) return(NULL)
  row <- DBI::dbGetQuery(con, paste(
    "SELECT r.receipt FROM wb_save_receipts r JOIN prov_commits c ON c.commit_id=r.commit_id",
    "WHERE c.state='complete' AND r.commit_id=? AND r.token=?;"),
    params = list(commit_id, token))
  if (!nrow(row)) return(NULL)
  receipt <- unserialize(row$receipt[[1L]])
  .wb_assert(is.data.frame(receipt) && identical(names(receipt), names(.wb_save_empty())) &&
    nrow(receipt) > 0L && all(receipt$status %in% c("ok", "skipped")) &&
    any(receipt$status == "ok"), "Invalid durable save receipt.")
  receipt
}
