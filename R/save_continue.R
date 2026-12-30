# The stage is a snapshot of the original source. Never rebind its sealed
# index. Track the newer committed state separately for subsequent writes.
.wb_save_source <- function(s) s$durable$committed_source %||% s$durable$source_identity
.wb_save_path <- function(s) file.path(s$durable$workspace, "SAVE.json")

#' Preview or publish a durable selection and preserve pending outputs
#' @param bundle Writable bundle.
#' @param session Current durable session.
#' @param outputs List of run-qualified terminal selectors, NULL for all pending.
#' @param name_prefix,description Optional artifact metadata.
#' @return A plan table or a publication receipt including the updated session.
#' @export
wb_client_save_plan <- function(bundle, session, outputs = NULL) {
  .wb_assert(!is.null(session$durable) && identical(session$durable$state,"active"),
             "Select an active durable session.")
  selected <- NULL
  if (!is.null(outputs)) {
    selected <- list()
    for (x in outputs) {
      .wb_assert(.wb_is_ref_run(x) && x$run_id %in% names(session$runs),
                 "Supply exact run and output references from the current workspace.")
      selected[[x$run_id]] <- union(selected[[x$run_id]], x$output)
    }
  }
  .wb_save_plan(bundle,session$runs,selected)
}

#' @rdname wb_client_save_plan
#' @export
wb_client_save <- function(bundle, session, outputs, name_prefix = NULL, description = NULL) {
  .wb_assert(!is.null(session$durable) && length(outputs)>0L,
             "Choose one or more run-qualified outputs.")
  .wb_promote_current(bundle,session,name_prefix,description,outputs=outputs,incremental=TRUE)
}

.wb_save_intent <- function(bundle, s) {
  path <- .wb_save_path(s)
  .wb_assert(!file.exists(path), "An earlier save is incomplete. Resume this workspace before saving again.")
  x <- list(commit_id=.wb_promotion_commit_id(bundle$con), token=.wb_writer_lock_token(),
            session_id=s$session_id, generation=s$durable$checkpoint_generation,
            seal=s$durable$checkpoint_metadata_sha256)
  .wb_session_atomic_json(x,path)
  x
}

.wb_save_observe <- function(bundle, s, rows) {
  observed <- .wb_session_source_identity(bundle)
  .wb_assert(identical(observed$bundle_dir, s$durable$source_identity$bundle_dir) &&
               identical(observed$scientific_state_fingerprint, attr(rows,"scientific_fingerprint")),
             "DURABLE_SESSION_SOURCE_CHANGED: committed state differs from the save receipt.")
  observed
}

.wb_save_finish <- function(bundle, s, intent, rows, recovery=FALSE) {
  s$durable$committed_source <- .wb_save_observe(bundle,s,rows)
  terminals <- lapply(s$runs,function(r)
    intersect(names(r$outputs), as.character(.wb_get_op(r$op_name)$promotable)))
  plan <- .wb_save_plan(bundle,s$runs,terminals[lengths(terminals)>0L])
  saved <- plan[plan$disposition=="reused",,drop=FALSE]
  key <- function(x) paste(x$run_id,x$output,sep="/")
  .wb_assert(!anyDuplicated(key(saved)) && all(key(rows) %in% key(saved)),
             "A published output cannot be resolved to a unique saved binding.")
  at <- match(key(rows), key(saved))
  for (field in c("snapshot_id", "entity_kind", "entity_id", "kind", "op_name"))
    .wb_assert(identical(unname(rows[[field]]), unname(saved[[field]][at])),
               paste0("Saved binding differs from the publication receipt: ", field, "."))
  complete <- nrow(saved)==nrow(plan)
  s$durable$promotion_receipt <- list(schema="scworkbench.incremental.v1",
    commit_id=intent$commit_id, token=intent$token, bindings=saved,
    artifact_ids=as.character(stats::na.omit(saved$artifact_id)), statuses=saved$status,
    view=if (complete) "receipt_only" else "active")
  if (recovery) .wb_session_fault("before_recovery_checkpoint")
  s <- .wb_session_checkpoint(s, if (complete) "promoted" else "active",
                              allow_uncheckpointed_state=TRUE)
  .wb_save_ack(s)
}

.wb_save_ack <- function(s) {
  unlink(.wb_save_path(s))
  if (identical(s$durable$state,"promoted")) {
    if (!is.null(s$staging_bundle)) {
      tryCatch({
        .wb_release_session_graphs(s)
        .wb_retire_promoted_stage(s)
      },error=function(e)
        message("Published results retained. Could not retire session stage: ",conditionMessage(e)))
      s$staging_bundle <- NULL
    }
  }
  s
}

# Called under the workspace lock before reopening any stage. A transaction
# either supplied the exact intent token and receipt or did not commit.
.wb_save_recover <- function(bundle,s) {
  path <- .wb_save_path(s)
  if (!file.exists(path)) return(NULL)
  x <- jsonlite::read_json(path,simplifyVector=TRUE)
  .wb_assert(identical(x$session_id,s$session_id) && is.character(x$token) &&
               length(x$token)==1L && nzchar(x$token) && is.character(x$commit_id) &&
               length(x$commit_id)==1L && nzchar(x$commit_id), "Invalid save intent.")
  rows <- .wb_save_receipt(bundle$con,x$commit_id,x$token)
  acknowledged <- identical(x$token,s$durable$promotion_receipt$token)
  if (acknowledged) {
    .wb_assert(!is.null(rows) && identical(x$commit_id,s$durable$promotion_receipt$commit_id),
               "Missing receipt for published checkpoint.")
    .wb_session_validate_source(s,bundle)
    return(list(ack=TRUE))
  }
  .wb_assert(identical(x$generation,s$durable$checkpoint_generation) &&
               identical(x$seal,s$durable$checkpoint_metadata_sha256), "Stale save intent.")
  if (is.null(rows)) {
    .wb_session_validate_source(s,bundle)
    unlink(path)
    return(NULL)
  }
  list(intent=x,rows=rows,source=.wb_save_observe(bundle,s,rows))
}
