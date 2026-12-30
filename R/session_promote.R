# R/session_promote.R
# One-liner "Save analysis" for clients: promote the current head run DAG.
#
# Requires:
# - session_context.R session object with fields:
#     session$runs (named list of wb_run)
#     session$head_run_id (current head run_id)
# - wb_promote_analysis() (promotes DAG from head)
#
# Export:
# - wb_session_promote_current

#' Promote the current analysis in a session
#'
#' Promotes all saveable outputs reachable from the session head run id, in dependency order.
#' This is the UI/agent-friendly "Save analysis" entry point.
#'
#' @param bundle Bundle handle
#' @param session wb_session created by wb_session_new() / updated by wb_session_run_op()
#' @param name_prefix Optional prefix for generated artifact names
#' @param description Optional description stored with promoted artifacts
#' @param created_by Optional actor string (user/agent)
#' @param fail_fast If TRUE, stop on first promotion failure
#' @param outputs Optional terminal output names or [wb_ref_run()] selectors to
#'   expose as public artifacts. A run-qualified selector chooses that exact
#'   terminal on that exact session run, which is required when runs share an
#'   output name such as `fit_summary`.
#'   Required ancestors are committed as internal provenance materializations.
#'   When an output name occurs in multiple session runs, the active head run is
#'   selected when it provides that output; otherwise the name must resolve
#'   uniquely within the session.
#' @return A publication receipt containing `promoted` (the publication table),
#'   `artifact_pool` and provenance/verification fields from [wb_promote_analysis()].
#'   For an in-memory session from [wb_session_new()], no `session` field is
#'   returned: keep the current operation-returned handle for inspection/discard.
#'   For a durable session from [wb_session_create()], `session` is the refreshed
#'   terminal handle; use it instead of the now-stale pre-promotion handle.
#'   After every output has been published successfully, the durable receipt
#'   replaces the private stage. Partially published sessions keep their stage.
#'   Promotion is terminal for durable execution. Start a new session and use
#'   retained IDs from `promoted` for the next chain.
#'
#' @section Long-running operation safety:
#' Promote expensive staged results immediately after [wb_session_run_op()] and
#' retaining `session <- result$session`. The returned `result$run` is a
#' structured `wb_run`, not a tabular object to coerce or serialize. Select
#' terminal `outputs=` using [wb_op_interface()] and emit reports, exports,
#' plots, identity cards, and diagnostics only after this call succeeds. See
#' the shipped `inst/onboarding/PLAYBOOK.md` for a minimal safe workflow.
#' @export
wb_session_promote_current <- function(bundle,
                                       session,
                                       name_prefix = NULL,
                                       description = NULL,
                                       created_by = NULL,
                                       fail_fast = TRUE,
                                       outputs = NULL) {
  .wb_promote_current(bundle,session,name_prefix,description,created_by,fail_fast,outputs)
}

.wb_promote_current <- function(bundle,session,name_prefix=NULL,description=NULL,
                                created_by=NULL,fail_fast=TRUE,outputs=NULL,incremental=FALSE) {
  .wb_assert_bundle_writable(bundle, "promotion")
  keep_owner <- FALSE
  .wb_assert(wb_is_session(session), "session must be a wb_session.")
  if (!is.null(session$durable)) {
    .wb_assert(identical(as.character(session$durable$state %||% "")[1], "active"),
               paste0("DURABLE_SESSION_", toupper(as.character(session$durable$state %||% "")[1]), ": terminal durable sessions cannot be promoted again. Start a new session with wb_session_create(bundle), or wb_session_new() for bounded work, and reference retained outputs."))
    session_lock <- .wb_bundle_writer_lock_acquire(
      session$durable$workspace, operation = "durable session promotion"
    )
    on.exit(.wb_bundle_writer_lock_release(session_lock), add = TRUE)
    .wb_session_assert_mutation_owner(session)
    .wb_session_validate_checkpoint_state(session)
  }
  owner <- NULL
  if (!is.null(session$staging_bundle)) {
    owner <- .wb_reservation_stage(session$staging_bundle, bundle)
    attr(bundle, "session_writer") <- owner
    if (!is.null(session$durable)) on.exit(if (!keep_owner) .wb_reservation_release(owner), add = TRUE)
  }
  if (!is.null(session$durable)) .wb_session_validate_source(session, bundle)
  .wb_assert(!is.null(session$head_run_id) && nzchar(session$head_run_id),
             "session$head_run_id is NULL/empty. Run at least one op before promoting.")
  .wb_assert(is.list(session$runs) && length(session$runs) > 0,
             "session$runs is empty. Nothing to promote.")
  .wb_assert(session$head_run_id %in% names(session$runs),
             "session$head_run_id not found in session$runs. Session may be corrupted.")

  if (is.null(outputs)) {
    head <- session$runs[[session$head_run_id]]
    choices <- intersect(
      as.character(.wb_get_op(head$op_name)$promotable %||% character(0)),
      names(head$outputs %||% list())
    )
    if (length(choices) == 1L) {
      outputs <- choices
    } else if (!length(choices)) {
      stop("wb_session_promote_current(): head run has zero promotable terminal outputs; no durable output can be committed.", call.=FALSE)
    } else {
      stop(
        "wb_session_promote_current(): head run has multiple promotable outputs. Supply outputs= explicitly. Available: ",
        paste(choices, collapse = ", "), call. = FALSE
      )
    }
  }

  selectors <- if (is.character(outputs)) as.list(outputs) else outputs
  .wb_assert(is.list(selectors), "outputs must be character output names or a list of wb_ref_run() selectors.")
  output_heads <- character(0)
  selected_by_run <- list()
  head <- session$runs[[session$head_run_id]]
  for (selector in selectors) {
    if (.wb_is_ref_run(selector)) {
      rid <- as.character(selector$run_id)[1]
      out_name <- as.character(selector$output)[1]
      .wb_assert(rid %in% names(session$runs), paste0("Run-qualified selector references absent session run: ", rid, "."))
      run <- session$runs[[rid]]
      .wb_assert(out_name %in% names(run$outputs %||% list()), paste0("Run-qualified selector output '", out_name, "' is absent from run ", rid, "."))
      .wb_assert(out_name %in% as.character(.wb_get_op(run$op_name)$promotable %||% character(0)), paste0("Run-qualified selector output '", out_name, "' on run ", rid, " is not promotable."))
      output_heads <- c(output_heads, rid)
      selected_by_run[[rid]] <- unique(c(selected_by_run[[rid]] %||% character(0), out_name))
      next
    }
    .wb_assert(is.character(selector) && length(selector) == 1L, "Each outputs selector must be a plain output name or wb_ref_run().")
    out_name <- as.character(selector)[1]
    # Prefer the active head when it produces the requested output. Output
    # names are op-level names, so earlier independent fits can legitimately
    # have another `pseudotime` or `model` output in the same session.
    if (out_name %in% names(head$outputs %||% list()) &&
        out_name %in% as.character(.wb_get_op(head$op_name)$promotable %||% character(0))) {
      output_heads <- c(output_heads, session$head_run_id)
      selected_by_run[[session$head_run_id]] <- unique(c(selected_by_run[[session$head_run_id]] %||% character(0), out_name))
      next
    }
    candidates <- vapply(session$runs, function(run) {
      out_name %in% names(run$outputs %||% list()) &&
        out_name %in% as.character(.wb_get_op(run$op_name)$promotable %||% character(0))
    }, logical(1))
    ids <- names(session$runs)[candidates]
    if (!length(ids)) {
      materialized <- vapply(session$runs, function(run) out_name %in% names(run$outputs %||% list()), logical(1))
      mids <- names(session$runs)[materialized]
      if (length(mids)) {
        run <- session$runs[[mids[1]]]
        terminals <- intersect(as.character(.wb_get_op(run$op_name)$promotable %||% character(0)), names(run$outputs %||% list()))
        stop(paste0("Output '", out_name, "' is a durability_role=materialization, not a terminal artifact. It is materialized when promoting terminal output(s): ", paste(terminals, collapse=", "), ". Request one or more of those terminal outputs."), call.=FALSE)
      }
    }
    .wb_assert(length(ids) == 1L,
               paste0("Output '", out_name, "' must resolve to exactly one promotable session run; found ", length(ids), "."))
    output_heads <- c(output_heads, ids)
    selected_by_run[[ids]] <- unique(c(selected_by_run[[ids]] %||% character(0), out_name))
  }
  output_heads <- unique(output_heads)

  promotion_stage <- session$staging_bundle %||% NULL
  if (!is.null(session$durable)) {
    attr(promotion_stage, "durable_index_binding") <- session$durable[c("workspace", "source_index", "source_identity")]
    attr(promotion_stage, "durable_source_identity") <- .wb_save_source(session)
    attr(promotion_stage, "durable_payload_identities") <- session$durable$payload_identities
    .wb_session_fault("before_promotion_source_lock")
  }
  if (incremental) {
    plan <- .wb_save_plan(bundle,session$runs,selected_by_run)
    if (all(plan$disposition=="reused")) {
      keep_owner <- TRUE
      return(list(promoted=plan,session=session))
    }
    intent <- .wb_save_intent(bundle,session)
    attr(promotion_stage,"save_intent") <- intent
  }
  promoted <- wb_promote_analysis(
    bundle = bundle,
    runs = session$runs,
    head_run_id = output_heads,
    name_prefix = name_prefix,
    description = description,
    created_by = created_by,
    fail_fast = fail_fast,
    outputs = unique(unlist(selected_by_run, use.names = FALSE)),
    selected_by_run = selected_by_run,
    staging_bundle = promotion_stage
  )
  if (!is.null(session$durable)) {
    if (incremental) {
      .wb_session_fault("after_bundle_promotion_before_session_receipt")
      rows <- .wb_save_receipt(bundle$con,intent$commit_id,intent$token)
      .wb_assert(!is.null(rows), "No durable receipt. Resume before continuing.")
      promoted$session <- .wb_save_finish(bundle,session,intent,rows)
      keep_owner <- identical(promoted$session$durable$state,"active")
      return(promoted)
    }
    # Bundle publication precedes this receipt.  If a crash occurs here, the
    # still-active checkpoint carries the old source identity and a later open
    # fails closed with DURABLE_SESSION_SOURCE_CHANGED; it cannot repeat the
    # promotion invisibly.  A successful receipt makes promotion terminal.
    .wb_session_fault("after_bundle_promotion_before_session_receipt")
    session$durable$promotion_receipt <- list(
      schema = "scworkbench.durable_session.promotion.v1",
      promoted_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6%z"),
      artifact_ids = as.character(stats::na.omit(promoted$promoted$artifact_id %||% character(0))),
      statuses = as.character(promoted$promoted$status %||% character(0))
    )
    # Only retire a private stage when every run and every output has a
    # successful publication. Partial selections retain their inspection view.
    rows <- promoted$promoted
    complete <- nrow(rows) > 0L && isTRUE(all(rows$status == "ok")) &&
      all(vapply(session$runs, function(run) {
        saved <- rows$output[rows$run_id == run$run_id]
        length(saved) > 0L && all(names(run$outputs) %in% saved)
      }, logical(1)))
    if (complete) session$durable$promotion_receipt$view <- "receipt_only"
    session <- .wb_session_checkpoint(session, "promoted", allow_uncheckpointed_state = TRUE)
    # CURRENT now names a terminal receipt. A failure before this point
    # leaves the recoverable stage intact. Still holding the workspace lock.
    if (complete) {
      tryCatch(.wb_retire_promoted_stage(session), error = function(e)
        message("Published results retained. Could not retire session stage: ", conditionMessage(e)))
      session$staging_bundle <- NULL
    }
    promoted$session <- session
  }
  if (is.null(session$durable)) .wb_reservation_release(owner)
  promoted
}
