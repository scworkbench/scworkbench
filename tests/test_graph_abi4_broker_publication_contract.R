test_graph_broker_atomic_response_and_ack_contract <- function() {
  # The current in-process reader acknowledges consumption in the invocation
  # receipt. Its atomic publication unit is the completed invocation directory.
  helpers <- new.env(parent = environment())
  sys.source("tests/test_graph_promotion_stream_contract.R", helpers)
  helpers$.pg_fixture(function(x) {
    old <- options(scworkbench.operation_pack_v2_test_hook = NULL)
    on.exit(options(old), add = TRUE)
    store <- .wb_operation_pack_v2_store(x$session$staging_bundle)
    before <- helpers$.pg_files(store)
    for (mode in c("substituted_payload", "substituted_grant", "valid")) {
      seen <- character()
      options(scworkbench.operation_pack_v2_test_hook = function(event, transition_id, ...) {
        if (!event %in% c("before_publication", "published")) return()
        pending <- file.path(store, ".pending", transition_id)
        final <- file.path(store, transition_id)
        seen <<- c(seen, event)
        if (event == "before_publication") {
          stopifnot(file.exists(file.path(pending, "invocation.json")), !file.exists(final))
          return()
        }
        stopifnot(!file.exists(pending), file.exists(file.path(final, "invocation.json")))
        output <- file.path(final, "outputs", "result")
        parts <- file.path(output, "graph.parts.ndjson")
        seal <- file.path(output, "payload.json")
        stopifnot(file.exists(parts), file.exists(seal))
        if (mode == "substituted_payload") writeLines("{}", parts)
        if (mode == "substituted_grant") {
          value <- jsonlite::read_json(seal, simplifyVector = FALSE)
          value$observation$grant_identity$sha256 <- strrep("0", 64L)
          jsonlite::write_json(value, seal, auto_unbox = TRUE)
        }
      })
      result <- tryCatch(wb_session_run_op(x$session, x$bundle,
        "ordinaryopenfixture::transform", inputs = list(source = wb_ref_run(x$run$run_id, "result"))),
        error = identity)
      stopifnot(identical(seen, c("before_publication", "published")))
      if (mode == "valid") {
        if (inherits(result, "error")) stop(result)
        path <- .wb_pack_call_path(result$session$staging_bundle, result$run$run_id)
        record <- .wb_operation_pack_record_validate(path, load_payloads = FALSE)
        read <- record$ledger$reads[[1L]]
        stopifnot(record$ok, identical(record$ledger$completion, "complete"),
          identical(read$input_name, "source"), isTRUE(read$complete),
          identical(read$content_identity$sha256, x$run$outputs$result$content_identity$sha256),
          !identical(result$run$outputs$result$content_identity, x$run$outputs$result$content_identity))
        .wb_graph_stage_discard(attr(result$run$outputs$result, "graph_stage"))
      } else {
        stopifnot(inherits(result, "error"), identical(result$code, "PYBENCH_REOPEN_VALIDATION_FAILED"),
          identical(helpers$.pg_files(store), before))
      }
    }
  })
}
