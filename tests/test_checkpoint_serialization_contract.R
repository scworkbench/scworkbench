test_checkpoint_serialization_contract <- function() {
  sha <- scworkbench:::.wb_session_checkpoint_state_sha
  verify <- scworkbench:::.wb_session_validate_checkpoint_state
  cells <- paste0("cell", seq_len(2048L))
  x <- list(source_index = 4L,
    runs = list(first = list(outputs = list(data.frame(
      id = cells, rank = 1:2048, label = rep(c("β", NA_character_), 1024L),
      distance = rep(c(0, NA_real_, Inf, -Inf, 1, NaN, 1e-20, -1), 256L))),
      blob = as.raw(0:255))),
    head_run_id = "first", active = list(space = "embedding"),
    payload_identities = list(first = "identity"),
    lifecycle_state = "active", promotion_receipt = NULL)
  s <- list(durable = list(source_index = x$source_index,
      payload_identities = x$payload_identities, state = x$lifecycle_state),
    runs = x$runs, head_run_id = x$head_run_id, active = x$active)
  path <- tempfile()
  on.exit(unlink(path))
  for (legacy in c(TRUE, FALSE)) {
    if (!legacy) s$durable$checkpoint_state_format <- "xdr-v3"
    saveRDS(x, path, version = 3, compress = legacy)
    s$durable$checkpoint_state_sha <- scworkbench:::.wb_prov_sha256_file(path)
    stopifnot(identical(sha(s), s$durable$checkpoint_state_sha), verify(s))
    changed <- s
    changed$runs$first$outputs[[1L]]$distance[[2048L]] <- 1
    err <- tryCatch(verify(changed), error = identity)
    stopifnot(inherits(err, "error"), grepl("UNCHECKPOINTED_STATE", conditionMessage(err)))
  }
  s$durable$checkpoint_state_format <- "unknown"
  stopifnot(inherits(tryCatch(verify(s), error = identity), "error"))
  TRUE
}
