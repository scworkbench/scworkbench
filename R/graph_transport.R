.wb_graph_import_parts <- function(path, budgets = list(), expected = NULL,
  connections = list(), cache_slots = 1L, .immutable_seal = FALSE,
  .compare_stage = NULL, .recovery = NULL) {
  budgets <- .wb_graph_budgets(budgets)
  if (!is.null(.compare_stage)) connections <- c(connections, list(.compare_stage$con))
  for (con in Filter(function(con) !is.null(con) && DBI::dbIsValid(con), connections))
    budgets <- .wb_graph_effective_budgets(con, budgets)
  .wb_graph_require(is.numeric(cache_slots) && length(cache_slots) == 1L &&
    is.finite(cache_slots) && cache_slots >= 1L && cache_slots == floor(cache_slots),
    "GRAPH_RESOURCE_POLICY_INVALID", "Invalid imported-stage cache reservation.")
  # Reserve every surviving output slot before SQLite creates the new stage.
  # The private connection context is never serialized into a request or grant.
  restore <- .wb_graph_aggregate_connection_budget(connections, budgets, extra = cache_slots)
  on.exit(restore(), add = TRUE)
  cache_kib <- attr(restore, "wb_graph_cache_kib", exact = TRUE)
  state <- NULL
  succeeded <- FALSE
  comparing <- !is.null(.compare_stage)
  .wb_graph_require(!comparing || !isTRUE(.immutable_seal), "GRAPH_PAYLOAD_INVALID",
    "Promotion comparison cannot issue a fresh handoff.")
  before <- if (comparing) .wb_promotion_graph_source_guard(.compare_stage) else NULL
  if (comparing) .wb_graph_require(!is.null(before), "GRAPH_PAYLOAD_INVALID",
    "Promotion comparison requires the actual immutable completed source.")
  on.exit({
    if (!succeeded && !comparing && !is.null(state)) .wb_graph_stage_discard(state)
  },add=TRUE)
  counts_seen <- vapply(.wb_graph_components(),function(k) expected$component_counts[[k]],character(1))
  meta <- list(sha=.wb_prov_sha256_file(path),counts=counts_seen,direction=expected$direction_mode)
  observations <- .wb_graph_column_observations(meta)
  .wb_graph_require(identical(meta$sha,expected$component_observations$header$chain_identity$sha256),
    "GRAPH_SEAL_MISMATCH","Graph transport bytes differ.")
  if (comparing) {
    state <- .compare_stage
    .wb_graph_require(identical(meta,.wb_graph_column_meta(state$con,"staged")),
      "GRAPH_SEAL_MISMATCH","Graph source and transport differ.")
  } else {
    state <- .wb_graph_stage_new(meta$direction,budgets,cache_kib)
    .wb_graph_require(file.copy(path,paste0(state$path,".h5")),"GRAPH_PAYLOAD_INVALID","Graph stage copy failed.")
    .wb_graph_column_attach(state,meta)
  }
  if (isTRUE(.immutable_seal)) {
    # Fresh handoffs and private recovery imports opt in. Quiesce BEFORE computing actual
    # semantic identities, not after hashing an already-claimed mutable stage.
    # Immutable SQLite uses no POSIX locks, so raw-byte observation cannot
    # cancel the owning SQLite connection's advisory locks.
    policy <- state$con@ref$wb_graph_policy
    share <- state$con@ref$wb_graph_cache_kib
    DBI::dbDisconnect(state$con)
    state$con <- NULL
    .wb_graph_require(!any(file.exists(paste0(state$path,
      c("-wal", "-shm", "-journal")))), "GRAPH_PAYLOAD_INVALID",
      "A quiescent graph stage still has journal sidecars.")
    state$con <- .wb_sqlite_connect_immutable(state$path, bigint = "character",
      cache_size = -cache_kib)
    attr(state$con, "wb_graph_owned_stage") <- TRUE
    .wb_graph_configure(state$con, state$budgets, cache_kib)
    state$con@ref$wb_graph_policy <- policy
    state$con@ref$wb_graph_cache_kib <- share
  }
  if (isTRUE(.immutable_seal)) {
    handoff_bytes <- .wb_operation_pack_v4_graph_stage_guard(state)
    .wb_graph_require(!is.null(handoff_bytes), "GRAPH_PAYLOAD_INVALID",
      "Cannot observe the quiescent graph stage before semantic validation.")
  }
  identity <- .wb_graph_payload_identities(state$con, "staged", budgets)
  if (comparing) {
    for (component in .wb_graph_components()) .wb_graph_require(
      identical(counts_seen[[component]], .wb_graph_count(state$con, "staged", component)),
      "GRAPH_SEAL_MISMATCH", "Transport does not cover the complete actual source.")
    .wb_graph_require(identical(before, .wb_promotion_graph_source_guard(.compare_stage)),
      "GRAPH_PAYLOAD_INVALID", "Actual source changed during transport verification.")
  } else {
    state$seal <- identity
    state$observations <- observations
  }
  if (!is.null(expected)) {
    counts <- c(list(header = "1"), stats::setNames(lapply(.wb_graph_components(),
      function(component) .wb_graph_count(state$con, "staged", component)), .wb_graph_components()))
    .wb_graph_require(identical(.wb_operation_pack_canonical_json(counts),
      .wb_operation_pack_canonical_json(expected$component_counts)),
      "GRAPH_SEAL_MISMATCH", "Imported graph counts disagree with the complete declared output seal.")
    .wb_graph_require(identical(.wb_operation_pack_canonical_json(observations),
      .wb_operation_pack_canonical_json(expected$component_observations)),
      "GRAPH_SEAL_MISMATCH", "Imported columns disagree with independently issued observation.")
    for (field in c("content_identity", "binding_identity", "descriptor_identity"))
      .wb_graph_require(identical(identity[[field]], expected[[field]]),
        "GRAPH_SEAL_MISMATCH", "Imported payload disagrees with the complete declared output seal.")
  }
  if (isTRUE(.immutable_seal))
    .wb_graph_require(identical(handoff_bytes,
      .wb_operation_pack_v4_graph_stage_guard(state)), "GRAPH_PAYLOAD_INVALID",
      "Graph stage bytes changed during semantic validation.")
  if (isTRUE(.immutable_seal)) {
    if (is.environment(.recovery)) {
      # Keep the verified bytes and computed identity off the mutable stage
      # and out of serialized sessions. Only this resume owns the observation.
      .recovery$observation <- list(stage = state, guard = handoff_bytes,
        identity = identity, budgets = state$budgets)
    } else state$handoff_bytes <- handoff_bytes
  }
  if (comparing) {
    succeeded <- TRUE
    return(list(stage = .compare_stage, identity = identity, guard = before,
      effective_budgets = .wb_graph_effective_budgets(.compare_stage$con, .compare_stage$budgets)))
  }
  state$finished <- TRUE; succeeded <- TRUE
  state
}
