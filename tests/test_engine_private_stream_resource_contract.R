# Additional tiny adversarial/resource contracts. No external Python dispatch or
# performance claim; actual installed candidate qualification remains required.
.engine_private_support <- function() {
  env <- environment(.engine_private_support)
  if (!exists('.engine_broker_fixture', env, inherits = FALSE))
    sys.source('tests/test_engine_broker_streaming_contract.R', env)
  invisible(env)
}

.engine_private_get <- function(name) {
  env <- environment(.engine_private_get)
  value <- get0(name, env, inherits = TRUE)
  if (is.null(value)) value <- get(name, asNamespace('scworkbench'))
  value
}

.engine_private_budget <- function(fixture, spill = TRUE) {
  budget <- .engine_private_get('.wb_operation_pack_v3_broker_projection_budget')(fixture$staged$bundle)
  if (spill) budget$limit <- 0
  budget
}

.engine_private_roots <- function() sort(list.files(tempdir(),
  '^scwb_broker_projection_', full.names = TRUE))

test_engine_private_active_policy_intersection_contract <- function() {
  .engine_private_support(); fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  con <- fixture$staged$bundle$con
  before <- con@ref$wb_graph_policy
  on.exit(con@ref$wb_graph_policy <- before, add = TRUE)
  declared <- scworkbench:::.wb_graph_budgets()
  active <- scworkbench:::.wb_graph_budgets(list(memory_bytes = "33554432",
    token_bytes = "134217728"))
  con@ref$wb_graph_policy <- active
  budget <- .engine_private_get('.wb_operation_pack_v3_broker_projection_budget')(
    fixture$staged$bundle, declared)
  stopifnot(identical(budget$policy$memory_bytes, active$memory_bytes),
    identical(budget$policy$token_bytes, active$token_bytes),
    budget$memory < as.numeric(active$memory_bytes),
    identical(con@ref$wb_graph_policy, active))
  implicit <- .engine_private_get('.wb_operation_pack_v3_broker_projection_budget')(fixture$staged$bundle)
  stopifnot(identical(implicit$memory, budget$memory),
    identical(implicit$policy, budget$policy))
  TRUE
}

test_engine_private_graph_reservation_restore_contract <- function() {
  .engine_private_support(); fixture <- .engine_broker_fixture()
  on.exit(.engine_broker_close(fixture), add = TRUE)
  bundle <- fixture$staged$bundle; bundle$staging_source_bundle <- fixture$bundle
  connections <- list(bundle$con, fixture$bundle$con)
  observe <- function()lapply(connections, function(con)list(
    cache = DBI::dbGetQuery(con, 'PRAGMA cache_size')[[1L]],
    temp = DBI::dbGetQuery(con, 'PRAGMA temp_store')[[1L]],
    policy = con@ref$wb_graph_policy, cap = con@ref$wb_graph_cache_kib,
    copy = con@ref$wb_graph_session_copy_bytes))
  policy <- .engine_private_get('.wb_graph_budgets')()
  bundle$con@ref$wb_graph_session_copy_bytes <- 131072
  before <- observe(); roots <- .engine_private_roots()
  changes <- lapply(connections, function(con)DBI::dbGetQuery(con, 'SELECT total_changes() n'))
  budget <- .engine_private_budget(fixture); budget$used <- 1048576; budget$disk <- 2097152
  reserve <- .engine_private_get('.wb_operation_pack_v3_broker_graph_reservation')
  for (fail in c(FALSE, TRUE)) {
    error <- tryCatch({
      restore <- reserve(bundle, budget, policy)
      tryCatch({
        for (con in connections)stopifnot(
          identical(con@ref$wb_graph_policy$memory_bytes, policy$memory_bytes),
          identical(con@ref$wb_graph_policy$token_bytes, as.character(as.numeric(policy$token_bytes) - budget$disk)))
        stopifnot(.engine_private_get('.wb_graph_session_copy_reservation')(bundle$con@ref$wb_graph_policy) >= 131072)
        if (fail)stop('injected inside lower graph policy')
      }, finally = restore())
    }, error = identity)
    stopifnot(identical(observe(), before), identical(roots, .engine_private_roots()),
      identical(changes, lapply(connections, function(con)DBI::dbGetQuery(con, 'SELECT total_changes() n'))),
      if (fail)inherits(error, 'error') else !inherits(error, 'error'))
  }
  # Memory admission is independent of the graph spill token reservation.
  budget$limit <- budget$used
  error <- tryCatch(.engine_private_get('.wb_operation_pack_memory_check')(
    budget, 1, 'contract probe'), error = identity)
  stopifnot(inherits(error, 'error'), identical(observe(), before), identical(roots, .engine_private_roots()))
  budget$used <- 0; budget$disk <- as.numeric(policy$token_bytes)
  error <- tryCatch(reserve(bundle, budget, policy), error = identity)
  stopifnot(inherits(error, 'error'), identical(observe(), before), identical(roots, .engine_private_roots()))
  TRUE
}
