test_sparse_membership_ledger_contract <- function() {
  # Default selector omission means the authenticated space in stored order,
  # even when its cells are a strict subset of the bundle. Other bindings and
  # restrictions carry their literal selection as before.
  select <- getFromNamespace(".wb_operation_pack_v3_bind_cell_selectors", "scworkbench")
  runtime <- getFromNamespace(".wb_pack_runner_params", "scworkbench")
  ids <- paste0("axis-", 26723:1)
  axis <- list(embedding = structure(list(cell_id = ids),
    native_space_plan = list(meta = list(cell_ids = ids))))
  op <- list(cell_selector_axes = list(list(parameter = "targets", default_all_cells = TRUE)),
    space_reads = list(list(name = "target_space", input = "embedding",
      selection = list(policy = "parameter_cell_selector_v1", parameter = "targets"))),
    params_schema = list(properties = list(targets = list(type = c("array", "string", "null"),
      minItems = 1L, uniqueItems = TRUE, items = list(type = "string", minLength = 1L)))))
  compact <- select(NULL, op, list(k = 2L, targets = NULL), axis)
  request <- structure(list(params = compact), space_reads = list(target_space = list(cells = ids)))
  stopifnot(identical(compact, list(k = 2L)), identical(runtime(request, op)$targets, as.list(ids)),
    identical(request$params, compact))
  limited <- op
  limited$params_schema$properties$targets$maxItems <- 20L
  stopifnot(identical(select(NULL, limited, list(), axis)$targets, as.list(ids)))
  limited <- op
  limited$retained_parameters <- list(list(parameter = "targets", source = "parameter_count"))
  stopifnot(identical(select(NULL, limited, list(), axis)$targets, as.list(ids)))
  axis$embedding$cell_id <- rev(ids)
  stopifnot(identical(select(NULL, op, list(), axis)$targets, as.list(rev(ids))))
  axis$embedding$cell_id <- ids[3L]
  stopifnot(identical(select(NULL, op, list(), axis)$targets, as.list(ids[3L])))

  ledger <- getFromNamespace(".wb_operation_pack_v3_sparse_ledger", "scworkbench")
  grant <- list(maximum_per_query = 3L,
    grant_identity = list(scheme = "synthetic", sha256 = strrep("0", 64)))
  attr(grant, "operation_pack_v3_query_cells") <- c("a", "b", "c", "d")
  attr(grant, "operation_pack_v3_candidate_cells") <- c("w", "x", "y", "z")
  rows <- data.frame(query_cell_id = c("a", "a", "c"), neighbor_rank = c(1L, 2L, 1L),
    cell_id = c("w", "x", "x"), distance = c(0.1, 0.2, 0.1))
  run <- function(x, repr, bound = 3L, validate = ledger) {
    grant$representation <- repr
    grant$maximum_per_query <- bound
    value <- if (repr == "obs_table") list(table = x) else
      list(key = x$query_cell_id, cell_id = x$cell_id, value = x$distance)
    validate(value, grant)
  }
  reject <- function(expr, pattern) {
    err <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(err, "wb_operation_pack_v3_error"),
      identical(err$code, "PYBENCH_OUTPUT_INVALID"), identical(err$phase, "audit"),
      grepl(pattern, conditionMessage(err), fixed = TRUE))
  }
  # Native output validation keeps typed columns. A vector family carries
  # equivalent implicit ranks, and any distance change must still disagree.
  columns <- getFromNamespace(".wb_sparse_membership_columns", "scworkbench")
  table_edges <- run(rows, "obs_table", validate = columns)
  stopifnot(identical(table_edges, as.list(rows)),
    identical(table_edges, run(rows, "cell_vector_family", validate = columns)),
    !identical(table_edges, run(transform(rows, distance = distance + 1e-14),
      "cell_vector_family", validate = columns)))
  reject(run(transform(rows, neighbor_rank = c(1, 2.5, 1)), "obs_table"), "invalid ranks")
  reject(run(rows[c(1, 2, 1), ], "obs_table"), "duplicate")
  bulk <- getFromNamespace(".wb_operation_pack_v3_pseudobulk_observe", "scworkbench")
  bulk_grant <- list(query_cells = list("a", "c"), features = list("g"),
    aggregate = "mean", zero_neighbor_policy = "zero_rows_forbidden_v1",
    grant_identity = grant$grant_identity)
  bulk_rows <- data.frame(feature_id = "g", query_cell_id = c("a", "c"),
    n_neighbors = c(2L, 1L), aggregate = "mean", value = c(0.5, 0.1))
  observation <- getFromNamespace(".wb_sparse_membership_observation", "scworkbench")
  edges <- observation(table_edges, grant)
  stopifnot(identical(edges, run(rows, "obs_table")),
    identical(bulk(list(table = bulk_rows), bulk_grant, edges)$edge_ledger_identity,
      edges$edge_ledger_identity))
  reject(bulk(list(table = transform(bulk_rows, n_neighbors = 1L)), bulk_grant, edges),
    "authenticated membership")
  # Pre-optimization ledger hashes. The middle and final groups have zero rows.
  for (repr in c("obs_table", "cell_vector_family")) {
    out <- run(rows, repr)
    empty <- run(rows[0, ], repr)
    stopifnot(identical(out$edge_ledger_identity$sha256,
      "dc01653703b070078bc85039cb9403a9e140a294b8331ad185afb3de642af9a6"),
      identical(out$observation_identity$sha256,
      "de17315ceb927ca4df8a70ba4f1fab82f0b671dd19f71365d37b5610e1e7762b"),
      identical(empty$observation_identity$sha256,
      "eb61ec961381b17cb05fba9c31838762c668836b490969b8250cd4064ac5a503"),
      identical(run(rows[3, ], repr)$edge_count, 1L))
    reject(run(rows, repr, 1L), "exceeds its bound")
    reject(run(rows[c(1, 3, 2), ], repr), "authenticated query order")
    reject(run(rows[c(1, 1, 3), ], repr), "duplicate")
    reject(run(transform(rows, distance = c(0, -1, 0)), repr), "invalid")
    reject(run(transform(rows, query_cell_id = c("a", "a", "z")), repr), "unauthorized")
    reject(run(transform(rows, cell_id = c("w", "x", "a")), repr), "unauthorized")
  }
  for (r in list(c(1L, 3L, 1L), c(1L, 2L, 3L), c(2L, 1L, 1L)))
    reject(run(transform(rows, neighbor_rank = r), "obs_table"), "invalid ranks")

  # Cross a canonical table batch boundary. Recompute both hashes from
  # the public shape of the result, independently of the columnar encoding.
  sha <- getFromNamespace(".wb_operation_pack_sha256", "scworkbench")
  ids <- paste0("q\n", 1001:1)
  attr(grant, "operation_pack_v3_query_cells") <- ids
  attr(grant, "operation_pack_v3_candidate_cells") <- c("a\\b", "\u00e9\"")
  many <- data.frame(query_cell_id = ids, neighbor_rank = 1L,
    cell_id = rep_len(c("a\\b", "\u00e9\""), length(ids)),
    distance = rep_len(c(0, pi, 1e-306, .Machine$double.xmax), length(ids)))
  for (repr in c("obs_table", "cell_vector_family")) {
    obs <- run(many, repr)
    identity_hash <- obs$observation_identity$sha256
    obs$observation_identity <- NULL
    stopifnot(identical(obs$edge_ledger_identity$sha256, sha(obs$edge_ledger)),
      identical(identity_hash, sha(obs)))
    many_bad <- many
    many_bad$distance[1001L] <- 1e-310
    err <- tryCatch(run(many_bad, repr), error = identity)
    stopifnot(identical(err$code, "OPERATION_PACK_CANONICAL_NUMBER_RANGE"))
  }

  # Many non-lexicographic keys, including empty groups. Exercise the rank
  # check separately so this test never has to serialize a large edge ledger.
  ranks <- getFromNamespace(".wb_sparse_membership_ranks", "scworkbench")
  queries <- paste0("q", 30000:1)
  counts <- rep(c(0L, 1L, 21L), 10000L)
  query <- rep(queries, counts)
  expected <- rep(c(1L, 1:21), 10000L)
  stopifnot(identical(ranks(query, queries, NULL, 21L), expected),
            identical(ranks(query, queries, expected, 21L), expected))
  expected[length(expected)] <- 1L
  reject(ranks(query, queries, expected, 21L), "invalid ranks")
  TRUE
}
