test_sparse_membership_ledger_contract <- function() {
  ledger <- getFromNamespace(".wb_operation_pack_v3_sparse_ledger", "scworkbench")
  grant <- list(maximum_per_query = 3L,
    grant_identity = list(scheme = "synthetic", sha256 = strrep("0", 64)))
  attr(grant, "operation_pack_v3_query_cells") <- c("a", "b", "c", "d")
  attr(grant, "operation_pack_v3_candidate_cells") <- c("w", "x", "y", "z")
  rows <- data.frame(query_cell_id = c("a", "a", "c"), neighbor_rank = c(1L, 2L, 1L),
    cell_id = c("w", "x", "x"), distance = c(0.1, 0.2, 0.1))
  run <- function(x, repr, bound = 3L) {
    grant$representation <- repr
    grant$maximum_per_query <- bound
    value <- if (repr == "obs_table") list(table = x) else
      list(key = x$query_cell_id, cell_id = x$cell_id, value = x$distance)
    ledger(value, grant)
  }
  reject <- function(expr, pattern) {
    err <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(err, "wb_operation_pack_v3_error"),
      identical(err$code, "PYBENCH_OUTPUT_INVALID"), identical(err$phase, "audit"),
      grepl(pattern, conditionMessage(err), fixed = TRUE))
  }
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
