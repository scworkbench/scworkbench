# Current typed-space and sparse-membership contracts.

.wb_operation_pack_v3_space_matrix <- function(value) {
  if (is.matrix(value)) return(value)
  if (is.data.frame(value)) return(.wb_as_coord_matrix(value))
  .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
    "Typed-space source is not a supported logical space view.",
    "resolution")
}

.wb_operation_pack_v3_selector_values <- function(bundle, value, parameter,
                                                     default_all = FALSE) {
  universe <- as.character(wb_cells(bundle, cell_set = "all"))
  if (is.null(value)) {
    if (!isTRUE(default_all)) .wb_operation_pack_v3_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Cell selector parameter '", parameter, "' is required."),
      "resolution")
    return(universe)
  }
  raw <- if (is.list(value) && !is.null(value$cell_set)) value$cell_set else
    value
  if (is.list(raw) && is.null(raw$cell_set)) raw <- as.character(unlist(raw,
    use.names = FALSE))
  if (is.character(raw) && length(raw) > 1L && anyDuplicated(raw))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Cell selector parameter '", parameter,
        "' contains duplicate identifiers."), "resolution")
  known <- tryCatch(as.character(wb_cell_sets(bundle)), error = function(e)
    character())
  symbolic <- is.character(raw) && length(raw) == 1L &&
    (startsWith(raw, "set:") || raw %in% c("core", "all", known))
  if (is.character(raw) && !symbolic && length(setdiff(raw, universe)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Cell selector parameter '", parameter,
        "' contains cells outside the declared bundle universe."),
      "resolution")
  selected <- tryCatch(.wb_resolve_group_cells(bundle, raw, universe),
    error = function(error) .wb_operation_pack_v3_error(
      "PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Cell selector parameter '", parameter, "' is invalid: ",
        conditionMessage(error)), "resolution"))
  selected <- as.character(selected)
  if (!length(selected) || anyNA(selected) || any(!nzchar(selected)) ||
      anyDuplicated(selected) || length(setdiff(selected, universe)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Cell selector parameter '", parameter,
        "' did not resolve to a nonempty unique bundle-cell axis."),
      "resolution")
  selected
}

# An absent optional selector refers to the entire ordered space in the
# invocation's authenticated inputs. Only the ordinary, unrestricted array
# contract can use this shorthand. More specific schemas still validate every
# resolved ID, and a sliced/reordered source must keep its literal selection.
.wb_pack_implicit_space_axis <- function(operation, parameter, bound) {
  if (!length(operation$cell_selector_axes) || !nzchar(parameter)) return(NULL)
  schema <- operation$params_schema
  property <- schema$properties[[parameter]]
  if (!("array" %in% unlist(property$type)) ||
      parameter %in% unlist(schema$required) ||
      length(setdiff(names(schema), c("type", "required", "properties", "additionalProperties"))) ||
      any(vapply(c(operation$parameter_bindings, operation$retained_parameters),
        function(x) identical(x$parameter, parameter), logical(1))) ||
      length(setdiff(names(property), c("type", "items", "minItems", "uniqueItems"))) ||
      !identical(property$items$type, "string") ||
      length(setdiff(names(property$items), c("type", "minLength"))) ||
      (property$minItems %||% 0) > 1 || (property$items$minLength %||% 0) > 1)
    return(NULL)
  declared <- Filter(function(x) identical(x$parameter, parameter),
    operation$cell_selector_axes)
  if (length(declared) != 1L || !isTRUE(declared[[1L]]$default_all_cells)) return(NULL)
  reads <- Filter(function(x) identical(x$selection$parameter, parameter),
    operation$space_reads)
  if (length(reads) != 1L) return(NULL)
  space <- bound[[reads[[1L]]$input]]
  if (identical(space$cell_id, attr(space, "native_space_plan", exact = TRUE)$meta$cell_ids))
    space$cell_id
}

.wb_operation_pack_v3_bind_cell_selectors <- function(bundle, operation,
                                                        params, bound) {
  for (declaration in operation$cell_selector_axes) {
    parameter <- declaration$parameter
    value <- params[[parameter]]
    if (is.null(value) && isTRUE(declaration$default_all_cells)) {
      if (!is.null(.wb_pack_implicit_space_axis(operation, parameter, bound))) {
        params[[parameter]] <- NULL
        next
      }
      reads <- Filter(function(read) identical(read$selection$parameter, parameter),
        operation$space_reads)
      .wb_operation_pack_assert(length(reads) == 1L, "PRIMITIVE_SELECTION_INVALID",
        "A default cell selector requires one matching space read.")
      cells <- bound[[reads[[1L]]$input]]$cell_id
    } else {
      cells <- .wb_operation_pack_v3_selector_values(bundle, value, parameter)
    }
    params[[parameter]] <- unname(as.list(cells))
  }
  params
}

# Preserve the pack runner ABI without putting the expanded defaults in the
# invocation, retained parameters or provenance.
.wb_pack_runner_params <- function(request, operation) {
  params <- .wb_operation_pack_v2_deep_copy(request$params)
  for (read in operation$space_reads) {
    key <- read$selection$parameter
    if (!is.null(key) && is.null(params[[key]]))
      params[[key]] <- unname(as.list(attr(request, "space_reads")[[read$name]]$cells))
  }
  .wb_pack_typed_params(params, operation$params_schema)
}

.wb_operation_pack_v3_space_content <- function(values, cells) {
  values <- .wb_operation_pack_v3_space_matrix(values)
  # Values are already a bounded reader block. Reuse the existing row-major
  # numeric encoder, not one R list per row/scalar. This emits the SAME sorted
  # canonical preimage; unsupported carriers/options keep the entire old path.
  # Keep all failed candidate temporaries local and released before fallback.
  bytes <- (function() {
    if (is.object(values) || !typeof(values) %in% c("integer", "double") ||
        length(values) > 131072L || !is.character(cells) ||
        !is.null(attributes(cells)) ||
        !exists("C_scwb_canonical_numeric_array", inherits = TRUE) ||
        !identical(getOption("OutDec", "."), ".") ||
        !identical(Sys.localeconv()[["decimal_point"]], ".")) return(NULL)
    limit <- getOption("scworkbench.max_dense_materialize_mb", 256)
    if (!is.null(attributes(limit)) || !is.numeric(limit) || length(limit) != 1L ||
        !is.finite(limit) || limit <= 0) return(NULL)
    available <- min(32 * 1024^2, limit * 1024^2 / 4)
    base <- 65536 + 256 * as.double(length(values)) + 64 * as.double(length(cells))
    if (!is.finite(base) || base > available) return(NULL)
    reservation <- base + 8 * .wb_operation_pack_space_json_bound(cells)
    if (!is.finite(reservation) || reservation > available) return(NULL)
    rows <- .Call(C_scwb_canonical_numeric_array, values, TRUE)
    if (is.null(rows)) return(NULL)
    encode <- .wb_operation_pack_canonical_json
    paste0('{"cell_id":', encode(unname(as.list(cells))),
      ',"dimensions":', encode(unname(as.list(as.integer(dim(values))))),
      ',"schema":', encode("scworkbench.operation_pack.space_slice.content.v1"),
      ',"values":', rows, '}')
  })()
  if (!is.null(bytes)) return(list(
    scheme = "scworkbench.operation_pack.space_slice.content.v1",
    sha256 = digest::digest(enc2utf8(bytes), algo = "sha256", serialize = FALSE)))
  .wb_operation_pack_v2_identity_plain(
    "scworkbench.operation_pack.space_slice.content.v1", list(
      schema = "scworkbench.operation_pack.space_slice.content.v1",
      dimensions = unname(as.list(as.integer(dim(values)))),
      cell_id = unname(as.list(as.character(cells))),
      values = lapply(seq_len(nrow(values)), function(i)
        unname(as.list(as.numeric(values[i, ]))))))
}

.wb_operation_pack_v3_space_source_content <- function(bundle, space_id, cells) {
  if (identical(.Platform$OS.type, "unix") && .wb_space_payload_exists(bundle,space_id)) {
    plan <- .wb_space_payload_reader(bundle, space_id)
    on.exit(plan$close(), add = TRUE)
    return(.wb_operation_pack_space_semantic_identity(cells,
      plan$dimensions[[2L]], plan$read, plan))
  }
  .wb_operation_pack_v3_space_content(wb_space(bundle, space_id, cells = cells), cells)
}

.wb_operation_pack_v3_full_space_assert_current <- function(bundle, space_id,
    expected_semantic_identity = NULL, cells = NULL,
    expected_provenance_identity = NULL, phase = "resolution") {
  observed <- tryCatch({
    plan <- if (.wb_space_payload_exists(bundle,space_id)) .wb_space_payload_reader(bundle,space_id) else NULL
    if (!is.null(plan)) on.exit(plan$close(),add=TRUE)
    provenance <- .wb_prov_payload_identity(bundle, wb_prim_space(space_id))
    semantic <- if (is.null(cells)) NULL else if (!is.null(plan))
      .wb_operation_pack_space_semantic_identity(cells,plan$dimensions[[2L]],plan$read,plan) else
      .wb_operation_pack_v3_space_source_content(bundle,space_id,cells)
    if (!is.null(plan)) plan$guard()
    list(provenance = provenance, semantic = semantic)
  }, error = identity)
  if (inherits(observed, "error") ||
      (!is.null(expected_semantic_identity) && !identical(
        observed$semantic, expected_semantic_identity)) ||
      (!is.null(expected_provenance_identity) && !identical(
        list(scheme = as.character(observed$provenance$
          content_identity_scheme)[1], sha256 = as.character(
            observed$provenance$content_sha256)[1]),
        expected_provenance_identity)))
    .wb_operation_pack_v3_error("PYBENCH_INPUT_IDENTITY_MISMATCH",
      paste0("Full typed-space source '", space_id,
        "' differs from its authenticated content identity."), phase)
  invisible(TRUE)
}


# Invocation-private issued plans alone permit byte-authority consolidation.
# Recovered/deserialized requests have no closures and use the old semantic
# checks. Full authentication is the default, including publication. Only the
# executor's freshly issued native-R predispatch call selects the light guard.


# Authenticate group order before using run lengths. Empty query groups
# contribute no ranks, and each nonempty group starts at one.
.wb_sparse_membership_ranks <- function(query, queries, rank, bound) {
  counts <- tabulate(match(query, queries), nbins = length(queries))
  if (!identical(query, rep(queries, times = counts)))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Sparse membership rows are not grouped in authenticated query order.",
      "audit")
  expected <- sequence(counts)
  if (any(counts > bound) || (!is.null(rank) && !identical(rank, expected)))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Sparse membership exceeds its bound or has invalid ranks.", "audit")
  expected
}

# Native sparse outputs are sealed by their ordinary payload identities.
# Validate and compare their edge columns directly, without rebuilding each
# row as a list or emitting an unused second identity over JSON.
.wb_sparse_membership_columns <- function(value, grant) {
  representation <- as.character(grant$representation)[1]
  if (identical(representation, "obs_table")) {
    table <- value$table
    required <- c("query_cell_id", "neighbor_rank", "cell_id", "distance")
    if (!is.data.frame(table) || !all(required %in% names(table)))
      .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
        "Sparse neighbor table lacks its required edge columns.", "audit")
    query <- as.character(table$query_cell_id)
    rank <- as.integer(table$neighbor_rank)
    if (!is.numeric(table$neighbor_rank) || anyNA(rank) ||
        any(table$neighbor_rank != rank))
      .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
        "Sparse membership has invalid ranks.", "audit")
    cell <- as.character(table$cell_id)
    distance <- as.numeric(table$distance)
  } else {
    query <- as.character(value$key %||% character())
    cell <- as.character(value$cell_id %||% character())
    distance <- as.numeric(value$value %||% numeric())
    # A vector family carries ranks implicitly in its row order.
    rank <- NULL
  }
  queries <- attr(grant, "operation_pack_v3_query_cells")
  candidates <- attr(grant, "operation_pack_v3_candidate_cells")
  query_index <- match(query, queries)
  cell_index <- match(cell, candidates)
  if (length(query) != length(cell) || length(query) != length(distance) ||
      (!is.null(rank) && length(query) != length(rank)) || anyNA(query) || anyNA(cell) ||
      anyNA(rank) || any(!is.finite(distance)) || any(distance < 0) ||
      anyNA(query_index) || anyNA(cell_index) ||
      .wb_sparse_membership_duplicates(query_index, cell_index))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Sparse membership has invalid, duplicate, or unauthorized edges.",
      "audit")
  rank <- .wb_sparse_membership_ranks(query, queries, rank,
    min(as.integer(grant$maximum_per_query), length(candidates)))
  # Preserve the canonical v1 value domain even on paths without a ledger.
  # Only values near/below the lower exponent boundary need decimal rounding.
  for (d in unique(distance[distance > 0 & distance < 1e-307]))
    .wb_operation_pack_canonical_number(.wb_operation_pack_number_token(d))
  ids <- unique(c(unique(query), unique(cell)))
  invalid <- which(is.na(iconv(ids, from = "", to = "UTF-8", sub = NA_character_)))
  if (length(invalid)) .wb_operation_pack_canonical_string(ids[[invalid[[1L]]]])
  list(query_cell_id = query, neighbor_rank = rank, cell_id = cell, distance = distance)
}

# Sort integer indexes only. No concatenated cell names or delimiter ambiguity.
.wb_sparse_membership_duplicates <- function(query, cell) {
  if (length(query) < 2L) return(FALSE)
  index <- order(query, cell, method = "radix")
  left <- index[-length(index)]
  right <- index[-1L]
  any(query[left] == query[right] & cell[left] == cell[right])
}

.wb_operation_pack_v3_sparse_ledger <- function(value, grant) {
  .wb_sparse_membership_observation(.wb_sparse_membership_columns(value, grant), grant)
}

# Only consumers that request a v1 observation (including pseudobulk) need
# its explicit row list and historical canonical digest.
.wb_sparse_membership_observation <- function(columns, grant) {
  query <- columns$query_cell_id
  rank <- columns$neighbor_rank
  cell <- columns$cell_id
  distance <- columns$distance
  ledger <- unname(Map(function(q, r, c, d) list(query_cell_id = q,
    neighbor_rank = as.integer(r), cell_id = c, distance = unname(d)),
    query, rank, cell, distance))
  # These same four normalized vectors define the returned row lists. Encode
  # their columnar view once, using the canonical encoder's bounded batches.
  # Keep the bytes local to this validation, including for sibling outputs.
  canonical <- .wb_operation_pack_canonical_json
  edges <- canonical(data.frame(query_cell_id = query, neighbor_rank = rank,
    cell_id = cell, distance = distance, stringsAsFactors = FALSE, row.names = NULL))
  hash <- function(bytes) {
    .wb_require_pkg("digest", "operation-pack canonical identity")
    digest::digest(bytes, algo = "sha256", serialize = FALSE)
  }
  out <- list(schema = "scworkbench.operation_pack.sparse_membership_observation.v1",
    grant_identity = .wb_operation_pack_v3_unscoped_identity(
      grant$grant_identity), edge_count = as.integer(length(ledger)),
    edge_ledger = ledger,
    edge_ledger_identity = list(
      scheme = "scworkbench.operation_pack.sparse_edge_ledger.v1", sha256 = hash(edges)),
    status = "validated")
  # The observation covers the complete array as well as its identity.
  # Keys are fixed ASCII schema fields. Encode all other values normally.
  fields <- vapply(sort(names(out), method = "radix"), function(key)
    paste0(canonical(key), ":", if (key == "edge_ledger") edges else canonical(out[[key]])),
    character(1))
  observation <- enc2utf8(paste0("{", paste(fields, collapse = ","), "}"))
  out$observation_identity <- list(scheme = out$schema,
    scope = "observation excluding observation_identity", sha256 = hash(observation))
  out
}

.wb_operation_pack_v3_pseudobulk_observe <- function(value, grant,
                                                       sparse_observation) {
  table <- value$table
  required <- c("feature_id", "query_cell_id", "n_neighbors", "aggregate",
    "value")
  if (!is.data.frame(table) || !all(required %in% names(table)))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Pseudobulk table lacks its required columns.", "audit")
  query <- as.character(unlist(grant$query_cells, use.names = FALSE))
  features <- as.character(unlist(grant$features, use.names = FALSE))
  expected_query <- rep(query, each = length(features))
  expected_features <- rep(features, times = length(query))
  ledger <- sparse_observation$edge_ledger
  counts <- tabulate(match(vapply(ledger, `[[`, character(1),
    "query_cell_id"), query), nbins = length(query))
  zero_neighbor_policy <- as.character(grant$zero_neighbor_policy)[1]
  if (!identical(zero_neighbor_policy, "zero_rows_forbidden_v1"))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Pseudobulk grant has an unknown zero-neighbor policy.", "audit")
  if (any(counts == 0L))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      paste0("Pseudobulk membership leaves authenticated queries without ",
        "neighbors under zero_rows_forbidden_v1."), "audit")
  if (!identical(as.character(table$query_cell_id), expected_query) ||
      !identical(as.character(table$feature_id), expected_features) ||
      !identical(as.integer(table$n_neighbors), rep(as.integer(counts),
        each = length(features))) ||
      any(as.character(table$aggregate) != as.character(grant$aggregate)) ||
      any(!is.finite(as.numeric(table$value))))
    .wb_operation_pack_v3_error("PYBENCH_OUTPUT_INVALID",
      "Pseudobulk rows differ from the authenticated membership and axes.",
      "audit")
  out <- list(schema = "scworkbench.operation_pack.pseudobulk_observation.v1",
    grant_identity = .wb_operation_pack_v3_unscoped_identity(
      grant$grant_identity),
    edge_ledger_identity = sparse_observation$edge_ledger_identity,
    row_count = as.integer(nrow(table)), aggregate = grant$aggregate,
    status = "validated")
  out$observation_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.pseudobulk_observation.v1",
    "observation excluding observation_identity", out)
  out
}
