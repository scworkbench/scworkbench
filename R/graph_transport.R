# Bounded component transport inside the existing private transition workspace.
# These hashes authenticate transport observations, never replace graph roots.
.wb_graph_partition <- function(component, first_ordinal, rows) {
  value <- list(schema = "scworkbench.graph.component_partition.v1",
    component = component, first_ordinal = first_ordinal,
    row_count = as.character(length(rows)), rows = rows)
  value$partition_identity <- .wb_graph_identity("scworkbench.graph.partition.v1", value)
  value
}

.wb_graph_chain_seed <- function(component) .wb_graph_identity(
  "scworkbench.graph.partition_chain.v1", list(
    schema = "scworkbench.graph.partition_chain.v1", component = component,
    partition_count = "0", previous = NULL))

.wb_graph_observations_new <- function() stats::setNames(lapply(
  c("header", .wb_graph_components()), function(component) list(rows = "0",
    partitions = "0", chain_identity = .wb_graph_chain_seed(component))),
  c("header", .wb_graph_components()))

.wb_graph_observe_part <- function(observations, part) {
  previous <- observations[[part$component]]
  .wb_graph_require(!is.null(previous) && identical(previous$rows, part$first_ordinal),
    "GRAPH_PART_ORDER_INVALID", "Repeated, missing or foreign partition.")
  count <- .wb_graph_add_count(previous$partitions, 1L)
  observations[[part$component]] <- list(
    rows = .wb_graph_add_count(previous$rows, .wb_graph_i64(part$row_count)),
    partitions = count, chain_identity = .wb_graph_identity(
      "scworkbench.graph.partition_chain.v1", list(
        schema = "scworkbench.graph.partition_chain.v1", component = part$component,
        partition_count = count, previous = previous$chain_identity,
        partition_identity = part$partition_identity)))
  observations
}

.wb_graph_partition_validate <- function(part, budgets) {
  .wb_graph_closed(part, c("schema", "component", "first_ordinal", "row_count",
    "rows", "partition_identity"), "graph partition")
  .wb_graph_require(identical(part$schema, "scworkbench.graph.component_partition.v1") &&
    .wb_graph_string(part$component) && part$component %in%
      c("header", .wb_graph_components()), "GRAPH_PART_ORDER_INVALID", "Unknown partition.")
  .wb_graph_i64(part$first_ordinal); .wb_graph_i64(part$row_count)
  .wb_graph_require(is.list(part$rows) && is.null(names(part$rows)) &&
    length(part$rows) > 0 && length(part$rows) <= budgets$partition_rows &&
    identical(part$row_count, as.character(length(part$rows))),
    "GRAPH_PART_ORDER_INVALID", "Incomplete partition rows.")
  .wb_graph_materialization_admit(part, budgets$partition_bytes)
  .wb_graph_identity_assert(part$partition_identity, "scworkbench.graph.partition.v1")
  preimage <- part; preimage$partition_identity <- NULL
  .wb_graph_require(identical(part$partition_identity,
    .wb_graph_identity("scworkbench.graph.partition.v1", preimage)),
    "GRAPH_CONTENT_IDENTITY_MISMATCH", "Partition bytes differ from its identity.")
  invisible(TRUE)
}

.wb_graph_ndjson_reader <- function(path, line_bytes) {
  .wb_graph_require(is.numeric(line_bytes) && length(line_bytes) == 1L &&
    is.finite(line_bytes) && line_bytes > 0 && line_bytes <= 2147483647,
    "GRAPH_RESOURCE_POLICY_INVALID", "Invalid transport record budget.")
  con <- file(path, "rb")
  closed <- FALSE; buffer <- raw()
  retire <- function() {if (!closed) close(con); closed <<- TRUE; invisible(TRUE)}
  next_line <- function() {
    .wb_graph_require(!closed, "GRAPH_READER_RETIRED", "Transport reader retired.")
    repeat {
      positions <- which(buffer == as.raw(10))
      if (length(positions)) {
        end <- positions[[1]]
        .wb_graph_require(end > 1L && end - 1L <= line_bytes,
          "GRAPH_RESOURCE_EXCEEDED", "Empty/oversized graph transport line.")
        raw_line <- buffer[seq_len(end - 1L)]
        .wb_graph_require(!any(raw_line == as.raw(0)), "GRAPH_PAYLOAD_INVALID",
          "Embedded NUL in graph transport; byte framing must not truncate payload evidence.")
        line <- iconv(rawToChar(raw_line), from = "UTF-8", to = "UTF-8", sub = NA_character_)
        .wb_graph_require(!is.na(line),
          "GRAPH_PAYLOAD_INVALID", "Graph transport record is not valid UTF-8.")
        buffer <<- if (end < length(buffer)) buffer[seq.int(end + 1L, length(buffer))] else raw()
        return(line)
      }
      .wb_graph_require(length(buffer) <= line_bytes,
        "GRAPH_RESOURCE_EXCEEDED", "Graph transport record exceeds byte budget before decoding.")
      chunk <- readBin(con, "raw", n = min(65536L, line_bytes + 1L - length(buffer)))
      if (!length(chunk)) {
        .wb_graph_require(!length(buffer), "GRAPH_READER_INCOMPLETE",
          "Interrupted graph transport: final newline missing.")
        retire(); return(NULL)
      }
      buffer <<- c(buffer, chunk)
    }
  }
  list(next_line = next_line, close = retire)
}

.wb_graph_import_parts <- function(path, budgets = list(), expected = NULL,
  connections = list(), cache_slots = 1L, .immutable_seal = FALSE,
  .compare_stage = NULL, .recovery = NULL, .snapshot_binding = NULL) {
  producer_budgets <- .wb_graph_budgets(budgets)
  budgets <- producer_budgets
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
  # Recorded transport frames belong to their producer grant. An unrelated
  # graph's smaller page limit cannot change that already-issued framing.
  # Keep the effective SQL page policy, and admit the producer frame within
  # the remaining aggregate working-memory envelope before decoding it.
  frame_budgets <- budgets
  frame_budgets$partition_rows <- producer_budgets$partition_rows
  frame_budgets$partition_bytes <- min(producer_budgets$partition_bytes,
    floor((as.numeric(budgets$memory_bytes) - budgets$sqlite_cache_kib * 1024) / 8))
  frame_budgets <- .wb_graph_budgets(frame_budgets)
  state <- if (is.environment(.recovery) && isTRUE(.immutable_seal) && is.null(.compare_stage))
    .wb_graph_snapshot_restore(.recovery, budgets, cache_kib, .snapshot_binding)
  restored <- !is.null(state)
  reader <- if (!restored) .wb_graph_ndjson_reader(path, frame_budgets$partition_bytes)
  succeeded <- FALSE
  comparing <- !is.null(.compare_stage)
  .wb_graph_require(!comparing || !isTRUE(.immutable_seal), "GRAPH_PAYLOAD_INVALID",
    "Promotion comparison cannot issue a fresh handoff.")
  before <- if (comparing) .wb_promotion_graph_source_guard(.compare_stage) else NULL
  if (comparing) .wb_graph_require(!is.null(before), "GRAPH_PAYLOAD_INVALID",
    "Promotion comparison requires the actual immutable completed source.")
  counts_seen <- stats::setNames(rep("0", length(.wb_graph_components())), .wb_graph_components())
  component_seen <- 1L
  on.exit({
    if (!restored) reader$close()
    if (!succeeded && !comparing && !is.null(state)) .wb_graph_stage_discard(state)
  }, add = TRUE)
  # Transport and receipt digests bind the partition chain. Independently
  # recompute SQL identities and check actual row counts on both routes.
  observations <- if (restored) .recovery$observations else .wb_graph_observations_new()
  first <- !restored
  while (!restored) {
    line <- reader$next_line()
    if (is.null(line)) break
    part <- .wb_graph_parse_partition(line, frame_budgets$partition_bytes)
    .wb_graph_partition_validate(part, frame_budgets)
    if (first) {
      .wb_graph_require(part$component == "header" && part$first_ordinal == "0" &&
        part$row_count == "1", "GRAPH_PART_ORDER_INVALID", "Header must occur once first.")
      header <- part$rows[[1]]
      .wb_graph_closed(header, c("schema", "direction_mode"), "graph header")
      .wb_graph_require(identical(header$schema, "scworkbench.graph.content.v1"),
        "GRAPH_VERSION_UNSUPPORTED", "Unsupported graph content header.")
      if (comparing) {
        # A fresh immutable reader observes actual file bytes rather than a
        # potentially stale page cache on the session's long-lived connection.
        state <- list2env(as.list.environment(.compare_stage, all.names = TRUE), parent = emptyenv())
        state$con <- .wb_sqlite_connect_immutable(state$path, bigint = "character", cache_size = -cache_kib)
        on.exit(DBI::dbDisconnect(state$con), add = TRUE)
        attr(state$con, "wb_graph_owned_stage") <- TRUE
        .wb_graph_configure(state$con, budgets, cache_kib)
        state$con@ref$wb_graph_policy <- budgets
        state$con@ref$wb_graph_cache_kib <- cache_kib
        direction <- DBI::dbGetQuery(state$con,
          "SELECT direction_mode FROM artifact_graph_meta WHERE artifact_id='staged';")$direction_mode
        .wb_graph_require(identical(direction, header$direction_mode),
          "GRAPH_SEAL_MISMATCH", "Transport direction differs from actual source.")
      } else state <- .wb_graph_stage_new(header$direction_mode, budgets, cache_kib)
      first <- FALSE
    } else {
      .wb_graph_require(part$component != "header", "GRAPH_PART_ORDER_INVALID", "Repeated header.")
      .wb_graph_rows_validate(part$component, part$rows, frame_budgets$partition_bytes)
      component <- part$component
      encoded <- NULL
      if (comparing || length(part$rows) > budgets$partition_rows ||
          frame_budgets$partition_bytes > budgets$partition_bytes) {
        encoded <- .wb_graph_rows_json(component, part$rows, frame_budgets$partition_bytes)
        if (is.null(encoded)) encoded <- vapply(part$rows, .wb_operation_pack_canonical_json, character(1))
      }
      if (comparing) {
        index <- match(component, .wb_graph_components())
        .wb_graph_require(index >= component_seen &&
          identical(part$first_ordinal, counts_seen[[component]]),
          "GRAPH_PART_ORDER_INVALID", "Comparison partition is repeated, missing or reordered.")
      }
      consumed <- 0L
      while (consumed < length(part$rows)) {
        ordinal <- .wb_graph_add_count(part$first_ordinal, consumed)
        page_rows <- min(length(part$rows)-consumed, budgets$partition_rows)
        if (comparing) {
          actual <- .wb_graph_page(state$con, "staged", component, ordinal,
            page_rows, budgets$partition_bytes)
          n <- nrow(actual)
          .wb_graph_require(n > 0L, "GRAPH_SEAL_MISMATCH",
            "Transport records exceed the actual source rows.")
          stored <- if (.wb_graph_json_rows_valid(component, actual$record_json, budgets$partition_bytes))
            actual$record_json else vapply(actual$record_json, function(text)
              .wb_operation_pack_canonical_json(.wb_graph_parse(text)), character(1))
          selected <- seq.int(consumed+1L, length.out=n)
          .wb_graph_require(identical(as.character(actual$row_ordinal), as.character(
            .wb_graph_i64(ordinal) + bit64::as.integer64(seq_len(n)-1L))) &&
            identical(unname(stored), unname(encoded[selected])), "GRAPH_SEAL_MISMATCH",
            "Transport records differ from the actual source rows.")
        } else {
          # Default imports also retain producer framing while writing only
          # effective, bounded SQL parts. Observation chains remain framed by
          # the original transport, never these private storage pieces.
          n <- page_rows
          if (!is.null(encoded)) {
            sizes <- nchar(encoded[seq.int(consumed+1L,length.out=page_rows)], type="bytes")
            n <- sum(cumsum(sizes) <= budgets$partition_bytes)
          }
          .wb_graph_require(n > 0L, "GRAPH_RESOURCE_EXCEEDED",
            "Single graph record exceeds the effective SQL-part budget.")
          selected <- seq.int(consumed+1L, length.out=n)
          .wb_graph_append(state, component,
            if (consumed == 0L && n == length(part$rows)) part$rows else part$rows[selected], ordinal)
        }
        consumed <- consumed + n
      }
      if (comparing) {
        counts_seen[[component]] <- .wb_graph_add_count(part$first_ordinal, length(part$rows))
        component_seen <- index
      }
    }
    observations <- .wb_graph_observe_part(observations, part)
    .wb_progress_units(paste("read graph", part$component), observations[[part$component]]$rows,
      if (is.list(expected) && is.list(expected$component_counts)) expected$component_counts[[part$component]])
  }
  .wb_graph_require(!first, "GRAPH_READER_INCOMPLETE", "Missing graph header.")
  if (isTRUE(.immutable_seal) && !restored) {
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
    if (restored) .wb_graph_require(identical(handoff_bytes$sha256, .recovery$snapshot$database),
      "GRAPH_SEAL_MISMATCH", "Graph snapshot changed before verification.")
    .wb_graph_require(!is.null(handoff_bytes), "GRAPH_PAYLOAD_INVALID",
      "Cannot observe the quiescent graph stage before semantic validation.")
  }
  identity <- .wb_graph_sql_identities(state$con, "staged", budgets)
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
      "GRAPH_SEAL_MISMATCH", "Imported SQL counts disagree with the complete declared output seal.")
    .wb_graph_require(identical(.wb_operation_pack_canonical_json(observations),
      .wb_operation_pack_canonical_json(expected$component_observations)),
      "GRAPH_SEAL_MISMATCH", "Imported partitions disagree with independently issued observation.")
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

.wb_graph_export_parts <- function(con, artifact_id, path, budgets = list()) {
  budgets <- .wb_graph_budgets(budgets)
  link <- Sys.readlink(path)
  .wb_graph_require(!file.exists(path) && (is.na(link) || !nzchar(link)),
    "GRAPH_WRITER_RETIRED", "Graph transport destination already exists.")
  .wb_graph_require(budgets$partition_bytes > 1024,
    "GRAPH_RESOURCE_EXCEEDED", "Partition budget cannot admit the transport envelope.")
  output <- file(path, "wb"); succeeded <- FALSE
  on.exit({close(output); if (!succeeded && file.exists(path)) unlink(path)}, add = TRUE)
  observations <- .wb_graph_observations_new()
  emit <- function(part) {
    .wb_graph_partition_validate(part, budgets)
    writeBin(charToRaw(paste0(.wb_graph_partition_encode(part), "\n")), output)
    observations <<- .wb_graph_observe_part(observations, part)
    .wb_progress_units(paste("wrote graph", part$component), observations[[part$component]]$rows)
  }
  mode <- DBI::dbGetQuery(con, "SELECT direction_mode FROM artifact_graph_meta WHERE artifact_id=?;",
    params = list(artifact_id))$direction_mode[[1]]
  emit(.wb_graph_partition("header", "0", list(list(
    schema = "scworkbench.graph.content.v1", direction_mode = mode))))
  for (component in .wb_graph_components()) .wb_graph_scan(con, artifact_id, component,
    function(rows) emit(.wb_graph_partition(component, as.character(rows$row_ordinal[[1]]),
      .wb_graph_parse_rows(component, rows$record_json, budgets$partition_bytes))), page = budgets$partition_rows,
    bytes = budgets$partition_bytes - 1024)
  succeeded <- TRUE
  observations
}
