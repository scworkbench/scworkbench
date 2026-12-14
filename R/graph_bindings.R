.wb_graph_identity_assert <- function(value, scheme) {
  .wb_graph_closed(value, c("scheme", "sha256"), "identity")
  .wb_graph_require(identical(value$scheme, scheme) && is.character(value$sha256) &&
    length(value$sha256) == 1L && !is.na(value$sha256) &&
    grepl("^[0-9a-f]{64}$", value$sha256), "GRAPH_IDENTITY_INVALID", scheme)
  invisible(TRUE)
}

.wb_graph_binding_header_validate <- function(binding) {
  .wb_graph_closed(binding, c("binding_id", "axis_kind", "source_ref",
    "source_snapshot_identity", "axis_content_identity", "axis_order_identity"), "binding")
  .wb_graph_require(.wb_graph_string(binding$binding_id) &&
    .wb_graph_string(binding$axis_kind) && binding$axis_kind %in% c("cell", "feature"),
    "GRAPH_BINDINGS_INVALID", "Invalid binding ID/axis kind.")
  .wb_graph_closed(binding$source_ref, c("kind", "source_id"), "source reference")
  .wb_graph_require(.wb_graph_string(binding$source_ref$source_id) &&
    .wb_graph_string(binding$source_ref$kind) && binding$source_ref$kind %in%
      c("matrix", "retained_cell_axis") &&
    (binding$axis_kind == "cell" || binding$source_ref$kind == "matrix"),
    "GRAPH_BINDINGS_INVALID", "Invalid source reference.")
  .wb_graph_identity_assert(binding$source_snapshot_identity,
    "scworkbench.provenance.snapshot_head.v1")
  .wb_graph_identity_assert(binding$axis_content_identity,
    "scworkbench.graph.source-axis-content.canonical-json.v1")
  .wb_graph_identity_assert(binding$axis_order_identity,
    paste0("scworkbench.", binding$axis_kind, "_order.v1"))
  invisible(TRUE)
}

.wb_graph_bindings_validate <- function(bindings, node_ids) {
  bindings <- .wb_graph_records(bindings)
  binding_ids <- character(length(bindings))
  for (i in seq_along(bindings)) {
    binding <- bindings[[i]]
    .wb_graph_closed(binding, c("binding_id", "axis_kind", "source_ref",
      "source_snapshot_identity", "axis_content_identity", "axis_order_identity", "mapping"),
      "binding with mapping")
    .wb_graph_binding_header_validate(binding[setdiff(names(binding), "mapping")])
    binding_ids[[i]] <- binding$binding_id
    mapping <- .wb_graph_records(binding$mapping)
    nodes <- axes <- character(length(mapping))
    for (j in seq_along(mapping)) {
      .wb_graph_closed(mapping[[j]], c("node_id", "axis_id"), "mapping")
      .wb_graph_require(.wb_graph_string(mapping[[j]]$node_id) &&
        .wb_graph_string(mapping[[j]]$axis_id), "GRAPH_BINDINGS_INVALID", "Invalid mapping IDs.")
      nodes[[j]] <- mapping[[j]]$node_id; axes[[j]] <- mapping[[j]]$axis_id
    }
    positions <- match(nodes, node_ids)
    .wb_graph_require(!anyNA(positions) && !anyDuplicated(nodes) && !anyDuplicated(axes) &&
      identical(order(positions), seq_along(positions)), "GRAPH_BINDINGS_INVALID",
      "Mappings must be injective within a binding and follow graph node order.")
  }
  .wb_graph_require(!anyDuplicated(binding_ids), "GRAPH_BINDINGS_INVALID", "Duplicate binding IDs.")
  invisible(TRUE)
}

#' Compute a Graph's Logical Identities
#' @param graph Graph primitive. Hash equality does not confer source authority.
#' @return Content, binding and path-free retained-descriptor identities and preimage.
#' @export
wb_graph_identity <- function(graph) {
  wb_graph_validate(graph)
  content <- .wb_graph_content_identity(graph$content)
  binding <- .wb_graph_identity("scworkbench.graph.axis-bindings.canonical-json.v1",
    list(schema = "scworkbench.graph.axis-bindings.v1", graph_content_identity = content,
      bindings = graph$associations))
  descriptor <- list(schema = "scworkbench.graph.retained-descriptor.v1",
    content_identity = content, binding_identity = binding,
    binding_count = length(graph$associations))
  list(content_identity = content, binding_identity = binding, descriptor = descriptor,
    descriptor_identity = .wb_graph_identity(
      "scworkbench.graph.retained-descriptor.canonical-json.v1", descriptor))
}

.wb_graph_validate_sql_bindings <- function(con, artifact_id, budgets) {
  database <- DBI::dbGetQuery(con, "PRAGMA database_list;")
  database_path <- database$file[database$name == "main"][[1L]]
  .wb_graph_scan(con, artifact_id, "bindings", function(rows) {
    for (row in seq_len(nrow(rows))) {
      header <- .wb_graph_parse(rows$record_json[[row]])
      .wb_graph_require(identical(header$binding_ordinal,
        as.character(rows$row_ordinal[[row]])), "GRAPH_BINDINGS_INVALID", "Binding ordinal mismatch.")
      header$binding_ordinal <- NULL
      .wb_graph_binding_header_validate(header)
      previous_node <- bit64::as.integer64(-1)
      expected_mapping <- "0"
      # Existence/order use the authoritative graph rows, not a full node list.
      query <- paste0("SELECT m.record_json,n.row_ordinal node_ordinal FROM artifact_graph_rows m ",
        "LEFT JOIN artifact_graph_rows n ON n.artifact_id=m.artifact_id AND n.component='nodes' ",
        "AND json_extract(n.record_json,'$.node_id')=json_extract(m.record_json,'$.node_id') ",
        "WHERE m.artifact_id=? AND m.component='binding_mappings' ",
        "AND json_extract(m.record_json,'$.binding_id')=? ORDER BY m.row_ordinal;")
      cursor <- DBI::dbSendQuery(con, query, params = list(artifact_id, header$binding_id))
      tryCatch(repeat {
        if (as.numeric(expected_mapping) %% budgets$partition_rows == 0)
          .wb_graph_transient_admit(budgets, database_path)
        # Stored JSON may be valid but whitespace-padded up to the per-record
        # byte ceiling. A row-count-only cursor could multiply this by hundreds.
        batch <- DBI::dbFetch(cursor, n = 1L)
        if (!nrow(batch)) break
        .wb_graph_storage_fault("binding_mapping_batch", list(rows = nrow(batch),
          encoded_bytes = sum(nchar(batch$record_json, type = "bytes"))))
        for (i in seq_len(nrow(batch))) {
          mapping <- .wb_graph_parse(batch$record_json[[i]])
          .wb_graph_row_validate("binding_mappings", mapping)
          .wb_graph_require(identical(mapping$mapping_ordinal, expected_mapping),
            "GRAPH_BINDINGS_INVALID", "Missing/reordered binding mapping ordinal.")
          expected_mapping <- .wb_graph_add_count(expected_mapping, 1L)
          node <- bit64::as.integer64(batch$node_ordinal[[i]])
          .wb_graph_require(!is.na(node) && node > previous_node,
            "GRAPH_BINDINGS_INVALID", "Foreign or reordered mapped graph node.")
          previous_node <- node
        }
      }, finally = DBI::dbClearResult(cursor))
    }
  }, page = budgets$partition_rows, bytes = budgets$partition_bytes)
  bad <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows m ",
    "LEFT JOIN artifact_graph_rows b ON b.artifact_id=m.artifact_id AND b.component='bindings' ",
    "AND json_extract(b.record_json,'$.binding_id')=json_extract(m.record_json,'$.binding_id') ",
    "WHERE m.artifact_id=? AND m.component='binding_mappings' AND b.row_ordinal IS NULL LIMIT 1;"),
    params = list(artifact_id))
  .wb_graph_require(!nrow(bad), "GRAPH_BINDINGS_INVALID", "Mapping without a binding.")
  invisible(TRUE)
}

.wb_graph_token_hash <- function(emitter, budgets, scratch_path = NULL) {
  # Feed the existing SHA-256 provider directly. Large registry JSON can
  # exceed a container's entire temporary filesystem even in bounded chunks.
  stream <- .wb_operation_pack_matrix_digest_open()
  sink <- NULL
  if (is.null(stream)) {
    token_file <- tempfile("scwb_graph_identity_")
    on.exit(unlink(token_file), add = TRUE)
    sink <- file(token_file, "wb")
    file_bytes <- 0
  } else {
    on.exit(.Call(C_scwb_matrix_digest_close, stream), add = TRUE)
  }
  count <- bit64::as.integer64(0)
  observed <- bit64::as.integer64(0)
  limit <- threshold <- NULL
  examined_policy <- FALSE; small_counter <- FALSE; numeric_limit <- NULL
  emit <- function(value) {
    bytes <- charToRaw(enc2utf8(value))
    if (small_counter && length(bytes) <= numeric_limit - count) {
      # Integers bounded by 2^53-1 are exact doubles. Check the remaining
      # allowance BEFORE addition, so an accepted sum cannot round or overflow.
      count <<- count + length(bytes)
    } else {
      if (small_counter) {
        # Preserve the OLD failed-emission state as well: an emitter can catch
        # an over-limit error and continue. Increment exact int64 state before
        # rejecting, rather than leaving an earlier acceptable count behind.
        count <<- bit64::as.integer64(count)
        observed <<- bit64::as.integer64(observed)
        small_counter <<- FALSE
      }
      count <<- count + bit64::as.integer64(length(bytes))
      actual_limit <- NULL
      .wb_graph_require(!is.na(count) && count <= {
        actual_limit <- if (is.null(limit)) .wb_graph_i64(budgets$token_bytes) else limit
        actual_limit
      }, "GRAPH_RESOURCE_EXCEEDED", "Identity token spill budget exceeded.")
      if (!examined_policy) {
        examined_policy <<- TRUE
        # Only immutable ordinary policy values may share their conversion.
        # Unknown attributes/classes/reference-like carriers keep the old path.
        owned <- attr(budgets, "wb_graph_session_copy_bytes", exact = TRUE)
        plain_owned <- is.null(owned) || (is.null(attributes(owned)) &&
          is.numeric(owned) && length(owned) == 1L &&
          !is.na(owned) && is.finite(owned) && owned >= 0)
        plain <- is.list(budgets) && !is.object(budgets) &&
          !length(setdiff(names(attributes(budgets)),
            c("names", "wb_graph_session_copy_bytes"))) && plain_owned &&
          is.character(budgets$token_bytes) &&
          is.null(attributes(budgets$token_bytes)) && length(budgets$token_bytes) == 1L
        if (plain) {
          limit <<- actual_limit
          if (limit <= bit64::as.integer64("9007199254740991")) {
            numeric_limit <<- as.numeric(limit)
            count <<- as.numeric(count); observed <<- as.numeric(observed)
            small_counter <<- TRUE
          }
        }
      }
    }
    if (is.null(stream)) {
      # Count admitted writes separately: an emitter can catch quota errors.
      file_bytes <<- file_bytes + length(bytes)
      writeBin(bytes, sink)
    } else {
      .Call(C_scwb_matrix_digest_update, stream, bytes)
    }
    # Initialize only at the original post-write conversion site. Empty or
    # failed emitters do not newly force policy, and unsupported policies retain
    # their original conversion behavior on every emission.
    boundary <- if (is.null(threshold)) {
      value <- min(1048576, as.numeric(budgets$token_bytes))
      if (!is.null(limit)) threshold <<- value
      value
    } else threshold
    if (count - observed >= boundary) {
      if (!is.null(sink)) flush(sink)
      .wb_graph_spill_admit(budgets, scratch_path)
      observed <<- count
    }
  }
  tryCatch({
    emitter(emit)
    if (!is.null(sink)) flush(sink)
    .wb_graph_spill_admit(budgets, scratch_path)
  }, finally = if (!is.null(sink)) close(sink))
  if (!is.null(stream)) return(.Call(C_scwb_matrix_digest_finish, stream))
  # writeBin and buffered close can warn instead of throwing on a full disk.
  # Never turn a truncated preimage into a plausible registry fingerprint.
  .wb_graph_require(identical(file.size(token_file), file_bytes),
    "GRAPH_RESOURCE_EXCEEDED",
    "Incomplete identity hash write. Check available space in TMPDIR.")
  input <- file(token_file, "rb")
  tryCatch(unclass(as.character(openssl::sha256(input))), finally = close(input))
}

.wb_graph_sql_identities <- function(con, artifact_id, budgets = .wb_graph_budgets()) {
  budgets <- .wb_graph_effective_budgets(con, budgets)
  restore_budget <- .wb_graph_scoped_connection_budget(con, budgets)
  on.exit(restore_budget(), add = TRUE)
  .wb_graph_storage_fault("identity_budget", list(con = con, budgets = budgets,
    artifact_id = artifact_id))
  content <- .wb_graph_sql_content_hash(con, artifact_id, budgets)
  .wb_graph_validate_sql_bindings(con, artifact_id, budgets)
  binding_count <- .wb_graph_count(con, artifact_id, "bindings")
  scratch_path <- NULL
  if (isTRUE(attr(con, "wb_graph_owned_stage"))) {
    database <- DBI::dbGetQuery(con, "PRAGMA database_list;")
    scratch_path <- database$file[database$name == "main"][[1L]]
  }
  .wb_graph_require(.wb_graph_i64(binding_count) <= bit64::as.integer64("999999999999999"),
    "GRAPH_COUNT_INVALID", "Binding-count representation exceeds canonical JSON v1 domain.")
  digest <- .wb_graph_token_hash(function(emit) {
    emit('{"bindings":['); first <- TRUE
    .wb_graph_scan(con, artifact_id, "bindings", function(rows) {
      for (json in rows$record_json) {
        binding <- .wb_graph_parse(json)
        binding$binding_ordinal <- NULL
        if (!first) emit(",")
        emit("{"); field_first <- TRUE
        for (name in sort(c(names(binding), "mapping"), method = "radix")) {
          if (!field_first) emit(",")
          emit(paste0(.wb_operation_pack_canonical_json(name), ":"))
          if (name == "mapping") {
            emit("["); mapping_first <- TRUE
            .wb_graph_scan(con, artifact_id, "binding_mappings", function(pairs) {
              for (pair_json in pairs$record_json) {
                pair <- .wb_graph_parse(pair_json)
                if (!mapping_first) emit(",")
                emit(.wb_operation_pack_canonical_json(pair[c("node_id", "axis_id")]))
                mapping_first <<- FALSE
              }
            }, page = budgets$partition_rows, bytes = budgets$partition_bytes,
              predicate = "AND json_extract(record_json,'$.binding_id')=?",
              params = list(binding$binding_id))
            emit("]")
          } else emit(.wb_operation_pack_canonical_json(binding[[name]]))
          field_first <- FALSE
        }
        emit("}"); first <<- FALSE
      }
    }, page = budgets$partition_rows, bytes = budgets$partition_bytes)
    emit(paste0('],"graph_content_identity":',
      .wb_operation_pack_canonical_json(content$identity),
      ',"schema":"scworkbench.graph.axis-bindings.v1"}'))
  }, budgets, scratch_path)
  binding <- list(scheme = "scworkbench.graph.axis-bindings.canonical-json.v1", sha256 = digest)
  descriptor <- list(schema = "scworkbench.graph.retained-descriptor.v1",
    content_identity = content$identity, binding_identity = binding,
    binding_count = as.numeric(binding_count))
  list(content_identity = content$identity, binding_identity = binding,
    descriptor = descriptor, descriptor_identity = .wb_graph_identity(
      "scworkbench.graph.retained-descriptor.canonical-json.v1", descriptor),
    canonical_bytes = content$canonical_bytes)
}
