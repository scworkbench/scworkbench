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
