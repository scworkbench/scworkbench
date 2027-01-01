# Preserve registry-table.v1: same row order, jsonlite formatting, SQL-query
# type promotion, logical 5000-row chunks and previous/rows_sha256 framing.
# Only physical reads and JSON emission change. Large TEXT/BLOB is never fetched
# through RSQLite or sent to jsonlite as a whole column/cell/chunk.
.wb_manifest_observation_resources <- function(con, budgets) {
  restore <- .wb_graph_aggregate_connection_budget(list(con), budgets)
  observer <- NULL; windows <- NULL; ready <- FALSE
  close <- function() {
    # Each resource unwinds independently even if an earlier close reports an
    # error; never strand the caller's cache/policy reservation on that path.
    on.exit(restore(), add = TRUE)
    on.exit(if (!is.null(observer)) observer$close(), add = TRUE, after = FALSE)
    if (!is.null(windows) && DBI::dbIsValid(windows)) DBI::dbDisconnect(windows)
  }
  on.exit(if (!ready) close(), add = TRUE)
  observer <- .wb_matrix_native_byte_observer(con)
  if (is.null(observer)) return(NULL)
  windows <- .wb_sqlite_aux_read_connect(con,
    bigint = con@bigint, extended_types = con@extended_types)
  DBI::dbExecute(windows, "PRAGMA cache_size=-64;")
  DBI::dbExecute(windows, "PRAGMA temp_store=FILE;")
  # Small in-memory chunks create no token spill, but the snapshot still owns
  # aggregate FD/scratch/session-copy admission at both lifecycle boundaries.
  .wb_graph_spill_admit(budgets)
  finish <- observer$finish
  observer$finish <- function() {
    .wb_graph_spill_admit(budgets)
    finish()
  }
  attr(observer, "wb_manifest_spill_boundaries") <- TRUE
  ready <- TRUE
  list(observer = observer, windows = windows, close = close)
}

.wb_manifest_small_chunk_bound <- function(rows, storage_types, key_tokens, budgets) {
  nr <- nrow(rows); nc <- ncol(rows)
  # Reject dimensions before creating any row-sized escaping/type vectors.
  carrier <- 4096 + 1024 * nc + 256 * nr * nc + 128 * nr
  if (!nr || !nc || !is.finite(carrier) || carrier > 8 * budgets$partition_bytes) return(NULL)
  if (any(vapply(storage_types, function(types)
      any(types %in% c("text_deferred", "blob_deferred")), logical(1)))) return(NULL)
  encoded <- 2 + max(0, nr - 1) + nr * (2 + max(0, nc - 1) +
    sum(nchar(key_tokens, type = "bytes") + 1))
  for (column in rows) {
    # Only actual SQLite scalar columns or its documented extended types.
    # Unknown/list/custom columns retain the existing streaming route.
    if (!is.atomic(column) || !typeof(column) %in% c("integer", "double", "logical", "character") ||
        (is.object(column) && !inherits(column, c("Date", "POSIXct", "difftime", "integer64"))))
      return(NULL)
    if (is.character(column)) {
      bytes <- nchar(column, type = "bytes")
      encoded <- encoded + sum(ifelse(is.na(bytes), 4, 6 * bytes + 2))
    } else {
      # Generous bound for jsonlite's finite/nonfinite/NA, signed int64 and
      # DATE/TIME/TIMESTAMP scalar representations; options/types stay unchanged.
      encoded <- encoded + sum(ifelse(is.na(column), 4, 512))
    }
    if (!is.finite(encoded) || carrier + 8 * encoded > 8 * budgets$partition_bytes ||
        encoded > as.numeric(budgets$token_bytes)) return(NULL)
  }
  # Cover the selected dataframe/type vectors, sanitizer/serializer carriers,
  # scalar lists, bounds and hash intermediates separately from fetched rows.
  reservation <- carrier + 8 * encoded
  if (!is.finite(reservation) || reservation > 8 * budgets$partition_bytes ||
      encoded > as.numeric(budgets$token_bytes)) return(NULL)
  list(carrier_bytes = carrier, encoded_bytes = encoded,
    reservation_bytes = reservation)
}

# A shared registry snapshot often contains short tables of provenance records
# with strings larger than the scalar projection's 256-byte limit. Admit a
# single logical chunk directly only when SQLite proves the entire payload
# fits. The uncorrelated guard and row fetch are ONE statement so a concurrent
# update cannot enlarge the result between sizing and decoding. The observer
# still checks the committed source at the end of the enclosing snapshot.
.wb_manifest_bounded_table <- function(con, table, fields, count, quoted, budgets, state) {
  nc <- nrow(fields)
  if (nc < 1L || nc > 64L || !all(fields$type %in% c("INTEGER", "REAL", "TEXT")) ||
      any(tolower(fields$name) %in% c("rowid", "_rowid_", "oid"))) return(NULL)
  nr <- as.numeric(count)
  text <- fields$type == "TEXT"
  # Reserve carriers and worst-case encoded keys, punctuation, numeric values,
  # nulls and quotes before any value is fetched. Charge each input text byte
  # for fetched copies and eight copies of a sixfold JSON escape. UTF-16
  # databases may expand by 1.5x in UTF-8. Cap the optimization independently
  # of the caller's memory policy and leave large tables on the stream.
  carrier <- 65536 + 1024 * nc + nr * (256 * nc + 128)
  fixed <- 2 + nr * (3 + sum(6 * nchar(fields$name, type = "bytes") + 4 +
    ifelse(text, 4, 512)))
  available <- as.numeric(budgets$memory_bytes) - budgets$sqlite_cache_kib * 1024 -
    8 * budgets$partition_bytes - carrier - 8 * fixed
  limit <- floor(min(2^21, available / 96, (as.numeric(budgets$token_bytes) - fixed) / 9))
  if (!is.finite(limit) || limit < 1) return(NULL)
  # Only inspect bounded strings for embedded NUL. RSQLite can truncate
  # those values, so leave them to the normal deferred reader.
  cell_limit <- min(65536, budgets$partition_bytes, limit)
  charge <- ifelse(text,
    paste0("CASE WHEN ", quoted, " IS NULL THEN 0 WHEN typeof(", quoted,
      ")!='text' THEN ", limit + 1, " WHEN octet_length(", quoted, ")>", cell_limit,
      " THEN ", limit + 1, " WHEN instr(", quoted, ",char(0))>0 THEN ", limit + 1,
      " ELSE octet_length(", quoted, ") END"),
    paste0("CASE WHEN typeof(", quoted, ") IN ('integer','real','null') THEN 0 ELSE ",
      limit + 1, " END"))
  from <- DBI::dbQuoteIdentifier(con, table)
  sql <- paste0("SELECT ", paste(quoted, collapse = ","), " FROM ", from,
    " WHERE (SELECT COUNT(*)=", nr, " AND TOTAL(", paste(charge, collapse = "+"),
    ")<=", limit, " FROM ", from, ") ORDER BY rowid;")
  rows <- DBI::dbGetQuery(con, sql)
  if (!nrow(rows) || any(vapply(rows, function(x)
      is.character(x) && !all(validUTF8(x)), logical(1)))) return(NULL)
  .wb_graph_require(nrow(rows) == nr, "GRAPH_SOURCE_PAYLOAD_INVALID",
    "Manifest logical chunk did not match its admitted row count.")
  payload <- as.character(jsonlite::toJSON(.wb_json_sanitize(rows),
    dataframe = "rows", auto_unbox = TRUE, null = "null", na = "null"))
  size <- nchar(payload, type = "bytes")
  .wb_graph_require(size <= fixed + 9 * limit, "GRAPH_RESOURCE_EXCEEDED",
    "Manifest registry table exceeded pre-admitted encoded size.")
  .wb_graph_storage_fault("manifest_bounded_table", list(con = con, table = table,
    rows = nr, budgets = budgets, actual_bytes = size, encoded_bytes = fixed + 9 * limit,
    reservation_bytes = carrier + 8 * fixed + 96 * limit))
  sha <- digest::digest(payload, algo = "sha256", serialize = FALSE)
  list(row_count = as.integer(nr), content_sha256 = .wb_prov_sha256_object(
    list(previous = state, rows_sha256 = sha)))
}

.wb_manifest_table_identity <- function(con, table, chunk_size = 5000L,
                                       observer = NULL, budgets = list(), windows = NULL) {
  budgets <- .wb_graph_effective_budgets(con, budgets)
  native_json <- exists("C_scwb_manifest_scalar_json", inherits = TRUE) &&
    .wb_literal_json_runtime_supported(getRversion(), getNamespaceVersion("jsonlite"))
  if (RSQLite::sqliteIsTransacting(con) || con@dbname %in% c("", ":memory:")) {
    .wb_graph_require(is.null(con@ref$wb_graph_policy), "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE",
      "Bounded manifest observation requires committed file-backed state.")
    return(.wb_manifest_table_identity_materialized(con, table, chunk_size))
  }
  owned <- is.null(observer)
  if (owned) {
    resources <- .wb_manifest_observation_resources(con, budgets)
    if (is.null(resources)) return(.wb_manifest_table_identity_materialized(con, table, chunk_size))
    on.exit(resources$close(), add = TRUE)
    observer <- resources$observer
    windows <- resources$windows
  }
  fields <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", DBI::dbQuoteIdentifier(con, table), ");"))
  # Expressions lose SQLite declared-type metadata. Capture only empty
  # prototypes so extended DATE/TIME/TIMESTAMP classes retain their original
  # jsonlite representation without reading any source values.
  prototypes <- if (isTRUE(con@extended_types)) DBI::dbGetQuery(con,
    paste0("SELECT * FROM ", DBI::dbQuoteIdentifier(con, table), " WHERE 0;")) else NULL
  header <- list(schema = "scworkbench.manifest.registry-table.v1", table = table,
    columns = fields[, intersect(c("name", "type", "notnull", "pk"), names(fields)), drop = FALSE])
  state <- .wb_prov_sha256_object(header)
  count <- DBI::dbGetQuery(con, paste0("SELECT COUNT(*) n FROM ",
    DBI::dbQuoteIdentifier(con, table), ";"))$n[[1L]]
  rows_admitted <- min(as.numeric(count), chunk_size)
  .wb_graph_require(rows_admitted * (24 * nrow(fields) + 32) +
    budgets$sqlite_cache_kib * 1024 + 8 * budgets$partition_bytes + 65536 <=
      as.numeric(budgets$memory_bytes), "GRAPH_RESOURCE_EXCEEDED",
    "Manifest projected type carriers exceed working-memory admission.")
  if (!count) {
    if (owned) observer$finish()
    return(list(row_count = 0L, content_sha256 = state))
  }
  quoted <- as.character(DBI::dbQuoteIdentifier(con, fields$name))
  if (!owned && isTRUE(attr(observer, "wb_manifest_spill_boundaries", exact = TRUE)) &&
      count <= min(chunk_size, 5000L)) {
    fast <- .wb_manifest_bounded_table(con, table, fields, count, quoted, budgets, state)
    if (!is.null(fast)) {
      .wb_graph_storage_fault("manifest_chunk", list(con = con, table = table,
        rows = fast$row_count, budgets = budgets))
      return(fast)
    }
  }
  projected <- vapply(quoted, function(column) paste0("CASE typeof(", column,
    ") WHEN 'text' THEN CASE WHEN octet_length(", column, ")<=256 THEN ", column,
    " ELSE '' END WHEN 'blob' THEN zeroblob(0) ELSE ", column, " END"), character(1))
  types <- paste0("CASE WHEN typeof(", quoted, ")='text' AND octet_length(", quoted,
    ")>256 THEN 'text_deferred' WHEN typeof(", quoted,
    ")='blob' THEN 'blob_deferred' ELSE typeof(", quoted, ") END")
  if (is.null(windows)) {
    windows <- .wb_sqlite_aux_read_connect(con,
      bigint = con@bigint, extended_types = con@extended_types)
    on.exit(DBI::dbDisconnect(windows), add = TRUE)
    DBI::dbExecute(windows, "PRAGMA cache_size=-64;")
    DBI::dbExecute(windows, "PRAGMA temp_store=FILE;")
  }
  text_charge <- paste(vapply(quoted, function(column) paste0("CASE WHEN typeof(", column,
    ")='text' AND octet_length(", column, ")<=256 THEN octet_length(", column,
    ")+64 ELSE 0 END"), character(1)), collapse = "+")
  # Projection substitutes only variable-width carriers, preserving every
  # storage type and original numeric value. One live cursor preserves RSQLite's
  # late type promotion across fetch boundaries exactly as the original query.
  .wb_graph_storage_fault("manifest_before_cursor", list(con = con, table = table,
    count = count, budgets = budgets))
  query <- DBI::dbSendQuery(con, paste0("SELECT rowid,", paste(c(projected,
    types), collapse = ","), " FROM ",
    DBI::dbQuoteIdentifier(con, table), " ORDER BY rowid;"))
  on.exit(if (!is.null(query)) DBI::dbClearResult(query), add = TRUE, after = FALSE)
  n <- 0L
  key_tokens <- vapply(fields$name, function(name)
    as.character(jsonlite::toJSON(name, auto_unbox = TRUE)), character(1))
  scalar_token <- function(rows, i, j) {
    # SQLite's ordinary scalar neighbours of a deferred value need no
    # one-cell data frame. Keep the original framing for classes, blobs,
    # nonstandard column names and encoders outside our verified tuples.
    column <- rows[[j]]
    if (native_json && is.null(attributes(column)) &&
        typeof(column) %in% c("character", "integer", "logical") &&
        nzchar(fields$name[[j]])) {
      return(as.character(jsonlite::toJSON(column[[i]], auto_unbox = TRUE, na = "null")))
    }
    row <- rows[i, j, drop = FALSE]; names(row) <- fields$name[[j]]
    json <- as.character(jsonlite::toJSON(.wb_json_sanitize(row), dataframe = "rows",
      auto_unbox = TRUE, null = "null", na = "null"))
    prefix <- paste0("[{", key_tokens[[j]], ":")
    .wb_graph_require(startsWith(json, prefix) && endsWith(json, "}]"),
      "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE", "Unsupported manifest scalar framing.")
    substr(json, nchar(prefix) + 1L, nchar(json) - 2L)
  }
  emit_text <- function(rowid, column, emit) {
    # Keep the ordinary UTF-8 reader as the oracle for anything outside
    # printable ASCII and for constrained partitions. A declined block has
    # consumed no bytes, so fallback retains the original chunk boundaries.
    fast <- if (native_json && budgets$partition_bytes >= 1048576 &&
        exists("C_scwb_manifest_ascii_json", inherits = TRUE)) function(bytes) {
      text <- .Call(C_scwb_manifest_ascii_json, bytes)
      if (is.null(text)) return(FALSE)
      emit(text)
      TRUE
    }
    emit('"')
    reader <- .wb_matrix_native_text_reader(con, rowid, column, budgets, observer, table,
      allow_blob = TRUE, consume_prefix = fast)
    repeat {
      chunk <- reader$next_chunk()
      if (is.null(chunk)) break
      escaped <- as.character(jsonlite::toJSON(chunk, auto_unbox = TRUE))
      emit(substr(escaped, 2L, nchar(escaped) - 1L))
    }
    emit('"')
  }
  emit_blob <- function(size, emit) {
    emit('"'); offset <- 0
    line_chars <- 0L
    chunk_size <- max(3L, 3L * floor(min(4095L, budgets$partition_bytes / 8) / 3L))
    repeat {
      bytes <- min(chunk_size, as.numeric(size) - offset)
      if (!bytes) break
      encoded <- as.character(openssl::base64_encode(observer$read(offset, bytes)))
      # jsonlite's raw-vector encoder inserts a newline every 72 base64
      # characters, including a final complete line. Preserve those escaped
      # newlines across independent incremental byte chunks.
      position <- 1L
      while (position <= nchar(encoded)) {
        width <- min(72L - line_chars, nchar(encoded) - position + 1L)
        emit(substr(encoded, position, position + width - 1L))
        position <- position + width; line_chars <- line_chars + width
        if (line_chars == 72L) {emit("\\n"); line_chars <- 0L}
      }
      offset <- offset + bytes
    }
    emit('"')
  }
  after <- NULL
  repeat {
    if (n == count) break
    # COUNT and this cursor need not share a snapshot. Reserve the FULL actual
    # requested capacity, never the expected last-chunk remainder.
    capacity <- if (typeof(chunk_size) %in% c("integer", "double") &&
      is.null(attributes(chunk_size)) && length(chunk_size) == 1L &&
      !is.na(chunk_size) && is.finite(chunk_size) && chunk_size > 0 &&
      chunk_size <= .Machine$integer.max && chunk_size == floor(chunk_size)) chunk_size else NULL
    coarse_bytes <- if (is.null(capacity)) Inf else 320 * capacity * nrow(fields)
    coarse_total <- if (is.null(capacity)) Inf else capacity * (24 * nrow(fields) + 32) +
      coarse_bytes + budgets$sqlite_cache_kib * 1024 + 8 * budgets$partition_bytes + 65536
    coarse <- is.finite(coarse_total) && coarse_total <= as.numeric(budgets$memory_bytes)
    admission <- if (coarse) list(n = capacity, bytes = coarse_bytes) else
      DBI::dbGetQuery(windows, paste0("SELECT COUNT(*) n,COALESCE(SUM(charge),0) bytes FROM ",
      "(SELECT ", text_charge, " charge FROM ", DBI::dbQuoteIdentifier(con, table),
      if (is.null(after)) "" else " WHERE rowid>?", " ORDER BY rowid LIMIT ?);"),
      params = c(if (is.null(after)) list() else list(after), list(as.integer(chunk_size))))
    .wb_graph_require(as.numeric(admission$n[[1L]]) * (24 * nrow(fields) + 32) +
      as.numeric(admission$bytes[[1L]]) + budgets$sqlite_cache_kib * 1024 +
      8 * budgets$partition_bytes + 65536 <= as.numeric(budgets$memory_bytes),
      "GRAPH_RESOURCE_EXCEEDED", "Manifest scalar/type carriers exceed admission before decoding.")
    .wb_graph_storage_fault("manifest_projection_admission", list(con = con, table = table,
      mode = if (coarse) "coarse" else "exact", reserved_capacity = capacity,
      admitted_rows = as.numeric(admission$n[[1L]]), admitted_bytes = as.numeric(admission$bytes[[1L]]),
      columns = nrow(fields), budgets = budgets,
      carrier_bytes = as.numeric(admission$n[[1L]]) * (24 * nrow(fields) + 32),
      cache_bytes = budgets$sqlite_cache_kib * 1024, decoded_reservation_bytes = 8 * budgets$partition_bytes,
      fixed_bytes = 65536))
    batch <- DBI::dbFetch(query, n = as.integer(chunk_size))
    .wb_graph_storage_fault("manifest_projection_decoded", list(con = con, table = table,
      rows = nrow(batch), initial_count = count, mode = if (coarse) "coarse" else "exact",
      reserved_capacity = capacity, admitted_rows = as.numeric(admission$n[[1L]])))
    .wb_graph_require(nrow(batch) > 0L, "GRAPH_SOURCE_PAYLOAD_INVALID",
      "Manifest cursor ended before its admitted row count.")
    .wb_graph_require(nrow(batch) == min(chunk_size, count - n),
      "GRAPH_SOURCE_PAYLOAD_INVALID",
      "Manifest logical chunk did not match its admitted row count.")
    n <- n + nrow(batch)
    .wb_graph_require(n <= count, "GRAPH_SOURCE_PAYLOAD_INVALID",
      "Manifest cursor exceeded its admitted row count.")
    after <- bit64::as.integer64(utils::tail(batch[[1L]], 1L))
    rows <- batch[seq.int(2L, nrow(fields) + 1L)]
    names(rows) <- fields$name
    if (!is.null(prototypes)) for (j in seq_len(nrow(fields))) {
      if (inherits(prototypes[[j]], c("Date", "POSIXct", "difftime"))) {
        rows[[j]] <- as.numeric(rows[[j]])
        attributes(rows[[j]]) <- attributes(prototypes[[j]])
      }
    }
    small <- if (isTRUE(attr(observer, "wb_manifest_spill_boundaries", exact = TRUE)))
      .wb_manifest_small_chunk_bound(rows,
        batch[seq.int(nrow(fields) + 2L, 2L * nrow(fields) + 1L)], key_tokens, budgets) else NULL
    whole <- NULL
    if (is.null(small) && native_json &&
        isTRUE(attr(observer, "wb_manifest_spill_boundaries", exact = TRUE)) &&
        nrow(batch) <= 5000L && nrow(fields) <= 8L &&
        typeof(budgets$token_bytes) %in% c("character", "integer", "double") &&
        !is.object(budgets$token_bytes) && is.null(attributes(budgets$token_bytes)) && length(budgets$token_bytes) == 1L &&
        !is.na(budgets$token_bytes) &&
        typeof(budgets$partition_bytes) %in% c("integer", "double") &&
        !is.object(budgets$partition_bytes) && is.null(attributes(budgets$partition_bytes)) && length(budgets$partition_bytes) == 1L &&
        !is.na(budgets$partition_bytes) && is.finite(budgets$partition_bytes) && budgets$partition_bytes > 0) {
      whole_carrier <- 4096 + 576 * nrow(fields) +
        nrow(batch) * (16 * nrow(fields) + 32 + 128)
      whole_capacity <- min(as.numeric(budgets$token_bytes),
        floor((8 * budgets$partition_bytes - whole_carrier) / 8))
      if (is.finite(whole_carrier) && is.finite(whole_capacity) && whole_capacity > 0 &&
          whole_carrier + 8 * whole_capacity <= 8 * budgets$partition_bytes &&
          !any(vapply(seq_len(nrow(fields)), function(j)
            any(batch[[nrow(fields) + 1L + j]] %in% c("text_deferred", "blob_deferred")), logical(1)))) {
        # Deferred projections contain placeholders; ALL markers above must be
        # excluded before the unchanged encoder can inspect actual values.
        whole <- .Call(C_scwb_manifest_scalar_json, rows, key_tokens, whole_capacity)
        .wb_graph_storage_fault("manifest_native_json", list(con = con, table = table,
          scope = "whole", mode = if (is.null(whole)) "fallback" else "native",
          rows = nrow(batch), budgets = budgets, encoded_bytes = whole_capacity,
          actual_bytes = if (is.null(whole)) NA_real_ else nchar(whole, type = "bytes"),
          buffer_ledger_bytes = if (is.null(whole)) NA_real_ else 6 * (nchar(whole, type = "bytes") + 1) + 256,
          carrier_bytes = whole_carrier, reservation_bytes = whole_carrier + 8 * whole_capacity,
          decoded_reservation_bytes = 8 * budgets$partition_bytes))
      }
    }
    if (!is.null(small)) {
      .wb_graph_storage_fault("manifest_small_chunk", c(list(con = con, table = table,
        budgets = budgets, rows = nrow(batch), decoded_reservation_bytes = 8 * budgets$partition_bytes,
        fetched_carrier_bytes = as.numeric(admission$n[[1L]]) * (24 * nrow(fields) + 32) +
          as.numeric(admission$bytes[[1L]])), small))
      json <- enc2utf8(as.character(jsonlite::toJSON(.wb_json_sanitize(rows),
        dataframe = "rows", auto_unbox = TRUE, null = "null", na = "null")))
      .wb_graph_require(nchar(json, type = "bytes") <= small$encoded_bytes &&
        nchar(json, type = "bytes") <= as.numeric(budgets$token_bytes),
        "GRAPH_RESOURCE_EXCEEDED", "Manifest small chunk exceeded pre-admitted encoded size.")
      sha <- digest::digest(json, algo = "sha256", serialize = FALSE)
      json <- NULL
    } else if (!is.null(whole)) {
      .wb_graph_require(nchar(whole, type = "bytes") <= whole_capacity &&
        nchar(whole, type = "bytes") <= as.numeric(budgets$token_bytes),
        "GRAPH_RESOURCE_EXCEEDED", "Manifest native whole chunk exceeded encoded admission.")
      .wb_graph_storage_fault("manifest_native_whole_chunk", list(con = con, table = table,
        rows = nrow(batch), budgets = budgets, carrier_bytes = whole_carrier,
        encoded_bytes = whole_capacity, actual_bytes = nchar(whole, type = "bytes"),
        reservation_bytes = whole_carrier + 8 * whole_capacity,
        decoded_reservation_bytes = 8 * budgets$partition_bytes))
      sha <- digest::digest(whole, algo = "sha256", serialize = FALSE)
      whole <- NULL
    } else sha <- .wb_graph_token_hash(function(emit) {
      # Dense deferred text otherwise forces per-cell JSON even for every
      # ordinary neighbour. Recover one column of printable ASCII in full
      # before admitting scalar batches. The 1024-byte ceiling is below the
      # original 4096-byte decoder boundary. Charge strings, rowid conversion,
      # indices and column copies separately from the eight-partition budget.
      if (native_json && is.function(observer$short_text) && coarse &&
          identical(budgets, .wb_graph_budgets()) && nrow(batch) <= 5000L &&
          !any(tolower(fields$name) %in% c("rowid", "_rowid_", "oid")) &&
          (is.integer(batch[[1L]]) || inherits(batch[[1L]], "integer64")) &&
          nrow(fields) <= 32L && coarse_total + 4096 * nrow(batch) <=
            as.numeric(budgets$memory_bytes) && all(nzchar(fields$name)) &&
          all(vapply(rows, function(x) is.null(attributes(x)) &&
            typeof(x) %in% c("character", "integer", "logical"), logical(1)))) {
        markers <- nrow(fields) + 1L + seq_len(nrow(fields))
        deferred <- which(vapply(markers, function(k)
          any(batch[[k]] %in% c("text_deferred", "blob_deferred")), logical(1)))
        if (length(deferred) == 1L && is.character(rows[[deferred]])) {
          k <- markers[[deferred]]
          indices <- which(batch[[k]] == "text_deferred")
          if (length(indices) >= 64L && !any(batch[[k]] == "blob_deferred")) {
            values <- observer$short_text(table, fields$name[[deferred]],
              as.character(batch[[1L]][indices]))
            if (!is.null(values)) {
              rows[[deferred]][indices] <- values
              batch[[k]][indices] <- "text"
              .wb_graph_storage_fault("manifest_short_text", list(table = table,
                rows = length(indices), reservation_bytes = coarse_total + 4096 * nrow(batch),
                budgets = budgets))
            }
            values <- NULL
          }
        }
      }
      emit("[")
      i <- 1L
      key_charge <- 2 + sum(nchar(key_tokens, type = "bytes") + 2L) + max(0L, nrow(fields) - 1L)
      while (i <= nrow(batch)) {
        if (i > 1L) emit(",")
        # Only already admitted scalar carriers enter this fast path. Huge
        # fields retain the existing incremental byte-reader path unchanged.
        first_deferred <- any(vapply(seq_len(nrow(fields)), function(j)
          batch[[nrow(fields) + 1L + j]][[i]] %in% c("text_deferred", "blob_deferred"), logical(1)))
        # Metadata JSON emission is not a graph wire partition. Reserve ALL
        # candidate-vector scratch before constructing it, independently of
        # partition_rows, while retaining the original 5000-row hash fold.
        base_carrier <- 4096 + 576 * nrow(fields)
        selected_carrier <- 16 * nrow(fields) + 32
        available <- 8 * budgets$partition_bytes - base_carrier
        candidate_limit <- min(5000L, nrow(batch) - i + 1L,
          max(0, floor(available / 128)))
        if (!first_deferred && candidate_limit > 0L) {
          # This first-row estimate only limits speculative allocation. Every
          # candidate's ACTUAL conservative charge below still controls take.
          first_charge <- key_charge
          for (j in seq_len(nrow(fields))) {
            value <- rows[[j]][i]
            first_charge <- first_charge + if (is.character(rows[[j]])) {
              if (is.na(value)) 4 else 6 * nchar(value, type = "bytes") + 2
            } else if (is.integer(rows[[j]]) && !is.object(rows[[j]]) &&
                is.null(attributes(rows[[j]]))) {
              if (is.na(value)) 4 else 16
            } else if (is.list(rows[[j]])) 512 else if (is.na(value)) 4 else 512
          }
          value <- NULL
          candidate_limit <- min(candidate_limit, max(0, floor((available - 16) /
            (128 + selected_carrier + 8 * first_charge))))
        }
        if (!first_deferred && candidate_limit > 0L) {
          candidate <- seq.int(i, i + candidate_limit - 1L)
          eligible <- rep(TRUE, length(candidate))
          charge <- rep(key_charge, length(candidate))
          for (j in seq_len(nrow(fields))) {
            eligible <- eligible & !batch[[nrow(fields) + 1L + j]][candidate] %in%
              c("text_deferred", "blob_deferred")
            scalar_charge <- if (is.character(rows[[j]])) {
              bytes <- nchar(rows[[j]][candidate], type = "bytes")
              ifelse(is.na(bytes), 4, 6 * bytes + 2)
            } else if (is.integer(rows[[j]]) && !is.object(rows[[j]]) &&
                is.null(attributes(rows[[j]]))) {
              # Ordinary SQLite int32: sign + at most ten decimal digits.
              # Extended integer64/date/time and doubles keep the old bound.
              ifelse(is.na(rows[[j]][candidate]), 4, 16)
            } else if (is.list(rows[[j]])) rep(512, length(candidate)) else
              ifelse(is.na(rows[[j]][candidate]), 4, 512)
            charge <- charge + scalar_charge
            scalar_charge <- bytes <- NULL
          }
          # Worst-case JSON escaping (six bytes per source byte), numeric,
          # date/time and small coerced raw-vector representations are charged
          # before serializing. The output/copies fit within the existing
          # eight-partition reservation. No logical hash chunk is changed.
          cumulative_charge <- cumsum(charge)
          eligible_prefix <- cumprod(eligible) == 1L
          # One monotone prefix calculation replaces the old repeated
          # take--/sum(prefix) search. All live vector temporaries (including
          # cumsum/cumprod, subset indices and per-column copies) share 128N.
          admissible <- eligible_prefix & base_carrier + 128 * length(candidate) +
            selected_carrier * seq_along(candidate) +
            8 * (cumulative_charge + 2) <= 8 * budgets$partition_bytes &
            cumulative_charge + 2 <= as.numeric(budgets$token_bytes)
          take <- sum(admissible)
          # Bound the selected dataframe/list/type carriers plus row indices,
          # eligibility/charge vectors and serializer intermediates separately
          # from the live fetched batch (which was admitted above).
          if (take > 0L) {
            carrier_bytes <- base_carrier + selected_carrier * take +
              128 * length(candidate)
            encoded_bytes <- cumulative_charge[[take]] + 2L
            batch_reservation <- carrier_bytes + 8 * encoded_bytes
            selected <- candidate[seq_len(take)]
            .wb_graph_storage_fault("manifest_scalar_batch", list(con = con, table = table,
              budgets = budgets, rows = take, carrier_bytes = carrier_bytes,
              candidate_rows = length(candidate),
              encoded_bytes = encoded_bytes, reservation_bytes = batch_reservation,
              decoded_reservation_bytes = 8 * budgets$partition_bytes,
              fetched_carrier_bytes = as.numeric(admission$n[[1L]]) * (24 * nrow(fields) + 32) +
                as.numeric(admission$bytes[[1L]])))
            candidate <- eligible <- charge <- cumulative_charge <- eligible_prefix <- admissible <- NULL
            selected_rows <- rows[selected, , drop = FALSE]
            json <- if (native_json) .Call(C_scwb_manifest_scalar_json, selected_rows,
              key_tokens, encoded_bytes) else NULL
            .wb_graph_storage_fault("manifest_native_json", list(con = con, table = table,
              scope = "scalar", mode = if (is.null(json)) "fallback" else "native", rows = take, budgets = budgets,
              encoded_bytes = encoded_bytes, actual_bytes = if (is.null(json)) NA_real_ else nchar(json, type = "bytes"),
              buffer_ledger_bytes = if (is.null(json)) NA_real_ else 6 * (nchar(json, type = "bytes") + 1) + 256,
              carrier_bytes = carrier_bytes, reservation_bytes = batch_reservation,
              decoded_reservation_bytes = 8 * budgets$partition_bytes))
            if (is.null(json)) json <- as.character(jsonlite::toJSON(.wb_json_sanitize(selected_rows),
              dataframe = "rows", auto_unbox = TRUE, null = "null", na = "null"))
            selected_rows <- NULL
            .wb_graph_require(nchar(json, type = "bytes") <= encoded_bytes,
              "GRAPH_RESOURCE_EXCEEDED", "Manifest scalar batch exceeded pre-admitted encoded size.")
            emit(substr(json, 2L, nchar(json) - 1L))
            i <- i + take
            candidate <- eligible <- charge <- cumulative_charge <- eligible_prefix <-
              admissible <- selected <- json <- NULL
            next
          }
          candidate <- eligible <- charge <- cumulative_charge <- eligible_prefix <-
            admissible <- selected <- json <- NULL
        }
        emit("{")
        for (j in seq_len(nrow(fields))) {
          if (j > 1L) emit(",")
          emit(key_tokens[[j]]); emit(":")
          kind <- batch[[nrow(fields) + 1L + j]][[i]]
          if (kind %in% c("text_deferred", "blob_deferred") && is.character(rows[[j]])) {
            emit_text(batch[[1L]][[i]], fields$name[[j]], emit)
          } else if (kind %in% c("text_deferred", "blob_deferred") && is.list(rows[[j]])) {
            size <- observer$column(batch[[1L]][[i]], fields$name[[j]], table)
            emit_blob(size, emit)
          } else if (kind %in% c("text_deferred", "blob_deferred")) {
            size <- observer$column(batch[[1L]][[i]], fields$name[[j]], table)
            class <- if (inherits(rows[[j]], c("Date", "POSIXct", "difftime"))) "numeric" else
              if (inherits(rows[[j]], "integer64")) "integer64" else
              if (is.integer(rows[[j]])) "integer" else if (is.numeric(rows[[j]])) "numeric" else "unsupported"
            value <- observer$numeric(batch[[1L]][[i]], fields$name[[j]], table,
              class, budgets$partition_bytes)
            if (class == "integer64") value <- bit64::as.integer64(value)
            rows[i, j] <- value
            emit(scalar_token(rows, i, j))
          } else emit(scalar_token(rows, i, j))
        }
        emit("}")
        i <- i + 1L
      }
      emit("]")
    }, budgets)
    state <- .wb_prov_sha256_object(list(previous = state, rows_sha256 = sha))
    .wb_graph_storage_fault("manifest_chunk", list(con = con, table = table,
      rows = nrow(batch), after = as.character(after), budgets = budgets))
  }
  .wb_graph_require(n == count, "GRAPH_SOURCE_PAYLOAD_INVALID",
    "Manifest cursor did not cover its admitted row count.")
  DBI::dbClearResult(query)
  query <- NULL
  if (owned) {
    observer$finish()
  }
  list(row_count = as.integer(n), content_sha256 = state)
}
