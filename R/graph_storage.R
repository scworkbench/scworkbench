# Graph SQLite profile: all component data are ordered rows, never header arrays.
.wb_graph_components <- function() c("nodes", "edges", "incidences",
  "attribute_fields", "attribute_values", "bindings", "binding_mappings")

.wb_graph_budgets <- function(overrides = list()) {
  defaults <- list(storage_bytes = "8589934592", token_bytes = "8589934592",
    published_bytes = "8589934592", wal_bytes = "8589934592", memory_bytes = "67108864",
    partition_bytes = 1048576, partition_rows = 512L, collect_bytes = 16777216,
    sqlite_cache_kib = 8192L)
  .wb_graph_require(is.list(overrides) && !anyDuplicated(names(overrides)) &&
    all(names(overrides) %in% names(defaults)), "GRAPH_RESOURCE_POLICY_INVALID",
    "Unknown or duplicate resource budget.")
  defaults[names(overrides)] <- overrides
  byte_fields <- c("storage_bytes", "token_bytes", "published_bytes", "wal_bytes", "memory_bytes")
  for (name in byte_fields)
    .wb_graph_require(.wb_graph_int64(defaults[[name]]) &&
      !startsWith(defaults[[name]], "-") && defaults[[name]] != "0",
      "GRAPH_RESOURCE_POLICY_INVALID", name)
  for (name in setdiff(names(defaults), byte_fields))
    .wb_graph_require(is.numeric(defaults[[name]]) && length(defaults[[name]]) == 1L &&
      is.finite(defaults[[name]]) && defaults[[name]] > 0 &&
      defaults[[name]] <= 2147483647 && defaults[[name]] == floor(defaults[[name]]),
      "GRAPH_RESOURCE_POLICY_INVALID", name)
  .wb_graph_require(defaults$sqlite_cache_kib * 1024 + 8 * defaults$partition_bytes <=
    as.numeric(defaults$memory_bytes) && defaults$collect_bytes <= as.numeric(defaults$memory_bytes),
    "GRAPH_RESOURCE_POLICY_INVALID", "Cache/decoded-partition or collect reservation exceeds working-memory admission.")
  owned <- attr(overrides,"wb_graph_session_copy_bytes",exact=TRUE)
  if(!is.null(owned)) {
    .wb_graph_require(is.numeric(owned) && length(owned)==1L && is.finite(owned) && owned>=0,
      "GRAPH_RESOURCE_POLICY_INVALID","Invalid private session-copy reservation.")
    attr(defaults,"wb_graph_session_copy_bytes") <- owned
  }
  defaults
}

.wb_graph_effective_budgets <- function(con, budgets = list()) {
  budgets <- .wb_graph_budgets(budgets)
  active <- con@ref$wb_graph_policy
  if (!is.null(active)) for (name in names(budgets)) {
    value <- min(as.numeric(budgets[[name]]), as.numeric(active[[name]]))
    budgets[[name]] <- if (is.character(budgets[[name]]))
      format(value, scientific = FALSE, trim = TRUE) else if (is.integer(budgets[[name]]))
        as.integer(value) else value
  }
  owned <- max(c(0,attr(budgets,"wb_graph_session_copy_bytes",exact=TRUE),
    attr(active,"wb_graph_session_copy_bytes",exact=TRUE),con@ref$wb_graph_session_copy_bytes))
  if(owned>0) attr(budgets,"wb_graph_session_copy_bytes") <- owned
  .wb_graph_budgets(budgets)
}

# Include the existing durable source connection of a point-in-time session.
# Its cache remains live while graph writers and verifier scratch coexist.
.wb_graph_bundle_connections <- function(bundle) {
  connections <- list(bundle$con)
  if (!is.null(bundle$staging_source_bundle))
    connections <- c(connections, list(bundle$staging_source_bundle$con))
  connections
}

# sqlite_cache_kib is an aggregate reservation. Every concurrently live graph
# connection receives a share; selector and native byte reader reserve 64 KiB each.
.wb_graph_aggregate_connection_budget <- function(connections, budgets, extra = 0L) {
  connections <- Filter(function(con) !is.null(con) && DBI::dbIsValid(con), connections)
  connections <- connections[!duplicated(vapply(connections,
    function(con) format(con@ref), character(1)))]
  for(con in connections) budgets <- .wb_graph_effective_budgets(con,budgets)
  owned_copies <- sum(vapply(connections,function(con)
    con@ref$wb_graph_session_copy_bytes %||% 0,numeric(1)))
  if(owned_copies>0) attr(budgets,"wb_graph_session_copy_bytes") <-
    max(owned_copies,.wb_graph_session_copy_reservation(budgets))
  share <- floor((budgets$sqlite_cache_kib - 128L) / (length(connections) + extra))
  .wb_graph_require(is.finite(share) && share >= 1,
    "GRAPH_RESOURCE_EXCEEDED", "Concurrent SQLite caches exceed aggregate admission.")
  restores <- list()
  success <- FALSE
  restore <- function() for (fn in rev(restores)) fn()
  on.exit(if (!success) restore(), add = TRUE)
  for (con in connections) restores[[length(restores) + 1L]] <-
    .wb_graph_scoped_connection_budget(con, budgets, cache_kib = share)
  success <- TRUE
  attr(restore, "wb_graph_cache_kib") <- share
  restore
}

.wb_graph_scoped_connection_budget <- function(con, budgets, cache_kib = budgets$sqlite_cache_kib) {
  # Connection-local execution policy only: never journal/schema/durable state.
  # Existing bundle connections need the same disk-backed sorter admission as
  # graph scratch connections. Restore the caller's exact settings on all exits.
  before_temp <- DBI::dbGetQuery(con, "PRAGMA temp_store;")[[1L]][[1L]]
  before_cache <- DBI::dbGetQuery(con, "PRAGMA cache_size;")[[1L]][[1L]]
  before_policy <- con@ref$wb_graph_policy
  before_cap <- con@ref$wb_graph_cache_kib
  budgets <- .wb_graph_effective_budgets(con, budgets)
  cache_kib <- min(cache_kib, budgets$sqlite_cache_kib,
    if (is.null(before_cap)) Inf else before_cap)
  # SQLite temp_store changes DROP existing TEMP objects. Settings restoration
  # cannot restore those objects: reject before changing anything instead.
  if (before_temp != 1L) .wb_graph_require(!nrow(DBI::dbGetQuery(con,
    "SELECT 1 FROM sqlite_temp_master LIMIT 1;")), "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE",
    "Cannot change sorter policy while caller-owned TEMP objects exist.")
  restore <- function() {
    if (!DBI::dbIsValid(con)) return(invisible(NULL))
    if (before_temp != 1L) .wb_graph_require(!nrow(DBI::dbGetQuery(con,
      "SELECT 1 FROM sqlite_temp_master LIMIT 1;")), "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE",
      "Cannot restore sorter policy while new caller-owned TEMP objects exist.")
    DBI::dbExecute(con, paste0("PRAGMA cache_size=", before_cache, ";"))
    if (before_temp != 1L) DBI::dbExecute(con, paste0("PRAGMA temp_store=", before_temp, ";"))
    con@ref$wb_graph_policy <- before_policy
    con@ref$wb_graph_cache_kib <- before_cap
    invisible(NULL)
  }
  tryCatch({
    if (before_temp != 1L) DBI::dbExecute(con, "PRAGMA temp_store=FILE;")
    DBI::dbExecute(con, paste0("PRAGMA cache_size=-", cache_kib, ";"))
    .wb_graph_require(DBI::dbGetQuery(con, "PRAGMA temp_store;")[[1L]][[1L]] == 1L &&
      DBI::dbGetQuery(con, "PRAGMA cache_size;")[[1L]][[1L]] == -cache_kib,
      "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE", "Source connection did not admit disk-backed bounded sorting.")
  }, error = function(error) {
    try(restore(), silent = TRUE)
    .wb_graph_error("GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE", conditionMessage(error))
  })
  con@ref$wb_graph_policy <- budgets
  con@ref$wb_graph_cache_kib <- cache_kib
  restore
}

.wb_graph_disk_usage <- function(con,budgets=.wb_graph_effective_budgets(con)) {
  database <- DBI::dbGetQuery(con, "PRAGMA database_list;")
  path <- database$file[database$name == "main"][[1L]]
  pages <- as.double(DBI::dbGetQuery(con, "PRAGMA page_count;")[[1L]][[1L]])
  page_bytes <- as.double(DBI::dbGetQuery(con, "PRAGMA page_size;")[[1L]][[1L]])
  transient <- .wb_graph_transient_usage(path,budgets)
  usage <- c(list(database_bytes = pages * page_bytes),transient)
  attr(usage,"wb_graph_owned_spill_inventory") <- attr(transient,"wb_graph_owned_spill_inventory")
  attr(usage,"wb_graph_database_path") <- path
  usage
}

.wb_graph_fd_metadata_reservation <- function(budgets) {
  available <- as.numeric(budgets$memory_bytes)-budgets$sqlite_cache_kib*1024-
    8*budgets$partition_bytes-65536
  .wb_graph_require(available>0,"GRAPH_RESOURCE_EXCEEDED",
    "No working reservation remains for owned spill metadata.")
  floor(min(max(65536,as.numeric(budgets$memory_bytes)/32),available))
}

.wb_graph_file_identity <- function(path) {
  tryCatch(.Call(C_scwb_graph_file_identity,path),error=function(error)
    .wb_graph_error("GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE",conditionMessage(error)))
}

.wb_graph_transient_usage <- function(path = "",budgets=.wb_graph_budgets()) {
  journal_paths <- paste0(path, c("-wal", "-journal", "-shm"))
  journal <- file.info(journal_paths)$size
  # SQLite unlinks temporary sort/spill files while their descriptors are
  # still open. Directory inventories alone would silently omit these bytes.
  # Procfs is used only inside core resource accounting; never exposed to packs.
  temp_bytes <- 0; owned_bytes <- 0; inventory <- numeric(); temporary_ids <- character()
  fd_root <- "/proc/self/fd"
  .wb_graph_require(dir.exists(fd_root), "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE",
    "Bounded graph SQLite runtime requires Linux procfs for unlinked temporary spill accounting.")
  if (dir.exists(fd_root)) {
    allowance <- .wb_graph_fd_metadata_reservation(budgets)
    names <- tryCatch(.Call(C_scwb_graph_source_directory,fd_root,allowance),error=function(error) {
      code <- if(startsWith(conditionMessage(error),"GRAPH_RESOURCE_EXCEEDED:"))
        "GRAPH_RESOURCE_EXCEEDED" else "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE"
      .wb_graph_error(code,conditionMessage(error))
    })
    used <- names[[2L]]
    for(name in names[[1L]]) {
      fd <- file.path(fd_root,name)
      link <- target <- NULL
      link <- tryCatch(.Call(C_scwb_graph_readlink,fd,allowance-used),error=function(error) {
        code <- if(startsWith(conditionMessage(error),"GRAPH_RESOURCE_EXCEEDED:"))
          "GRAPH_RESOURCE_EXCEEDED" else "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE"
        .wb_graph_error(code,conditionMessage(error))
      })
      if(is.null(link))next
      # Only one readlink result remains live. The directory names and owned
      # inode inventory survive the loop; unrelated visited paths do not.
      target <- link[[1L]]; link_charge <- link[[2L]]
      # Classification accompanies this same actual bounded readlink; older
      # private adapters without the third scalar retain the literal predicate.
      kind <- if (length(link) >= 3L) link[[3L]] else NULL
      if (is.null(kind)) {
        temporary <- grepl("(^|/)(etilqs_|scwb_graph_tokens_|scwb_graph_identity_|scwb_object_meta_)",target,useBytes=TRUE)
        if(!temporary && !grepl("(^|/)scwb_graph_stage_",target,useBytes=TRUE))next
      } else {
        temporary <- kind == 1L
        if (kind == 0L) next
      }
      # Reserve a bounded stat/identity slot before constructing its R carrier.
      .wb_graph_require(used + link_charge + 2048 <= allowance,
        "GRAPH_RESOURCE_EXCEEDED", "Owned spill identity metadata exceeds bounded admission.")
      identity <- .wb_graph_file_identity(fd)
      size <- suppressWarnings(file.info(fd)$size)
      if(is.na(identity) || is.na(size))next
      before <- inventory[identity]
      if(is.na(before)) {
        # Includes names, inventory/temporary-ID vectors and their update copies.
        charge <- 1024 + 16 * (nchar(identity, type = "bytes") + 1)
        .wb_graph_require(used + link_charge + 2048 + charge <= allowance,
          "GRAPH_RESOURCE_EXCEEDED", "Owned spill inventory exceeds bounded admission.")
        used <- used + charge
        before <- 0
      }
      inventory[identity] <- max(size,before)
      if(temporary && !identity %in% temporary_ids)temporary_ids <- c(temporary_ids,identity)
    }
    owned_bytes <- sum(inventory)
    temp_bytes <- sum(inventory[temporary_ids])
  }
  usage <- list(journal_bytes = sum(journal[!is.na(journal)]), temporary_bytes = temp_bytes,
    owned_spill_bytes=owned_bytes,
    temporary_accounting = if (dir.exists(fd_root)) "procfs_open_descriptors" else "unavailable")
  attr(usage,"wb_graph_owned_spill_inventory") <- inventory
  usage
}

.wb_graph_spill_adjustment <- function(usage,path,bytes) {
  .wb_graph_require(length(bytes)==1L && is.finite(bytes) && bytes>=0,
    "GRAPH_RESOURCE_ACCOUNTING_UNAVAILABLE","Cannot measure owned graph scratch.")
  if(is.null(path) || !nzchar(path))return(bytes)
  inventory <- attr(usage,"wb_graph_owned_spill_inventory",exact=TRUE)
  identity <- .wb_graph_file_identity(path)
  observed <- if(is.na(identity))NA_real_ else inventory[identity]
  if(!length(observed) || is.na(observed))observed <- 0
  max(0,bytes-observed)
}

.wb_graph_transient_admit <- function(budgets, path = "") {
  usage <- .wb_graph_transient_usage(path,budgets)
  .wb_graph_require(usage$journal_bytes <= as.numeric(budgets$wal_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Graph SQLite WAL/journal/SHM budget exceeded.")
  .wb_graph_require(usage$owned_spill_bytes + .wb_graph_session_copy_reservation(budgets) <= as.numeric(budgets$token_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Graph combined canonical-token/SQLite temporary spill budget exceeded.")
  invisible(usage)
}

.wb_graph_spill_admit <- function(budgets, scratch_path = NULL) {
  usage <- .wb_graph_transient_usage(budgets=budgets)
  scratch_bytes <- if (is.null(scratch_path)) 0 else file.info(scratch_path)$size
  adjustment <- .wb_graph_spill_adjustment(usage,scratch_path,scratch_bytes)
  .wb_graph_require(usage$owned_spill_bytes + adjustment +
    .wb_graph_session_copy_reservation(budgets) <=
    as.numeric(budgets$token_bytes), "GRAPH_RESOURCE_EXCEEDED",
    "Combined graph scratch database/canonical-token/temporary spill budget exceeded.")
  invisible(usage)
}

.wb_graph_disk_admit <- function(con, budgets, baseline = NULL) {
  usage <- .wb_graph_disk_usage(con,budgets)
  if (is.null(baseline)) .wb_graph_require(usage$database_bytes <= as.numeric(budgets$storage_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Graph staging database budget exceeded.")
  else .wb_graph_require(max(0, usage$database_bytes - baseline$database_bytes) <=
    as.numeric(budgets$published_bytes), "GRAPH_RESOURCE_EXCEEDED",
    "Graph publication database-growth budget exceeded.")
  .wb_graph_require(usage$journal_bytes <= as.numeric(budgets$wal_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Graph SQLite WAL/journal/SHM budget exceeded.")
  adjustment <- if(is.null(baseline) || isTRUE(attr(con,"wb_graph_owned_stage")))
    .wb_graph_spill_adjustment(usage,attr(usage,"wb_graph_database_path"),usage$database_bytes) else 0
  .wb_graph_require(usage$owned_spill_bytes + adjustment + .wb_graph_session_copy_reservation(budgets) <=
    as.numeric(budgets$token_bytes), "GRAPH_RESOURCE_EXCEEDED", "Combined graph scratch and spill budget exceeded.")
  invisible(usage)
}

.wb_graph_session_copy_reservation <- function(budgets) {
  attr(budgets,"wb_graph_session_copy_bytes",exact=TRUE) %||% 0
}

.wb_graph_i64 <- function(value) {
  .wb_graph_require(.wb_graph_int64(value) && !startsWith(value, "-"),
    "GRAPH_COUNT_INVALID", "Expected exact nonnegative decimal int64.")
  bit64::as.integer64(value)
}

.wb_graph_add_count <- function(count, increment) {
  next_count <- suppressWarnings(.wb_graph_i64(count) + bit64::as.integer64(increment))
  .wb_graph_require(!is.na(next_count), "GRAPH_COUNT_OVERFLOW", "Count overflow.")
  as.character(next_count)
}

.wb_graph_materialization_admit <- function(value, bytes) {
  # Count canonical tokens without allocating a whole serialized graph or
  # expanded attribute/mapping rows. Abort before visiting the remaining tree.
  .wb_graph_require(is.numeric(bytes) && length(bytes) == 1L &&
    is.finite(bytes) && bytes > 0, "GRAPH_RESOURCE_POLICY_INVALID", "Materialization budget.")
  fast <- .wb_graph_partition_json(value, bytes)
  if (!is.null(fast)) return(invisible(nchar(fast, type = "bytes")))
  used <- 0
  add <- function(n) {
    used <<- used + n
    .wb_graph_require(used <= bytes, "GRAPH_RESOURCE_EXCEEDED",
      "Whole-object materialization budget exceeded; use bounded graph parts.")
  }
  walk <- function(x) {
    if (is.null(x)) {add(4); return(invisible(NULL))}
    if (is.list(x)) {
      add(2 + max(0, length(x) - 1))
      object <- !is.null(names(x))
      for (i in seq_along(x)) {
        if (object) {
          .wb_graph_require(nchar(names(x)[[i]], type = "bytes") <= bytes,
            "GRAPH_RESOURCE_EXCEEDED", "Oversized field token.")
          add(nchar(.wb_operation_pack_canonical_json(names(x)[[i]]), type = "bytes") + 1)
        }
        walk(x[[i]])
      }
    } else {
      if (is.character(x)) .wb_graph_require(all(nchar(x, type = "bytes") <= bytes),
        "GRAPH_RESOURCE_EXCEEDED", "Oversized scalar token.")
      add(nchar(.wb_operation_pack_canonical_json(x), type = "bytes"))
    }
    invisible(NULL)
  }
  walk(value)
  invisible(used)
}

.wb_graph_create_schema <- function(con, retained = TRUE) {
  .wb_graph_backend_assert(con)
  DBI::dbExecute(con, paste0("CREATE TABLE IF NOT EXISTS artifact_graph_meta (",
    "artifact_id TEXT PRIMARY KEY,profile TEXT NOT NULL,direction_mode TEXT NOT NULL,",
    "content_identity_json TEXT,binding_identity_json TEXT,descriptor_json TEXT,",
    "descriptor_identity_json TEXT,canonical_bytes TEXT,",
    if (retained) "FOREIGN KEY(artifact_id) REFERENCES artifacts(artifact_id) DEFERRABLE INITIALLY DEFERRED" else
      "CHECK(profile='graph_sqlite_v1' OR profile LIKE 'graph_hdf5_v1:%')", ");"))
  DBI::dbExecute(con, paste0("CREATE TABLE IF NOT EXISTS artifact_graph_rows (",
    "artifact_id TEXT NOT NULL,component TEXT NOT NULL CHECK(component IN (",
    paste0("'", .wb_graph_components(), "'", collapse = ","), ")),",
    "row_ordinal INTEGER NOT NULL CHECK(typeof(row_ordinal)='integer' AND row_ordinal>=0),",
    .wb_graph_column_ddl(),",PRIMARY KEY(artifact_id,component,row_ordinal),",
    "FOREIGN KEY(artifact_id) REFERENCES artifact_graph_meta(artifact_id) DEFERRABLE INITIALLY DEFERRED);"))
  unique_fields <- list(nodes = "node_id", edges = "edge_id", incidences = "incidence_id",
    bindings = "binding_id")
  for (component in names(unique_fields)) DBI::dbExecute(con, paste0(
    "CREATE UNIQUE INDEX IF NOT EXISTS graph_", component, "_id ON artifact_graph_rows",
    "(artifact_id,", unique_fields[[component]],
    ") WHERE component='", component, "';"))
  DBI::dbExecute(con, paste0("CREATE UNIQUE INDEX IF NOT EXISTS graph_edge_incidence ",
    "ON artifact_graph_rows(artifact_id,edge_id,",
    "ordinal) WHERE component='incidences';"))
  DBI::dbExecute(con, paste0("CREATE UNIQUE INDEX IF NOT EXISTS graph_field_id ",
    "ON artifact_graph_rows(artifact_id,scope,",
    "field_ordinal) WHERE component='attribute_fields';"))
  DBI::dbExecute(con, paste0("CREATE UNIQUE INDEX IF NOT EXISTS graph_field_name ",
    "ON artifact_graph_rows(artifact_id,scope,",
    "name) WHERE component='attribute_fields';"))
  DBI::dbExecute(con, paste0("CREATE UNIQUE INDEX IF NOT EXISTS graph_value_key ",
    "ON artifact_graph_rows(artifact_id,scope,",
    "field_ordinal,entity_ordinal) ",
    "WHERE component='attribute_values';"))
  for (field in c("node_id", "axis_id")) DBI::dbExecute(con, paste0(
    "CREATE UNIQUE INDEX IF NOT EXISTS graph_mapping_", field,
    " ON artifact_graph_rows(artifact_id,binding_id,",
    field, ") WHERE component='binding_mappings';"))
  invisible(TRUE)
}

.wb_graph_backend_assert <- function(con) {
  available <- tryCatch(DBI::dbGetQuery(con, "SELECT octet_length('x') n;")$n[[1]] == 1,
    error = function(error) FALSE)
  .wb_graph_require(isTRUE(available), "GRAPH_BACKEND_VERSION_UNSUPPORTED",
    "Graph bounded reads require SQLite octet_length support (3.43 or later).")
  invisible(TRUE)
}

.wb_graph_configure <- function(con, budgets, cache_kib = budgets$sqlite_cache_kib) {
  DBI::dbExecute(con, "PRAGMA foreign_keys=ON;")
  DBI::dbExecute(con, "PRAGMA temp_store=FILE;")
  DBI::dbExecute(con, paste0("PRAGMA cache_size=-", cache_kib, ";"))
  invisible(TRUE)
}

.wb_graph_stage_new <- function(direction_mode, budgets = list(), cache_kib = NULL) {
  budgets <- .wb_graph_budgets(budgets)
  .wb_graph_transient_usage(budgets=budgets)
  .wb_graph_require(.wb_graph_string(direction_mode) && direction_mode %in%
    c("directed", "undirected", "mixed"), "GRAPH_DIRECTION_INVALID", "Invalid header.")
  state <- new.env(parent = emptyenv())
  state$budgets <- .wb_graph_budgets(budgets)
  if (!is.null(cache_kib)) .wb_graph_require(is.numeric(cache_kib) && length(cache_kib) == 1L &&
    is.finite(cache_kib) && cache_kib == floor(cache_kib) && cache_kib >= 1 &&
    cache_kib <= state$budgets$sqlite_cache_kib, "GRAPH_RESOURCE_POLICY_INVALID", "Invalid stage cache share.")
  state$path <- tempfile("scwb_graph_stage_", fileext = ".sqlite")
  state$closed <- FALSE
  succeeded <- FALSE
  on.exit(if (!succeeded) .wb_graph_stage_discard(state), add = TRUE)
  state$con <- DBI::dbConnect(RSQLite::SQLite(), state$path, bigint = "character")
  attr(state$con, "wb_graph_owned_stage") <- TRUE
  # Register after SQLite creates its external pointer. R finalizes newer
  # registrations first: close our owned connection before its pointer is
  # collected, including abandoned session values and process exit.
  reg.finalizer(state, function(x) .wb_graph_stage_discard(x), onexit = TRUE)
  .wb_graph_storage_fault("connected", state)
  .wb_graph_configure(state$con, state$budgets,
    if (is.null(cache_kib)) state$budgets$sqlite_cache_kib else cache_kib)
  if (!is.null(cache_kib)) {
    state$con@ref$wb_graph_policy <- state$budgets
    state$con@ref$wb_graph_cache_kib <- cache_kib
  }
  .wb_graph_storage_fault("configured", state)
  .wb_graph_create_schema(state$con, retained = FALSE)
  DBI::dbExecute(state$con, paste0("INSERT INTO artifact_graph_meta",
    "(artifact_id,profile,direction_mode) VALUES('staged','graph_sqlite_v1',?);"),
    params = list(direction_mode))
  state$counts <- stats::setNames(rep("0", length(.wb_graph_components())),
    .wb_graph_components())
  state$component <- 1L
  state$finished <- FALSE
  .wb_graph_disk_admit(state$con, state$budgets)
  succeeded <- TRUE
  state
}

.wb_graph_storage_fault <- function(event, state) {
  hook <- getOption("scworkbench.graph_storage_test_hook")
  if (is.function(hook)) hook(event, state)
  invisible(TRUE)
}

.wb_graph_stage_discard <- function(state) {
  if (!isTRUE(state$closed)) {
    if (!is.null(state$con) && DBI::dbIsValid(state$con)) DBI::dbDisconnect(state$con)
    for (path in c(state$path, paste0(state$path, c(".h5", "-wal", "-shm", "-journal"))))
      if (file.exists(path)) unlink(path)
    state$closed <- TRUE
  }
  invisible(TRUE)
}

.wb_graph_page_scope <- local({
  counter <- 0
  function() {
    counter <<- counter + 1
    paste0("wb_graph_page_", Sys.getpid(), "_", format(counter, scientific = FALSE, trim = TRUE))
  }
})

.wb_graph_page <- function(con, artifact_id, component, after, page, bytes,
                           predicate = "", params = list(), native = FALSE) {
  .wb_graph_require(is.numeric(page) && length(page) == 1L &&
    is.finite(page) && page > 0 && page == floor(page) && page <= 2147483647 &&
    is.numeric(bytes) && length(bytes) == 1L && is.finite(bytes) && bytes > 0,
    "GRAPH_RESOURCE_POLICY_INVALID", "Invalid graph page row/byte limit.")
  # Ordinal/length carriers have their own finite allowance even for tiny JSON.
  header_limit <- min(page, max(1, floor(bytes / 256)), 16384)
  where <- paste0(" WHERE artifact_id=? AND component=? ", predicate,
    " AND row_ordinal>=CAST(? AS INTEGER)")
  values <- c(list(artifact_id, component), params, list(after))
  # A single statement reads one SQLite snapshot. Admit equal byte shares
  # before returning text to R. A wide row needs the original variable-size
  # admission below, so discard this probe and read a fresh complete page.
  if (!native) {
    # OFFSET 0 keeps the ordered LIMIT in a subquery so SQLite can project
    # virtual JSON once. Check order explicitly across the outer projection.
    rows <- DBI::dbGetQuery(con, paste0("SELECT row_ordinal,octet_length(record_json) n,",
      "CASE WHEN octet_length(record_json)<=? THEN record_json END record_json",
      " FROM (SELECT row_ordinal,record_json FROM artifact_graph_rows", where,
      " ORDER BY row_ordinal LIMIT ? OFFSET 0);"),
      params = c(list(floor(bytes / header_limit)), values, list(header_limit)))
    if (!nrow(rows)) {
      rows$record_json <- character()
      rows$n <- NULL
      return(rows)
    }
    ord <- bit64::as.integer64(rows$row_ordinal)
    if (is.character(rows$record_json) && !anyNA(rows$record_json) &&
        !anyNA(ord) && all(ord[-1L] > ord[-length(ord)])) {
      .wb_graph_require(identical(as.numeric(rows$n),
        as.numeric(nchar(enc2utf8(rows$record_json), type = "bytes"))),
        "GRAPH_SOURCE_PAYLOAD_INVALID",
        "Graph page differs from its admitted ordinal/encoded-length header.")
      rows$n <- NULL
      return(rows)
    }
    rm(rows, ord)
  }
  # One private snapshot across the two bounded reads. SAVEPOINT nests without
  # committing or rolling back caller-owned transactions, including RO handles.
  scope <- .wb_graph_page_scope()
  DBI::dbExecute(con, paste0("SAVEPOINT ", scope, ";"))
  active <- TRUE
  on.exit(if (active) {
    try(DBI::dbExecute(con, paste0("ROLLBACK TO ", scope, ";")), silent = TRUE)
    try(DBI::dbExecute(con, paste0("RELEASE ", scope, ";")), silent = TRUE)
  }, add = TRUE)
  header <- DBI::dbGetQuery(con, paste0("SELECT row_ordinal,octet_length(record_json) n",
    " FROM artifact_graph_rows", where, " ORDER BY row_ordinal LIMIT ?;"),
    params = c(values, list(header_limit)))
  if (!nrow(header)) {
    rows <- header[FALSE, "row_ordinal", drop = FALSE]
    rows$record_json <- character()
  } else {
    lengths <- as.numeric(header$n)
    .wb_graph_require(all(is.finite(lengths) & lengths >= 0 &
      lengths == floor(lengths) & lengths <= 2147483647),
      "GRAPH_SOURCE_PAYLOAD_INVALID", "Invalid graph encoded-record length.")
    used <- 0; admitted <- 0L
    for (n in lengths) {
      if (n > bytes - used) break
      used <- used + n; admitted <- admitted + 1L
    }
    .wb_graph_require(admitted > 0L, "GRAPH_RESOURCE_EXCEEDED",
      "Single graph record exceeds the admitted decoded-partition budget.")
    ordinals <- as.character(header$row_ordinal[seq_len(admitted)])
    projection <- if (native) {
      fields <- .wb_graph_columns[[component]]
      if (component=="attribute_values") fields <- c(fields,"value_bool")
      paste(c("octet_length(record_json) AS canonical_nbytes",fields),collapse=",")
    } else "record_json"
    rows <- DBI::dbGetQuery(con, paste0("SELECT row_ordinal,",projection,
      " FROM artifact_graph_rows", where,
      " AND row_ordinal<=CAST(? AS INTEGER) ORDER BY row_ordinal;"),
      params = c(values, list(ordinals[[admitted]])))
    .wb_graph_require(identical(as.character(rows$row_ordinal), ordinals) &&
      identical(as.numeric(if(native) rows$canonical_nbytes else nchar(enc2utf8(rows$record_json), type = "bytes")),
        lengths[seq_len(admitted)]), "GRAPH_SOURCE_PAYLOAD_INVALID",
      "Graph page differs from its admitted ordinal/encoded-length header.")
  }
  DBI::dbExecute(con, paste0("RELEASE ", scope, ";"))
  active <- FALSE
  rows
}

.wb_graph_scan <- function(con, artifact_id, component, callback, page = 512L,
                           predicate = "", params = list(), bytes = 1048576, native = FALSE) {
  # RSQLite has one live result per connection. Keyset pages are independently
  # closed before callbacks, permitting bounded nested field/value scans.
  after <- "0"
  repeat {
    rows <- .wb_graph_page(con, artifact_id, component, after, page, bytes,
      predicate, params, native=native)
    if (!nrow(rows)) break
    callback(rows)
    after <- .wb_graph_add_count(as.character(rows$row_ordinal[[nrow(rows)]]), 1L)
  }
  invisible(TRUE)
}

.wb_graph_parse <- function(json) .wb_operation_pack_parse_canonical_json(json)

.wb_graph_append <- function(state, component, rows, first_ordinal = NULL) {
  .wb_graph_require(!state$closed && !state$finished, "GRAPH_WRITER_RETIRED", "Writer retired.")
  index <- match(component, .wb_graph_components())
  .wb_graph_require(!is.na(index) && index >= state$component,
    "GRAPH_PART_ORDER_INVALID", "Components cannot be repeated or reordered.")
  rows <- .wb_graph_records(rows)
  .wb_graph_require(as.numeric(utils::object.size(rows)) <= as.numeric(state$budgets$memory_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Decoded graph part exceeds working-memory admission.")
  .wb_graph_require(length(rows) <= state$budgets$partition_rows,
    "GRAPH_RESOURCE_EXCEEDED", "Partition row budget exceeded.")
  start <- state$counts[[component]]
  .wb_graph_require(is.null(first_ordinal) || identical(first_ordinal, start),
    "GRAPH_PART_ORDER_INVALID", "Partition is stale, repeated or missing.")
  if (!length(rows)) {state$component <- index; return(invisible(TRUE))}
  encoded <- .wb_graph_rows_json(component, rows, state$budgets$partition_bytes)
  if (is.null(encoded)) {
    .wb_graph_rows_validate(component,rows,state$budgets$partition_bytes)
    encoded <- vapply(rows, .wb_operation_pack_canonical_json, character(1))
  }
  .wb_graph_require(sum(nchar(encoded, type = "bytes")) <= state$budgets$partition_bytes,
    "GRAPH_RESOURCE_EXCEEDED", "Decoded partition byte budget exceeded.")
  ordinals <- as.character(.wb_graph_i64(start) + bit64::as.integer64(seq_along(rows) - 1L))
  tryCatch(DBI::dbWithTransaction(state$con, {
    DBI::dbAppendTable(state$con, "artifact_graph_rows", data.frame(artifact_id = "staged",
      component = component, row_ordinal = bit64::as.integer64(ordinals), .wb_graph_native_rows(component,rows)))
    .wb_graph_disk_admit(state$con, state$budgets)
  }), error = function(error) {
    if (inherits(error, "wb_graph_error")) stop(error)
    .wb_graph_error("GRAPH_ROWS_INVALID", conditionMessage(error))
  })
  state$counts[[component]] <- .wb_graph_add_count(start, length(rows))
  state$component <- index
  .wb_graph_disk_admit(state$con, state$budgets)
  invisible(TRUE)
}

.wb_graph_row_validate <- function(component, record) {
  fields <- switch(component, nodes = "node_id", edges = c("edge_id", "kind", "direction"),
    incidences = c("incidence_id", "edge_id", "node_id", "role", "ordinal"),
    attribute_fields = c("scope", "field_ordinal", "name", "type", "nullable"),
    attribute_values = c("scope", "field_ordinal", "entity_ordinal", "value"),
    bindings = c("binding_ordinal", "binding_id", "axis_kind", "source_ref", "source_snapshot_identity",
      "axis_content_identity", "axis_order_identity"),
    binding_mappings = c("binding_id", "mapping_ordinal", "node_id", "axis_id"))
  .wb_graph_closed(record, fields, component)
  for (name in intersect(fields, c("node_id", "edge_id", "incidence_id", "binding_id", "axis_id", "name")))
    .wb_graph_require(.wb_graph_string(record[[name]]), "GRAPH_ID_INVALID", name)
  for (name in intersect(fields, "ordinal")) {
    value <- record[[name]]
    .wb_graph_require(is.numeric(value) && length(value) == 1L && is.finite(value) &&
      value >= 0 && value <= 999999999999999 && value == floor(value),
      "GRAPH_ORDINAL_INVALID", name)
  }
  for (name in intersect(fields, c("field_ordinal", "entity_ordinal", "binding_ordinal", "mapping_ordinal")))
    .wb_graph_i64(record[[name]])
  if (component == "edges") .wb_graph_require(.wb_graph_string(record$kind) &&
    .wb_graph_string(record$direction) && record$kind %in% c("ordinary", "hyper") &&
    record$direction %in% c("directed", "undirected"), "GRAPH_DIRECTION_INVALID", "Invalid edge.")
  if (component == "incidences") .wb_graph_require(.wb_graph_string(record$role) &&
    record$role %in% c("tail", "head", "member"),
    "GRAPH_ROLE_INVALID", "Invalid incidence role.")
  if (component %in% c("attribute_fields", "attribute_values"))
    .wb_graph_require(.wb_graph_string(record$scope) &&
      record$scope %in% c("graph", "node", "edge", "incidence"),
      "GRAPH_ATTRIBUTE_INVALID", "Invalid attribute scope.")
  if (component == "attribute_fields") .wb_graph_require(.wb_graph_string(record$type) && record$type %in%
    c("bool", "utf8", "int64_decimal_string", "float64_le_hex") &&
    is.logical(record$nullable) && length(record$nullable) == 1L && !is.na(record$nullable),
    "GRAPH_ATTRIBUTE_INVALID", "Invalid attribute declaration.")
  invisible(TRUE)
}

.wb_graph_validate_sql <- function(con, artifact_id, budgets = .wb_graph_budgets()) {
  .wb_graph_backend_assert(con)
  .wb_graph_require("node_id" %in% DBI::dbGetQuery(con,"PRAGMA main.table_info(artifact_graph_rows)")$name,
    "GRAPH_VERSION_UNSUPPORTED","Expected native graph columns. Open row-JSON bundles with their original runtime.")
  database <- DBI::dbGetQuery(con, "PRAGMA database_list;")
  database_path <- database$file[database$name == "main"][[1L]]
  oversized <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows WHERE artifact_id=? ",
    "AND octet_length(record_json)>? LIMIT 1;"), params = list(artifact_id, budgets$partition_bytes))
  .wb_graph_require(!nrow(oversized), "GRAPH_RESOURCE_EXCEEDED", "Stored graph record exceeds decoded budget.")
  oversized <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_meta WHERE artifact_id=? AND (",
    "COALESCE(octet_length(content_identity_json),0)+COALESCE(octet_length(binding_identity_json),0)+",
    "COALESCE(octet_length(descriptor_json),0)+COALESCE(octet_length(descriptor_identity_json),0)+",
    "COALESCE(octet_length(profile),0)+COALESCE(octet_length(direction_mode),0)+",
    "COALESCE(octet_length(canonical_bytes),0)+COALESCE(octet_length(artifact_id),0)>?) LIMIT 1;"),
    params = list(artifact_id, budgets$partition_bytes))
  .wb_graph_require(!nrow(oversized), "GRAPH_RESOURCE_EXCEEDED", "Graph identity header exceeds decoded budget.")
  meta <- DBI::dbGetQuery(con, paste0("SELECT * FROM artifact_graph_meta WHERE artifact_id=? AND ",
    "COALESCE(octet_length(content_identity_json),0)+COALESCE(octet_length(binding_identity_json),0)+",
    "COALESCE(octet_length(descriptor_json),0)+COALESCE(octet_length(descriptor_identity_json),0)+",
    "COALESCE(octet_length(profile),0)+COALESCE(octet_length(direction_mode),0)+",
    "COALESCE(octet_length(canonical_bytes),0)+COALESCE(octet_length(artifact_id),0)<=?;"),
    params = list(artifact_id, budgets$partition_bytes))
  .wb_graph_require(nrow(meta) == 1L && meta$profile[[1]] == "graph_sqlite_v1",
    "GRAPH_VERSION_UNSUPPORTED", "Graph registry missing or unsupported.")
  .wb_graph_require(meta$direction_mode[[1]] %in% c("directed", "undirected", "mixed"),
    "GRAPH_DIRECTION_INVALID", "Invalid stored direction mode.")
  hidden <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows WHERE artifact_id=? AND (",
    "typeof(row_ordinal)!='integer' OR row_ordinal<0 OR component NOT IN (",
    paste0("'", .wb_graph_components(), "'", collapse = ","),
    ") OR NOT json_valid(record_json)) LIMIT 1;"), params = list(artifact_id))
  .wb_graph_require(!nrow(hidden), "GRAPH_ROWS_INVALID", "Hidden/unknown/invalid stored component rows.")
  unique_keys <- list(nodes = "node_id", edges = "edge_id", incidences = "incidence_id",
    attribute_fields = c("scope", "name"), attribute_values = c("scope", "field_ordinal", "entity_ordinal"),
    bindings = "binding_id", binding_mappings = c("binding_id", "node_id"))
  for (component in names(unique_keys)) {
    group <- paste(unique_keys[[component]], collapse = ",")
    duplicate <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows ",
      "WHERE artifact_id=? AND component=? GROUP BY ", group, " HAVING COUNT(*)>1 LIMIT 1;"),
      params = list(artifact_id, component))
    .wb_graph_require(!nrow(duplicate), "GRAPH_ID_DUPLICATE", component)
  }
  duplicate <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows ",
    "WHERE artifact_id=? AND component='binding_mappings' GROUP BY ",
    "binding_id,axis_id ",
    "HAVING COUNT(*)>1 LIMIT 1;"), params = list(artifact_id))
  .wb_graph_require(!nrow(duplicate), "GRAPH_BINDINGS_INVALID", "Noninjective axis mapping.")
  max_edge_bytes <- 0
  for (component in .wb_graph_components()) {
    expected <- "0"
    .wb_graph_scan(con, artifact_id, component, function(rows) {
      .wb_graph_require(identical(as.character(rows$row_ordinal), as.character(
        .wb_graph_i64(expected) + bit64::as.integer64(seq_len(nrow(rows)) - 1L))),
        "GRAPH_PART_ORDER_INVALID", "Missing/gapped stored partition rows.")
      if (!.wb_graph_json_rows_valid(component, rows$record_json, budgets$partition_bytes))
        for (json in rows$record_json) .wb_graph_row_validate(component, .wb_graph_parse(json))
      if (component == "edges" && nrow(rows))
        max_edge_bytes <<- max(max_edge_bytes,nchar(rows$record_json,type="bytes"))
      expected <<- .wb_graph_add_count(expected, nrow(rows))
    }, page = budgets$partition_rows, bytes = budgets$partition_bytes)
  }
  # The disk join computes arity/counts, not a per-edge in-memory incidence list.
  # Reuse the maximum observed by the complete validated scan, never another
  # graph pass. A single giant record retains the historical scalar admission.
  aggregate_carrier_bytes <- 1024
  .wb_graph_require(is.numeric(max_edge_bytes) && length(max_edge_bytes)==1L &&
    is.finite(max_edge_bytes) && max_edge_bytes>=0 && max_edge_bytes==floor(max_edge_bytes) &&
    is.numeric(budgets$partition_bytes) && length(budgets$partition_bytes)==1L &&
    is.finite(budgets$partition_bytes) && budgets$partition_bytes>0 &&
    max_edge_bytes<=budgets$partition_bytes && is.numeric(budgets$partition_rows) &&
    length(budgets$partition_rows)==1L && is.finite(budgets$partition_rows) &&
    budgets$partition_rows>=1 && budgets$partition_rows<=2147483647 &&
    budgets$partition_rows==floor(budgets$partition_rows),
    "GRAPH_RESOURCE_EXCEEDED","Invalid graph aggregate byte-bound observation.")
  aggregate_rows <- max(1,min(budgets$partition_rows,
    floor(budgets$partition_bytes/(max_edge_bytes+aggregate_carrier_bytes))))
  .wb_graph_require(is.finite(aggregate_rows) && aggregate_rows>=1 &&
    aggregate_rows<=budgets$partition_rows && aggregate_rows==floor(aggregate_rows),
    "GRAPH_RESOURCE_EXCEEDED","Invalid graph aggregate fetch bound.")
  aggregate_rows <- as.integer(aggregate_rows)
  .wb_graph_storage_fault("edge_aggregate_ready",list(con=con,artifact_id=artifact_id,
    observed_max_edge_bytes=max_edge_bytes,max_rows=aggregate_rows))
  edge_sql <- paste0("SELECT CASE WHEN typeof(e.record_json)='text' AND ",
    "octet_length(e.record_json)<=? THEN e.record_json ELSE NULL END edge_json,COUNT(i.row_ordinal) n,",
    "MIN(i.ordinal) lo,MAX(i.ordinal) hi,",
    "SUM(i.role='tail') tails,",
    "SUM(i.role='head') heads,",
    "SUM(i.role='member') members ",
    "FROM artifact_graph_rows e LEFT JOIN artifact_graph_rows i ON i.artifact_id=e.artifact_id ",
    "AND i.component='incidences' AND i.edge_id=e.edge_id ",
    "WHERE e.artifact_id=? AND e.component='edges' GROUP BY e.row_ordinal ORDER BY e.row_ordinal;")
  cursor <- DBI::dbSendQuery(con, edge_sql, params = list(max_edge_bytes,artifact_id))
  tryCatch(repeat {
    .wb_graph_transient_admit(budgets, database_path)
    batch <- DBI::dbFetch(cursor, n = aggregate_rows)
    if (!nrow(batch)) break
    .wb_graph_require(is.character(batch$edge_json) && !anyNA(batch$edge_json),
      "GRAPH_RESOURCE_EXCEEDED", "Graph aggregate record changed after byte admission.")
    encoded <- nchar(batch$edge_json,type="bytes")
    .wb_graph_require(all(encoded<=max_edge_bytes) &&
      all(encoded<=budgets$partition_bytes) &&
      (nrow(batch)==1L || sum(encoded)+aggregate_carrier_bytes*nrow(batch)<=budgets$partition_bytes),
      "GRAPH_RESOURCE_EXCEEDED", "Graph aggregate batch exceeds decoded byte admission.")
    .wb_graph_storage_fault("edge_aggregate_batch", list(
      rows = nrow(batch), encoded_bytes = sum(encoded),
      carrier_bytes=aggregate_carrier_bytes*nrow(batch),max_rows=aggregate_rows,
      observed_max_edge_bytes=max_edge_bytes))
    edge <- .wb_graph_parse_rows("edges", batch$edge_json, budgets$partition_bytes)
    direction <- vapply(edge, `[[`, character(1), "direction")
    kind <- vapply(edge, `[[`, character(1), "kind")
    n <- bit64::as.integer64(batch$n)
    mode_ok <- meta$direction_mode[[1]] == "mixed" | meta$direction_mode[[1]] == direction
    ordinal_ok <- n > 0 & as.character(batch$lo) == "0" & bit64::as.integer64(batch$hi) == n - 1
    arity_ok <- ifelse(kind == "ordinary", ifelse(direction == "directed",
      n == 2 & batch$tails == 1 & batch$heads == 1,
      n == 2 & batch$members == 2), ifelse(direction == "directed",
      batch$tails > 0 & batch$heads > 0 & batch$members == 0, batch$members == n))
    valid <- mode_ok & ordinal_ok & arity_ok
    bad <- which(is.na(valid) | !valid)
    if (length(bad)) {
      i <- bad[[1L]]; id <- edge[[i]]$edge_id
      .wb_graph_require(mode_ok[[i]], "GRAPH_DIRECTION_INVALID", id)
      .wb_graph_require(ordinal_ok[[i]], "GRAPH_ORDINAL_INVALID", id)
      .wb_graph_require(arity_ok[[i]], "GRAPH_ARITY_INVALID", id)
    }
  }, finally = DBI::dbClearResult(cursor))
  .wb_graph_transient_admit(budgets,database_path)
  # Existence/order are independently checked against indexed durable rows.
  bad <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows i ",
    "LEFT JOIN artifact_graph_rows n ON n.artifact_id=i.artifact_id AND n.component='nodes' ",
    "AND n.node_id=i.node_id ",
    "LEFT JOIN artifact_graph_rows e ON e.artifact_id=i.artifact_id AND e.component='edges' ",
    "AND e.edge_id=i.edge_id ",
    "WHERE i.artifact_id=? AND i.component='incidences' AND ",
    "(n.row_ordinal IS NULL OR e.row_ordinal IS NULL) LIMIT 1;"), params = list(artifact_id))
  .wb_graph_require(!nrow(bad), "GRAPH_INCIDENCE_DANGLING", "Dangling incidence.")
  order_cursor <- DBI::dbSendQuery(con, paste0("SELECT e.row_ordinal edge_ordinal,",
    "i.ordinal ordinal,",
    "i.role role,e.kind kind,",
    "e.direction direction FROM artifact_graph_rows i ",
    "JOIN artifact_graph_rows e ON e.artifact_id=i.artifact_id AND e.component='edges' ",
    "AND e.edge_id=i.edge_id ",
    "WHERE i.artifact_id=? AND i.component='incidences' ORDER BY i.row_ordinal;"),
    params = list(artifact_id))
  previous_edge <- bit64::as.integer64(-1)
  previous_ordinal <- -1
  tryCatch(repeat {
    .wb_graph_transient_admit(budgets, database_path)
    batch <- DBI::dbFetch(order_cursor, n = budgets$partition_rows)
    if (!nrow(batch)) break
    current <- bit64::as.integer64(batch$edge_ordinal)
    ordinal <- as.numeric(batch$ordinal)
    before_edge <- c(previous_edge, utils::head(current, -1L))
    before_ordinal <- c(previous_ordinal, utils::head(ordinal, -1L))
    order_ok <- (current > before_edge & ordinal == 0) |
      (current == before_edge & ordinal == before_ordinal + 1)
    role_ok <- !(batch$kind == "ordinary" & batch$direction == "directed") |
      batch$role == ifelse(ordinal == 0, "tail", "head")
    valid <- order_ok & role_ok; bad <- which(is.na(valid) | !valid)
    if (length(bad)) {
      i <- bad[[1L]]
      .wb_graph_require(order_ok[[i]], "GRAPH_ORDER_INVALID", "Incidences do not follow declared edge/ordinal order.")
      .wb_graph_require(role_ok[[i]], "GRAPH_ROLE_INVALID", "Directed ordinary edge must be tail then head.")
    }
    previous_edge <- utils::tail(current, 1L); previous_ordinal <- utils::tail(ordinal, 1L)
  }, finally = DBI::dbClearResult(order_cursor))
  .wb_graph_validate_sql_attributes(con, artifact_id, budgets)
  invisible(TRUE)
}

.wb_graph_count <- function(con, artifact_id, component) {
  meta <- .wb_graph_column_meta(con,artifact_id)
  if (!is.null(meta)) return(meta$counts[[component]])
  DBI::dbGetQuery(con, paste0("SELECT CAST(COUNT(*) AS TEXT) n FROM artifact_graph_rows ",
    "WHERE artifact_id=? AND component=?;"), params = list(artifact_id, component))$n[[1]]
}

.wb_graph_validate_sql_attributes <- function(con, artifact_id, budgets) {
  expected_fields <- stats::setNames(rep("0", 4), c("graph", "node", "edge", "incidence"))
  counts <- c(graph = "1", node = .wb_graph_count(con, artifact_id, "nodes"),
    edge = .wb_graph_count(con, artifact_id, "edges"),
    incidence = .wb_graph_count(con, artifact_id, "incidences"))
  .wb_graph_scan(con, artifact_id, "attribute_fields", function(rows) {
    for (json in rows$record_json) {
      field <- .wb_graph_parse(json)
      .wb_graph_require(identical(field$field_ordinal, expected_fields[[field$scope]]),
        "GRAPH_ATTRIBUTE_INVALID", "Gapped/reordered field declarations.")
      expected_fields[[field$scope]] <<- .wb_graph_add_count(expected_fields[[field$scope]], 1L)
      expected <- "0"
      .wb_graph_scan(con, artifact_id, "attribute_values", function(values) {
        if (identical(field$type, "float64_le_hex") &&
            .wb_graph_json_rows_valid("attribute_values", values$record_json, budgets$partition_bytes)) {
          # The bounded canonical proof covers every row and finite hex token.
          # SQL has selected this field; still prove dense entity order.
          ordinals <- as.character(.wb_graph_i64(expected) +
            bit64::as.integer64(seq_len(nrow(values)) - 1L))
          .wb_graph_require(all(startsWith(values$record_json,
            paste0('{"entity_ordinal":"', ordinals, '",'))),
            "GRAPH_ATTRIBUTE_INVALID", field$name)
          expected <<- .wb_graph_add_count(expected, nrow(values))
          return(invisible(NULL))
        }
        for (value_json in values$record_json) {
          value <- .wb_graph_parse(value_json)
          .wb_graph_require(.wb_graph_i64(value$entity_ordinal) == .wb_graph_i64(expected) &&
            .wb_graph_scalar(value$value, field$type, field$nullable),
            "GRAPH_ATTRIBUTE_INVALID", field$name)
          expected <<- .wb_graph_add_count(expected, 1L)
        }
      }, page = budgets$partition_rows, bytes = budgets$partition_bytes,
      predicate = "AND scope=? AND field_ordinal=?",
      params = list(field$scope, field$field_ordinal))
      .wb_graph_require(identical(expected, counts[[field$scope]]),
        "GRAPH_ATTRIBUTE_INVALID", "Attribute dense coverage mismatch.")
    }
  }, page = budgets$partition_rows, bytes = budgets$partition_bytes)
  bad <- DBI::dbGetQuery(con, paste0("SELECT 1 FROM artifact_graph_rows v ",
    "LEFT JOIN artifact_graph_rows f ON f.artifact_id=v.artifact_id ",
    "AND f.component='attribute_fields' AND f.scope=v.scope ",
    "AND f.field_ordinal=v.field_ordinal ",
    "WHERE v.artifact_id=? AND v.component='attribute_values' AND f.row_ordinal IS NULL LIMIT 1;"),
    params = list(artifact_id))
  .wb_graph_require(!nrow(bad), "GRAPH_ATTRIBUTE_INVALID", "Undeclared attribute values.")
  invisible(TRUE)
}

.wb_graph_sql_content_hash <- function(con, artifact_id, budgets = .wb_graph_budgets()) {
  meta <- .wb_graph_column_meta(con,artifact_id)
  if (!is.null(meta)) {
    .wb_graph_require(!nrow(DBI::dbGetQuery(con,"SELECT 1 FROM artifact_graph_rows WHERE artifact_id=? LIMIT 1",
      params=list(artifact_id))),"GRAPH_PAYLOAD_INVALID","Unexpected rows alongside graph columns.")
    x <- .wb_graph_column_read(.wb_graph_column_path(con,artifact_id),meta,budgets)
    return(.wb_graph_column_content(x,budgets))
  }
  .wb_graph_validate_sql(con, artifact_id, budgets)
  scratch_path <- NULL
  if (isTRUE(attr(con, "wb_graph_owned_stage"))) {
    database <- DBI::dbGetQuery(con, "PRAGMA database_list;")
    scratch_path <- database$file[database$name == "main"][[1L]]
  }
  file <- tempfile("scwb_graph_tokens_")
  on.exit(if (file.exists(file)) unlink(file), add = TRUE)
  sink <- file(file, "wb")
  written <- bit64::as.integer64(0)
  observed_spill <- bit64::as.integer64(0)
  emit <- function(token) {
    bytes <- charToRaw(enc2utf8(token))
    written <<- written + bit64::as.integer64(length(bytes))
    .wb_graph_require(!is.na(written) && written <= .wb_graph_i64(budgets$token_bytes),
      "GRAPH_RESOURCE_EXCEEDED", "Canonical-token spill budget exceeded.")
    writeBin(bytes, sink)
    if (written - observed_spill >= min(1048576, as.numeric(budgets$token_bytes))) {
      flush(sink); .wb_graph_spill_admit(budgets, scratch_path)
      observed_spill <<- written
    }
  }
  array <- function(component, predicate = "", params = list()) {
    emit("["); first <- TRUE
    .wb_graph_scan(con, artifact_id, component, function(rows) {
      # The bounded canonical proof admits the same bytes as the scalar
      # encoder. Attribute arrays hash the scalar token, not the row envelope.
      attribute_values <- identical(component, "attribute_values")
      fast <- .wb_graph_json_rows_valid(component, rows$record_json, budgets$partition_bytes)
      if (fast && attribute_values) {
        size <- nchar(rows$record_json, type = "bytes")
        tokens <- substring(rows$record_json, size - 18L, size - 1L)
      } else if (fast) {
        tokens <- rows$record_json
      } else {
        tokens <- vapply(rows$record_json, function(json) {
          value <- .wb_graph_parse(json)
          .wb_operation_pack_canonical_json(if (attribute_values) value$value else value)
        }, character(1))
      }
      if (length(tokens)) {
        if (!first) emit(",")
        emit(paste(tokens, collapse = ",")); first <<- FALSE
      }
    }, page = budgets$partition_rows, bytes = budgets$partition_bytes,
      predicate = predicate, params = params)
    emit("]")
  }
  tryCatch({
    emit('{"attributes":{')
    first_scope <- TRUE
    for (scope in c("edge", "graph", "incidence", "node")) {
      if (!first_scope) emit(",")
      emit(paste0('"', scope, '":[')); first_field <- TRUE
      .wb_graph_scan(con, artifact_id, "attribute_fields", function(rows) {
        for (json in rows$record_json) {
          field <- .wb_graph_parse(json)
          if (!first_field) emit(",")
          emit(paste0('{"name":', .wb_operation_pack_canonical_json(field$name),
            ',"nullable":', .wb_operation_pack_canonical_json(field$nullable),
            ',"type":', .wb_operation_pack_canonical_json(field$type), ',"values":'))
          array("attribute_values",
            "AND scope=? AND field_ordinal=?",
            list(scope, field$field_ordinal))
          emit("}"); first_field <<- FALSE
        }
      }, page = budgets$partition_rows, bytes = budgets$partition_bytes,
        predicate = "AND scope=?", params = list(scope))
      emit("]"); first_scope <- FALSE
    }
    mode <- DBI::dbGetQuery(con, "SELECT direction_mode FROM artifact_graph_meta WHERE artifact_id=?;",
      params = list(artifact_id))$direction_mode[[1]]
    emit(paste0('},"direction_mode":', .wb_operation_pack_canonical_json(mode), ',"edges":'))
    array("edges"); emit(',"incidences":'); array("incidences")
    emit(',"nodes":'); array("nodes")
    emit(',"schema":"scworkbench.graph.content.v1"}')
    flush(sink); .wb_graph_spill_admit(budgets, scratch_path)
    .wb_graph_storage_fault("canonical_tokens", list(path = file, budgets = budgets,
      canonical_bytes = as.character(written)))
  }, finally = close(sink))
  input <- file(file, "rb")
  sha <- tryCatch(unclass(as.character(openssl::sha256(input))), finally = close(input))
  list(identity = list(scheme = "scworkbench.graph.content.canonical-json.v1", sha256 = sha),
    canonical_bytes = as.character(written))
}

.wb_graph_stage_small <- function(graph, budgets = list(), cache_kib = NULL,
    .defer_content_closure = FALSE) {
  admitted <- .wb_graph_budgets(budgets)
  .wb_graph_materialization_admit(list(content = graph$content,
    bindings = graph$associations), admitted$collect_bytes)
  wb_graph_validate(graph)
  state <- .wb_graph_stage_new(graph$content$direction_mode, budgets, cache_kib)
  succeeded <- FALSE
  on.exit(if (!succeeded) .wb_graph_stage_discard(state), add = TRUE)
  append <- function(component, producer) {
    buffer <- list(); bytes <- 0
    flush <- function() {
      if (length(buffer)) .wb_graph_append(state, component, buffer)
      buffer <<- list(); bytes <<- 0
    }
    put <- function(record) {
      n <- nchar(.wb_operation_pack_canonical_json(record), type = "bytes")
      .wb_graph_require(n <= state$budgets$partition_bytes,
        "GRAPH_RESOURCE_EXCEEDED", "Single output record exceeds partition budget.")
      if (length(buffer) >= state$budgets$partition_rows ||
          bytes + n > state$budgets$partition_bytes) flush()
      buffer[[length(buffer) + 1L]] <<- record; bytes <<- bytes + n
    }
    producer(put); flush()
  }
  for (component in c("nodes", "edges", "incidences"))
    append(component, function(put) for (record in graph$content[[component]]) put(record))
  for (component in c("attribute_fields", "attribute_values")) append(component,
    function(put) for (scope in c("graph", "node", "edge", "incidence")) {
    declarations <- graph$content$attributes[[scope]]
    for (i in seq_along(declarations)) {
      field <- declarations[[i]]
      if (component == "attribute_fields") put(list(scope = scope, field_ordinal = as.character(i - 1L),
        name = field$name, type = field$type, nullable = field$nullable)) else
        for (j in seq_along(field$values)) put(list(scope = scope,
          field_ordinal = as.character(i - 1L), entity_ordinal = as.character(j - 1L), value = field$values[[j]]))
    }
  })
  # Associations enter the same streamed tables; authentication is independent.
  append("bindings", function(put) for (i in seq_along(graph$associations)) {
    binding <- graph$associations[[i]]
    put(c(list(binding_ordinal = as.character(i - 1L)), binding[setdiff(names(binding), "mapping")]))
  })
  append("binding_mappings", function(put) for (binding in graph$associations)
    for (j in seq_along(binding$mapping)) put(c(list(binding_id = binding$binding_id,
      mapping_ordinal = as.character(j - 1L)), binding$mapping[[j]])))
  if (!isTRUE(.defer_content_closure))
    state$content <- .wb_graph_sql_content_hash(state$con, "staged", state$budgets)
  succeeded <- TRUE
  state
}
