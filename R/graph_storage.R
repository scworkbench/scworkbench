# Graph resource policy and transactional metadata.
.wb_graph_components <- function() c("nodes", "edges",
  "attribute_fields", "attribute_values", "bindings", "binding_mappings")

.wb_graph_budgets <- function(overrides = list()) {
  defaults <- list(storage_bytes = "8589934592", token_bytes = "8589934592",
    published_bytes = "8589934592", wal_bytes = "8589934592", memory_bytes = "134217728",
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
  used <- 0
  add <- function(n) {
    used <<- used + n
    .wb_graph_require(used <= bytes, "GRAPH_RESOURCE_EXCEEDED",
      "Whole-object materialization budget exceeded.")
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
      "CHECK(profile='empty' OR profile LIKE 'graph_hdf5_v2:%')", ");"))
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
    c("directed", "undirected"), "GRAPH_DIRECTION_INVALID", "Invalid header.")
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
    "(artifact_id,profile,direction_mode) VALUES('staged','empty',?);"),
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

.wb_graph_parse <- function(json) .wb_operation_pack_parse_canonical_json(json)
