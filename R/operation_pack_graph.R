# Graph calls share the existing serial broker spool and process supervisor.
.wb_operation_pack_v4_scoped_assert <- function(value, field, scheme, scope) {
  observed <- value[[field]]
  .wb_graph_closed(observed, c("scheme", "scope", "sha256"), "scoped identity")
  .wb_graph_require(identical(observed$scheme, scheme) && identical(observed$scope, scope),
    "GRAPH_GRANT_INVALID", "Unknown or substituted graph identity scheme/scope.")
  preimage <- value; preimage[[field]] <- NULL
  .wb_graph_require(identical(observed, .wb_operation_pack_v2_identity_scoped(scheme, scope, preimage)),
    "GRAPH_CONTENT_IDENTITY_MISMATCH", "Self-rehashed or malformed graph identity.")
  invisible(TRUE)
}

# Explicit manifest-selected source axes are authenticated by core. A pack
# cannot derive publication authority from its own binding hashes.
.wb_operation_pack_v4_graph_selection <- function(operation, input_name, params) {
  selected <- character()
  for (output in operation$outputs) for (source in output$axis_sources %||% list()) {
    if (!identical(source$input_name, input_name) ||
        source$selection_mode != "selected_graph_binding") next
    selector <- source$source_binding_selector
    id <- if (selector$kind == "fixed_binding_id_v1") selector$binding_id else params[[selector$parameter]]
    .wb_graph_require(.wb_graph_string(id), "GRAPH_BINDING_SELECTION_INVALID", "Missing exact binding selector.")
    if (!id %in% selected) selected <- c(selected, id)
  }
  unname(as.list(selected))
}

.wb_operation_pack_v4_graph_binding <- function(bundle, artifact_id, binding_id, budgets) {
  rows <- .wb_graph_page(bundle$con, artifact_id, "bindings", "0", 1L, budgets$partition_bytes,
    predicate = "AND binding_id=?", params = list(binding_id))
  .wb_graph_require(nrow(rows) == 1L, "GRAPH_BINDING_SELECTION_INVALID", "Selected binding is absent.")
  binding <- .wb_graph_parse(rows$record_json[[1L]]); binding$binding_ordinal <- NULL
  binding
}

.wb_operation_pack_v4_graph_axis_authorities <- function(bundle, output, inputs,
    params, source_refs, transition_identity, .graph_sources = list()) {
  budgets <- .wb_operation_pack_v4_graph_budgets(output$resource_budgets)
  durable <- bundle$staging_source_bundle %||% bundle
  budgets <- .wb_graph_effective_budgets(bundle$con, budgets)
  budgets <- .wb_graph_effective_budgets(durable$con, budgets)
  restore <- .wb_graph_aggregate_connection_budget(list(bundle$con, durable$con), budgets)
  on.exit(restore(), add = TRUE)
  lapply(output$axis_sources %||% list(), function(source) {
    name <- source$input_name
    value <- inputs[[name]]
    .wb_graph_require(!is.null(value), "GRAPH_SOURCE_AUTHORITY_REQUIRED", "Declared source input is absent.")
    binding_id <- NULL
    if (source$selection_mode == "selected_graph_binding") {
      selector <- source$source_binding_selector
      binding_id <- if (selector$kind == "fixed_binding_id_v1") selector$binding_id else params[[selector$parameter]]
      staged <- .graph_sources[[name]]
      if (is.null(staged)) {
        .wb_graph_require(!is.null(value$artifact_id), "GRAPH_SOURCE_AUTHORITY_REQUIRED", "Binding source must be retained.")
        binding <- .wb_operation_pack_v4_graph_binding(bundle, value$artifact_id, binding_id, budgets)
      } else {
        source_bundle <- bundle; source_bundle$con <- staged$stage$con
        binding <- .wb_operation_pack_v4_graph_binding(source_bundle, "staged", binding_id, budgets)
      }
      .wb_graph_require(identical(binding$axis_kind, source$axis_kind),
        "GRAPH_BINDING_SELECTION_INVALID", "Selected binding axis kind differs from declaration.")
    } else if (source$selection_mode == "retained_matrix_axis") {
      selected <- attr(inputs, "operation_pack_v4_matrix_source_selections", exact = TRUE)[[name]]
      .wb_graph_require(!is.null(selected) && identical(value$kind, "matrix") &&
        identical(value$matrix_id, selected$matrix_id), "GRAPH_SOURCE_AUTHORITY_REQUIRED",
        "Matrix source lacks exact pre-staging promoted producer selection.")
      durable <- bundle$staging_source_bundle %||% bundle
      selection <- .wb_graph_matrix_retained_selector(durable, value$matrix_id,
        budgets, selected$producer_ref)
      .wb_graph_require(identical(selection, selected$selection), "GRAPH_SOURCE_AUTHORITY_INVALID",
        "Matrix producer selection changed after pre-staging admission.")
      retained <- .wb_graph_matrix_retained_snapshot(durable, selection, budgets)
      reference <- list(kind = "matrix", source_id = value$matrix_id)
      axes <- .wb_graph_source_axis_hash(durable, reference, source$axis_kind, budgets)
      binding <- c(list(binding_id = "source_admission", axis_kind = source$axis_kind,
        source_ref = reference, source_snapshot_identity = retained$source_snapshot_identity),
        axes[c("axis_content_identity", "axis_order_identity")])
    } else {
      ref <- .wb_operation_pack_v3_artifact_ref(source_refs[[name]])
      .wb_graph_require(!is.null(ref), "GRAPH_SOURCE_AUTHORITY_REQUIRED", "Cell-axis source must name a retained artifact.")
      header <- DBI::dbGetQuery(bundle$con, paste0("SELECT h.snapshot_id,h.schema_version,",
        "h.head_run_ids_json,h.n_runs,h.n_artifacts,h.commit_id,h.replay_status FROM prov_heads h ",
        "JOIN artifacts a ON a.provenance_snapshot_id=h.snapshot_id WHERE a.artifact_id=? AND ",
        "COALESCE(octet_length(h.head_run_ids_json),0)+COALESCE(octet_length(h.commit_id),0)+",
        "COALESCE(octet_length(h.replay_status),0)+COALESCE(octet_length(h.schema_version),0)+",
        "COALESCE(octet_length(h.snapshot_id),0)<=? AND typeof(h.n_runs)='integer' AND typeof(h.n_artifacts)='integer';"),
        params = list(ref$artifact_id, budgets$partition_bytes))
      .wb_graph_require(nrow(header) == 1L, "GRAPH_SOURCE_AUTHORITY_REQUIRED", "Retained source snapshot missing or oversized.")
      snapshot <- .wb_operation_pack_v3_head_snapshot(header)$source_snapshot_identity; snapshot$scope <- NULL
      reference <- list(kind = "retained_cell_axis", source_id = ref$artifact_id)
      axes <- .wb_graph_source_axis_hash(bundle, reference, "cell", budgets)
      binding <- list(binding_id = "source_admission", axis_kind = "cell", source_ref = reference,
        source_snapshot_identity = snapshot, axis_content_identity = axes$axis_content_identity,
        axis_order_identity = axes$axis_order_identity)
      # A filtered/reordered primitive must not claim the full retained axis.
      .wb_graph_require(identical(.wb_operation_pack_v2_identity_plain("scworkbench.cell_order.v1",
        unname(as.list(unique(as.character(value$cell_id))))), axes$axis_order_identity),
        "GRAPH_SOURCE_AUTHORITY_INVALID", "Input order/coverage differs from its complete retained source axis.")
    }
    actual <- .wb_graph_source_authorize(bundle, binding, budgets)
    authority <- c(list(schema = "scworkbench.graph.source_axis_authority.v1",
      output_name = output$name, input_name = name, source_binding_id = binding_id),
      binding[c("axis_kind", "source_ref", "source_snapshot_identity")],
      list(source_payload_closure_identity = actual$source_payload_closure_identity),
      binding[c("axis_content_identity", "axis_order_identity")],
      list(axis_count = actual$axis_count, transition_identity = transition_identity))
    authority$authority_identity <- .wb_operation_pack_v2_identity_scoped(
      "scworkbench.operation_pack.graph_source_axis_authority.v1", "authority excluding authority_identity", authority)
    authority
  })
}

.wb_operation_pack_v4_graph_authorities_assert <- function(bundle, grant) {
  for (authority in grant$authorized_source_axes) {
    .wb_operation_pack_v4_scoped_assert(authority, "authority_identity",
      "scworkbench.operation_pack.graph_source_axis_authority.v1", "authority excluding authority_identity")
    binding <- c(list(binding_id = "source_admission"),
      authority[c("axis_kind", "source_ref", "source_snapshot_identity", "axis_content_identity", "axis_order_identity")])
    actual <- .wb_graph_source_authorize(bundle, binding,
      .wb_operation_pack_v4_graph_budgets(grant$resource_budgets))
    for (field in c("source_payload_closure_identity", "axis_count"))
      .wb_graph_require(identical(actual[[field]], authority[[field]]),
        "GRAPH_SOURCE_AUTHORITY_INVALID", "Admitted source changed before publication.")
  }
  invisible(TRUE)
}

.wb_operation_pack_v4_graph_output_bindings_assert <- function(staged, grant) {
  .wb_graph_scan(staged$con, "staged", "bindings", function(rows) {
    for (json in rows$record_json) {
      binding <- .wb_graph_parse(json)
      matched <- Filter(function(authority) all(vapply(c("axis_kind", "source_ref",
        "source_snapshot_identity", "axis_content_identity", "axis_order_identity"),
        function(field) identical(.wb_operation_pack_canonical_json(binding[[field]]),
          .wb_operation_pack_canonical_json(authority[[field]])), logical(1))), grant$authorized_source_axes)
      .wb_graph_require(length(matched) >= 1L, "GRAPH_SOURCE_AUTHORITY_REQUIRED",
        "Output binding is not authorized by an explicit declared source axis.")
    }
  }, page = staged$budgets$partition_rows, bytes = staged$budgets$partition_bytes)
  invisible(TRUE)
}

# The ABI4 graph callbacks extend the existing invocation adapter. Their
# closures own staging state; none of it is returned to an operation pack.
.wb_operation_pack_v4_graph_budgets <- function(resource) {
  .wb_graph_budgets(list(storage_bytes = resource$max_spill_bytes,
    token_bytes = resource$max_spill_bytes,
    published_bytes = resource$max_published_bytes, wal_bytes = resource$max_wal_bytes,
    memory_bytes = resource$max_memory_bytes,
    sqlite_cache_kib = max(1L, as.integer(min(8192, as.numeric(resource$max_memory_bytes) / 4096))),
    partition_bytes = as.numeric(resource$partition_limits$max_decoded_bytes),
    partition_rows = as.numeric(resource$partition_limits$max_rows),
    collect_bytes = as.numeric(resource$max_collect_bytes)))
}

.wb_operation_pack_v4_lowest_graph_budgets <- function(resources) {
  if (!length(resources)) return(.wb_graph_budgets())
  policies <- lapply(resources, .wb_operation_pack_v4_graph_budgets)
  budgets <- policies[[1L]]
  for (name in names(budgets)) {
    value <- min(vapply(policies, function(policy)as.numeric(policy[[name]]), numeric(1)))
    budgets[[name]] <- if(is.character(budgets[[name]])) format(value,scientific=FALSE,trim=TRUE) else value
  }
  .wb_graph_budgets(budgets)
}

.wb_operation_pack_v4_scoped_graph_budgets <- function(bundle, budgets, .source_connections = list()) {
  connections <- c(.wb_graph_bundle_connections(bundle), .source_connections)
  for(con in connections) budgets <- .wb_graph_effective_budgets(con,budgets)
  .wb_graph_aggregate_connection_budget(connections,budgets)
}

.wb_operation_pack_v4_graph_cursor <- function(bundle, grant, .source_id = grant$source_artifact_id,
    .source_assert = function() .wb_operation_pack_v4_sources_assert_current(bundle,
      list(graph_read_grants = list(grant)))) {
  components <- c("header", .wb_graph_components())
  state <- new.env(parent = emptyenv())
  state$component <- 1L; state$offset <- "0"; state$complete <- FALSE
  state$observations <- .wb_graph_observations_new()
  state$counts <- grant$component_counts
  state$limits <- .wb_graph_effective_budgets(bundle$con, .wb_graph_budgets(list(
    partition_rows = as.numeric(grant$partition_limits$max_rows),
    partition_bytes = as.numeric(grant$partition_limits$max_decoded_bytes))))
  meta <- .wb_graph_column_meta(bundle$con,.source_id)
  columns <- NULL
  if (!is.null(meta)) {
    columns <- .wb_graph_column_read(.wb_graph_column_path(bundle$con,.source_id),meta,state$limits)
    state$columns <- function() {
      .wb_graph_require(!state$complete && state$component==1L && state$offset=="0",
        "GRAPH_READER_RETIRED","Graph columns require a fresh cursor.")
      .source_assert()
      state$observations <- .wb_graph_column_observations(meta)
      state$complete <- TRUE
      columns
    }
  }
  state$expected <- function() {
    while (state$component <= length(components) &&
      state$offset == state$counts[[components[[state$component]]]]) {
      state$component <- state$component + 1L; state$offset <- "0"
    }
    if (state$component > length(components)) "end" else components[[state$component]]
  }
  state$peek <- function() {
    .wb_graph_require(!state$complete, "GRAPH_READER_RETIRED", "Graph reader has been retired.")
    component <- state$expected()
    if (component == "end") return(NULL)
    if (component == "header") {
      mode <- DBI::dbGetQuery(bundle$con, paste0("SELECT direction_mode FROM artifact_graph_meta ",
        "WHERE artifact_id=? AND octet_length(direction_mode)<=10;"), params = list(.source_id))
      .wb_graph_require(nrow(mode) == 1L, "GRAPH_SOURCE_AUTHORITY_INVALID", "Graph source header changed.")
      return(.wb_graph_partition("header", "0", list(list(
        schema = "scworkbench.graph.content.v1", direction_mode = mode$direction_mode[[1L]]))))
    }
    if (!is.null(columns)) {
      rows <- .wb_graph_column_rows(columns,component,state$offset,state$limits$partition_rows,
        state$limits$partition_bytes-1024)
      part <- .wb_graph_partition(component,state$offset,rows)
      .wb_graph_partition_validate(part,state$limits)
      return(part)
    }
    rows <- .wb_graph_page(bundle$con, .source_id, component, state$offset,
      state$limits$partition_rows, state$limits$partition_bytes - 1024)
    .wb_graph_require(nrow(rows) > 0L, "GRAPH_READER_INCOMPLETE", "Missing admitted graph partition.")
    part <- .wb_graph_partition(component, state$offset, .wb_graph_parse_rows(component, rows$record_json, state$limits$partition_bytes))
    .wb_graph_partition_validate(part, state$limits)
    part
  }
  state$accept <- function(part) {
    if (is.null(part)) {
      .wb_graph_require(state$expected() == "end" && !state$complete,
        "GRAPH_READER_INCOMPLETE", "Graph stream ended before its complete declared closure.")
      .source_assert()
      state$complete <- TRUE
    } else {
      .wb_graph_require(!state$complete && identical(part$component, state$expected()) &&
        identical(part$first_ordinal, state$offset), "GRAPH_PART_ORDER_INVALID", "Graph read schedule differs.")
      state$observations <- .wb_graph_observe_part(state$observations, part)
      state$offset <- .wb_graph_add_count(state$offset, .wb_graph_i64(part$row_count))
      .wb_graph_require(.wb_graph_i64(state$offset) <= .wb_graph_i64(state$counts[[part$component]]),
        "GRAPH_READER_INCOMPLETE", "Graph stream exceeds admitted source counts.")
    }
    invisible(TRUE)
  }
  state$usage <- function() {
    .wb_graph_require(state$complete, "GRAPH_READER_INCOMPLETE", "Graph reader was not fully consumed.")
    list(input_name = grant$input_name, grant_identity = grant$grant_identity,
      content_identity = grant$content_identity, binding_identity = grant$binding_identity,
      descriptor_identity = grant$descriptor_identity, selected_binding_ids = grant$selected_binding_ids,
      component_observations = state$observations, complete = TRUE)
  }
  state
}

.wb_operation_pack_v4_graph_adapter <- function(base, request, bundle, stage_root,
    .cursor = function(grant) .wb_operation_pack_v4_graph_cursor(bundle, grant),
    .source_connections = list()) {
  state <- base$state; state$graph_cursors <- list(); state$graph_opened <- list()
  invocation_budgets <- .wb_operation_pack_v4_lowest_graph_budgets(lapply(
    request$graph_write_grants %||% list(), `[[`, "resource_budgets"))
  restore_invocation <- .wb_operation_pack_v4_scoped_graph_budgets(bundle, invocation_budgets, .source_connections)
  initialized <- FALSE
  on.exit(if(!initialized) restore_invocation(),add=TRUE)
  state$graph_budget_restores <- list()
  state$graph_temporary <- list()
  grants <- stats::setNames(request$graph_read_grants %||% list(),
    vapply(request$graph_read_grants %||% list(), `[[`, character(1), "input_name"))
  for (name in names(grants)) local({
    input_name <- name; grant <- grants[[name]]
    base$readers[[input_name]] <<- function(...) {
      .wb_graph_require(!state$used && !length(list(...)) && is.null(state$graph_cursors[[input_name]]),
        "GRAPH_READER_RETIRED", "Graph input reader is invocation-scoped and exactly once.")
      cursor <- .cursor(grant)
      state$graph_cursors[[input_name]] <- cursor
      mode <- cursor$peek()$rows[[1L]]$direction_mode
      list(header = c(list(direction_mode = mode, component_counts = grant$component_counts),
        grant[c("content_identity", "binding_identity", "descriptor_identity")]),
        read_columns = if (is.function(cursor$columns)) function() {
          .wb_graph_require(!state$used,"GRAPH_READER_RETIRED","Invocation has ended.")
          cursor$columns()
        },
        next_part = function() {
          .wb_graph_require(!state$used, "GRAPH_READER_RETIRED", "Invocation has ended.")
          part <- cursor$peek(); cursor$accept(part); part
        })
    }
  })
  write_grants <- stats::setNames(request$graph_write_grants %||% list(),
    vapply(request$graph_write_grants %||% list(), `[[`, character(1), "output_name"))
  open <- function(name, header) {
    .wb_graph_require(.wb_graph_string(name) && !state$used && !is.null(write_grants[[name]]) &&
      is.null(state$graph_opened[[name]]), "GRAPH_WRITER_RETIRED", "Graph output is not granted or was opened before.")
    .wb_graph_closed(header, c("schema", "direction_mode"), "writer header")
    .wb_graph_require(header$schema == "scworkbench.graph.content.v1", "GRAPH_VERSION_UNSUPPORTED", "Writer schema.")
    grant <- write_grants[[name]]
    budgets <- .wb_graph_effective_budgets(bundle$con,
      .wb_operation_pack_v4_graph_budgets(grant$resource_budgets))
    connections <- c(.wb_graph_bundle_connections(bundle), .source_connections, lapply(c(state$graph_opened, state$graph_temporary),
      function(stage) stage$con))
    state$graph_budget_restores[[length(state$graph_budget_restores) + 1L]] <-
      .wb_graph_aggregate_connection_budget(connections, budgets, extra = 1L)
    staged <- .wb_graph_stage_new(header$direction_mode, budgets,
      cache_kib = bundle$con@ref$wb_graph_cache_kib)
    state$graph_opened[[name]] <- staged
    finished <- FALSE
    columns <- FALSE
    list(write_columns = function(x) {
      .wb_graph_require(!finished && !state$used && !columns && all(staged$counts=="0") &&
        header$direction_mode=="undirected","GRAPH_WRITER_RETIRED","Expected fresh undirected graph writer.")
      columns <<- .wb_graph_column_write(staged,x)
      invisible(columns)
    }, write_part = function(component, rows) {
      .wb_graph_require(!columns,"GRAPH_WRITER_RETIRED","Cannot mix rows with graph columns.")
      .wb_graph_require(!finished && !state$used, "GRAPH_WRITER_RETIRED", "Graph writer finished.")
      .wb_graph_require(component %in% .wb_graph_components(), "GRAPH_PART_ORDER_INVALID", "Unknown graph component.")
      .wb_graph_rows_validate(component, rows, staged$budgets$partition_bytes)
      .wb_graph_append(staged, component, rows)
      .wb_progress_units(paste("staged graph", component), staged$counts[[component]])
      invisible(NULL)
    }, finish = function() {
      .wb_graph_require(!finished && !state$used, "GRAPH_WRITER_RETIRED", "Graph writer finished.")
      identity <- .wb_graph_sql_identities(staged$con, "staged", staged$budgets)
      .wb_graph_sources_assert(bundle, staged$con, "staged", staged$budgets)
      count <- c(list(header = "1"), stats::setNames(lapply(.wb_graph_components(),
        function(component) .wb_graph_count(staged$con, "staged", component)), .wb_graph_components()))
      .wb_graph_require(grant$binding_policy != "required" || count$bindings != "0",
        "GRAPH_BINDINGS_REQUIRED", "Graph output requires bindings.")
      .wb_graph_require(grant$binding_policy != "forbidden" || count$bindings == "0",
        "GRAPH_BINDINGS_FORBIDDEN", "Graph output forbids bindings.")
      .wb_operation_pack_v4_graph_authorities_assert(bundle, grant)
      .wb_operation_pack_v4_graph_output_bindings_assert(staged, grant)
      for (component in c("nodes", "edges", "incidences", "attribute_fields"))
        .wb_graph_require(.wb_graph_i64(count[[component]]) <=
          .wb_graph_i64(grant$resource_budgets[[paste0("max_", component)]]),
          "GRAPH_RESOURCE_EXCEEDED", "Graph output count budget exceeded.")
      root <- file.path(stage_root, "outputs", name)
      dir.create(root, recursive = TRUE, showWarnings = FALSE)
      parts <- file.path(root, "graph.parts.scg")
      observations <- if (columns) {
        meta <- .wb_graph_column_meta(staged$con,"staged")
        .wb_graph_require(file.copy(paste0(staged$path,".h5"),parts),"GRAPH_PAYLOAD_INVALID","Graph transport copy failed.")
        .wb_graph_column_check(parts,meta$sha)
        .wb_graph_column_observations(meta)
      } else .wb_graph_export_parts(staged$con, "staged", parts, staged$budgets)
      .wb_graph_require(file.info(parts)$size <= as.numeric(grant$resource_budgets$max_staged_bytes),
        "GRAPH_RESOURCE_EXCEEDED", "Graph transport exceeds staged budget.")
      sealed <- list(output_name = name, grant_identity = grant$grant_identity,
        content_identity = identity$content_identity, binding_identity = identity$binding_identity,
        descriptor_identity = identity$descriptor_identity, component_counts = count,
        component_observations = observations, complete = TRUE)
      sealed$sealed_output_identity <- .wb_operation_pack_v2_identity_scoped(
        "scworkbench.graph.sealed_output.v1", "seal excluding sealed_output_identity", sealed)
      .wb_operation_pack_v2_atomic_json(list(schema = "scworkbench.graph.staged_payload.v1",
        output_name = name, parts_file = "graph.parts.scg", observation = sealed),
        file.path(root, "payload.json"))
      .wb_graph_require(sum(file.info(c(parts, file.path(root, "payload.json")))$size) <=
        as.numeric(grant$resource_budgets$max_staged_bytes), "GRAPH_RESOURCE_EXCEEDED",
        "Complete graph stage including its descriptor exceeds admitted staged bytes.")
      state$writes[[name]] <- list(graph_observation = sealed, payload = parts)
      finished <<- TRUE
      .wb_graph_stage_discard(staged)
      invisible(NULL)
    })
  }
  base$writers$open_graph <- open
  base$writers$write_graph <- function(name, value) {
    grant <- write_grants[[name]]
    .wb_graph_require(!is.null(grant), "GRAPH_WRITER_REQUIRED", "No graph output grant.")
    budgets <- .wb_graph_effective_budgets(bundle$con,
      .wb_operation_pack_v4_graph_budgets(grant$resource_budgets))
    connections <- c(.wb_graph_bundle_connections(bundle), .source_connections, lapply(state$graph_opened, function(stage) stage$con))
    state$graph_budget_restores[[length(state$graph_budget_restores) + 1L]] <-
      .wb_graph_aggregate_connection_budget(connections, budgets, extra = 2L)
    staged <- .wb_graph_stage_small(value, budgets, bundle$con@ref$wb_graph_cache_kib)
    state$graph_temporary <- c(state$graph_temporary, list(staged))
    on.exit(.wb_graph_stage_discard(staged), add = TRUE)
    writer <- open(name, list(schema = "scworkbench.graph.content.v1", direction_mode = value$content$direction_mode))
    for (component in .wb_graph_components()) .wb_graph_scan(staged$con, "staged", component,
      function(rows) writer$write_part(component, lapply(rows$record_json, .wb_graph_parse)),
      page = budgets$partition_rows, bytes = budgets$partition_bytes)
    writer$finish()
  }
  original_consume <- base$consume
  graph_consumed <- FALSE
  base$consume <- function() {
    if (graph_consumed) return(invisible(TRUE))
    graph_consumed <<- TRUE
    on.exit(restore_invocation(),add=TRUE)
    for (staged in state$graph_opened) .wb_graph_stage_discard(staged)
    for (staged in state$graph_temporary) .wb_graph_stage_discard(staged)
    for (restore in rev(state$graph_budget_restores)) restore()
    original_consume()
  }
  initialized <- TRUE
  base
}

# Reopen is independent of pack installation and never trusts a compact seal
# in place of the actual contained partitions.
.wb_operation_pack_v4_graph_payload <- function(root, name, observation, grant,
  connections = list(), cache_slots = 1L, .immutable_seal = FALSE,
  .compare_stage = NULL, .recovery = NULL) {
  path <- file.path(root, "outputs", name, "payload.json")
  parts <- file.path(root, "outputs", name, "graph.parts.scg")
  for (target in c(path, parts)) .wb_graph_require(file.exists(target) &&
    !nzchar(Sys.readlink(target)) && !dir.exists(target), "GRAPH_PAYLOAD_INVALID", "Missing or linked graph payload.")
  .wb_graph_require(file.info(path)$size <= 16384,
    "GRAPH_RESOURCE_EXCEEDED", "Graph compact payload exceeds metadata admission.")
  raw <- readChar(path, file.info(path)$size, useBytes = TRUE)
  .wb_operation_pack_v2_assert_strict_json(raw)
  compact <- .wb_graph_parse(raw)
  .wb_graph_closed(compact, c("schema", "output_name", "parts_file", "observation"), "staged graph payload")
  .wb_graph_require(compact$schema == "scworkbench.graph.staged_payload.v1" &&
    identical(compact$output_name, name) && identical(compact$parts_file, "graph.parts.scg") &&
    identical(.wb_operation_pack_canonical_json(compact$observation),
      .wb_operation_pack_canonical_json(observation)), "GRAPH_SEAL_MISMATCH", "Compact graph payload disagrees with receipt.")
  .wb_graph_require(sum(file.info(c(parts, path))$size) <= as.numeric(grant$resource_budgets$max_staged_bytes),
    "GRAPH_RESOURCE_EXCEEDED", "Complete graph stage including descriptor exceeds admitted storage budget.")
  # A snapshot can substitute only for the exact previously decoded transport,
  # including partition observations and the complete producing grant.
  binding <- if (is.null(.compare_stage)) list(
    transport = .wb_prov_sha256_file(parts),
    receipt = digest::digest(list(observation, grant), algo = "sha256"),
    available = as.numeric(grant$resource_budgets$max_staged_bytes) -
      sum(file.info(c(parts, path))$size))
  staged <- .wb_graph_import_parts(parts,
    .wb_operation_pack_v4_graph_budgets(grant$resource_budgets), expected = observation,
    connections = connections, cache_slots = cache_slots,
    .immutable_seal = .immutable_seal, .compare_stage = .compare_stage,
    .recovery = .recovery, .snapshot_binding = binding)
  observed <- if (!is.null(.compare_stage)) staged else NULL
  if (!is.null(observed)) staged <- observed$stage
  succeeded <- FALSE
  on.exit(if (!succeeded && is.null(observed)) .wb_graph_stage_discard(staged), add = TRUE)
  if (!is.null(binding)) {
    .wb_graph_require(identical(binding$transport, .wb_prov_sha256_file(parts)),
      "GRAPH_SEAL_MISMATCH", "Graph transport changed during import.")
    size <- file.info(staged$path)$size
    if (is.null(.wb_graph_column_meta(staged$con,"staged")) && size <= binding$available) {
      staged$snapshot <- list(schema = "graph_sqlite_v1", binding = binding,
        size = size, database = .wb_prov_sha256_file(staged$path))
    }
  }
  # Independently enforce the manifest-issued ceilings for Python admission
  # and retained reopen; native writer checks are not publication authority.
  for (component in c("nodes", "edges", "incidences", "attribute_fields"))
    .wb_graph_require(.wb_graph_i64(.wb_graph_count(staged$con, "staged", component)) <=
      .wb_graph_i64(grant$resource_budgets[[paste0("max_", component)]]),
      "GRAPH_RESOURCE_EXCEEDED", "Actual graph payload exceeds the issued count budget.")
  succeeded <- TRUE
  if (!is.null(observed)) observed else staged
}


# Recovery/public loading ALWAYS validates the actual complete retained record.
# Fresh-invocation handoff authority is deliberately not accepted here.

# Private custody of ONE already independently decoded fresh native output.
# No persisted freshness claim; ordinary/recovery/Python reads remain full.


.wb_operation_pack_v4_graph_stage_guard <- function(stage) {
  tryCatch({
    if (!is.environment(stage) || isTRUE(stage$closed) ||
        is.null(stage$con) || !DBI::dbIsValid(stage$con) ||
        RSQLite::sqliteIsTransacting(stage$con)) return(NULL)
    target <- .wb_sqlite_aux_read_target(stage$con)
    if (!isTRUE(target$immutable) || !identical(target$path,
        normalizePath(stage$path, winslash = "/", mustWork = TRUE)) ||
        nzchar(Sys.readlink(stage$path)) ||
        any(file.exists(paste0(stage$path, c("-wal", "-shm", "-journal"))))) return(NULL)
    list(connection = stage$con@ref, target = target,
      file_identity = .wb_graph_file_identity(stage$path),
      columns = .wb_graph_column_guard(stage),
      sha256 = .wb_prov_sha256_file(stage$path),
      policy = stage$con@ref$wb_graph_policy,
      cache_cap = stage$con@ref$wb_graph_cache_kib,
      cache = DBI::dbGetQuery(stage$con, "PRAGMA cache_size;"),
      temp = DBI::dbGetQuery(stage$con, "PRAGMA temp_store;"))
  }, error = function(error) NULL)
}

# ABI4 adds graph descriptor/grant projections to the existing transition
# executor. Authentication stays core-owned; no graph executor is introduced.
.wb_operation_pack_v4_graph_input <- function(bundle, name, value, declaration, selected_binding_ids = list()) {
  .wb_graph_require(!is.null(value$artifact_id), "GRAPH_SOURCE_AUTHORITY_REQUIRED",
    "Graph readers currently require an independently promoted retained artifact.")
  budgets <- .wb_graph_effective_budgets(bundle$con)
  identity <- .wb_graph_retained_identities(bundle, value$artifact_id, budgets)
  .wb_graph_sources_assert(bundle, bundle$con, value$artifact_id, budgets, selected_binding_ids)
  snapshot <- DBI::dbGetQuery(bundle$con, paste0("SELECT h.snapshot_id,h.schema_version,",
    "h.head_run_ids_json,h.n_runs,h.n_artifacts,h.commit_id,h.replay_status FROM prov_heads h ",
    "JOIN artifacts a ON a.provenance_snapshot_id=h.snapshot_id WHERE a.artifact_id=? AND ",
    "COALESCE(octet_length(h.snapshot_id),0)+COALESCE(octet_length(h.head_run_ids_json),0)+",
    "COALESCE(octet_length(h.commit_id),0)+COALESCE(octet_length(h.replay_status),0)+",
    "COALESCE(octet_length(h.schema_version),0)<=? AND typeof(h.n_runs)='integer' ",
    "AND typeof(h.n_artifacts)='integer';"),
    params = list(value$artifact_id, budgets$partition_bytes))
  .wb_graph_require(nrow(snapshot) == 1L, "GRAPH_SOURCE_AUTHORITY_REQUIRED",
    "Graph input has no admitted retained source snapshot.")
  source <- .wb_operation_pack_v3_head_snapshot(snapshot)$source_snapshot_identity
  source$scope <- NULL
  .wb_graph_source_snapshot(bundle, source, budgets,
    snapshot_id = snapshot$snapshot_id[[1L]], artifact_id = value$artifact_id)
  counts <- c(list(header = "1"), stats::setNames(lapply(.wb_graph_components(),
    function(component) .wb_graph_count(bundle$con, value$artifact_id, component)),
    .wb_graph_components()))
  .wb_graph_require(declaration$binding_policy != "required" || counts$bindings != "0",
    "GRAPH_BINDINGS_REQUIRED", "This input requires authenticated associations.")
  .wb_graph_require(declaration$binding_policy != "forbidden" || counts$bindings == "0",
    "GRAPH_BINDINGS_FORBIDDEN", "This input forbids associations.")
  grant <- list(schema = "scworkbench.graph.read_grant.v1", input_name = name,
    source_artifact_id = value$artifact_id, source_snapshot_identity = source,
    content_identity = identity$content_identity, binding_identity = identity$binding_identity,
    descriptor_identity = identity$descriptor_identity, component_counts = counts,
    partition_limits = list(max_rows = as.character(budgets$partition_rows),
      max_decoded_bytes = as.character(budgets$partition_bytes)), selected_binding_ids = selected_binding_ids)
  for (binding_id in selected_binding_ids)
    .wb_operation_pack_v4_graph_binding(bundle, value$artifact_id, binding_id, budgets)
  grant$grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.graph_read_grant.v1", "grant excluding grant_identity", grant)
  descriptor <- list(kind = "graph", storage_profile = "graph_sqlite_v1",
    reader = "read_graph_parts", alignment = "none", content_identity = identity$content_identity,
    binding_identity = identity$binding_identity, retained_descriptor_identity = identity$descriptor_identity,
    source_snapshot_identity = source, component_counts = counts,
    graph_read_grant_identity = grant$grant_identity)
  descriptor$descriptor_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.graph_input_descriptor.v1",
    "descriptor excluding descriptor_identity", descriptor)
  out <- list(name = name, reference = paste0("graph:", value$artifact_id), descriptor = descriptor)
  attr(out, "graph_read_grant") <- grant
  out
}

.wb_operation_pack_v4_graph_output <- function(output, allocated, authorities = list()) {
  grant <- list(schema = "scworkbench.graph.write_grant.v1", output_name = output$name,
    binding_policy = output$binding_policy, component_order = "graph_components_v1",
    authorized_source_axes = authorities, resource_budgets = output$resource_budgets)
  grant$grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.graph_write_grant.v1", "grant excluding grant_identity", grant)
  descriptor <- list(category = output$category, kind = "graph", storage_profile = "graph_sqlite_v1",
    writer = "write_graph", binding_policy = output$binding_policy,
    resource_budgets = output$resource_budgets, graph_write_grant_identity = grant$grant_identity)
  descriptor$grant_identity <- .wb_operation_pack_v2_identity_scoped(
    "scworkbench.operation_pack.output_grant.v4", "descriptor excluding grant_identity", descriptor)
  out <- list(name = output$name, allocated_id = allocated, descriptor = descriptor)
  attr(out, "graph_write_grant") <- grant
  out
}


.wb_operation_pack_v4_sources_assert_current <- function(bundle, request, .staged_sources = FALSE) {
  budgets <- .wb_operation_pack_v4_lowest_graph_budgets(lapply(
    request$graph_write_grants %||% list(), `[[`, "resource_budgets"))
  restore <- .wb_operation_pack_v4_scoped_graph_budgets(bundle,budgets)
  on.exit(restore(),add=TRUE)
  budgets <- .wb_graph_effective_budgets(bundle$con,budgets)
  for (grant in request$graph_write_grants %||% list())
    .wb_operation_pack_v4_graph_authorities_assert(bundle, grant)
  for (grant in request$graph_read_grants %||% list()) {
    read_budgets <- budgets
    read_budgets$partition_rows <- min(read_budgets$partition_rows,as.numeric(grant$partition_limits$max_rows))
    read_budgets$partition_bytes <- min(read_budgets$partition_bytes,as.numeric(grant$partition_limits$max_decoded_bytes))
    .wb_graph_source_snapshot(bundle, grant$source_snapshot_identity, read_budgets,
      artifact_id = grant$source_artifact_id)
    actual <- .wb_graph_retained_identities(bundle, grant$source_artifact_id,read_budgets)
    for (field in c("content_identity", "binding_identity", "descriptor_identity"))
      .wb_graph_require(identical(actual[[field]], grant[[field]]),
        "GRAPH_SOURCE_AUTHORITY_INVALID", "Graph source changed after grant issuance.")
    .wb_graph_sources_assert(bundle, bundle$con, grant$source_artifact_id, read_budgets, grant$selected_binding_ids)
  }
  invisible(TRUE)
}

# Ordinary staged reads bind actual session custody plus a completed producer
# seal. No durable snapshot, graph copy, or numerical per-read proof is minted.
.wb_operation_pack_v8_stage_guard <- function(stage) {
  tryCatch({
    if (!is.environment(stage) || isTRUE(stage$closed) || !isTRUE(stage$finished) ||
        is.null(stage$con) || !DBI::dbIsValid(stage$con) ||
        RSQLite::sqliteIsTransacting(stage$con)) return(NULL)
    target <- .wb_sqlite_aux_read_target(stage$con)
    if (!isTRUE(target$immutable) || !identical(target$path,
        normalizePath(stage$path, winslash = "/", mustWork = TRUE)) ||
        nzchar(Sys.readlink(stage$path)) ||
        any(file.exists(paste0(stage$path, c("-wal", "-shm", "-journal"))))) return(NULL)
    list(connection = stage$con@ref, file_identity = .wb_graph_file_identity(stage$path),
      columns = .wb_graph_column_guard(stage),
      seal = stage$seal, observations = stage$observations)
  }, error = function(error) NULL)
}
.wb_operation_pack_v8_stage_readonly <- function(stage) {
  .wb_graph_require(is.environment(stage) && !isTRUE(stage$closed) &&
    isTRUE(stage$finished) && !is.null(stage$con) && DBI::dbIsValid(stage$con) &&
    !RSQLite::sqliteIsTransacting(stage$con), "GRAPH_SOURCE_AUTHORITY_REQUIRED",
    "The actual completed source stage is unavailable.")
  if (!isTRUE(.wb_sqlite_aux_read_target(stage$con)$immutable)) {
    policy <- stage$con@ref$wb_graph_policy; cache <- stage$con@ref$wb_graph_cache_kib
    DBI::dbDisconnect(stage$con); stage$con <- NULL
    .wb_graph_require(!any(file.exists(paste0(stage$path, c("-wal", "-shm", "-journal")))),
      "GRAPH_SOURCE_AUTHORITY_INVALID", "Source graph could not be quiesced.")
    stage$con <- .wb_sqlite_connect_immutable(stage$path, bigint = "character", cache_size = -cache)
    attr(stage$con, "wb_graph_owned_stage") <- TRUE
    .wb_graph_configure(stage$con, stage$budgets, cache)
    stage$con@ref$wb_graph_policy <- policy; stage$con@ref$wb_graph_cache_kib <- cache
  }
  guard <- .wb_operation_pack_v8_stage_guard(stage)
  .wb_graph_require(!is.null(guard), "GRAPH_SOURCE_AUTHORITY_INVALID", "Source graph is not a sealed read-only stage.")
  guard
}
