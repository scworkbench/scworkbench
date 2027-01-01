# Bundle-level persisted provenance DAG composition.

.wb_prov_bundle_empty_nodes <- function() {
  data.frame(
    id = character(0),
    node_type = character(0),
    label = character(0),
    title = character(0),
    artifact_id = character(0),
    run_id = character(0),
    snapshot_id = character(0),
    snapshot_ids = character(0),
    artifact_type = character(0),
    primitive_kind = character(0),
    op_name = character(0),
    created_at = character(0),
    status = character(0),
    lineage_status = character(0),
    canonical = logical(0),
    superseded = logical(0),
    entity_id = character(0),
    output_name = character(0),
    content_sha256 = character(0),
    content_identity_scheme = character(0),
    stringsAsFactors = FALSE
  )
}

.wb_prov_bundle_empty_edges <- function() {
  data.frame(
    from = character(0),
    to = character(0),
    edge_type = character(0),
    label = character(0),
    binding = character(0),
    run_id = character(0),
    snapshot_id = character(0),
    snapshot_ids = character(0),
    artifact_id = character(0),
    stringsAsFactors = FALSE
  )
}

# Every column is already an explicitly coerced scalar. Assemble the one-row
# frame directly instead of dispatching as.data.frame once per field.
.wb_prov_bundle_node <- function(id,
                                 node_type,
                                 label = NA_character_,
                                 title = NA_character_,
                                 artifact_id = NA_character_,
                                 run_id = NA_character_,
                                 snapshot_id = NA_character_,
                                 artifact_type = NA_character_,
                                 primitive_kind = NA_character_,
                                 op_name = NA_character_,
                                 created_at = NA_character_,
                                 status = NA_character_,
                                 lineage_status = NA_character_,
                                 canonical = NA,
                                 superseded = NA,
                                 entity_id = NA_character_, output_name = NA_character_,
                                 content_sha256 = NA_character_, content_identity_scheme = NA_character_) {
  snapshot_id <- as.character(snapshot_id %||% NA_character_)[1]
  structure(list(
    id = as.character(id)[1],
    node_type = as.character(node_type)[1],
    label = as.character(label %||% NA_character_)[1],
    title = as.character(title %||% NA_character_)[1],
    artifact_id = as.character(artifact_id %||% NA_character_)[1],
    run_id = as.character(run_id %||% NA_character_)[1],
    snapshot_id = snapshot_id,
    snapshot_ids = .wb_prov_snapshot_ids_json(snapshot_id),
    artifact_type = as.character(artifact_type %||% NA_character_)[1],
    primitive_kind = as.character(primitive_kind %||% NA_character_)[1],
    op_name = as.character(op_name %||% NA_character_)[1],
    created_at = as.character(created_at %||% NA_character_)[1],
    status = as.character(status %||% NA_character_)[1],
    lineage_status = as.character(lineage_status %||% NA_character_)[1],
    canonical = as.logical(canonical)[1],
    superseded = as.logical(superseded)[1],
    entity_id = as.character(entity_id)[1],
    output_name = as.character(output_name)[1],
    content_sha256 = as.character(content_sha256)[1],
    content_identity_scheme = as.character(content_identity_scheme)[1]
  ), class = "data.frame", row.names = 1L)
}

.wb_prov_bundle_edge <- function(from,
                                 to,
                                 edge_type,
                                 label = NA_character_,
                                 run_id = NA_character_,
                                 snapshot_id = NA_character_,
                                 artifact_id = NA_character_,
                                 binding = NA_character_) {
  snapshot_id <- as.character(snapshot_id %||% NA_character_)[1]
  structure(list(
    from = as.character(from)[1],
    to = as.character(to)[1],
    edge_type = as.character(edge_type)[1],
    label = as.character(label %||% NA_character_)[1],
    binding = as.character(binding %||% NA_character_)[1],
    run_id = as.character(run_id %||% NA_character_)[1],
    snapshot_id = snapshot_id,
    snapshot_ids = .wb_prov_snapshot_ids_json(snapshot_id),
    artifact_id = as.character(artifact_id %||% NA_character_)[1]
  ), class = "data.frame", row.names = 1L)
}

.wb_prov_snapshot_ids <- function(snapshot_id = NULL, snapshot_ids = NULL) {
  out <- as.character(unlist(snapshot_id %||% character(0), recursive = TRUE, use.names = FALSE))
  encoded <- as.character(unlist(snapshot_ids %||% character(0), recursive = TRUE, use.names = FALSE))
  for (txt in encoded[!is.na(encoded) & nzchar(encoded)]) {
    parsed <- try(jsonlite::fromJSON(txt, simplifyVector = TRUE), silent = TRUE)
    if (!inherits(parsed, "try-error")) out <- c(out, as.character(parsed %||% character(0)))
    else out <- c(out, txt)
  }
  sort(unique(out[!is.na(out) & nzchar(out)]))
}

.wb_prov_snapshot_ids_json <- function(snapshot_ids) {
  # Most graph rows reference zero or one machine-generated snapshot.
  # Preserve jsonlite escaping for identifiers outside this literal alphabet.
  if (is.character(snapshot_ids) && length(snapshot_ids) == 1L) {
    if (is.na(snapshot_ids) || !nzchar(snapshot_ids)) return("[]")
    if (grepl("^[A-Za-z0-9._:-]+$", snapshot_ids))
      return(paste0('["', snapshot_ids, '"]'))
  }
  ids <- .wb_prov_snapshot_ids(snapshot_id = snapshot_ids)
  as.character(jsonlite::toJSON(ids, auto_unbox = FALSE, null = "null"))
}

.wb_prov_composition_abort <- function(code, message, evidence = list()) {
  stop(structure(
    c(list(message = as.character(message)[1], call = NULL, code = as.character(code)[1]), evidence),
    class = c("scworkbench_provenance_composition_error", "scworkbench_provenance_error", "error", "condition")
  ))
}

.wb_prov_lookup_abort <- function(code, message, evidence = list()) {
  stop(structure(
    c(list(message = as.character(message)[1], call = NULL, code = as.character(code)[1]), evidence),
    class = c("scworkbench_provenance_lookup_error", "scworkbench_provenance_error", "error", "condition")
  ))
}

.wb_prov_evidence_values <- function(x) {
  if (is.logical(x)) return(unique(x[!is.na(x)]))
  x <- as.character(x)
  unique(x[!is.na(x) & nzchar(x)])
}

# A singleton constructed with an empty or simple snapshot already has
# canonical evidence. All other encodings (including inconsistent JSON)
# still pass through the evidence merger in sorted key and field order.
.wb_prov_merge_evidence <- function(records, key_column) {
  key <- as.character(records[[key_column]])
  keys <- sort(unique(key))
  if (!length(keys)) return(NULL) # Preserve the error for entirely missing node IDs.
  groups <- split(seq_along(key), factor(key, levels = keys))
  ans <- records[match(keys, key), , drop = FALSE]
  sid <- ans$snapshot_id
  simple <- (is.na(sid) & ans$snapshot_ids == "[]") |
    (!is.na(sid) & grepl("^[A-Za-z0-9._:-]+$", sid) &
       ans$snapshot_ids == paste0('["', sid, '"]'))
  pending <- which(lengths(groups) != 1L | !nzchar(keys) | is.na(simple) | !simple)
  if (length(pending)) {
    stable <- setdiff(names(records), c("snapshot_id", "snapshot_ids", "semantic_key"))
    merged <- vector("list", length(pending))
    for (j in seq_along(pending)) {
      i <- pending[[j]]
      id <- keys[[i]]
      # As with named list lookup, an empty key has no matching group.
      rows <- records[if (nzchar(id)) groups[[i]] else NULL, , drop = FALSE]
      row <- rows[1L, , drop = FALSE]
      for (field in stable) {
        values <- .wb_prov_evidence_values(rows[[field]])
        if (length(values) > 1L) {
          if (key_column == "id") {
            .wb_prov_composition_abort(
              "PROVENANCE_NODE_CONFLICT",
              paste0("Conflicting canonical provenance node evidence for '", id,
                     "' field '", field, "'."),
              list(entity_id = id, field = field, values = values)
            )
          }
          .wb_prov_composition_abort(
            "PROVENANCE_EDGE_CONFLICT",
            paste0("Conflicting canonical provenance edge evidence for semantic key '",
                   id, "' field '", field, "'."),
            list(semantic_key = id, field = field, values = values)
          )
        }
        if (length(values) == 1L) row[[field]] <- values[[1L]]
      }
      snapshots <- .wb_prov_snapshot_ids(rows$snapshot_id, rows$snapshot_ids)
      row$snapshot_id <- if (length(snapshots) == 1L) snapshots else NA_character_
      row$snapshot_ids <- .wb_prov_snapshot_ids_json(snapshots)
      merged[[j]] <- row
    }
    ans[pending, ] <- do.call(rbind, merged)
  }
  rownames(ans) <- NULL
  ans
}

.wb_prov_canonicalize_nodes <- function(nodes) {
  if (!nrow(nodes)) return(nodes)
  ans <- .wb_prov_merge_evidence(nodes, "id")
  ans[order(ans$node_type, ans$id), , drop = FALSE]
}

.wb_prov_edge_semantic_key <- function(from, to, edge_type, label, binding) {
  fields <- c(as.character(from), as.character(to), as.character(edge_type),
              as.character(label), as.character(binding))
  fields[is.na(fields)] <- ""
  .wb_identifier_sha256(fields, "provenance_semantic_edge")
}

.wb_prov_canonicalize_edges <- function(edges) {
  if (!nrow(edges)) {
    edges$semantic_key <- character(0)
    return(edges)
  }
  edges$semantic_key <- vapply(seq_len(nrow(edges)), function(i) {
    .wb_prov_edge_semantic_key(edges$from[i], edges$to[i], edges$edge_type[i],
                               edges$label[i], edges$binding[i])
  }, character(1))
  ans <- .wb_prov_merge_evidence(edges, "semantic_key")
  ans[order(ans$from, ans$to, ans$edge_type, ans$label, ans$binding,
            ans$semantic_key, na.last = TRUE), , drop = FALSE]
}

.wb_prov_assert_record_consistency <- function(rows, id_columns, fields, code) {
  if (!nrow(rows)) return(invisible(TRUE))
  id_columns <- intersect(as.character(id_columns), names(rows))
  fields <- intersect(as.character(fields), names(rows))
  key <- do.call(paste, c(lapply(rows[id_columns], function(x) {
    out <- as.character(x)
    out[is.na(out)] <- ""
    out
  }), sep = "\034"))
  # Visit only repeated records, preserving first occurrence for diagnostics.
  groups <- split(seq_along(key), match(key, unique(key)))
  for (indices in groups[lengths(groups) > 1L]) {
    group <- rows[indices, , drop = FALSE]
    for (field in fields) {
      values <- .wb_prov_evidence_values(group[[field]])
      if (length(values) > 1L) {
        display_key <- paste(vapply(id_columns, function(column) {
          paste0(column, "=", as.character(group[[column]][[1L]]))
        }, character(1)), collapse = ", ")
        .wb_prov_composition_abort(
          code,
          paste0("Conflicting canonical provenance record evidence for ",
                 display_key, " field '", field, "'."),
          list(
            entity_id = display_key, field = field, values = values,
            records = group[, intersect(unique(c(id_columns, "snapshot_id", fields)), names(group)), drop = FALSE]
          )
        )
      }
    }
  }
  invisible(TRUE)
}

# Only internal node/edge constructors feed these batches. Their fields
# are plain character and logical vectors in a fixed order.
.wb_prov_stack <- function(rows) {
  columns <- lapply(rows, unclass)
  result <- lapply(seq_along(columns[[1L]]), function(i) {
    unlist(lapply(columns, `[[`, i), use.names = FALSE)
  })
  names(result) <- names(columns[[1L]])
  structure(result, class = "data.frame", row.names = .set_row_names(length(result[[1L]])))
}

.wb_prov_bundle_bind <- function(rows, empty) {
  if (!length(rows)) return(empty())
  unique(.wb_prov_stack(rows))
}

.wb_prov_append <- function(existing, rows) {
  if (!length(rows)) return(existing)
  .wb_prov_stack(c(list(existing), rows))
}

# Producers are optional and follow their source node immediately. Resolve
# duplicate producers and ordinary bindings against the first node seen,
# including any earlier entries in this batch.
.wb_prov_binding_batch <- function(nodes, edges, bindings, projected) {
  new_nodes <- new_edges <- list()
  ordinary <- producers <- integer(nrow(bindings))
  ni <- ei <- 0L
  for (i in seq_len(nrow(bindings))) {
    ni <- ni + 1L
    source <- projected[[i]]
    if (!is.null(source)) {
      new_nodes[[ni]] <- source$node
      if (!is.null(source$producer)) {
        ni <- ni + 1L
        producers[i] <- ni
        new_nodes[[ni]] <- source$producer
        ei <- ei + 1L
        new_edges[[ei]] <- source$producer_edge
      }
      ei <- ei + 1L
      new_edges[[ei]] <- .wb_prov_bundle_edge(
        from = source$node$id, to = paste0("run:", bindings$run_id[i]),
        edge_type = bindings$relationship_type[i], label = bindings$binding_name[i],
        binding = bindings$binding_name[i], run_id = bindings$run_id[i],
        snapshot_id = bindings$snapshot_id[i])
      next
    }
    kind <- as.character(bindings$entity_kind[i])
    id <- as.character(bindings$entity_id[i])
    node_id <- paste0(kind, ":", id)
    ordinary[i] <- ni
    new_nodes[[ni]] <- .wb_prov_bundle_node(
      id = node_id, node_type = kind, label = id,
      title = if (identical(kind, "cell_set")) paste0("Cell set ", id) else paste(kind, id),
      snapshot_id = bindings$snapshot_id[i], status = "durable")
    consumes <- identical(as.character(bindings$relationship_type[i]), "CONSUMES")
    ei <- ei + 1L
    new_edges[[ei]] <- .wb_prov_bundle_edge(
      from = if (consumes) node_id else paste0("run:", bindings$run_id[i]),
      to = if (consumes) paste0("run:", bindings$run_id[i]) else node_id,
      edge_type = as.character(bindings$relationship_type[i]),
      label = as.character(bindings$binding_name[i]), run_id = bindings$run_id[i],
      snapshot_id = bindings$snapshot_id[i])
  }
  offset <- nrow(nodes)
  nodes <- .wb_prov_append(nodes, new_nodes)
  first <- match(nodes$id, nodes$id)
  inherit <- offset + ordinary[ordinary > 0L]
  inherit <- inherit[first[inherit] != inherit]
  if (length(inherit)) {
    fields <- setdiff(names(nodes), c("snapshot_id", "snapshot_ids"))
    nodes[inherit, fields] <- nodes[first[inherit], fields, drop = FALSE]
  }
  producers <- offset + producers[producers > 0L]
  omit <- producers[first[producers] != producers]
  if (length(omit)) nodes <- nodes[-omit, , drop = FALSE]
  list(nodes = nodes, edges = .wb_prov_append(edges, new_edges))
}

.wb_prov_json_read <- function(txt) {
  txt <- as.character(txt %||% "")[1]
  if (!nzchar(txt)) return(list())
  out <- try(jsonlite::fromJSON(txt, simplifyVector = FALSE), silent = TRUE)
  if (inherits(out, "try-error") || is.null(out)) list() else out
}

.wb_prov_refs_from_object <- function(x, path = "root") {
  refs <- .wb_dag_collect_refs(x, path = path)
  if (!is.data.frame(refs) || !nrow(refs)) {
    return(data.frame(
      path = character(0),
      ref_type = character(0),
      run_id = character(0),
      artifact_id = character(0),
      output = character(0),
      stringsAsFactors = FALSE
    ))
  }
  refs
}

.wb_prov_staged_slots <- function(inputs, parent, output) {
  slots <- names(inputs)
  if (is.null(slots)) return(character())
  matched <- vapply(inputs, function(ref) {
    is.list(ref) && identical(ref[["ref_type"]], "run") &&
      identical(ref[["run_id"]], parent) && identical(ref[["output"]], output)
  }, logical(1))
  slots[matched & !is.na(slots) & nzchar(slots)]
}

.wb_prov_run_artifact_refs <- function(row) {
  objs <- list()
  sym_txt <- as.character(row$symbolic_inputs_json %||% "")[1]
  inp_txt <- as.character(row$inputs_json %||% "")[1]
  if (nzchar(sym_txt) && !identical(sym_txt, "null")) {
    objs$symbolic_inputs <- .wb_prov_json_read(sym_txt)
  }
  if (nzchar(inp_txt) && !identical(inp_txt, "null")) {
    inp <- .wb_prov_json_read(inp_txt)
    objs$inputs <- inp
    if (is.list(inp$user_inputs)) objs$user_inputs <- inp$user_inputs
    if (is.list(inp$provenance_refs)) objs$provenance_refs <- inp$provenance_refs
  }
  if (!length(objs)) return(.wb_prov_refs_from_object(list()))

  rows <- list()
  k <- 0L
  for (nm in names(objs)) {
    rr <- .wb_prov_refs_from_object(objs[[nm]], path = nm)
    if (!nrow(rr)) next
    k <- k + 1L
    rows[[k]] <- rr
  }
  if (!length(rows)) return(.wb_prov_refs_from_object(list()))
  out <- unique(do.call(rbind, rows))
  out <- out[out$ref_type == "artifact" & nzchar(as.character(out$artifact_id %||% "")), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.wb_prov_bundle_registry_mutations <- function(bundle, artifact_ids) {
  con <- bundle$con
  artifact_ids <- unique(as.character(artifact_ids %||% character(0)))
  artifact_ids <- artifact_ids[nzchar(artifact_ids)]
  if (!length(artifact_ids)) {
    return(list(nodes = .wb_prov_bundle_empty_nodes(), edges = .wb_prov_bundle_empty_edges()))
  }
  if (!.wb_table_exists(con, "artifact_tables") || !.wb_table_exists(con, "artifact_table_rows")) {
    return(list(nodes = .wb_prov_bundle_empty_nodes(), edges = .wb_prov_bundle_empty_edges()))
  }

  cl <- .wb_sql_in_clause(artifact_ids)
  info <- DBI::dbGetQuery(
    con,
    paste0(
      "SELECT artifact_id, table_type, meta_json FROM artifact_tables ",
      "WHERE table_type IN ('winner_cell_set_manifest', 'derived_cell_set_manifest', 'derived_cell_set_rules', 'feature_set_import_manifest', 'feature_set_transfer_manifest') ",
      "AND artifact_id ", cl$sql, ";"
    ),
    params = cl$params
  )
  if (!nrow(info)) {
    return(list(nodes = .wb_prov_bundle_empty_nodes(), edges = .wb_prov_bundle_empty_edges()))
  }

  nodes <- list()
  edges <- list()
  ni <- 0L
  ei <- 0L
  for (aid in unique(as.character(info$artifact_id))) {
    table_type <- as.character(info$table_type[as.character(info$artifact_id) == aid][1])
    table_meta <- .wb_prov_json_read(as.character(info$meta_json[as.character(info$artifact_id) == aid][1] %||% "{}"))
    typed <- .wb_table_artifact_is_typed(con, aid)
    table_meta <- .wb_table_decode_meta(table_meta, typed)$meta
    native <- typed && .wb_sql_table_info(info[info$artifact_id==aid,,drop=FALSE])
    rows <- if (native) .wb_sql_table_scan(con,aid,load=TRUE) else
      DBI::dbGetQuery(con,
        "SELECT row_json FROM artifact_table_rows WHERE artifact_id=? ORDER BY row_idx",
        params=list(aid))
    for (i in seq_len(nrow(rows))) {
      obj <- if (native) lapply(rows,function(v) if (!is.na(v[i])) v[i]) else
        .wb_prov_json_read(rows$row_json[i])
      if (identical(table_type, "winner_cell_set_manifest") || identical(table_type, "derived_cell_set_manifest")) {
        cs <- as.character(obj$cell_set %||% "")[1]
        if (!nzchar(cs)) next
        node_id <- paste0("cell_set:", cs)
        status <- if (identical(table_type, "derived_cell_set_manifest")) {
          as.character(obj$status %||% "registered")[1]
        } else {
          "registered"
        }
        ni <- ni + 1L
        nodes[[ni]] <- .wb_prov_bundle_node(
          id = node_id,
          node_type = "cell_set",
          label = cs,
          title = paste0("Cell set ", cs),
          status = status
        )
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0("artifact:", aid),
          to = node_id,
          edge_type = "MUTATES_REGISTRY",
          label = if (identical(table_type, "derived_cell_set_manifest")) "derives cell set" else "registers cell set",
          artifact_id = aid
        )
      } else if (identical(table_type, "derived_cell_set_rules")) {
        cs <- as.character(table_meta$cell_set %||% "")[1]
        source_kind <- as.character(obj$source_kind %||% "")[1]
        source_id <- sub("^artifact:", "", as.character(obj$source_id %||% "")[1])
        if (!nzchar(cs) || !identical(source_kind, "cell_vector") || !nzchar(source_id)) next
        ni <- ni + 1L
        nodes[[ni]] <- .wb_prov_bundle_node(
          id = paste0("cell_set:", cs), node_type = "cell_set", label = cs,
          title = paste0("Cell set ", cs), status = "registered"
        )
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0("artifact:", source_id), to = paste0("cell_set:", cs),
          edge_type = "SELECTS_FOR", label = as.character(obj$rule_type %||% "vector selector")[1],
          artifact_id = aid
        )
      } else if (identical(table_type, "feature_set_import_manifest")) {
        if (!identical(as.character(obj$status %||% "")[1], "imported")) next
        ns <- as.character(obj$namespace %||% "")[1]
        fs <- as.character(obj$feature_set %||% "")[1]
        if (!nzchar(ns) || !nzchar(fs)) next
        node_id <- paste0("feature_set:", ns, ":", fs)
        ni <- ni + 1L
        nodes[[ni]] <- .wb_prov_bundle_node(
          id = node_id,
          node_type = "feature_set",
          label = paste0(ns, "/", fs),
          title = paste0("Feature set ", ns, "/", fs),
          status = "registered"
        )
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0("artifact:", aid),
          to = node_id,
          edge_type = "MUTATES_REGISTRY",
          label = "registers feature set",
          artifact_id = aid
        )
      } else if (identical(table_type, "feature_set_transfer_manifest")) {
        if (!identical(as.character(obj$status %||% "")[1], "transferred")) next
        src_ns <- as.character(obj$source_namespace %||% "")[1]
        tgt_ns <- as.character(obj$target_namespace %||% "")[1]
        fs <- as.character(obj$feature_set %||% "")[1]
        src_mid <- as.character(obj$source_matrix_id %||% "")[1]
        tgt_mid <- as.character(obj$target_matrix_id %||% "")[1]
        if (!nzchar(tgt_ns) || !nzchar(fs)) next
        target_registry_id <- paste0("feature_set:", tgt_ns, ":", fs)
        ni <- ni + 1L
        nodes[[ni]] <- .wb_prov_bundle_node(
          id = target_registry_id,
          node_type = "feature_set",
          label = paste0(tgt_ns, "/", fs),
          title = paste0("Feature set ", tgt_ns, "/", fs),
          status = "registered"
        )
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0("artifact:", aid),
          to = target_registry_id,
          edge_type = "MUTATES_REGISTRY",
          label = "transfers feature set",
          artifact_id = aid
        )
        if (nzchar(src_ns) && nzchar(src_mid) && nzchar(tgt_mid)) {
          source_id <- paste0("feature_set:", src_ns, ":", fs, "@", src_mid)
          target_id <- paste0("feature_set:", tgt_ns, ":", fs, "@", tgt_mid)
          ni <- ni + 1L
          nodes[[ni]] <- .wb_prov_bundle_node(
            id = source_id,
            node_type = "feature_set",
            label = paste0(src_ns, "/", fs, "@", src_mid),
            title = paste0("Feature set ", src_ns, "/", fs, " on ", src_mid),
            status = "source"
          )
          ni <- ni + 1L
          nodes[[ni]] <- .wb_prov_bundle_node(
            id = target_id,
            node_type = "feature_set",
            label = paste0(tgt_ns, "/", fs, "@", tgt_mid),
            title = paste0("Feature set ", tgt_ns, "/", fs, " on ", tgt_mid),
            status = "registered"
          )
          ei <- ei + 1L
          edges[[ei]] <- .wb_prov_bundle_edge(
            from = source_id,
            to = target_id,
            edge_type = "TRANSFERRED_TO",
            label = "transferred to",
            artifact_id = aid
          )
        }
      }
    }
  }

  list(
    nodes = .wb_prov_bundle_bind(nodes, .wb_prov_bundle_empty_nodes),
    edges = .wb_prov_bundle_bind(edges, .wb_prov_bundle_empty_edges)
  )
}

.wb_prov_bundle_replayed_registry_mutations <- function(bundle, snapshot_ids = character(0)) {
  con <- bundle$con
  if (!.wb_table_exists(con, "prov_registry_mutations") || !.wb_table_exists(con, "prov_heads")) {
    return(list(nodes = .wb_prov_bundle_empty_nodes(), edges = .wb_prov_bundle_empty_edges()))
  }
  rows <- DBI::dbGetQuery(con, "SELECT prm.*, ph.snapshot_id FROM prov_registry_mutations prm JOIN prov_heads ph ON ph.commit_id = prm.commit_id;")
  if (length(snapshot_ids)) rows <- rows[as.character(rows$snapshot_id) %in% as.character(snapshot_ids), , drop = FALSE]
  if (!nrow(rows)) return(list(nodes = .wb_prov_bundle_empty_nodes(), edges = .wb_prov_bundle_empty_edges()))
  nodes <- list(); edges <- list(); ni <- 0L; ei <- 0L
  for (i in seq_len(nrow(rows))) {
    registry_type <- as.character(rows$registry_type[i])
    key <- .wb_prov_json_read(as.character(rows$registry_key_json[i]))
    if (registry_type %in% c("cell_set", "cell_set_recipe")) {
      cs <- as.character(key$cell_set %||% "")[1]
      if (!nzchar(cs)) next
      node_id <- paste0("cell_set:", cs)
      ni <- ni + 1L
      nodes[[ni]] <- .wb_prov_bundle_node(
        id = node_id,
        node_type = "cell_set",
        label = cs,
        title = paste0("Cell set ", cs),
        snapshot_id = rows$snapshot_id[i],
        status = NA_character_
      )
      ei <- ei + 1L
      edges[[ei]] <- .wb_prov_bundle_edge(
        from = paste0("run:", rows$run_id[i]),
        to = node_id,
        edge_type = "MUTATES_REGISTRY",
        label = as.character(rows$action[i]),
        run_id = rows$run_id[i],
        snapshot_id = rows$snapshot_id[i]
      )
      next
    }
    if (!identical(registry_type, "feature_set")) next
    fs <- as.character(key$feature_set %||% "")[1]; mid <- as.character(key$matrix_id %||% "")[1]
    if (!nzchar(fs)) next
    payload <- .wb_prov_json_read(as.character(rows$payload_json[i] %||% "{}"))
    meta <- payload$metadata %||% list()
    ns <- as.character(meta$namespace %||% "")[1]
    label <- paste(c(ns, fs, mid)[nzchar(c(ns, fs, mid))], collapse = "/")
    node_id <- paste0("feature_set:", if (nzchar(ns)) paste0(ns, ":") else "", fs, if (nzchar(mid)) paste0("@", mid) else "")
    ni <- ni + 1L; nodes[[ni]] <- .wb_prov_bundle_node(id = node_id, node_type = "feature_set", label = label, title = paste0("Feature set ", label), snapshot_id = rows$snapshot_id[i], status = NA_character_)
    ei <- ei + 1L; edges[[ei]] <- .wb_prov_bundle_edge(from = paste0("run:", rows$run_id[i]), to = node_id, edge_type = "MUTATES_REGISTRY", label = as.character(rows$action[i]), run_id = rows$run_id[i], snapshot_id = rows$snapshot_id[i])
  }
  list(nodes = .wb_prov_bundle_bind(nodes, .wb_prov_bundle_empty_nodes), edges = .wb_prov_bundle_bind(edges, .wb_prov_bundle_empty_edges))
}

.wb_prov_bundle_subgraph <- function(graph,
                                     start_ids,
                                     direction = c("both", "upstream", "downstream"),
                                     max_depth = NULL) {
  direction <- match.arg(direction)
  nodes <- graph$nodes
  edges <- graph$edges
  start_ids <- unique(as.character(start_ids %||% character(0)))
  start_ids <- start_ids[nzchar(start_ids) & start_ids %in% as.character(nodes$id)]
  if (!length(start_ids)) {
    return(list(nodes = nodes[0, , drop = FALSE], edges = edges[0, , drop = FALSE]))
  }
  if (!nrow(edges)) {
    keep <- as.character(nodes$id) %in% start_ids
    return(list(nodes = nodes[keep, , drop = FALSE], edges = edges[0, , drop = FALSE]))
  }

  max_depth <- if (is.null(max_depth)) Inf else suppressWarnings(as.integer(max_depth)[1])
  if (!is.finite(max_depth) || max_depth < 0L) max_depth <- Inf

  visited <- character(0)
  queue <- start_ids
  depth <- rep.int(0L, length(queue))
  while (length(queue)) {
    cur <- queue[[1]]
    d <- depth[[1]]
    queue <- queue[-1]
    depth <- depth[-1]
    if (cur %in% visited) next
    visited <- c(visited, cur)
    if (d >= max_depth) next

    nxt <- character(0)
    if (direction %in% c("downstream", "both")) {
      nxt <- c(nxt, as.character(edges$to[as.character(edges$from) == cur]))
    }
    if (direction %in% c("upstream", "both")) {
      nxt <- c(nxt, as.character(edges$from[as.character(edges$to) == cur]))
    }
    nxt <- unique(nxt[nzchar(nxt) & !(nxt %in% visited)])
    if (length(nxt)) {
      queue <- c(queue, nxt)
      depth <- c(depth, rep.int(d + 1L, length(nxt)))
    }
  }

  keep_nodes <- as.character(nodes$id) %in% visited
  keep_edges <- as.character(edges$from) %in% visited & as.character(edges$to) %in% visited
  list(
    nodes = nodes[keep_nodes, , drop = FALSE],
    edges = edges[keep_edges, , drop = FALSE]
  )
}

#' Build A Bundle-Level Composed Provenance DAG
#'
#' Composes all persisted provenance snapshots into one canonical graph. A
#' durable entity or globally unique run has one stable node `id` across
#' snapshots. Repeated evidence is merged into the deterministic JSON array
#' `snapshot_ids`; `snapshot_id` is populated only for single-snapshot evidence.
#' Edges are unique by `semantic_key`, whose identity tuple is `from`, `to`,
#' `edge_type`, `label`, and `binding`. Conflicting canonical evidence fails
#' with a typed `scworkbench_provenance_composition_error`.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param snapshot_id Optional snapshot filter.
#' @param run_id Optional run-centered subgraph filter.
#' @param artifact_id Optional artifact-centered subgraph filter.
#' @param direction Subgraph direction when `run_id` or `artifact_id` is set.
#' @param max_depth Optional maximum graph distance for subgraph filters.
#' @param include_snapshots Include provenance snapshot nodes/edges.
#' @param include_registry_mutations Include cell-set registry mutation nodes
#'   and edges where supported.
#' @param include_superseded If `FALSE`, omit ephemeral, superseded, rejected,
#'   and retracted durable-entity identities from the returned current-claim
#'   view. Ordinary run and snapshot nodes remain present.
#'
#' @return A list with canonical `nodes` and semantic-keyed `edges` data.frames.
#' @export
wb_prov_bundle_dag <- function(bundle,
                               snapshot_id = NULL,
                               run_id = NULL,
                               artifact_id = NULL,
                               direction = c("both", "upstream", "downstream"),
                               max_depth = NULL,
                               include_snapshots = TRUE,
                               include_registry_mutations = TRUE,
                               include_superseded = TRUE) {
  .wb_assert(inherits(bundle, "scworkbench_bundle"), "bundle must be scworkbench_bundle")
  .wb_require_pkg("jsonlite", "bundle-level provenance DAG")
  direction <- match.arg(direction)
  con <- bundle$con
  .wb_assert_observational_schema(
    bundle,
    c("prov_heads", "prov_runs", "prov_run_outputs", "prov_run_edges", "artifacts"),
    action = "bundle provenance inspection"
  )

  sid_filter <- as.character(snapshot_id %||% character(0))
  sid_filter <- sid_filter[nzchar(sid_filter)]
  has_sid_filter <- length(sid_filter) > 0L

  heads <- DBI::dbGetQuery(
    con,
    "SELECT snapshot_id, created_at, created_by, name_prefix, description, schema_version, n_runs, n_artifacts
     FROM prov_heads ORDER BY created_at, snapshot_id;"
  )
  if (has_sid_filter && nrow(heads)) {
    heads <- heads[as.character(heads$snapshot_id) %in% sid_filter, , drop = FALSE]
  }

  runs <- DBI::dbGetQuery(
    con,
    paste0("SELECT snapshot_id, run_id, op_name, created_at, notes, params_json, inputs_json, symbolic_inputs_json, execution_inputs_json, run_hash, op_version, runtime_fingerprint_json, contract_json, contract_hash, ",
           .wb_prov_run_identity_select(con)," FROM prov_runs ORDER BY created_at, snapshot_id, run_id;")
  )
  if (has_sid_filter && nrow(runs)) {
    runs <- runs[as.character(runs$snapshot_id) %in% sid_filter, , drop = FALSE]
  }
  .wb_prov_assert_record_consistency(
    runs, "run_id",
    c("op_name", "created_at", "notes", "params_json", "inputs_json",
      "symbolic_inputs_json", "execution_inputs_json", "run_hash", "op_version",
      "runtime_fingerprint_json", "contract_json", "contract_hash",
      "run_hash_scheme", "contract_hash_scheme"),
    "PROVENANCE_NODE_CONFLICT"
  )

  outputs <- DBI::dbGetQuery(
    con,
    paste0("SELECT snapshot_id, run_id, output_name, primitive_kind, output_hash, artifact_id, ",
           .wb_prov_output_identity_select(con), " FROM prov_run_outputs ORDER BY snapshot_id, run_id, output_name;")
  )
  if (has_sid_filter && nrow(outputs)) {
    outputs <- outputs[as.character(outputs$snapshot_id) %in% sid_filter, , drop = FALSE]
  }
  .wb_prov_assert_record_consistency(
    outputs, c("run_id", "output_name"),
    c("primitive_kind", "output_hash", "structural_fingerprint", "content_sha256",
      "verification_level", "verification_status", "replay_equivalence_policy",
      "replay_equivalence_reference", "replay_equivalence_status",
      "content_identity_scheme", "output_hash_scheme", "structural_fingerprint_scheme"),
    "PROVENANCE_EDGE_CONFLICT"
  )
  artifact_outputs <- outputs[
    !is.na(outputs$artifact_id) & nzchar(as.character(outputs$artifact_id)),
    , drop = FALSE
  ]
  .wb_prov_assert_record_consistency(
    artifact_outputs, "artifact_id", c("run_id", "output_name", "primitive_kind"),
    "PROVENANCE_NODE_CONFLICT"
  )

  run_edges_src <- DBI::dbGetQuery(
    con,
    "SELECT snapshot_id, parent_run_id, child_run_id, edge_type, edge_label
     FROM prov_run_edges ORDER BY snapshot_id, parent_run_id, child_run_id, edge_type;"
  )
  if (has_sid_filter && nrow(run_edges_src)) {
    run_edges_src <- run_edges_src[as.character(run_edges_src$snapshot_id) %in% sid_filter, , drop = FALSE]
  }

  arts <- .wb_getter_provenance_artifact_registry(bundle)
  if (!is.data.frame(arts)) arts <- data.frame(stringsAsFactors = FALSE)
  if (has_sid_filter && nrow(arts) && "provenance_snapshot_id" %in% names(arts)) {
    keep_sid <- is.na(arts$provenance_snapshot_id) | !nzchar(as.character(arts$provenance_snapshot_id)) |
      as.character(arts$provenance_snapshot_id) %in% sid_filter |
      as.character(arts$artifact_id) %in% as.character(outputs$artifact_id)
    arts <- arts[keep_sid, , drop = FALSE]
  }

  artifact_kind <- character(0)
  output_artifact_ids <- unique(as.character(outputs$artifact_id %||% character(0)))
  output_artifact_ids <- output_artifact_ids[!is.na(output_artifact_ids) & nzchar(output_artifact_ids)]
  for (aid in output_artifact_ids) {
    kinds <- .wb_prov_evidence_values(outputs$primitive_kind[as.character(outputs$artifact_id) == aid])
    if (length(kinds) > 1L) {
      .wb_prov_composition_abort(
        "PROVENANCE_NODE_CONFLICT",
        paste0("Conflicting canonical provenance artifact kind for '", aid, "'."),
        list(entity_id = paste0("artifact:", aid), field = "primitive_kind", values = kinds)
      )
    }
    artifact_kind[[aid]] <- if (length(kinds)) kinds[[1L]] else NA_character_
  }

  nodes <- list()
  edges <- list()
  ni <- 0L
  ei <- 0L

  if (isTRUE(include_snapshots) && nrow(heads)) {
    for (i in seq_len(nrow(heads))) {
      sid <- as.character(heads$snapshot_id[i])
      ni <- ni + 1L
      nodes[[ni]] <- .wb_prov_bundle_node(
        id = paste0("snapshot:", sid),
        node_type = "snapshot",
        label = sid,
        title = as.character(heads$name_prefix[i] %||% sid)[1],
        snapshot_id = sid,
        created_at = as.character(heads$created_at[i] %||% NA_character_)[1],
        status = "persisted"
      )
    }
  }

  if (nrow(runs)) {
    for (i in seq_len(nrow(runs))) {
      rid <- as.character(runs$run_id[i])
      ni <- ni + 1L
      nodes[[ni]] <- .wb_prov_bundle_node(
        id = paste0("run:", rid),
        node_type = "run",
        label = as.character(runs$op_name[i] %||% rid)[1],
        title = paste0(as.character(runs$op_name[i] %||% "run")[1], " / ", rid),
        run_id = rid,
        snapshot_id = as.character(runs$snapshot_id[i] %||% NA_character_)[1],
        op_name = as.character(runs$op_name[i] %||% NA_character_)[1],
        created_at = as.character(runs$created_at[i] %||% NA_character_)[1],
        status = "persisted"
      )
    }
  }

  if (nrow(arts)) {
    for (i in seq_len(nrow(arts))) {
      aid <- as.character(arts$artifact_id[i] %||% "")[1]
      if (!nzchar(aid)) next
      pk <- unname(artifact_kind[aid])
      if (length(pk) == 0L || is.na(pk)) pk <- NA_character_
      ni <- ni + 1L
      nodes[[ni]] <- .wb_prov_bundle_node(
        id = paste0("artifact:", aid),
        node_type = "artifact",
        label = as.character(arts$name[i] %||% aid)[1],
        title = paste0(as.character(arts$type[i] %||% "artifact")[1], " / ", aid),
        artifact_id = aid,
        snapshot_id = as.character(arts$provenance_snapshot_id[i] %||% NA_character_)[1],
        artifact_type = as.character(arts$type[i] %||% NA_character_)[1],
        primitive_kind = as.character(pk)[1],
        op_name = as.character(arts$source_op[i] %||% NA_character_)[1],
        created_at = as.character(arts$created_at[i] %||% NA_character_)[1],
        status = "promoted",
        lineage_status = as.character(arts$lineage_status[i] %||% NA_character_)[1],
        canonical = NA,
        superseded = NA
      )
    }
  }

  if (isTRUE(include_snapshots) && nrow(runs)) {
    for (i in seq_len(nrow(runs))) {
      sid <- as.character(runs$snapshot_id[i])
      rid <- as.character(runs$run_id[i])
      ei <- ei + 1L
      edges[[ei]] <- .wb_prov_bundle_edge(
        from = paste0("snapshot:", sid),
        to = paste0("run:", rid),
        edge_type = "HAS_SNAPSHOT",
        label = "contains run",
        run_id = rid,
        snapshot_id = sid
      )
    }
  }

  if (nrow(outputs)) {
    outputs2 <- outputs[!is.na(outputs$artifact_id) & nzchar(as.character(outputs$artifact_id)), , drop = FALSE]
    for (i in seq_len(nrow(outputs2))) {
      aid <- as.character(outputs2$artifact_id[i])
      rid <- as.character(outputs2$run_id[i])
      sid <- as.character(outputs2$snapshot_id[i])
      ei <- ei + 1L
      edges[[ei]] <- .wb_prov_bundle_edge(
        from = paste0("run:", rid),
        to = paste0("artifact:", aid),
        edge_type = "PRODUCES",
        label = as.character(outputs2$output_name[i] %||% "output")[1],
        run_id = rid,
        snapshot_id = sid,
        artifact_id = aid
      )
      if (isTRUE(include_snapshots)) {
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0("artifact:", aid),
          to = paste0("snapshot:", sid),
          edge_type = "PROMOTED_IN",
          label = as.character(outputs2$output_name[i] %||% "output")[1],
          run_id = rid,
          snapshot_id = sid,
          artifact_id = aid
        )
      }
    }
  }

  if (nrow(run_edges_src)) {
    for (i in seq_len(nrow(run_edges_src))) {
      parent <- as.character(run_edges_src$parent_run_id[i])
      child <- as.character(run_edges_src$child_run_id[i])
      sid <- as.character(run_edges_src$snapshot_id[i])
      ei <- ei + 1L
      edges[[ei]] <- .wb_prov_bundle_edge(
        from = paste0("run:", parent),
        to = paste0("run:", child),
        edge_type = "DERIVED_FROM",
        label = as.character(run_edges_src$edge_label[i] %||% run_edges_src$edge_type[i])[1],
        run_id = child,
        snapshot_id = sid,
        binding = as.character(run_edges_src$edge_type[i])
      )
    }
  }

  # Relay each staged reference through its exact producer binding. These
  # outputs were filtered above, so historical views cannot acquire a sibling
  # published later. The whole investigation can bridge separate saves.
  sources <- artifact_outputs[, c("run_id", "output_name", "artifact_id")]
  sources$entity_kind <- rep("artifact", nrow(sources))
  if (.wb_table_exists(con, "prov_run_entity_bindings")) {
    native <- DBI::dbGetQuery(con, paste0(
      "SELECT snapshot_id,run_id,binding_name AS output_name,entity_id AS artifact_id,entity_kind ",
      "FROM prov_run_entity_bindings WHERE direction='output' AND entity_kind IN ('space','matrix');"))
    if (has_sid_filter) native <- native[native$snapshot_id %in% sid_filter, , drop = FALSE]
    sources <- rbind(sources, native[, names(sources), drop = FALSE])
  }
  .wb_prov_assert_record_consistency(sources, c("run_id", "output_name"),
    c("entity_kind", "artifact_id"), "PROVENANCE_EDGE_CONFLICT")
  relays <- merge(
    run_edges_src[which(run_edges_src$edge_type == "input_run_ref"),
                  c("snapshot_id", "parent_run_id", "child_run_id", "edge_label")],
    unique(sources),
    by.x = c("parent_run_id", "edge_label"),
    by.y = c("run_id", "output_name"), sort = FALSE
  )

  if (nrow(runs)) {
    for (i in seq_len(nrow(runs))) {
      rr <- .wb_prov_run_artifact_refs(runs[i, , drop = FALSE])
      if (!nrow(rr)) next
      rid <- as.character(runs$run_id[i])
      sid <- as.character(runs$snapshot_id[i])
      for (j in seq_len(nrow(rr))) {
        aid <- as.character(rr$artifact_id[j])
        if (!nzchar(aid)) next
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0("artifact:", aid),
          to = paste0("run:", rid),
          edge_type = "CONSUMES",
          label = as.character(rr$output[j] %||% rr$path[j] %||% "artifact input")[1],
          run_id = rid,
          snapshot_id = sid,
          artifact_id = aid
        )
      }
    }
  }

  dep_edges <- .wb_art_dependency_edges(bundle)
  if (has_sid_filter && nrow(dep_edges) && nrow(arts)) {
    keep_aids <- as.character(arts$artifact_id)
    dep_edges <- dep_edges[
      as.character(dep_edges$parent_artifact_id) %in% keep_aids |
        as.character(dep_edges$child_artifact_id) %in% keep_aids,
      ,
      drop = FALSE
    ]
  }
  if (nrow(dep_edges)) {
    for (i in seq_len(nrow(dep_edges))) {
      parent <- as.character(dep_edges$parent_artifact_id[i])
      child <- as.character(dep_edges$child_artifact_id[i])
      ei <- ei + 1L
      edges[[ei]] <- .wb_prov_bundle_edge(
        from = paste0("artifact:", parent),
        to = paste0("artifact:", child),
        edge_type = "DERIVED_FROM",
        label = "parent artifact",
        artifact_id = child
      )
    }
  }

  if (nrow(runs)) for (i in seq_len(nrow(runs))) {
    recorded <- .wb_prov_json_read(runs$inputs_json[[i]])
    sid <- runs$snapshot_id[[i]]
    child <- runs$run_id[[i]]
    for (j in which(relays$snapshot_id == sid & relays$child_run_id == child)) {
      aid <- relays$artifact_id[[j]]
      kind <- relays$entity_kind[[j]]
      output <- relays$edge_label[[j]]
      if (is.na(output) || !nzchar(output)) next
      # Preserve the original output edge. One producer can occupy several
      # named slots. Only direct, recorded references identify those slots.
      slots <- .wb_prov_staged_slots(recorded$user_inputs, relays$parent_run_id[[j]], output)
      labels <- c(output, if (length(slots)) paste0("inputs$provenance_refs$", slots))
      for (label in labels) {
        ei <- ei + 1L
        edges[[ei]] <- .wb_prov_bundle_edge(
          from = paste0(kind, ":", aid), to = paste0("run:", child),
          edge_type = "CONSUMES", label = label, run_id = child,
          snapshot_id = sid, artifact_id = if (kind == "artifact") aid else NA_character_
        )
      }
    }
    for (selection in recorded$selection_bindings) {
      to <- paste0("run:",runs$run_id[[i]])
      for (part in selection$lineage) {
        id <- paste0("selection:",part$revision)
        ni <- ni+1L
        nodes[[ni]] <- .wb_prov_bundle_node(id=id,node_type="selection",
          label=part$name,status=part$origin,entity_id=part$revision)
        ei <- ei+1L
        edges[[ei]] <- .wb_prov_bundle_edge(from=id,to=to,
          edge_type=if (startsWith(to,"run:")) "CONSUMES" else "REVISION_OF",
          label=selection$binding,binding=selection$binding,run_id=runs$run_id[[i]])
        for (artifact in part$artifacts) {
          ei <- ei+1L
          edges[[ei]] <- .wb_prov_bundle_edge(from=paste0("artifact:",artifact),
            to=id,edge_type="DERIVED_FROM",label="selection source",artifact_id=artifact)
        }
        to <- id
      }
    }

    # A retained invocation input may be reused from another snapshot. Its
    # existing sealed input reference is the dependency; do not fabricate a
    # producer-output row or violate same-snapshot prov_run_edges constraints.
    refs <- .wb_dag_collect_refs(recorded)
    refs <- refs[refs$ref_type == "native_intake",,drop=FALSE]
    if (!nrow(refs)) next
    for (j in seq_len(nrow(refs))) {
      parent <- as.character(refs$run_id[[j]]);child<-as.character(runs$run_id[[i]])
      if (identical(parent,child)) next
      if (!parent %in% runs$run_id) {
        source <- DBI::dbGetQuery(con,
          "SELECT snapshot_id,op_name,created_at FROM prov_runs WHERE run_id=? ORDER BY rowid LIMIT 1;",
          params=list(parent))
        ni <- ni+1L
        nodes[[ni]] <- .wb_prov_bundle_node(id=paste0("run:",parent),node_type="run",
          label=if(nrow(source))source$op_name[[1]] else parent,run_id=parent,
          snapshot_id=if(nrow(source))source$snapshot_id[[1]] else NA_character_,
          status=if(nrow(source))"persisted" else "unavailable_input_scope")
      }
      ei<-ei+1L
      edges[[ei]] <- .wb_prov_bundle_edge(from=paste0("run:",parent),to=paste0("run:",child),
        edge_type="input_scope_ref",label=refs$output[[j]],run_id=child,
        snapshot_id=runs$snapshot_id[[i]])
    }
  }

  nodes_df <- .wb_prov_bundle_bind(nodes, .wb_prov_bundle_empty_nodes)
  edges_df <- .wb_prov_bundle_bind(edges, .wb_prov_bundle_empty_edges)

  if (.wb_table_exists(con, "prov_run_entity_bindings")) {
    bindings <- DBI::dbGetQuery(con, "SELECT * FROM prov_run_entity_bindings;")
    if (has_sid_filter && nrow(bindings)) bindings <- bindings[as.character(bindings$snapshot_id) %in% sid_filter, , drop = FALSE]
    projected <- .wb_prov_historical_binding_projection(bundle, bindings)
    if (nrow(bindings)) {
      batch <- .wb_prov_binding_batch(nodes_df, edges_df, bindings, projected)
      nodes_df <- batch$nodes
      edges_df <- batch$edges
    }
  }

  if (isTRUE(include_registry_mutations)) {
    replayed <- .wb_prov_bundle_replayed_registry_mutations(bundle = bundle, snapshot_ids = sid_filter)
    if (nrow(replayed$nodes)) nodes_df <- unique(rbind(nodes_df, replayed$nodes))
    if (nrow(replayed$edges)) edges_df <- unique(rbind(edges_df, replayed$edges))
    reg <- .wb_prov_bundle_registry_mutations(
      bundle = bundle,
      artifact_ids = nodes_df$artifact_id[nodes_df$node_type == "artifact"]
    )
    if (nrow(reg$nodes)) nodes_df <- unique(rbind(nodes_df, reg$nodes))
    if (nrow(reg$edges)) edges_df <- unique(rbind(edges_df, reg$edges))
  }

  # Registration-only analysis capsules are first-class terminal provenance
  # entities. They are deliberately not represented as operation runs or
  # ordinary promoted artifacts.
  if (.wb_table_exists(con, "analysis_capsules")) {
    caps <- DBI::dbGetQuery(con, "SELECT capsule_id,name,purpose,registered_at,assurance_level,replay_status FROM analysis_capsules ORDER BY capsule_id;")
    cin <- DBI::dbGetQuery(con, "SELECT capsule_id,input_order,input_name,entity_kind,entity_id FROM analysis_capsule_inputs ORDER BY capsule_id,input_order;")
    cout <- DBI::dbGetQuery(con, "SELECT output_id,capsule_id,output_order,output_name,role FROM analysis_capsule_outputs ORDER BY capsule_id,output_order;")
    crel <- DBI::dbGetQuery(con, "SELECT capsule_id,relationship_order,relationship_type,related_capsule_id FROM analysis_capsule_relationships ORDER BY capsule_id,relationship_order;")
    cap_ids <- paste0("capsule:", caps$capsule_id, recycle0 = TRUE)
    input_ids <- paste0(cin$entity_kind, ":", cin$entity_id, recycle0 = TRUE)
    output_ids <- paste0("capsule_output:", cout$output_id, recycle0 = TRUE)
    missing <- which(!duplicated(input_ids) & !input_ids %in% c(nodes_df$id, cap_ids))
    related <- which(!is.na(crel$related_capsule_id) & nzchar(crel$related_capsule_id))
    nodes_df <- .wb_prov_append(nodes_df, c(
      lapply(seq_len(nrow(caps)), function(i) .wb_prov_bundle_node(
        id = cap_ids[i], node_type = "capsule", label = caps$name[i],
        title = paste0(caps$name[i], " / externally executed terminal evidence"),
        created_at = caps$registered_at[i], status = caps$assurance_level[i],
        lineage_status = paste0("replay_", caps$replay_status[i]),
        canonical = TRUE, superseded = FALSE)),
      lapply(missing, function(i) .wb_prov_bundle_node(
        id = input_ids[i], node_type = cin$entity_kind[i], label = cin$entity_id[i],
        title = paste(cin$entity_kind[i], cin$entity_id[i]), status = "accepted")),
      lapply(seq_len(nrow(cout)), function(i) .wb_prov_bundle_node(
        id = output_ids[i], node_type = "capsule_output", label = cout$output_name[i],
        title = paste0(cout$role[i], " / ", cout$output_name[i]),
        status = "content_registered", canonical = TRUE, superseded = FALSE))
    ))
    edges_df <- .wb_prov_append(edges_df, c(
      lapply(seq_len(nrow(cin)), function(i) .wb_prov_bundle_edge(
        from = input_ids[i], to = paste0("capsule:", cin$capsule_id[i]),
        edge_type = "CONSUMES", label = cin$input_name[i], binding = cin$input_name[i])),
      lapply(seq_len(nrow(cout)), function(i) .wb_prov_bundle_edge(
        from = paste0("capsule:", cout$capsule_id[i]), to = output_ids[i],
        edge_type = "PRODUCES", label = cout$output_name[i], binding = cout$output_name[i])),
      lapply(related, function(i) .wb_prov_bundle_edge(
        from = paste0("capsule:", crel$capsule_id[i]),
        to = paste0("capsule:", crel$related_capsule_id[i]),
        edge_type = toupper(crel$relationship_type[i]),
        label = "operator-declared; not engine-proven"))
    ))
  }

  lifecycle <- wb_entity_lifecycle(bundle, include_history = TRUE)
  if (nrow(lifecycle)) {
    # The first occurrence supplies the descriptor, the last supplies state.
    ids <- paste0(lifecycle$entity_kind, ":", lifecycle$entity_id)
    missing <- which(!duplicated(ids) & !ids %in% nodes_df$id)
    nodes_df <- .wb_prov_append(nodes_df, lapply(missing, function(i) {
      kind <- as.character(lifecycle$entity_kind[i])
      entity_id <- as.character(lifecycle$entity_id[i])
      .wb_prov_bundle_node(id = ids[i], node_type = kind, label = entity_id,
                           title = paste(kind, entity_id), created_at = lifecycle$created_at[i])
    }))
    last <- which(!duplicated(ids, fromLast = TRUE))
    idx <- match(nodes_df$id, ids[last])
    found <- which(!is.na(idx))
    state <- as.character(lifecycle$lifecycle_state[last[idx[found]]])
    nodes_df$status[found] <- state
    nodes_df$canonical[found] <- state %in% "current"
    nodes_df$superseded[found] <- state %in% "superseded"
  }
  supersessions <- wb_entity_supersessions(bundle)
  if (is.data.frame(supersessions) && nrow(supersessions)) {
    edges_df <- .wb_prov_append(edges_df, lapply(seq_len(nrow(supersessions)), function(i) {
      .wb_prov_bundle_edge(
        from = paste0(supersessions$successor_kind[i], ":", supersessions$successor_id[i]),
        to = paste0(supersessions$predecessor_kind[i], ":", supersessions$predecessor_id[i]),
        edge_type = "SUPERSEDES", label = as.character(supersessions$reason[i] %||% "supersedes")[1])
    }))
  }

  if (!isTRUE(include_superseded) && nrow(nodes_df) && nrow(lifecycle)) {
    removed_ids <- paste0(
      as.character(lifecycle$entity_kind[lifecycle$lifecycle_state != "current"]),
      ":",
      as.character(lifecycle$entity_id[lifecycle$lifecycle_state != "current"])
    )
    nodes_df <- nodes_df[!(as.character(nodes_df$id) %in% removed_ids), , drop = FALSE]
    if (length(removed_ids) && nrow(edges_df)) {
      edges_df <- edges_df[!(edges_df$from %in% removed_ids | edges_df$to %in% removed_ids), , drop = FALSE]
    }
  }

  nodes_df <- .wb_prov_canonicalize_nodes(nodes_df)
  edges_df <- .wb_prov_canonicalize_edges(edges_df)

  if (nrow(edges_df)) {
    node_ids <- as.character(nodes_df$id)
    keep <- as.character(edges_df$from) %in% node_ids & as.character(edges_df$to) %in% node_ids
    edges_df <- edges_df[keep, , drop = FALSE]
    edges_df <- edges_df[order(edges_df$from, edges_df$to, edges_df$edge_type,
                               edges_df$label, edges_df$binding, na.last = TRUE), , drop = FALSE]
    rownames(edges_df) <- NULL
  }
  if (nrow(nodes_df)) {
    nodes_df <- nodes_df[order(nodes_df$node_type, nodes_df$id), , drop = FALSE]
    rownames(nodes_df) <- NULL
  }

  graph <- list(
    nodes = nodes_df,
    edges = edges_df,
    schema = "scworkbench.provenance.bundle_dag.v2",
    filters = list(
      snapshot_id = sid_filter,
      run_id = run_id %||% NULL,
      artifact_id = artifact_id %||% NULL,
      direction = direction,
      max_depth = max_depth %||% NULL,
      include_snapshots = isTRUE(include_snapshots),
      include_registry_mutations = isTRUE(include_registry_mutations),
      include_superseded = isTRUE(include_superseded)
    )
  )

  starts <- character(0)
  if (!is.null(run_id)) {
    starts <- c(starts, paste0("run:", unique(as.character(run_id))))
  }
  if (!is.null(artifact_id)) {
    starts <- c(starts, paste0("artifact:", unique(as.character(artifact_id))))
  }
  starts <- starts[nzchar(starts)]
  if (length(starts)) {
    sub <- .wb_prov_bundle_subgraph(graph, start_ids = starts, direction = direction, max_depth = max_depth)
    graph$nodes <- sub$nodes
    graph$edges <- sub$edges
  }

  graph
}

#' Get Composed Provenance Lineage Around One Artifact
#'
#' Convenience wrapper over [wb_prov_bundle_dag()] for artifact-centered
#' upstream, downstream, or bidirectional lineage views.
#'
#' @param bundle Open `scworkbench_bundle`.
#' @param artifact_id Artifact ID to center.
#' @param direction `"upstream"`, `"downstream"`, or `"both"`.
#' @param max_depth Optional maximum graph distance.
#' @param ... Additional arguments passed to [wb_prov_bundle_dag()].
#'
#' @return A composed provenance graph list with `nodes` and `edges`.
#' @export
wb_prov_artifact_lineage <- function(bundle,
                                     artifact_id,
                                     direction = c("both", "upstream", "downstream"),
                                     max_depth = NULL,
                                     ...) {
  direction <- match.arg(direction)
  wb_prov_bundle_dag(
    bundle = bundle,
    artifact_id = artifact_id,
    direction = direction,
    max_depth = max_depth,
    ...
  )
}
