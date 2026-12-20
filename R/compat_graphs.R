# A directed graph may be legal with explicit projection parameters. Never
# silently discard it as an alternative to an undirected graph.
.wb_compat_graph <- function(bundle, session, ref, slot) {
  unknown <- function(reason) .wb_compat_result("unknown", reason)
  if (!identical(slot$graph_contract, "ordinary_undirected_auto_v1") ||
      !identical(slot$source_policy, "completed_staged_or_retained_v1") ||
      !identical(slot$binding_policy, "forbidden") ||
      !identical(slot$participation, "reference") ||
      length(setdiff(names(slot), c("name","kind","required","participation",
        "source_policy","binding_policy","graph_contract"))))
    return(unknown("Select the graph explicitly"))
  source <- .wb_compat_source(bundle, session, ref)
  if (is.null(source)) return(unknown("Unavailable graph source"))
  if (!identical(source$kind, "graph"))
    return(.wb_compat_result("incompatible", "Different primitive kind"))
  if (!is.null(source$run)) {
    stage <- attr(source$value, "graph_stage", exact = TRUE)
    guard <- .wb_operation_pack_v8_stage_guard(stage)
    if (is.null(guard)) return(unknown("Missing completed graph stage"))
    con <- stage$con
    id <- "staged"
    fields <- c("content_identity","binding_identity","descriptor_identity")
    if (!all(vapply(fields, function(k) identical(stage$seal[[k]], source$value[[k]]), logical(1))))
      return(unknown("Inconsistent graph seal"))
    counts <- c(list(header = "1"), stats::setNames(lapply(.wb_graph_components(),
      function(k) .wb_graph_count(con, id, k)), .wb_graph_components()))
    grant <- c(list(component_counts = counts, selected_binding_ids = list(),
      staged_source = list(run_id = ref$run_id, output = ref$output)), stage$seal[fields])
    .wb_pack_graph_source_current(session$staging_bundle, grant,
      list(stage = stage, guard = guard, operation = source$run$op_name))
  } else {
    con <- bundle$con
    id <- ref$artifact_id
    info <- wb_art_graph_info(bundle, id)
    if (!identical(info$source_authority$status, "verified"))
      return(unknown("Unverified graph source"))
    counts <- info$component_counts
  }
  if (!identical(counts$bindings, "0"))
    return(.wb_compat_result("incompatible", "Graph input forbids bindings"))
  mode <- DBI::dbGetQuery(con, "SELECT direction_mode FROM artifact_graph_meta WHERE artifact_id=?",
    params = list(id))$direction_mode
  if (!identical(mode, "undirected"))
    return(unknown("Select graph explicitly and check projection parameters"))
  other <- DBI::dbGetQuery(con, paste("SELECT 1 FROM artifact_graph_rows",
    "WHERE artifact_id=? AND component='edges' AND (json_extract(record_json,'$.kind') IS NOT 'ordinary'",
    "OR json_extract(record_json,'$.direction') IS NOT 'undirected') LIMIT 1"), params = list(id))
  if (nrow(other)) return(unknown("Expected homogeneous ordinary edges"))
  .wb_compat_result("compatible", "Verified ordinary undirected graph without bindings")
}
