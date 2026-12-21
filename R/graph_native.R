# Named columns in component order. Binding source and identity descriptors
# contain metadata only; mappings are separate rows.
.wb_graph_columns <- list(
  header = c("schema","direction_mode"),
  nodes = "node_id",
  edges = c("direction","edge_id","kind"),
  incidences = c("edge_id","incidence_id","node_id","ordinal","role"),
  attribute_fields = c("field_ordinal","name","nullable","scope","type"),
  attribute_values = c("entity_ordinal","field_ordinal","scope","value"),
  bindings = c("axis_content_identity","axis_kind","axis_order_identity","binding_id",
    "binding_ordinal","source_ref","source_snapshot_identity"),
  binding_mappings = c("axis_id","binding_id","mapping_ordinal","node_id"))
.wb_graph_descriptors <- c("source_ref","source_snapshot_identity","axis_content_identity","axis_order_identity")

# Project the canonicalization input on demand. No row JSON is stored.
# Native joins and indexes never extract fields from the projection.
.wb_graph_column_ddl <- function() {
  fields <- .wb_graph_columns[.wb_graph_components()]
  all <- c(unique(unlist(fields)), "value_bool")
  types <- ifelse(all %in% c("ordinal","nullable","value_bool")," INTEGER"," TEXT")
  pair <- function(key) {
    value <- if (key %in% .wb_graph_descriptors) paste0("json(",key,")") else switch(key,
      # Preserve the frozen number grammar in the virtual projection. Plain
      # SQLite integers would force every ordinary edge through scalar parsing.
      # Use only decimal digits here so multi-digit ordinals never round.
      ordinal = paste0("json(CASE ordinal WHEN 0 THEN '0' WHEN 1 THEN '1e0' ELSE ",
        "rtrim(substr(ordinal,1,1)||'.'||rtrim(substr(ordinal,2),'0'),'.')",
        "||'e'||(length(ordinal)-1) END)"),
      nullable = "json(CASE nullable WHEN 1 THEN 'true' ELSE 'false' END)",
      value = "CASE WHEN value_bool IS NULL THEN value ELSE json(CASE value_bool WHEN 1 THEN 'true' ELSE 'false' END) END",
      key)
    paste0("'",key,"',",value)
  }
  expr <- vapply(names(fields), function(component) paste0(
      " WHEN '",component,"' THEN json_object(",
      paste(vapply(fields[[component]],pair,character(1)),collapse=","),")"),character(1))
  rules <- vapply(names(fields), function(component) {
    cols <- fields[[component]]
    if ("value" %in% cols) cols <- c(cols, "value_bool")
    paste0(" WHEN '",component,"' THEN ", paste(c(
      paste0(setdiff(cols,c("value","value_bool"))," IS NOT NULL"),
      paste0(setdiff(all,cols)," IS NULL")),collapse=" AND "))
  },character(1))
  paste0(paste0(all,types,collapse=","),",record_json TEXT GENERATED ALWAYS AS (CASE component",
    paste(expr,collapse="")," END) VIRTUAL,",
    "CHECK(ordinal IS NULL OR (typeof(ordinal)='integer' AND ordinal>=0)),",
    "CHECK(nullable IN (0,1)), CHECK(value_bool IN (0,1)), CHECK(value_bool IS NULL OR value IS NULL),",
    "CHECK(CASE component",paste(rules,collapse="")," ELSE 0 END)")
}

.wb_graph_native_rows <- function(component, rows) {
  fields <- .wb_graph_columns[[component]]
  columns <- lapply(fields, function(key) {
    if (key %in% .wb_graph_descriptors)
      return(vapply(rows, function(row) .wb_operation_pack_canonical_json(row[[key]]), character(1)))
    if (key == "value")
      return(vapply(rows,function(row) if(is.character(row$value)) row$value else NA_character_,character(1)))
    if (key == "nullable") return(as.integer(vapply(rows,`[[`,logical(1),key)))
    if (key == "ordinal") return(vapply(rows,`[[`,numeric(1),key))
    vapply(rows,`[[`,character(1),key)
  })
  names(columns) <- fields
  if (component == "attribute_values") {
    columns$value_bool <- vapply(rows,function(row) {
      x <- row$value
      .wb_graph_require(is.null(x) || is.character(x) || is.logical(x),
        "GRAPH_ATTRIBUTE_INVALID","Unsupported native attribute scalar")
      if (is.logical(x)) as.integer(x) else NA_integer_
    },integer(1))
  }
  as.data.frame(columns, stringsAsFactors=FALSE,check.names=FALSE)
}
