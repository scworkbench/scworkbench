# Test optional role alternatives and reject malformed declarations before execution.
library(scworkbench)
schema <- jsonlite::read_json(system.file("protocol", "operation-contract.schema.json",
                                         package = "scworkbench", mustWork = TRUE))
validate <- getFromNamespace(".wb_json_schema_validate_2020", "scworkbench")
valid <- function(x, def) validate(x, list(`$ref` = paste0("#/$defs/",def),
  `$defs` = schema[["$defs"]]))$ok
selector <- list(role = "pseudotime", additional_roles = list("path_scores"),
                 value_kind = "continuous")
stopifnot(valid(selector, "vector_selection"))
for (roles in list(list(), list("invalid role"), list("path_scores", "path_scores"), "path_scores")) {
  selector$additional_roles <- roles
  stopifnot(!valid(selector, "vector_selection"))
}
for (role in c("clustering","pseudotime","lineage_weights","trajectory_membership",
               "trajectory_confidence","path_scores","trajectory_assignment_status",
               "trajectory_relative_rank","example.signal_strength","external_v2")) {
  stopifnot(valid(role, "vector_role"))
}
for (role in list("any", "", ".", "a.", ".x", "a..b", "A", "a b", "a\n", "1a", "*", 1L))
  stopifnot(!valid(role, "vector_role"))
selector <- list(role="example.signal_strength",additional_roles=list("other.amplitude"),
                 value_kind="continuous")
match_role <- getFromNamespace(".wb_vector_selection_match","scworkbench")
status <- function(role, type="continuous") match_role(selector,type,role)$status
stopifnot(valid(selector,"vector_selection"),
          status("example.signal_strength")=="compatible",
          status("other.amplitude")=="compatible",
          status("other.signal_strength")=="incompatible",
          status("example.signal_strength","categorical")=="incompatible",
          status(NULL)=="unknown")
for (kind in c("obs_table","feature_table")) {
  input <- list(name = "data", participation = "reference", kind = kind,
                column_parameters = list("value_column"))
  stopifnot(valid(input, "input"))
  input$column_parameters <- list()
  stopifnot(!valid(input, "input"))
}
cat("PASS selection role and table mapping schema\n")
