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
for (roles in list(list(), list("unknown_role"), list("path_scores", "path_scores"), "path_scores")) {
  selector$additional_roles <- roles
  stopifnot(!valid(selector, "vector_selection"))
}
for (kind in c("obs_table","feature_table")) {
  input <- list(name = "data", participation = "reference", kind = kind,
                column_parameters = list("value_column"))
  stopifnot(valid(input, "input"))
  input$column_parameters <- list()
  stopifnot(!valid(input, "input"))
}
cat("PASS selection role and table mapping schema\n")
