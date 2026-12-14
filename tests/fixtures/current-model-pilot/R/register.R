register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(system.file("scworkbench",
    "operation-pack.json", package = "scwbGraphPilot"), list(
    `graphpilot::fit_numeric_model` = .fit_numeric_model,
    `graphpilot::transform_numeric_model` = .transform_numeric_model,
    `graphpilot::inspect_numeric_model` = .inspect_numeric_model))
}
