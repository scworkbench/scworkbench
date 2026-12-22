#!/usr/bin/env Rscript
# Declaration inventory generation, not another validator or schema.
`%||%` <- function(x, y) if (is.null(x)) y else x
schema <- jsonlite::read_json("inst/protocol/operation-contract.schema.json", simplifyVector = FALSE)
sdk <- "inst/sdk/operation-packs"
ports <- c(schema[["$defs"]]$input$oneOf, schema[["$defs"]]$output$oneOf)
kinds <- sort(unique(unlist(lapply(ports, function(port)
  port$properties$kind$const %||% port$properties$kind$enum), use.names = FALSE)))
scientific <- setdiff(kinds, c("cell_set_family_admission", "external_state_candidate"))
stopifnot(setequal(scientific, c("matrix", "space", "space_2d", "cell_vector",
  "cell_vector_family", "relation_family", "feature_table", "obs_table",
  "model_ref", "path_2d_family", "space_path_family", "graph")))
fields <- names(schema[["$defs"]]$operation$properties)
entry <- function(kind) list(id = kind, backends = list("R"), kinds = list(kind),
  declaration = "protocol/operation-contract.schema.json", callback = "function(readers, writers, params, context)",
  access = "Only named declared readers/writers and explicitly admitted source, selection and budget policies.",
  runtime = "Current R invocation; native retention uses existing kind getters/materializers and provenance owners.",
  limits = "Exact declared axes, role-specific bounds and required output closure; inventory grants no authority.",
  evidence = "Current scientific pack and generic primitive qualification; no historical ABI or native Python parity claim.")
write_json <- function(value, name) jsonlite::write_json(value, file.path(sdk, name),
  auto_unbox = TRUE, pretty = TRUE, null = "null", digits = 17)
write_json(list(contract = "scworkbench.operation_pack.current", capabilities = lapply(scientific, entry),
  declaration_fields = as.list(fields),
  registry_admission = "cell_set_family_admission and external_state_candidate denote authenticated capabilities outside the scientific primitive vocabulary."),
  "capabilities-current.json")
write_json(list(contract = "scworkbench.operation_pack.current", arguments = list(
  readers = "Named invocation-scoped typed accessors.", writers = "Named primitive writers or scoped stream/tree handles.",
  params = "Effective scientific parameters resolved by core.", context = "Logical selected/reference axes and admitted role metadata."),
  r_table_callbacks = list(
    input_kinds = list("obs_table", "feature_table"),
    reader = list(signature = "readers[[input_name]]()",
      returns = "A table primitive. Use wb_primitive_to_table(value, include_context = FALSE) to extract the data frame."),
    output_kinds = list("obs_table", "feature_table"),
    writer = list(signature = "writers$write_terminal_primitive(name, value, semantic_metadata = list())",
      name = "The exact output name in the operation manifest.",
      value = "A matching primitive from wb_prim_obs_table() or wb_prim_feature_table(). Call once per declared output; the runner return value does not publish it.")),
  lifecycle = "Declare, consume admitted reads, compute, emit complete scientific outputs, return; core publishes and records actual facts."),
  "callbacks.json")
write_json(list(contract = "scworkbench.operation_pack.current", kinds = as.list(scientific),
  declaration = "protocol/operation-contract.schema.json", operation_fields = as.list(fields),
  canonical_schema_is_the_only_declaration_authority = TRUE), "interface.json")
write_json(list(contract = "scworkbench.operation_pack.current", native_pack_backends = list("R"),
  native_python_pack_runtime = "unsupported; historical releases retain their own protocols",
  R_owned_scientific_python_processes = "supported where the scientific pack already implements and qualifies them"),
  "python_support.json")
writeLines(c("# Current operation-pack capabilities", "",
  "Generated from operation-contract.schema.json by inst/dev/generate_operation_pack_sdk_catalog.R.",
  "The catalogue describes the single current R contract; it supplies no access grants or scientific validation.", "",
  paste0("- `", scientific, "`"), "",
  "Registry snapshots and cell-set admission are capabilities, not additional primitive kinds.",
  "Axes, budgets, containment, source occurrences and mandatory siblings are admitted by the declared policies.",
  "R callbacks may invoke their qualified scientific Python processes; native Python pack activation is not supported."),
  file.path(sdk, "CAPABILITIES.md"))
