test_post_migration_documentation_contract <- function() {
  root <- normalizePath(Sys.getenv("SCWORKBENCH_SOURCE_ROOT", unset = "."),
                        winslash = "/", mustWork = TRUE)
  read_doc <- function(path) paste(readLines(file.path(root, path), warn = FALSE),
                                 collapse = "\n")
  overview <- read_doc("inst/onboarding/SYSTEM_OVERVIEW.md")
  profile <- jsonlite::read_json(file.path(root, "inst/distribution/manifest.json"))
  # Installed task guides teach the protocol. Scientific calls belong to packs.
  task_guides <- list.files(file.path(root, "inst/onboarding"), pattern = "[.]md$", full.names = TRUE)
  task_text <- unlist(lapply(task_guides, readLines, warn = FALSE))
  for (pack in profile$packs) {
    stopifnot(!any(grepl(paste0(tolower(pack$package), "::"), task_text, fixed = TRUE)),
              !any(grepl(paste0("$", tolower(pack$package), "$"), task_text, fixed = TRUE)))
    rows <- readLines(file.path(root, "inst/distribution/README.md"))
    row <- rows[startsWith(rows, paste0("| ", pack$package, " |"))]
    stopifnot(length(row) == 1L)
    fields <- trimws(strsplit(row, "|", fixed = TRUE)[[1L]])
    stopifnot(identical(as.integer(fields[[4L]]), as.integer(pack$operation_count)))
  }
  stopifnot(sum(vapply(profile$packs, function(pack) pack$operation_count,
                      numeric(1))) == profile$packed_operation_count)
  for (op in profile$core_operations) {
    stopifnot(grepl(paste0("`", op, "`"), overview, fixed = TRUE))
  }
  kinds <- c("matrix", "space", "space_2d", "cell_vector", "cell_vector_family",
             "relation_family", "feature_table", "obs_table", "model_ref",
             "path_2d_family", "space_path_family")
  for (path in c("inst/onboarding/SYSTEM_OVERVIEW.md", "README.md", "AGENTS.md")) {
    text <- read_doc(path)
    stopifnot(all(vapply(kinds, function(kind) {
      grepl(paste0("`", kind, "`"), text, fixed = TRUE)
    }, logical(1))))
  }
  manifest <- jsonlite::read_json(file.path(root, "inst/documentation_manifest.json"))
  paths <- vapply(manifest$entries, `[[`, character(1), "path")
  stopifnot("inst/onboarding/SYSTEM_OVERVIEW.md" %in% paths)
  sessions <- read_doc("docs/sessions_and_ops.md")
  stopifnot(grepl('op_name = "metadata_cell_vector"', sessions, fixed = TRUE),
            !grepl("cells_counts_by", sessions, fixed = TRUE))
  stopifnot(grepl("pybench-op-v4", read_doc("docs/python_bridge.md"), fixed = TRUE),
            grepl("operation_pack_sdk.md", read_doc("docs/getting_started.md"), fixed = TRUE),
            grepl("SYSTEM_OVERVIEW.md", read_doc("inst/onboarding/README.md"), fixed = TRUE))
  source(file.path(root, "inst/dev/audit_agent_documentation.R"), local = TRUE)
  audit <- scwb_audit_agent_documentation(root)
  project_label <- paste0("b", "dev")
  stopifnot(!any(grepl(project_label, audit$paths, ignore.case = TRUE)),
            !any(vapply(audit$paths, function(path) {
              grepl(project_label, read_doc(path), ignore.case = TRUE)
            }, logical(1))))
  # Coverage is defined by current author tasks, not a quota of prose/code.
  # Removing obsolete guides must not require padding the remaining examples.
  canonical <- c("README.md", "docs/getting_started.md",
    "docs/sessions_and_ops.md", "docs/promotion_and_provenance.md",
    "docs/source_ingestion.md", "docs/tabular_primitives.md",
    "docs/python_bridge.md", "inst/onboarding/SYSTEM_OVERVIEW.md",
    "inst/onboarding/AGENT_OPERATOR_GUIDE.md",
    "inst/sdk/operation-packs/GUIDE.md",
    "inst/sdk/operation-packs/FIRST_OPERATION.md",
    "inst/sdk/operation-packs/MATRIX_SELECTIONS.md",
    "inst/sdk/operation-packs/GRAPH_GUIDE.md",
    "inst/sdk/operation-packs/MODEL_COMPOSITION_GUIDE.md",
    "inst/distribution/README.md")
  code_guides <- c("docs/sessions_and_ops.md", "docs/source_ingestion.md",
    "docs/tabular_primitives.md", "inst/sdk/operation-packs/FIRST_OPERATION.md",
    "inst/distribution/README.md")
  examples <- c("inst/examples/public_getters_and_continuation.R",
    "inst/examples/public_session_lifecycles.R",
    "inst/sdk/operation-packs/scripts/tutorial.R")
  stopifnot(all(canonical %in% audit$paths),
    all(vapply(code_guides, function(path)
      grepl("(?m)^```[rR][[:space:]]*$", read_doc(path), perl = TRUE), logical(1))),
    all(file.exists(file.path(root, examples))),
    all(vapply(examples, function(path)
      length(parse(file.path(root, path))) > 0L, logical(1))),
    audit$r_blocks > 0L, audit$api_calls > 0L, nrow(audit$issues) == 0L)
  TRUE
}
