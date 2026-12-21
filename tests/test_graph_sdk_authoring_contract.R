test_graph_sdk_inventory_and_public_scaffold_contract <- function() {
  catalog <- wb_operation_pack_capabilities(backend = "R", kind = "graph")
  stopifnot(catalog$contract == "scworkbench.operation_pack.current",
    identical(vapply(catalog$capabilities, `[[`, "", "id"), "graph"),
    !length(wb_operation_pack_capabilities("Python", "graph")$capabilities))
  root <- tempfile("graph_sdk_scaffold_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  before <- wb_list_ops()
  project <- wb_operation_pack_scaffold(file.path(root, "Graph Pack"), "scwbGraphSdkProbe",
    "graphsdkprobe", "SDK Test Author", "author@example.org")
  stopifnot(identical(project$contract, catalog$contract), wb_operation_pack_check(project$path)$qualified,
    identical(before, wb_list_ops()))
  # The graph-only fixture replaces the entire scale_matrix scaffold.
  stopifnot(file.remove(file.path(project$path, "inst/examples/scale.R"),
                        file.path(project$path, "inst/scworkbench/examples.tsv"),
                        file.path(project$path, "inst/scworkbench/methods.json")))
  # Graph recipes extend the single R scaffold with declared graph callbacks.
  graph <- "tests/fixtures/ordinary-open-graph"
  manifest <- readLines(file.path(graph, "inst/scworkbench/operation-pack.json"))
  manifest <- gsub("ordinaryopenfixture", project$namespace,
    gsub("scwbOrdinaryOpenGraphFixture", project$package, manifest, fixed = TRUE), fixed = TRUE)
  version <- read.dcf(file.path(project$path, "DESCRIPTION"))[1L, "Version"]
  fixture_version <- read.dcf(file.path(graph, "DESCRIPTION"))[1L, "Version"]
  writeLines(sub(paste0('"version": "', fixture_version, '"'), paste0('"version": "', version, '"'),
    manifest, fixed = TRUE), project$manifest)
  code <- readLines(file.path(graph, "R/register.R"))
  code <- gsub("ordinaryopenfixture", project$namespace,
    gsub("scwbOrdinaryOpenGraphFixture", project$package, code, fixed = TRUE), fixed = TRUE)
  writeLines(code, file.path(project$path, "R/register.R"))
  text <- paste(code, collapse = "\n")
  check <- wb_operation_pack_check(project$path, level = "installed", trusted = TRUE, lib.loc = .libPaths())
  stopifnot(!grepl(":::|DBI::|SELECT |payload[.]rds|[.]wb_", text),
    grepl("write_graph", text, fixed = TRUE), grepl("wb_graph_binding_from_source", text, fixed = TRUE),
    check$qualified,
    identical(before, wb_list_ops()))
  old <- options(scworkbench.sdk_scaffold_publication_test_hook = function(stage, target) {
    dir.create(target); writeLines("COMPETITOR", file.path(target, "owned"))
  })
  on.exit(options(old), add = TRUE)
  target <- file.path(root, "competing_graph")
  failed <- tryCatch(wb_operation_pack_scaffold(target, "scwbGraphSdkProbe", "graphsdkprobe",
    "SDK Test Author", "author@example.org"), error = identity)
  options(old)
  stopifnot(inherits(failed, "error"), identical(readLines(file.path(target, "owned")), "COMPETITOR"),
    !any(grepl(".scwb-sdk-", list.files(root, all.files = TRUE), fixed = TRUE)))
  TRUE
}
