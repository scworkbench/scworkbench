source(if (dir.exists("tests/fixtures")) "tests/fixtures/current_graph_support.R" else
  "fixtures/current_graph_support.R", local = TRUE)

# Keep stable inventory names while exercising current declarations and grants.
.graph_manifest <- function() jsonlite::read_json(
  "tests/fixtures/ordinary-open-graph/inst/scworkbench/operation-pack.json")

test_graph_abi4_closed_admission_contract <- function() {
  manifest <- .graph_manifest()
  stopifnot(identical(.wb_pack_normalize(manifest), manifest))
  # Registration rereads the declaration after loading the entry point. Even a
  # same-size source change must not reuse the previous validation.
  file <- tempfile(fileext = ".json")
  on.exit(unlink(file), add = TRUE)
  file.copy("tests/fixtures/ordinary-open-graph/inst/scworkbench/operation-pack.json", file)
  pkg <- manifest$package$name
  desc <- list(Version = manifest$package$version)
  read <- scworkbench:::.wb_pack_declaration
  declaration <- read(file, pkg, desc)
  stopifnot(identical(read(file, pkg, desc, declaration), declaration))
  wrong <- list(Version = "0.0.2")
  stopifnot(inherits(tryCatch(read(file, pkg, wrong, declaration), error = identity),
                     "wb_operation_pack_error"))
  changed <- sub("Fixed", "fixed", declaration$text, fixed = TRUE)
  stopifnot(!identical(changed, declaration$text))
  writeBin(charToRaw(changed), file)
  fresh <- read(file, pkg, desc, declaration)
  stopifnot(!identical(fresh$manifest, declaration$manifest),
            identical(fresh, read(file, pkg, desc)))
  writeBin(charToRaw(sub("ordinaryopenfixture", "ordinaryopenfixturx", changed, fixed = TRUE)), file)
  stopifnot(inherits(tryCatch(read(file, pkg, desc, fresh), error = identity),
                     "wb_operation_pack_error"))
  legacy <- manifest
  legacy$operations[[1L]]$outputs[[1L]]$resource_budgets$max_incidences <- "64"
  for (attack in c("legacy", "unknown", "budget", "duplicate")) {
    bad <- manifest
    if (attack == "legacy") bad <- legacy
    if (attack == "unknown") bad$pack_abi_version <- "4"
    if (attack == "budget") bad$operations[[1L]]$outputs[[1L]]$resource_budgets$extra <- "1"
    if (attack == "duplicate") bad$operations <- c(bad$operations, bad$operations[1L])
    stopifnot(inherits(tryCatch(.wb_pack_normalize(bad), error = identity), "wb_operation_pack_error"))
  }
  TRUE
}

test_graph_abi4_axis_source_declaration_contract <- function() {
  normalize <- .wb_pack_normalize
  before <- wb_list_ops()
  good <- normalize(.graph_manifest())
  bound <- which(vapply(good$operations, function(op) op$name == "graph_and_cell_metadata", logical(1)))
  stopifnot(length(bound) == 1L,
    good$operations[[bound]]$outputs[[1L]]$axis_sources[[1L]]$selection_mode == "retained_input_axis")
  for (attack in c("missing_source", "foreign_input", "wrong_kind", "duplicate_source",
      "unexpected_selector", "foreign_axis", "omitted_sources")) {
    bad <- good
    output <- bad$operations[[bound]]$outputs[[1L]]
    source <- output$axis_sources[[1L]]
    if (attack == "missing_source") output$axis_sources <- list()
    if (attack == "foreign_input") source$input_name <- "absent"
    if (attack == "wrong_kind") source$input_name <- "source"
    if (attack == "unexpected_selector") source$source_binding_selector <- list(kind = "fixed_binding_id_v1", binding_id = "other")
    if (attack == "foreign_axis") source$axis_kind <- "feature"
    if (!attack %in% c("missing_source", "omitted_sources")) output$axis_sources <- list(source)
    if (attack == "duplicate_source") output$axis_sources <- list(source, source)
    if (attack == "omitted_sources") output$axis_sources <- NULL
    bad$operations[[bound]]$outputs[[1L]] <- output
    rejected <- tryCatch(normalize(bad), error = identity)
    if (!inherits(rejected, "error")) stop(paste("Axis declaration attack accepted:", attack))
    stopifnot(identical(before, wb_list_ops()))
  }
  TRUE
}

test_graph_abi4_core_issued_request_contract <- function() {
  .pg_fixture(function(x) {
    b <- wb_session_view(x$session)
    path <- .wb_pack_call_path(b, x$run$run_id)
    checked <- .wb_operation_pack_record_validate(path)
    output <- checked$ledger$outputs[[1L]]
    grant <- output$graph_policy
    stopifnot(isTRUE(checked$ok), identical(grant$output_name, "result"),
      identical(grant$grant_identity, output$graph$grant_identity),
      identical(output$graph$content_identity, x$stage$seal$content_identity))
    for (attack in c("grant", "completion", "name", "count", "identity")) {
      bad <- output
      if (attack == "grant") bad$graph_policy$grant_identity$sha256 <- strrep("0", 64L)
      if (attack == "completion") bad$graph$complete <- FALSE
      if (attack == "name") bad$graph$output_name <- "foreign"
      if (attack == "count") bad$graph$component_counts$nodes <- "3"
      if (attack == "identity") bad$graph$sealed_output_identity$scheme <- "unknown"
      error <- tryCatch(.wb_pack_graph_record_value(path, bad), error = identity)
      stopifnot(inherits(error, "wb_graph_error"))
    }
  })
}
