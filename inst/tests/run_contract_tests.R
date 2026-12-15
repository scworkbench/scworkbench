#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
option <- function(prefix) sub(prefix, "", grep(prefix, args, value = TRUE))
bundle <- option("^--bundle=")
files <- option("^--test-file=")
results <- option("^--results=")
list_only <- "--list" %in% args
unknown <- args[!grepl("^--(bundle=|test-file=|results=|list$)", args)]
if (length(unknown)) stop("Unknown argument(s): ", paste(unknown, collapse = ", "))
if (length(bundle) > 1L || length(results) > 1L || any(!nzchar(c(bundle, results))))
  stop("Specify at most one nonempty --bundle= and --results= path.")
if (list_only && length(results)) stop("--results requires execution.")
if (length(bundle)) bundle <- normalizePath(bundle, mustWork = TRUE)
if (length(results)) results <- file.path(normalizePath(dirname(results), mustWork = TRUE), basename(results))

script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])
repo <- normalizePath(file.path(dirname(script), "..", ".."), mustWork = TRUE)
setwd(repo)
source("inst/tests/contract_test_runner.R")
if (identical(Sys.getenv("SCWORKBENCH_CONTRACT_TRACEBACK"), "1")) {
  options(error = function() {
    traceback(2)
    q(status = 1)
  })
}
# Discover before compiling or generating data. Each file retains its own
# environment, with shared access to installed engine internals for unit tests.
engine <- new.env(parent = globalenv())
inventory <- contract_test_discover("tests", parent_env = engine,
  files = if (length(files)) files else NULL)
if ("scworkbench" %in% loadedNamespaces())
  stop("Contract discovery loaded scworkbench before the test library was prepared.")
cat("Discovered ", length(inventory$tests), " contract tests in ",
    length(inventory$files), " files.\n", sep = "")
if (list_only) {
  for (test in inventory$tests) cat(basename(test$file), test$name, test$signature$kind, "\n")
  quit(status = 0L)
}

# Children that reopen bundles must load exactly the same package as this
# process. A pkgload source directory has no installed Meta/package.rds.
lib <- tempfile("contract-library-")
dir.create(lib)
.libPaths(c(lib, .libPaths()))
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
           SCWORKBENCH_SOURCE_ROOT = repo)
install <- function(path) {
  status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
    "--no-multiarch", "-l", shQuote(lib), shQuote(path)))
  if (status != 0L) stop("Contract installation failed for ", path)
}
install(repo)
library(scworkbench, lib.loc = lib)
ns <- asNamespace("scworkbench")
stopifnot(identical(normalizePath(getNamespaceInfo(ns, "path")),
                    normalizePath(file.path(lib, "scworkbench"))))
for (name in c(ls(ns, pattern = "^\\.wb_", all.names = TRUE), "%||%"))
  engine[[name]] <- get(name, envir = ns, inherits = FALSE)

selected <- basename(inventory$files)
if ("test_completed_collection_authority_contract.R" %in% selected)
  install("tests/fixtures/output-provenance")
if ("test_current_model_workflow_contract.R" %in% selected)
  install("tests/fixtures/current-model-pilot")
if (any(selected %in% c("test_completed_producer_authority_contract.R",
    "test_direct_replay_receipt_contract.R", "test_replay_logical_space_contract.R",
    "test_ordinary_open_recovery_contract.R")))
  install("tests/fixtures/completed-producer")
if (any(selected %in% c("test_ordinary_open_recovery_contract.R",
    "test_engine_fresh_graph_handoff_contract.R",
    "test_graph_abi4_admission_contract.R",
    "test_graph_abi4_public_execution_contract.R",
    "test_graph_native_matrix_public_promotion_first_contract.R",
    "test_native_space_staged_contract.R",
    "test_graph_promotion_stream_contract.R",
    "test_graph_abi4_broker_publication_contract.R")))
  install("tests/fixtures/ordinary-open-graph")

if (!length(bundle) && any(vapply(inventory$tests, function(x) x$signature$uses_bundle, logical(1)))) {
  bundle <- tempfile("scworkbench_golden_")
  status <- system2(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "inst/golden_bundle/create_golden_bundle.R", shQuote(bundle)),
    env = "SCWORKBENCH_GOLDEN_INSTALLED=1")
  if (status != 0L) stop("Golden bundle generation failed.")
}
run <- contract_test_execute(inventory,
  baseline_bundle_dir = if (length(bundle)) bundle else NULL, reporter = TRUE)
if (length(results)) write.csv(run$results, results, row.names = FALSE)
contract_test_assert_success(run)
cat("scworkbench contract suite passed\n")
