# Execute one trusted installed example in a fresh R process. Never run at pack load.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
package <- args[[1L]]
file <- args[[2L]]
index <- read.delim(system.file("scworkbench", "examples.tsv", package = package,
                               mustWork = TRUE), colClasses = "character")
expected <- index$operation[index$file == file]
stopifnot(length(expected) > 0L, grepl("^[A-Za-z0-9_-]+[.]R$", file))
path <- system.file("examples", file, package = package, mustWork = TRUE)
seen <- character()
example <- new.env(parent = globalenv())
# Observe successful calls through the SDK example convention, including helper functions.
example$wb_session_run_op <- function(session, bundle, op_name, ..., inputs = list(), notes = NULL) {
  z <- scworkbench::wb_session_run_op(session, bundle, op_name, ..., inputs = inputs, notes = notes)
  stopifnot(length(z$run$outputs) > 0L)
  seen <<- union(seen, op_name)
  message("EXECUTED ", op_name, " -> ", paste(names(z$run$outputs), collapse = ", "))
  z
}
sys.source(path, envir = example)
missing <- setdiff(expected, seen)
if (length(missing)) stop("Example did not run ", paste(missing, collapse = ", "))
for (id in expected) message("PASSED ", id)
