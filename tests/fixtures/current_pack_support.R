# Discovery creates one environment per file, but R loads one namespace per
# package. All consumers of a fixture must therefore use the same installation.
.current_pack_library <- function(directory, package) {
  root <- normalizePath(Sys.getenv("SCWORKBENCH_SOURCE_ROOT", unset = "."))
  lib <- file.path(tempdir(), "current-pack-fixtures")
  if (!dir.exists(lib)) dir.create(lib)
  if (!file.exists(file.path(lib, package, "Meta", "package.rds"))) {
    log <- tempfile(fileext = ".log")
    status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
      paste0("--library=", shQuote(lib)), shQuote(file.path(root, "tests", "fixtures", directory))),
      env = paste0("R_LIBS=", shQuote(paste(.libPaths(), collapse = .Platform$path.sep))),
      stdout = log, stderr = log)
    if (status != 0L) stop(paste(readLines(log), collapse = "\n"))
  }
  lib
}
