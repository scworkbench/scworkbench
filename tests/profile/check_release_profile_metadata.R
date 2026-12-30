test_release_metadata_profile_contract <- function() {
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  profile <- jsonlite::read_json(file.path(root, "inst/distribution/manifest.json"))
  # Exercise the actual activation gate with the checked-out release metadata.
  gate <- new.env(parent = globalenv())
  gate$system.file <- function(..., package, mustWork)
    file.path(root, "inst", ...)
  sys.source(file.path(root, "inst/distribution/activate.R"), envir = gate)
  preflight <- function(lock) tryCatch({
    gate$.scwb_profile_preflight(lock, list())
    "unexpected success"
  }, error = conditionMessage)
  # A valid pin reaches the subsequent receipt check, while a changed peer cannot.
  stopifnot(startsWith(preflight(profile), "DISTRIBUTION_RECEIPT_MISMATCH:"))
  changed <- profile
  changed$pybench_source_commit <- strrep("0", 40L)
  stopifnot(startsWith(preflight(changed), "DISTRIBUTION_LOCK_INVALID:"))
  matrix_script <- parse(file.path(root,"tests/profile/run_distribution_matrix.R"))
  expected_expr <- Filter(function(expr) is.call(expr) &&
    identical(expr[[1L]],as.name("<-")) && identical(expr[[2L]],as.name("expected")),
    as.list(matrix_script))
  stopifnot(length(expected_expr)==1L)
  expected <- eval(expected_expr[[1L]][[3L]],
    envir=list2env(list(profile_lock=profile),parent=globalenv()))
  pinned <- setNames(vapply(profile$packs,`[[`,character(1),"source_commit"),
    vapply(profile$packs,`[[`,character(1),"package"))
  stopifnot(identical(expected,pinned))
  scratch <- tempfile("scwb-release-profile-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
  files <- c("DESCRIPTION", "inst/release/composite_release.dcf",
    "inst/release/gate_policy.json", "inst/distribution/manifest.json",
    "inst/protocol/pybench-op-v2.schema.json",
    "containers/apptainer/fullstack_r_versions.lock.csv",
    "containers/apptainer/fullstack_python_requirements.lock",
    "containers/apptainer/scworkbench_fullstack.def")
  for (file in files) {
    target <- file.path(scratch, file)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    stopifnot(file.copy(file.path(root, file), target))
  }
  metadata <- file.path(scratch, "inst/release/composite_release.dcf")
  original <- readLines(metadata, warn = FALSE)
  validator <- file.path(root, "inst/ci/validate_release_metadata.R")
  validate <- function() suppressWarnings(system2("Rscript",
    c("--vanilla", shQuote(validator), shQuote(scratch)),
    stdout = FALSE, stderr = FALSE))
  stopifnot(identical(validate(), 0L))
  # A valid checksum alone cannot detect an obsolete core version.
  lock <- file.path(scratch, "containers/apptainer/fullstack_r_versions.lock.csv")
  bytes <- readLines(lock)
  stale <- bytes
  row <- grep('^"scworkbench",', bytes)
  stopifnot(length(row) == 1L)
  stale[row] <- sub(',"[^"]+"$', ',"0.0.0"', stale[row])
  writeLines(stale, lock)
  sha <- sub(" .*", "", system2("sha256sum", shQuote(lock), stdout = TRUE))
  writeLines(sub("^RVersionLockSHA256:.*", paste("RVersionLockSHA256:", sha), original), metadata)
  stopifnot(validate() != 0L)
  writeLines(bytes, lock)
  writeLines(original, metadata)
  stopifnot(validate() == 0L)
  replace_field <- function(field, value) {
    lines <- original
    index <- grep(paste0("^", field, ": "), lines)
    stopifnot(length(index) == 1L)
    lines[[index]] <- paste0(field, ": ", value)
    writeLines(lines, metadata)
    stopifnot(validate() != 0L)
  }
  replace_field("DistributionSHA256", strrep("0", 64L))
  replace_field("DistributionPackedOperationCount", "55")
  replace_field("PyBenchCommit", strrep("0", 40L))
  TRUE
}

stopifnot(test_release_metadata_profile_contract())
cat("release profile metadata contract: PASS\n")
