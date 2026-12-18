.sdk_project <- function(package = "scwbSdkTest", namespace = "sdktest")
  wb_operation_pack_scaffold(tempfile("SDK project "), package, namespace,
    "SDK Test Author", "sdk@example.org")

test_operation_pack_sdk_scaffold_safety <- function() {
  before <- wb_list_ops()
  root <- tempfile("SDK safety "); dir.create(root)
  project <- wb_operation_pack_scaffold(file.path(root, "Pack with spaces"),
    "scwbSdkSafe", "sdksafe", "SDK Author", "sdk@example.org")
  stopifnot(wb_operation_pack_check(project$path)$qualified,
    identical(before, wb_list_ops()))
  reject <- function(...) stopifnot(inherits(tryCatch(
    wb_operation_pack_scaffold(...), error = identity), "error"))
  existing <- readLines(file.path(project$path, "DESCRIPTION"))
  reject(project$path, "scwbSdkSafe", "sdksafe", "SDK Author", "sdk@example.org")
  reject(file.path(root, "..", "unsafe"), "scwbSdkSafe", "sdksafe", "SDK Author", "sdk@example.org")
  reject(file.path(root, "bad"), "../unsafe", "sdksafe", "SDK Author", "sdk@example.org")
  reject(file.path(root, "reserved"), "scwbSdkSafe", "core", "SDK Author", "sdk@example.org")
  stopifnot(identical(existing, readLines(file.path(project$path, "DESCRIPTION"))))
  old <- getOption("scworkbench.sdk_scaffold_test_hook")
  on.exit(options(scworkbench.sdk_scaffold_test_hook = old), add = TRUE)
  options(scworkbench.sdk_scaffold_test_hook = function(...) stop("generation fault"))
  reject(file.path(root, "failed"), "scwbSdkSafe", "sdksafe", "SDK Author", "sdk@example.org")
  stopifnot(!file.exists(file.path(root, "failed")),
    !any(grepl("scwb-sdk", list.files(root, all.files = TRUE))))
  options(scworkbench.sdk_scaffold_test_hook = old)
  old_publication <- getOption("scworkbench.sdk_scaffold_publication_test_hook")
  on.exit(options(scworkbench.sdk_scaffold_publication_test_hook = old_publication), add = TRUE)
  destination_identity <- function(path) {
    info <- fs::file_info(path, follow = FALSE)
    stopifnot(all(c("device_id", "inode") %in% names(info)))
    info[, c("type", "size", "permissions", "modification_time",
      "change_time", "device_id", "inode")]
  }
  for (kind in c("empty_directory", "nonempty_directory", "file", "symlink", "dangling_symlink")) {
    destination <- file.path(root, paste0("Publication race ", kind))
    observed <- NULL
    options(scworkbench.sdk_scaffold_publication_test_hook = function(stage, target) {
      stopifnot(identical(target, destination), file.exists(file.path(stage, "DESCRIPTION")))
      if (kind %in% c("empty_directory", "nonempty_directory")) {
        stopifnot(dir.create(target))
        if (kind == "nonempty_directory") writeLines("COMPETITOR", file.path(target, "owned"))
      } else if (kind == "file") writeLines("COMPETITOR", target)
      else stopifnot(file.symlink(if (kind == "symlink") root else
        file.path(root, "absent target"), target))
      observed <<- destination_identity(target)
    })
    failure <- tryCatch(wb_operation_pack_scaffold(destination, "scwbSdkSafe",
      "sdksafe", "SDK Author", "sdk@example.org"), error = identity)
    # The hook creates the competitor only. Production native publication is
    # actually invoked and must reject EEXIST; no rename is mocked here.
    stopifnot(inherits(failure, "error"), grepl("renameat2.*File exists", conditionMessage(failure)),
      identical(observed, destination_identity(destination)),
      !any(grepl(".scwb-sdk-", list.files(root, all.files = TRUE), fixed = TRUE)))
    if (kind == "empty_directory") stopifnot(length(list.files(destination, all.files = TRUE, no.. = TRUE)) == 0L)
    if (kind == "nonempty_directory") stopifnot(identical(readLines(file.path(destination, "owned")), "COMPETITOR"))
    if (kind == "file") stopifnot(identical(readLines(destination), "COMPETITOR"))
    if (kind %in% c("symlink", "dangling_symlink")) stopifnot(nzchar(Sys.readlink(destination)))
    # The same competitors must also reject at initial admission.
    reject(destination, "scwbSdkSafe", "sdksafe", "SDK Author", "sdk@example.org")
    stopifnot(identical(observed, destination_identity(destination)))
  }
  TRUE
}

test_operation_pack_sdk_manifest_negatives <- function() {
  project <- .sdk_project()
  source <- readLines(project$manifest)
  manifest <- jsonlite::read_json(project$manifest)
  before <- wb_list_ops()
  mutations <- list(
    reserved = function(x) {x$namespace <- "core"; x},
    mismatch = function(x) {x$operations[[1]]$qualified_name <- "other::scale_matrix"; x},
    duplicate_output = function(x) {x$operations[[1]]$outputs[[2]] <- x$operations[[1]]$outputs[[1]]; x},
    invalid_params = function(x) {x$operations[[1]]$params_schema <- "not a schema object"; x},
    inconsistent_groups = function(x) {
      x$operations[[1]]$dimension_policies <- list(list(
        output = "matrix", policy = "authenticated_output_axes_v1",
        shape = "cell_key_cartesian",
        cell_axis = list(source = "effective_cells_v1", input = "matrix"),
        key_axis = list(source = "declared_bounded_key_groups_v1",
          required_keys = list("all"), optional_groups = list(),
          selection_owner = "operation_pack_v1", group_order = "manifest_order_v1"),
        row_order = "key_major_then_cell_v1", missing_values = "canonical_null_allowed"))
      x
    },
    dangling_closure = function(x) {x$operations[[1]]$promotion_closure <- list(matrix=list("matrix","ghost")); x},
    wrong_kind = function(x) {x$operations[[1]]$inputs[[1]]$kind <- "unknown"; x})
  for (change in mutations) {
    jsonlite::write_json(change(manifest), project$manifest, auto_unbox = TRUE, null = "null")
    failure <- tryCatch(wb_operation_pack_manifest_validate(project$manifest), error = identity)
    stopifnot(inherits(failure, "error"), identical(before, wb_list_ops()))
  }
  duplicate <- sub('"namespace": "sdktest"',
    '"namespace": "sdktest", "namespace": "sdktest"', source, fixed=TRUE)
  stopifnot(!identical(duplicate, source))
  writeLines(duplicate, project$manifest)
  stopifnot(inherits(tryCatch(wb_operation_pack_manifest_validate(project$manifest), error=identity), "error"))
  writeLines(source, project$manifest)
  dcf <- read.dcf(file.path(project$path, "DESCRIPTION"))
  dcf[[1, "Authors@R"]] <- "{ stop('STATIC MUST NOT EXECUTE'); person('Bad', email='x@example.org',role='cre') }"
  write.dcf(dcf, file.path(project$path, "DESCRIPTION"))
  checked <- wb_operation_pack_check(project$path)
  stopifnot(!checked$qualified, grepl("literal person", checked$checks$static$reason),
    inherits(tryCatch(wb_operation_pack_check(project$path, "installed"), error = identity), "error"))
  TRUE
}

test_operation_pack_sdk_catalog_coverage <- function() {
  catalog <- wb_operation_pack_capabilities()
  stopifnot(identical(catalog$contract, "scworkbench.operation_pack.current"),
    length(catalog$capabilities)==12L,
    all(vapply(catalog$capabilities,function(x) identical(x$backends,list("R")),logical(1))),
    length(wb_operation_pack_capabilities(backend="Python")$capabilities)==0L)
  root <- system.file("sdk","operation-packs","templates","current-R",package="scworkbench")
  files <- list.files(root,recursive=TRUE,full.names=TRUE)
  text <- paste(unlist(lapply(files,readLines,warn=FALSE)),collapse="\n")
  stopifnot(length(files)>0L,!grepl(":::|DBI::|SELECT |payload[.]rds|[.]wb_",text))
  TRUE
}

test_operation_pack_sdk_case_accounting <- function() {
  report <- wb_operation_pack_sdk_cases(list(passes = function() TRUE,
    skips = function() wb_operation_pack_sdk_skip("fixture deliberately absent"),
    fails = function() stop("deliberate assertion")))
  stopifnot(!report$qualified, report$counts$discovered == 3L,
    report$counts$executed == 3L, report$counts$passed == 1L,
    report$counts$skipped == 1L, report$counts$failed == 1L,
    nzchar(report$cases[[2]]$reason), nzchar(report$cases[[3]]$reason))
  TRUE
}

.sdk_installed_library <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    lib <- tempfile("SDK clean core library "); dir.create(lib)
    log <- tempfile("sdk-core-install-", fileext = ".log")
    status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL",
      paste0("--library=", shQuote(lib)), shQuote(normalizePath("."))), stdout = log, stderr = log)
    if (status != 0L) stop(paste(readLines(log), collapse = "\n"))
    cached <<- lib
    lib
  }
})

test_operation_pack_sdk_installed_contract <- function() {
  lib <- .sdk_installed_library()
  log <- tempfile("sdk-installed-contract-", fileext = ".log")
  script <- tempfile(fileext = ".R")
  writeLines(c("library(scworkbench)",
    "p <- wb_operation_pack_scaffold(tempfile('SDK installed project '), 'scwbSdkAcceptance', 'sdkacceptance', 'SDK Author', 'sdk@example.org')",
    "r <- wb_operation_pack_check(p$path, 'contract', trusted=TRUE)",
    "for (path in r$logs) cat(readLines(path), sep='\\n')",
    "stopifnot(r$qualified, r$method_coverage$level == 'validated', r$tests$discovered == 1L, r$tests$passed == 1L, r$tests$skipped == 0L, r$tests$failed == 0L)"), script)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)),
    env = paste0("R_LIBS=", shQuote(paste(c(lib, .libPaths()), collapse = .Platform$path.sep))),
    stdout = log, stderr = log)
  cat(readLines(log), sep = "\n")
  stopifnot(status == 0L)
  TRUE
}

.sdk_run_tutorial <- function(filename, marker) {
  lib <- .sdk_installed_library()
  script <- file.path(lib, "scworkbench", "sdk", "operation-packs", "scripts", filename)
  log <- tempfile("sdk-installed-tutorial-", fileext = ".log")
  old <- setwd(tempdir()); on.exit(setwd(old), add = TRUE)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)),
    env = paste0("R_LIBS=", shQuote(paste(c(lib, .libPaths()), collapse = .Platform$path.sep))),
    stdout = log, stderr = log)
  cat(readLines(log), sep = "\n")
  stopifnot(status == 0L, marker %in% readLines(log))
  TRUE
}

test_operation_pack_sdk_documentation <- function() {
  project <- .sdk_project()
  path <- project$path
  manifest <- jsonlite::read_json(project$manifest)
  result <- wb_operation_pack_check(path)
  stopifnot(isTRUE(result$checks$documentation$passed))
  stopifnot(result$method_coverage$level == "documented",
            result$method_coverage$declared_checks == 1L,
            result$method_coverage$verified_checks == 0L)
  # Method notes are optional and use the same validated example index.
  method_file <- file.path(path, "inst", "scworkbench", "methods.json")
  id <- manifest$operations[[1L]]$qualified_name
  example <- list(purpose="Scale a matrix.", assumptions="Numeric values.",
    algorithm="Scalar multiplication.", definition="y = x * scale.",
    outputs="Scaled values.", computation="Chunked reads.",
    reproducibility="No random sampling.", compatibility="Scalar scaling.",
    limitations="No centering.", references="R Arithmetic help.",
    capabilities=list(transformation="scaling"))
  save_note <- function(record, key=id) {
    jsonlite::write_json(stats::setNames(list(record), key), method_file, auto_unbox=TRUE)
    wb_operation_pack_check(path)$qualified
  }
  evidence <- list(reference="R arithmetic", scope="Dense example", check="fixture",
                   result="Equal after scaling")
  stopifnot(save_note(c(example, list(validation=list(evidence)))),
    !save_note(c(example, list(validation=evidence))),
    !save_note(c(example, list(validation=list(evidence, evidence)))),
    !save_note(c(example, list(validation=list(evidence[-1L])))),
    !save_note(c(example, list(validation=list(c(evidence, tolerance="TODO"))))),
    isTRUE(save_note(example)))
  read_methods <- getFromNamespace(".wb_pack_methods", "scworkbench")
  note <- read_methods(file.path(path, "inst"), manifest)[[id]]
  stopifnot(identical(note$example, "scale.R"), identical(note$capabilities, example$capabilities))
  stopifnot(!save_note(example, "unknown::operation"),
    !save_note(example[-1L]), !save_note(utils::modifyList(example, list(definition="TODO"))),
    !save_note(utils::modifyList(example, list(capabilities=list(transformation=FALSE)))))
  writeLines('{"duplicate": 1, "duplicate": 2}', method_file)
  stopifnot(!wb_operation_pack_check(path)$qualified, save_note(example))
  check <- getFromNamespace(".wb_sdk_help_check", "scworkbench")
  for (placeholder in c("ABI v2 parameter chunk_size", "chunk size",
                        "Scaling chunk_size parameter.", "TODO")) {
    bad <- manifest
    bad$operations[[1]]$public_interface$parameters[[1]]$help <- placeholder
    stopifnot(inherits(try(check(path, bad), silent = TRUE), "try-error"))
  }
  file <- file.path(path, "inst", "examples", "scale.R")
  marker <- tempfile()
  writeLines(sprintf("file.create(%s)", deparse(marker)), file)
  stopifnot(check(path, manifest)$passed, !file.exists(marker))
  writeLines("broken(", file)
  stopifnot(inherits(try(check(path, manifest), silent = TRUE), "try-error"))
  TRUE
}

test_operation_pack_sdk_installed_tutorial <- function() {
  .sdk_run_tutorial("tutorial.R", "SDK_CURRENT_INSTALLED_TUTORIAL_OK")
}

test_operation_pack_sdk_installed_space_tutorial <- function() {
  .sdk_run_tutorial("space_tutorial.R", "SDK_INSTALLED_SPACE_ORDINARY_ROLE_AND_GETTER_OK")
}
