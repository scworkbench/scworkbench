args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 5L) stop("usage: profile_process.R MODE LIB CORE_LIB PROFILE_SOURCE RECEIPT")
mode <- args[[1L]]
library <- normalizePath(args[[2L]], winslash = "/", mustWork = TRUE)
core_library <- normalizePath(args[[3L]], winslash = "/", mustWork = TRUE)
.libPaths(c(library, core_library, .libPaths()))
base::library(scworkbench, lib.loc = core_library)
installed_profile <- system.file("distribution", "activate.R",
  package = "scworkbench", lib.loc = core_library, mustWork = TRUE)
stopifnot(identical(digest::digest(installed_profile, algo = "sha256", file = TRUE),
  digest::digest(args[[4L]], algo = "sha256", file = TRUE)))
sys.source(installed_profile, envir = .GlobalEnv)

expect_error_code <- function(expr, code) {
  error <- tryCatch({ force(expr); NULL }, error = identity)
  if (is.null(error) || !grepl(paste0("DISTRIBUTION_", code),
      conditionMessage(error), fixed = TRUE)) {
    stop("expected profile error ", code, "; observed: ",
      if (is.null(error)) "success" else conditionMessage(error))
  }
  invisible(TRUE)
}

core <- c("feature_set_import", "feature_set_namespace_transfer",
          "cell_set_derive", "metadata_cell_vector", "slingshot_adopt")
stopifnot(setequal(wb_list_ops(), core), nrow(wb_operation_packs()) == 0L)

receipt_path <- args[[5L]]

if (identical(mode, "core_only")) {
  stopifnot(setequal(wb_list_ops(), core), nrow(wb_operation_packs()) == 0L)
  cat("PASS core_only: clean five-operation catalog and no ambient activation\n")
} else if (startsWith(mode, "pack:")) {
  package <- sub("^pack:", "", mode)
  pinned <- Filter(function(x) identical(x$package, package), .scwb_profile_read_lock()$packs)
  stopifnot(length(pinned) == 1L)
  manifest <- system.file("scworkbench", "operation-pack.json", package = package,
    lib.loc = library, mustWork = TRUE)
  record <- wb_operation_pack_validate(package, lib.loc = library)
  stopifnot(nrow(wb_operation_packs()) == 0L)
  .scwb_profile_check_identity(record$identity, pinned[[1L]])
  activated <- wb_operation_pack_activate(manifest, lib.loc = library)
  .scwb_profile_check_identity(activated$identity, pinned[[1L]])
  stopifnot(nrow(wb_operation_packs()) == 1L,
    length(wb_list_ops()) == 5L + as.integer(pinned[[1L]]$operation_count))
  operation <- names(record$identity$operation_definition_sha256)[[1L]]
  interface <- wb_op_interface(operation)
  stopifnot(identical(interface$source_pack$pack_sha256, activated$identity$pack_sha256))
  cat("PASS pack:", package, " operations=", pinned[[1L]]$operation_count,
      " pack_sha256=", activated$identity$pack_sha256, "\n", sep = "")
} else if (identical(mode, "missing_pack")) {
  absent_library <- tempfile("profile-absent-pack-library-")
  dir.create(absent_library)
  expect_error_code(scwb_distribution_activate(receipt_path,
    lib.loc = absent_library), "MISSING_PACK")
  stopifnot(nrow(wb_operation_packs()) == 0L)
  cat("PASS missing_pack: activation rejected before catalog registration\n")
} else if (mode %in% c("profile", "profile_catalog")) {
  lock <- .scwb_profile_read_lock()
  receipt <- .scwb_profile_read_receipt(receipt_path)
  change_digest <- function(value) paste0(
    if (startsWith(value, "0")) "1" else "0", substring(value, 2L))
  for (bad_count in list(0, 1.5, NA_real_, Inf, TRUE, "65")) {
    bad_lock <- lock; bad_lock$packed_operation_count <- bad_count
    expect_error_code(.scwb_distribution_activate_locked(bad_lock, receipt,
      lib.loc = library), "LOCK_INVALID")
    bad_lock <- lock; bad_lock$packs[[1L]]$operation_count <- bad_count
    expect_error_code(.scwb_distribution_activate_locked(bad_lock, receipt,
      lib.loc = library), "LOCK_INVALID")
  }
  wrong_total <- lock; wrong_total$packed_operation_count <- lock$packed_operation_count + 1L
  expect_error_code(.scwb_distribution_activate_locked(wrong_total, receipt,
    lib.loc = library), "LOCK_INVALID")
  expect_error_code(scwb_distribution_activate(tempfile(),lib.loc=library), "RECEIPT_REQUIRED")
  wrong_tree <- receipt; wrong_tree$core_installed_tree_sha256 <- strrep("0",64L)
  expect_error_code(.scwb_distribution_activate_locked(lock,wrong_tree,lib.loc=library),"RECEIPT_MISMATCH")
  wrong_python <- receipt; wrong_python$latent_python_entry <- paste0(receipt$latent_python_entry,"-wrong")
  expect_error_code(.scwb_distribution_activate_locked(lock,wrong_python,lib.loc=library),"RECEIPT_MISMATCH")
  wrong_source <- receipt; wrong_source$packs[[1L]]$source_commit <- strrep("0",40L)
  expect_error_code(.scwb_distribution_activate_locked(lock,wrong_source,lib.loc=library),"RECEIPT_MISMATCH")
  wrong_pybench <- lock
  wrong_pybench$pybench_source_commit <- strrep("0", 40L)
  expect_error_code(.scwb_distribution_activate_locked(wrong_pybench, receipt,
    lib.loc = library), "LOCK_INVALID")
  stale_receipt <- receipt
  stale_receipt$pybench_source_commit <- strrep("0", 40L)
  expect_error_code(.scwb_distribution_activate_locked(lock, stale_receipt,
    lib.loc = library), "RECEIPT_MISMATCH")
  wrong <- lock
  wrong$packs[[1L]]$manifest_sha256 <- change_digest(
    wrong$packs[[1L]]$manifest_sha256)
  expect_error_code(.scwb_distribution_activate_locked(wrong, receipt,
    lib.loc = library), "RECEIPT_MISMATCH")
  wrong_receipt <- receipt
  wrong_receipt$packs[[1L]]$pack_sha256 <- change_digest(
    wrong_receipt$packs[[1L]]$pack_sha256)
  expect_error_code(.scwb_distribution_activate_locked(lock,
    wrong_receipt, lib.loc = library), "WRONG_PIN")
  stopifnot(nrow(wb_operation_packs()) == 0L)

  if (length(lock$packs) > 1L) {
  colliding <- lock
  colliding$packs[[2L]]$namespace <- colliding$packs[[1L]]$namespace
  expect_error_code(.scwb_distribution_activate_locked(colliding, receipt,
    lib.loc = library), "LOCK_COLLISION")
  stopifnot(nrow(wb_operation_packs()) == 0L)

  }
  previous <- getOption("scworkbench.operation_pack_v2_test_hook", NULL)
  options(scworkbench.operation_pack_v2_test_hook = function(event, namespace = NULL, ...) {
    if (identical(event, "catalog_before_commit") &&
        identical(namespace, lock$packs[[length(lock$packs)]]$namespace)) stop("injected profile activation fault")
  })
  expect_error_code(.scwb_distribution_activate_locked(lock, receipt,
    lib.loc = library),
    "ACTIVATION_FAILED")
  options(scworkbench.operation_pack_v2_test_hook = previous)
  stopifnot(nrow(wb_operation_packs()) == 0L, setequal(wb_list_ops(), core))

  result <- scwb_distribution_activate(receipt_path, lib.loc = library)
  stopifnot(nrow(result$packs) == length(.scwb_profile_read_lock()$packs), length(result$operations) == length(lock$core_operations) + lock$packed_operation_count,
    sum(result$packs$operation_count) == lock$packed_operation_count,
    all(!result$packs$used),
    setequal(names(table(result$packs$namespace)),
      vapply(lock$packs, `[[`, character(1), "namespace")))
  for (entry in lock$packs) {
    inspected <- wb_operation_pack_inspect(entry$namespace)
    .scwb_profile_check_identity(inspected$identity, entry)
    installation <- Filter(function(x) identical(x$package, entry$package), receipt$packs)[[1L]]
    .scwb_profile_check_identity(inspected$identity, installation)
    operation <- names(inspected$identity$operation_definition_sha256)[[1L]]
    stopifnot(identical(wb_op_interface(operation)$source_pack$pack_sha256,
      installation$pack_sha256))
  }
  repeated <- scwb_distribution_activate(receipt_path, lib.loc = library)
  stopifnot(identical(result$packs$pack_sha256, repeated$packs$pack_sha256),
    identical(result$distribution_sha256, repeated$distribution_sha256))
  dispatch <- identical(mode,"profile") && "scwbrna::cell_suffix_label" %in% result$operations
  if (dispatch) {
  bundle_dir <- tempfile("distribution-run-")
  bundle <- wb_init_bundle(bundle_dir)
  wb_define_cells(bundle, c("cell_1-A", "cell_2-B"))
  executed <- wb_session_run_op(wb_session_new(), bundle,
    "scwbrna::cell_suffix_label", inputs = list(cell_set = "all",
      min_cells = 1L, sep = "-", default_label = "other"))
  rna_receipt <- Filter(function(x) identical(x$package, "scwbRNA"),
    receipt$packs)[[1L]]
  stopifnot(identical(executed$run$operation_pack$pack_sha256,
    rna_receipt$pack_sha256),
    identical(executed$run$operation_pack$package$version, rna_receipt$version))
  wb_session_discard(executed$session)
  wb_close_bundle(bundle)
  unlink(bundle_dir, recursive = TRUE)
  }
  cat("PASS profile: wrong pin, receipt/tree/Python/count guards, lock collision, publication rollback,",
      length(result$operations), "ops, idempotence; scientific_dispatch=",dispatch,"\n")
} else if (identical(mode, "active_collision")) {
  fixture <- "scwbProfileCollision"
  manifest <- system.file("scworkbench", "operation-pack.json", package = fixture,
    lib.loc = library, mustWork = TRUE)
  wb_operation_pack_activate(manifest, lib.loc = library)
  before <- wb_operation_packs()
  expect_error_code(scwb_distribution_activate(receipt_path,
    lib.loc = library), "ACTIVE_COLLISION")
  after <- wb_operation_packs()
  stopifnot(identical(before, after))
  cat("PASS active_collision: unapproved pack remains, distribution unchanged\n")
} else stop("unknown profile mode: ", mode)
