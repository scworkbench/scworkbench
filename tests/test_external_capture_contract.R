test_external_capture_contract <- function() {
  root <- tempfile()
  on.exit(unlink(root, recursive = TRUE))
  bundle <- wb_init_bundle(root)
  on.exit(wb_close_bundle(bundle), add = TRUE, after = FALSE)
  x <- matrix(seq_len(12), 6L, dimnames = list(paste0("id", 1:6), c("A", "B")))
  capture <- list(coords = x, source_id = "forged", source_sha256 = strrep("0", 64L))
  base <- function(view) list(set_name = "core", cell_ids = rownames(view$coords),
    spaces = list(basis = view$coords),
    matrices = list(counts = t(view$coords)))
  z <- wb_external_import(bundle, capture, "fixture", base)
  ref <- z$source_ref
  stopifnot(!length(z$candidates), z$adopted == 0L, ref$scope == "in_memory",
    !length(wb_external_plan(bundle, ref, capture)),
    !length(wb_external_receipts(bundle)), nrow(wb_prov_source_inputs(bundle)) == 1L)
  # One physical matrix/space must have one authoritative producer. More
  # than one binding used to make native packs look for an operation seal.
  check_producers <- function(b, ref) {
    rows <- DBI::dbGetQuery(b$con, paste(
      "SELECT run_id, snapshot_id, entity_kind, entity_id FROM prov_run_entity_bindings",
      "WHERE entity_kind IN ('matrix','space') AND direction='output'",
      "AND relationship_type='MATERIALIZES' ORDER BY entity_kind"))
    stopifnot(identical(rows$entity_id, c("counts", "basis")),
              all(rows$run_id == ref$run_id), all(rows$snapshot_id == ref$snapshot_id))
    require_measurement <- getFromNamespace(".wb_require_matrix_measurement", "scworkbench")
    require_measurement(b, "counts", list(measurement = "counts"))
  }
  check_producers(bundle, ref)
  reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
  check_reader <- function(b, ref, input, sha) {
    resolve <- getFromNamespace(".wb_external_resolve", "scworkbench")
    bind <- getFromNamespace(".wb_external_bind", "scworkbench")
    pending <- getFromNamespace(".wb_external_pending", "scworkbench")
    cap <- resolve(b, ref, input)
    sid <- wb_session_new()$session_id
    on.exit(pending[[sid]] <- NULL)
    request <- list(params = list(dims = 1:2))
    operation <- list(qualified_name = "fixture::adopt",
      supported_external_state_adoptions = list(list(state_input = "prepared",
        primary_path = "model.bin", model_output = "model")))
    dispatch <- function() bind(request, operation, list(wb_prim_space("basis")), sid)
    binding <- list(source_id = cap$source_id, source_sha256 = cap$sha256,
      entries = list(model.bin = as.raw(1L)),
      selection = list(op = "fixture::adopt", space = "basis", dims = as.list(1:2),
        source_id = ref$source_id))
    pending[[sid]] <- modifyList(binding, list(source_id = "forged"))
    reject(dispatch())
    pending[[sid]] <- modifyList(binding, list(source_sha256 = NULL))
    reject(dispatch())
    pending[[sid]] <- binding
    grant <- dispatch()$supported_external_state_adoption_grants[[1L]]
    reject(dispatch())
    p <- grant$reader()
    stopifnot(identical(p$source_id, ref$source_id), identical(p$source_sha256, sha),
      identical(p$read_entry(p$primary_path), as.raw(1L)))
    grant$close()
    reject(grant$reader())
    reject(p$read_entry(p$primary_path))
  }
  sha <- digest::digest(serialize(capture, NULL, version = 3L), "sha256", serialize = FALSE)
  check_reader(bundle, ref, capture, sha)
  file <- tempfile()
  file_root <- tempfile()
  on.exit(unlink(c(file, file_root), recursive = TRUE), add = TRUE)
  fb <- wb_init_bundle(file_root)
  on.exit(wb_close_bundle(fb), add = TRUE, after = FALSE)
  saveRDS(capture, file, compress = FALSE, version = 3L)
  fref <- wb_external_import(fb, file, "fixture", base)$source_ref
  stopifnot(fref$scope == "external_file", identical(wb_source_sha256(file), sha))
  check_producers(fb, fref)
  check_reader(fb, fref, NULL, sha)
  # Equal bytes alone cannot authorize a different scope.
  reject(wb_external_plan(fb, fref, capture))
  reject(wb_external_plan(bundle, ref, file))
  reject(wb_external_plan(bundle, modifyList(ref, list(sha256 = capture$source_sha256)), capture))
  reject(wb_external_plan(bundle, modifyList(ref, list(source_id = fref$source_id)), capture))
  saveRDS(capture, file, compress = TRUE)
  reject(wb_external_plan(fb, fref))
  bad <- ref
  bad$snapshot_id <- "wrong"
  reject(wb_external_plan(bundle, bad, capture))
  reject(wb_external_adopt(bundle, ref, list(op = "foreign"), capture))
  capture$coords[1, 1] <- 22L
  reject(wb_external_plan(bundle, ref, capture))
  reject(wb_external_plan(bundle, ref))
  stopifnot(!length(wb_external_receipts(bundle)))
  invisible(TRUE)
}

test_external_fitted_evidence_contract <- function() {
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  build <- getFromNamespace(".wb_operation_pack_v3_model_tree_manifest", "scworkbench")
  check <- getFromNamespace(".wb_check_adopted_tree", "scworkbench")
  tree <- function() build(path, "example", "fit", "model.bin")
  reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
  model <- file.path(path, "model.bin")
  writeBin(charToRaw("model"), model)
  candidate <- tree()
  check(candidate, candidate)
  axis <- ".scworkbench/selected-axis-v1.json"
  sidecar <- file.path(path, axis)
  dir.create(dirname(sidecar))
  writeBin(charToRaw("axis"), sidecar)
  evidence <- list(relative_path = axis, sha256 = digest::digest(file = sidecar, algo = "sha256"))
  check(tree(), candidate, evidence)
  reject(check(candidate, candidate, evidence))
  reject(check(tree(), candidate))
  writeBin(charToRaw("xxxx"), sidecar)
  reject(check(tree(), candidate, evidence))
  writeBin(charToRaw("axis"), sidecar)
  writeBin(charToRaw("other"), model)
  reject(check(tree(), candidate, evidence))
  writeBin(charToRaw("model"), model)
  writeBin(charToRaw("extra"), file.path(path, "unexpected"))
  reject(check(tree(), candidate, evidence))
  invisible(TRUE)
}
