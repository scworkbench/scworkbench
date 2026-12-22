test_model_metadata_contract <- function() {
  core <- function(name) getFromNamespace(name, "scworkbench")
  save <- core(".wb_model_meta_write")
  restore <- core(".wb_model_descriptors")
  validate <- core(".wb_model_meta_validate")
  reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  tree <- function() core(".wb_operation_pack_v3_model_tree_manifest")(
    root, "example", "fit", "model.bin")
  hash <- function() core(".wb_prov_path_identity")(root)$content_sha256
  model <- file.path(root, "model.bin")
  writeBin(charToRaw("fixture"), model)
  empty <- wb_prim_model_ref("out", "in", engine = "example")
  initial <- tree()
  initial_hash <- hash()
  stopifnot(!save(root, empty, NULL), identical(initial, tree()),
    identical(empty, restore(empty, root, initial, TRUE)))
  for (bad in list(1L, list(1L), list(x = NA), list(x = Inf), list(x = NaN),
      list(x = NULL), list(x = factor("a")), list(x = list(1L)), list(x = raw(4)),
      list(x = 1:3), list(x = matrix(1)), list(x = c(a = 1)), list(x = data.frame(a = 1)),
      list(x = new.env()), list(x = function() 1), list(x = 1, x = 2),
      list(cells = "id"), list(source_sha256 = "fake"), list(engine = "fake"),
      list(fitted_cell_ids = "id"), list(source_id = "fake"), list(model_obj = "fake"),
      list(x = strrep("x", 1025L)), structure(list(1), names = ""))) reject(validate(bad))

  value <- empty
  value$meta <- list(z = TRUE, a = FALSE, label = "M\u00f6del", n = 2L,
    fraction = pi, whole = 2, small = .Machine$double.xmin, zero = -0)
  stopifnot(save(root, value, NULL))
  first <- tree()
  first_hash <- hash()
  stopifnot(!identical(initial_hash, first_hash), !identical(initial, first),
    identical(value, restore(empty, root, first), num.eq = FALSE))
  reject(save(root, value, NULL))
  reject(restore(empty, root, first, TRUE))
  altered <- value
  altered$meta$n <- 2
  reject(restore(altered, root, first, TRUE))
  replay <- core(".wb_external_output_content")
  stopifnot(identical(replay(empty, initial_hash), initial_hash),
    !identical(replay(value, initial_hash), replay(altered, initial_hash)),
    !identical(replay(value, initial_hash), replay(empty, initial_hash)),
    !identical(replay(value, initial_hash), replay(value, first_hash)))
  sidecar <- file.path(root, core(".wb_model_meta_path"))
  writeBin(charToRaw("bad"), sidecar)
  reject(restore(empty, root, first))
  unlink(sidecar)
  reject(restore(empty, root, first))
  stopifnot(save(root, altered, NULL), !identical(hash(), first_hash),
    !identical(tree(), first), identical(readBin(model, "raw", 7), charToRaw("fixture")))
  unlink(sidecar)
  source <- list(sha256 = strrep("a", 64), source_id = "example")
  stopifnot(save(root, empty, source), identical(restore(empty, root, tree())$model_source_ref, source))
  invisible(TRUE)
}
