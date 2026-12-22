test_external_capture_contract <- function() {
  root <- tempfile()
  on.exit(unlink(root, recursive = TRUE))
  bundle <- wb_init_bundle(root)
  on.exit(wb_close_bundle(bundle), add = TRUE, after = FALSE)
  x <- matrix(seq_len(12), 6L, dimnames = list(paste0("id", 1:6), c("A", "B")))
  capture <- list(coords = x)
  base <- function(view) list(set_name = "core", cell_ids = rownames(view$coords),
    spaces = list(basis = view$coords))
  z <- wb_external_import(bundle, capture, "fixture", base)
  ref <- z$source_ref
  stopifnot(!length(z$candidates), z$adopted == 0L, ref$scope == "in_memory",
    !length(wb_external_plan(bundle, ref, capture)),
    !length(wb_external_receipts(bundle)), nrow(wb_prov_source_inputs(bundle)) == 1L)
  reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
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
