test_stage_ownership_contract <- function() {
  fx <- new.env(parent = environment())
  sys.source("tests/test_computed_matrix_publication_contract.R", fx)
  cleanup <- fx$.computed_pack()
  on.exit(cleanup(), add = TRUE)
  f <- fx$.computed_fixture()
  b <- f$bundle
  root <- tempfile("ownership-")
  dir.create(root)
  on.exit({ fx$.computed_close(f); unlink(root, recursive = TRUE) }, add = TRUE)

  first <- fx$.computed_run(b)
  wb_session_promote_current(b, first$session, outputs = "summary")
  wb_session_discard(first$session)
  s <- wb_session_create(b, root, "snapshot")
  stage <- s$staging_bundle
  fx$.computed_error(wb_open_bundle(stage$dir), "wb_session_open")
  loc <- .wb_pack_call_location(stage, first$run$run_id)
  stopifnot(identical(loc$scope, "committed"), identical(loc$root, b$dir), !file.exists(file.path(stage$dir, loc$relative)),
    !length(.wb_transition_records(stage, "owned")),
    identical(as.matrix(wb_slice(stage, "computed")), f$x * .25 - .5))
  fx$.computed_error(.wb_transition_owner(stage, loc$relative, "write"), "read-only")
  fx$.computed_error(.wb_pack_call_location(stage, first$run$run_id, "owned"))
  fx$.computed_error(.wb_transition_owner(stage, paste0(loc$relative, "/../../manifest.json")))
  fx$.computed_error(.wb_stage_require_new_transition(stage, loc$transition_id, "unused"), "shadow")
  fx$.computed_error(.wb_stage_require_new_transition(stage, "transition_new", first$run$run_id), "shadow")
  # Inject damage after the first lazy read. Only this disposable fixture is changed.
  fragment <- wb_matrix_fragments(stage, "computed")$path[[1L]]
  leaf <- file.path(b$dir, fragment, "val")
  bytes <- readBin(leaf, "raw", file.size(leaf))
  cat("bad", file=leaf, append=TRUE)
  fx$.computed_error(.wb_read_path(stage, fragment, "directory"), "differs from its seal")
  writeBin(bytes, leaf)
  stopifnot(identical(as.matrix(wb_slice(stage, "computed")), f$x * .25 - .5))
  child <- fx$.computed_run(b, "child", s, matrix = "computed", layer = "child_scores")
  stopifnot(identical(names(.wb_transition_records(stage, "owned")), child$run$run_id))
  wb_close_bundle(stage)
  reopened <- wb_session_open(s$durable$workspace)
  stopifnot(identical(.wb_pack_call_location(reopened$staging_bundle, first$run$run_id), loc))
  wb_close_bundle(reopened$staging_bundle)
  foreign <- file.path(b$dir, loc$relative, "invocation.json")
  seal <- .wb_prov_sha256_file(foreign)
  original <- readBin(foreign, "raw", file.size(foreign))
  cat("\n", file = foreign, append = TRUE)
  fx$.computed_error(wb_session_open(s$durable$workspace), "STAGE_SOURCE_CHANGED")
  writeBin(original, foreign)
  dir.create(file.path(stage$dir, loc$relative), recursive = TRUE)
  fx$.computed_error(wb_session_open(s$durable$workspace), "shadows inherited")
  stopifnot(identical(.wb_prov_sha256_file(foreign), seal))
  cat("bad", file = file.path(s$durable$workspace, "source-index.rds"), append = TRUE)
  fx$.computed_error(wb_session_open(s$durable$workspace), "index seal mismatch")
  TRUE
}
