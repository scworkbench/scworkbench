test_stage_bound_payload_contract <- function() {
  fx <- new.env(parent = environment())
  sys.source("tests/test_computed_matrix_publication_contract.R", fx)
  f <- fx$.computed_fixture()
  b <- f$bundle
  root <- tempfile("bound-")
  dir.create(root)
  on.exit({ fx$.computed_close(f); unlink(root, recursive=TRUE) }, add=TRUE)
  wb_add_space(b, "attached", t(f$x), source="fixture")
  space <- wb_space(b, "attached")
  rel <- wb_matrix_fragments(b,"source")$path[[1L]]
  extra <- file.path("mat","unregistered")
  writeLines("not an input", file.path(b$dir,extra))
  s <- wb_session_create(b,root,"bound")
  stage <- s$staging_bundle
  owner <- .wb_read_owner(stage,rel)
  stopifnot(identical(owner$scope,"committed"), identical(owner$root,b$dir),
    !file.exists(file.path(stage$dir,rel)), !file.exists(file.path(stage$dir,extra)),
    identical(as.matrix(wb_slice(stage,"source")), f$x),
    identical(wb_space(stage,"attached"), space))
  fx$.computed_error(.wb_read_owner(stage,extra))
  private <- file.path(stage$dir,rel)
  dir.create(private,recursive=TRUE)
  fx$.computed_error(.wb_read_owner(stage,rel),"shadows")
  unlink(private,recursive=TRUE)
  wb_close_bundle(stage)
  # A tampered workspace must be rejected before recovery.
  link <- file.path(stage$dir,extra)
  stopifnot(file.symlink(file.path(b$dir,extra),link))
  fx$.computed_error(wb_session_open(s$durable$workspace),"Unsafe link")
  unlink(link)
  stopifnot(file.link(file.path(b$dir,extra),link))
  fx$.computed_error(wb_session_open(s$durable$workspace),"Unsafe link")
  unlink(link)
  s <- wb_session_resume(b,s$durable$workspace)
  stage <- s$staging_bundle
  stopifnot(identical(as.matrix(wb_slice(stage,"source")),f$x))
  leaf <- file.path(owner$absolute,"val")
  bytes <- readBin(leaf,"raw",file.size(leaf))
  bytes[1L] <- as.raw(bitwXor(as.integer(bytes[1L]),1L))
  writeBin(bytes,leaf)
  fx$.computed_error(.wb_read_path(stage,rel),"STAGE_SOURCE_CHANGED")
  wb_close_bundle(stage)
  fx$.computed_error(wb_session_open(s$durable$workspace),"STAGE_SOURCE_CHANGED")
  unlink(leaf)
  fx$.computed_error(wb_session_resume(b,s$durable$workspace))
  TRUE
}

test_stage_bound_model_contract <- function() {
  fx <- new.env(parent=environment())
  sys.source("tests/fixtures/matrix_model_support.R",fx)
  f <- fx$.matrix_model_case("retained")
  b <- f$bundle
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(f$root,recursive=TRUE)},add=TRUE)
  kept <- wb_session_promote_current(b,f$fit$session,outputs="model")
  id <- kept$promoted$artifact_id[kept$promoted$output=="model"]
  wb_session_discard(f$fit$session)
  model <- wb_art_load(b,id)
  session <- .wb_session_stage_bundle(b,wb_session_new())$session
  on.exit(wb_session_discard(session),add=TRUE,after=FALSE)
  stage <- session$staging_bundle
  stage$staging_source_bundle <- NULL
  observed <- wb_art_load(stage,id)
  stopifnot(identical(observed$model_tree_root,model$model_tree_root),
    identical(observed$model_tree_manifest,model$model_tree_manifest))
  DBI::dbExecute(stage$con, "UPDATE artifact_model_ref SET in_space_id='other' WHERE artifact_id=?;", params=list(id))
  stopifnot(inherits(try(wb_art_load(stage,id),silent=TRUE),"try-error"))
  TRUE
}
