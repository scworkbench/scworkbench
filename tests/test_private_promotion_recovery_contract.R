test_private_promotion_recovery_contract <- function() {
  root <- tempfile()
  b <- wb_init_bundle(root)
  on.exit({
    if (DBI::dbIsValid(b$con)) wb_close_bundle(b)
    unlink(root, recursive = TRUE)
  })
  id <- scworkbench:::.wb_promotion_commit_id(b$con)
  w <- scworkbench:::.wb_promotion_workspace_new(b, id)
  payload <- scworkbench:::.wb_promotion_workspace_path(w, "artifact_models/test/model.bin")
  writeLines("original", payload)
  scworkbench:::.wb_promotion_seal_private(w)
  refused <- function(expr) {
    error <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(error, "error"), file.exists(payload), file.exists(w$seal))
    conditionMessage(error)
  }
  recover <- function() scworkbench:::.wb_operation_pack_v2_recover(b)
  for (state in c("pending", "complete")) {
    DBI::dbExecute(b$con, "INSERT INTO prov_commits
      (commit_id, created_at, state, selected_outputs_json, runtime_fingerprint_json)
      VALUES (?, 'test', ?, '[]', '{}')", params = list(id, state))
    refused(recover())
    DBI::dbExecute(b$con, "DELETE FROM prov_commits WHERE commit_id=?", params = list(id))
  }
  writeLines("modified", payload)
  refused(recover())
  writeLines("original", payload)
  extra <- file.path(w$pending_root, "unknown")
  writeLines("preserve", extra)
  refused(recover())
  stopifnot(identical(readLines(extra), "preserve"), file.remove(extra))
  stopifnot(file.symlink(payload, extra))
  refused(recover())
  stopifnot(file.remove(extra))
  wb_close_bundle(b)
  stopifnot(grepl("open writable", refused(wb_open_bundle(root, read_only = TRUE, immutable = FALSE))))
  b <- wb_open_bundle(root)
  stopifnot(!dir.exists(w$pending_root))
  wb_close_bundle(b)
  b <- wb_open_bundle(root, read_only = TRUE, immutable = FALSE)
  TRUE
}
