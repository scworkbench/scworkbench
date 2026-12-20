# Optional cross-pack regression. Requires scwbRepresentation and scwbNetworks.
library(scworkbench)
for (pkg in c("scwbRepresentation", "scwbNetworks")) invisible(wb_operation_pack_load(pkg))

main <- function() {
  path <- tempfile()
  on.exit(unlink(path, recursive = TRUE))
  ids <- paste0("c", 1:12)
  b <- wb_init_bundle(path)
  on.exit(wb_close_bundle(b), add = TRUE, after = FALSE)
  wb_define_cells(b, ids)
  set.seed(4)
  wb_add_space(b, "latent", matrix(rnorm(36), 12, dimnames = list(ids, NULL)))
  s <- wb_session_new()
  run <- function(op, ...) {
    ans <- wb_session_run_op(s, b, op, inputs = list(...))
    s <<- ans$session
    id <- ans$run$run_id
    keys <- names(ans$run$outputs)
    setNames(lapply(keys, function(k) wb_ref_run(id, k)), keys)
  }
  nn <- run("scwbrepresentation::knn_neighbors", space = "latent",
    query_cells = ids, candidate_cells = ids, k = 4L, include_query = TRUE,
    backend = "rann_exact")
  g <- run("scwbnetworks::graph_from_neighbors", neighbors = nn$neighbors, k = 3L)
  part <- run("scwbnetworks::graph_communities", source = g$result,
    weight_attribute = "weight", seed = 4L, iterations = 2L, resolution = 1.2)
  check <- function(candidates, session = s)
    wb_client_compatibility(b, "scwbnetworks::communities_to_cells",
      "memberships", candidates, session)
  stopifnot(check(part)$selected == "memberships",
    check(c(part, list(other = NULL)))$status == "unknown",
    check(c(part, list(copy = part$memberships)))$status == "ambiguous")

  # Validate even a sibling following a successful candidate in the same call.
  wrong <- s
  rid <- part$memberships$run_id
  wrong$runs[[rid]]$outputs$run_summary$table$invented <- 1
  changed <- check(part[c("memberships", "run_summary")], wrong)
  stopifnot(changed$status == "unknown", is.null(changed$selected),
    identical(changed$checks$status, c("compatible", "unknown")))
  receipt <- wb_session_promote_current(b, s, outputs = unname(part))
  rows <- receipt$promoted
  retained <- lapply(part, function(x) {
    id <- rows$artifact_id[rows$run_id == rid & rows$output == x$output]
    stopifnot(length(id) == 1L, !is.na(id))
    wb_ref_artifact(id, x$output)
  })
  wb_close_bundle(b)
  b <- wb_open_bundle(path)
  stopifnot(check(retained, NULL)$selected == "memberships")
  id <- retained$memberships$artifact_id
  cert <- wb_entity_certificate(b, "artifact", id)
  stopifnot(cert$producer$output$output_name == "memberships",
    !is.null(cert$producer$run$parameters))
  # A lifecycle change between checks must never leave the old choice available.
  DBI::dbBegin(b$con)
  count <- DBI::dbExecute(b$con,
    "UPDATE entity_lifecycle SET lifecycle_state='retracted' WHERE entity_kind='artifact' AND entity_id=?",
    params = list(id))
  stopifnot(count == 1L, check(retained, NULL)$status == "unknown")
  DBI::dbRollback(b$con)
  stopifnot(check(retained, NULL)$selected == "memberships")
  cat("PASS staged siblings, reopened binding and lifecycle changes\n")
}
main()
