test_client_compatibility_contract <- function() {
  slot <- list(name = "observations", kind = "obs_table",
    participation = "reference", reference_policy = "completed_producer_bound_v1",
    table_contract = list(type = "measurements", columns = list(id = "character", x = "numeric")))
  value <- wb_prim_obs_table(data.frame(id = "a", x = 1L, extra = FALSE), "measurements")
  status <- function(v, s = slot) .wb_compat_slot(s, v)$status
  stopifnot(status(value) == "compatible",
    status(NULL) == "unknown",
    status(value, within(slot, table_contract <- NULL)) == "unknown",
    status(value, c(slot, list(extra_constraint = TRUE))) == "unknown",
    status(value, within(slot, kind <- "space")) == "unknown",
    status(list(kind = "model_ref")) == "incompatible",
    status(wb_prim_obs_table(value$table, "other")) == "incompatible",
    status(wb_prim_obs_table(value$table["id"], "measurements")) == "incompatible",
    status(wb_prim_obs_table(transform(value$table, x = factor(x)), "measurements")) ==
      "incompatible")
  # A list of alternative schemas still needs a certified table type.
  flexible <- slot
  flexible$table_contract <- NULL
  flexible$column_parameters <- list("value_col","index_col")
  diagnosis <- .wb_compat_slot(flexible, value)
  stopifnot(diagnosis$status=="unknown", grepl("index_col", diagnosis$reason))
  alternative <- slot
  alternative$table_selection <- list(slot$table_contract, list(type="other",columns=list(extra="logical")))
  alternative$table_contract <- NULL
  stopifnot(status(value, alternative)=="compatible",
    status(wb_prim_obs_table(value$table, "other"),alternative)=="compatible",
    status(wb_prim_obs_table(value$table["id"], "other"),alternative)=="incompatible",
    status(wb_prim_obs_table(value$table, "unrelated"),alternative)=="incompatible")
  # Every permutation of up to four siblings, including unknown alternatives.
  for (n in 1:4) {
    grid <- expand.grid(rep(list(c("compatible", "unknown", "incompatible")), n),
                        stringsAsFactors = FALSE)
    for (i in seq_len(nrow(grid))) {
      checks <- data.frame(candidate = letters[seq_len(n)], status = unlist(grid[i, ]))
      answer <- .wb_compat_choice(checks)
      ok <- checks$status == "compatible"
      stopifnot(answer$runtime_validation_required,
        identical(answer$selected, if (sum(ok) == 1L && all(checks$status[!ok] == "incompatible"))
          checks$candidate[ok] else NULL),
        (answer$status == "ambiguous") == (sum(ok) > 1L),
        (answer$status == "incompatible") == all(checks$status == "incompatible"))
    }
  }
  TRUE
}
