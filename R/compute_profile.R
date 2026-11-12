#' Apply A Runtime Compute Profile
#'
#' Sets package runtime options for memory/performance tradeoffs.
#' Use conservative defaults for local development and higher limits on
#' cluster nodes with large RAM. These profiles set dense-allocation and chunk
#' options only; they neither set nor clear `scworkbench.memory_budget_mb`.
#' That optional estimated live typed-space reader budget defaults to `NULL`
#' (unconfigured), and is distinct from process RSS or graph working units.
#'
#' @param profile One of `local`, `cluster`, or `custom`.
#' @param max_dense_materialize_mb Numeric MB limit for dense fallback
#'   materialization in matrix coercion (`scworkbench.max_dense_materialize_mb`).
#'   For `custom`, this value is required.
#' @param feature_plan_chunk_size Integer chunk size used by
#'   `wb_exec_feature_selection_plan()` for prevalence/variance rules
#'   (`scworkbench.feature_plan_chunk_size`).
#'   For `custom`, this value is required.
#'
#' @details
#' Ordinary reader admission has no default whole-axis memory ceiling.
#' `options(scworkbench.memory_budget_mb = 512)` explicitly admits estimated
#' live typed-space reader metadata, HDF buffers and reserved response/template
#' work within 512 MiB. `NULL` removes that discretionary admission policy.
#' Multi-space plans created together share the budget; independent getter calls
#' have independent budgets. Closing readers releases their reservations, including
#' on failed preparation. Authentication admits its simultaneously live fresh plan.
#' This option does not limit total process RSS, arbitrary pack allocations, or
#' native matrix/graph payloads. Graph cache/partition/collection and disk limits
#' retain their documented scope. Dense allocations still obey
#' `scworkbench.max_dense_materialize_mb`; explicitly configured dense limits
#' remain enforced. Streaming work units stay bounded regardless of axis size.
#'
#' @return Named list of applied option values.
#' @export
wb_compute_profile <- function(profile = c("local", "cluster", "custom"),
                               max_dense_materialize_mb = NULL,
                               feature_plan_chunk_size = NULL) {
  profile <- match.arg(profile)

  if (identical(profile, "local")) {
    max_dense_materialize_mb <- 256
    feature_plan_chunk_size <- 500L
  } else if (identical(profile, "cluster")) {
    max_dense_materialize_mb <- 32768
    feature_plan_chunk_size <- 2000L
  } else {
    .wb_assert(!is.null(max_dense_materialize_mb),
               "custom profile requires max_dense_materialize_mb")
    .wb_assert(!is.null(feature_plan_chunk_size),
               "custom profile requires feature_plan_chunk_size")
  }

  max_dense_materialize_mb <- suppressWarnings(as.numeric(max_dense_materialize_mb))
  feature_plan_chunk_size <- suppressWarnings(as.integer(feature_plan_chunk_size))

  .wb_assert(is.finite(max_dense_materialize_mb) && max_dense_materialize_mb > 0,
             "max_dense_materialize_mb must be a positive number")
  .wb_assert(is.finite(feature_plan_chunk_size) && feature_plan_chunk_size > 0L,
             "feature_plan_chunk_size must be a positive integer")

  options(
    scworkbench.max_dense_materialize_mb = max_dense_materialize_mb,
    scworkbench.feature_plan_chunk_size = feature_plan_chunk_size
  )

  list(
    profile = profile,
    scworkbench.max_dense_materialize_mb = getOption("scworkbench.max_dense_materialize_mb"),
    scworkbench.feature_plan_chunk_size = getOption("scworkbench.feature_plan_chunk_size")
  )
}
