# Revising a result and reusing a report calculation

Start with `scwbClient::scwb_help("inspect")`, then inspect `wb$reports()`, `wb$results()` and `wb$decisions()`. Use exact keys and named bindings from your own study. These examples use two specific investigation copies, each opened from the working directory. They require a client with `recompute_plan` and `compare_results`. The depth example also requires the separately installed pilot pack scwbDepthReview 0.1.0.

## What changes if I replace one output?

In the revised Bahamas study, keep the target fixed at the first seed's panel statistics. Compare replacing the fixed-depth totals with replacing the original counts. Look up both source keys in the target's ancestry before making a plan.

```r
library(scwbClient)
wb <- scwb_open("revised.bundle", read_only = TRUE, immutable = TRUE)
inputs <- wb$report("cap_ci27cjl1q8p3")$inputs
target <- inputs$panel_statistics_20261227
print(target$ancestry())
totals <- wb$get("prov_20261226_211544_cke11p63/run_ytqzo7fs8zvp/totals")
counts <- wb$get("prov_20261226_184202_wcihnlop/run_2rr33ev6quma/matrix_counts")
p <- wb$recompute_plan(totals, target)
q <- wb$recompute_plan(counts, target)
for (plan in list(p, q)) {
  print(plan$lineage_gaps)
  print(plan$required$op_name)
  print(plan$boundary[c("context", "label", "eligible", "check_sibling")])
  print(plan$review[c("capsule_id", "binding", "scope")])
}
stopifnot(!length(p$lineage_gaps), !length(q$lineage_gaps),
          nrow(p$required) == 2, nrow(q$required) == 4,
          nrow(q$off_target) == 17,
          length(unique(p$review$capsule_id)) == 1,
          length(unique(q$review$capsule_id)) == 5)
comparison <- wb$compare_results(inputs$original_panel_statistics, target)
print(comparison$reason)
stopifnot(isFALSE(comparison$equal))
wb$close()
```

The plan assumes you supply the replacement. Its producer stays outside the run list. Replacing totals leaves normalization and contrast analysis. Replacing counts adds QC and thinning. Follow `required` in order. Review `off_target` separately, including the other seed. A plan executes nothing and changes no decision.

- Inspect `boundary` for inputs to the replacement producer and unchanged inputs to required runs. Check availability, identities, axes and compatibility even when eligible. A selector can lack a key.
- Replacing one output leaves its producer's other outputs intact. A sibling consumed alongside the replacement can require a shared identity check. Inspect `check_sibling` and plan both replacements if needed. By contrast, rerunning a required operation affects its other outputs too. See `outputs$scope`. For the counts plan the first seed's depth coverage is a sibling, the second seed's coverage is off target.
- Check every current decision binding in `review`, including off-target evidence. Read `historical` for superseded judgments. A scientist determines which choices still apply and records any revision with reasons.
- With `lineage_gaps`, treat impact as a lower bound. Eligibility is withheld, `unknown` can replace `unaffected` and `target_affected` can be NA. Inspect omitted inputs and manual selections even when no gap is detected.
- Compare current results by exact ordered values and supported types. For a second open client pass its reference on the right. NA means unresolved. Check parameters, external axes and bundle integrity separately. Use immutable reads only for closed, finalized copies without pending writes.

## When a report calculation becomes a reusable input

The historical report records source and output files. Identify the statistic from the script and confirm that the needed **retained inputs** resolve. Here the denominator is the sample SD of the unweighted cluster means, separately for RNA and peaks. Flag either absolute z score strictly above two. Two sample summaries used elsewhere in the script lack bindings. They are outside this calculation.

Inspect installed methods first. Where a capability is missing, review and install a tested operation from source. In this example the pilot pack implements the missing calculation. Use a disposable writable copy of the original Phase 46 A study. The following block expects no previous flags or burden.

```r
library(scwbClient)
wb <- scwb_open("phase46.bundle", packs = "scwbDepthReview")
report <- wb$report("cap_7bjush28psxq")
print(report$bindings)
stopifnot(!any(grepl("/(flags|burden)$", wb$results()$key)))
op <- wb$ops$scwbdepthreview
flags <- op$depth_flags(rna = report$inputs$rna_qc_cluster,
                        peaks = report$inputs$peaks_qc_cluster)$flags
flags <- wb$keep(flags)
burden <- op$depth_burden(flags = flags)$burden
wb$keep(burden)
wb$close()
```

Reopen in a fresh process. Only validation reads the historical CSV. Match cluster IDs before comparing. For this single-run example insist on unique output names. In a larger history select the intended exact publication keys.

```r
library(scwbClient)
wb <- scwb_open("phase46.bundle", read_only = TRUE)
lookup <- function(name) {
  key <- grep(paste0("/", name, "$"), wb$results()$key, value = TRUE)
  stopifnot(length(key) == 1L)
  wb$get(key)
}
a <- lookup("flags")$data()
d <- lookup("burden")
b <- d$data()
ref <- read.csv(wb$report("cap_7bjush28psxq")$path("cluster_depth"))
stopifnot(nrow(a) == 21L, !anyDuplicated(a$entity_id),
          !anyDuplicated(ref$cluster), setequal(a$entity_id, ref$cluster))
ref <- ref[match(a$entity_id, ref$cluster), ]
stopifnot(identical(a$n_cells, ref$n_cells))
for (nm in c("rna_zscore", "peaks_zscore"))
  stopifnot(all(abs(a[[nm]] - ref[[nm]]) <= 1e-10))
for (nm in c("rna_flagged", "peaks_flagged", "unusual_depth"))
  stopifnot(!anyNA(a[[nm]]), identical(a[[nm]], ref[[nm]]))
stopifnot(b$clusters == 3, b$cells == 6288)
print(d$ancestry())
wb$close()
```

Keep the original report unchanged. Register a separate report with `wb$capsule()` binding both QC references and the new flags and burden. Include validation code, results, pack source, tests and offline build instructions. A declared `reproduction_of` relationship documents the connection to the historical report. Computational ancestry follows the retained QC inputs through the two operations. This is manual reimplementation and verification. Capsule registration alone neither converts a CSV into a typed result nor establishes replay. Review any exclusion separately and finalize the closed copy before transfer.
