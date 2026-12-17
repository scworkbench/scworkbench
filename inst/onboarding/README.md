# scworkbench Onboarding Library

This directory is the canonical, shipped onboarding library for human and AI
operators of scworkbench. It is included in the source distribution and in an
installed R package.

## Inspect an operation before running it

If scwbClient is installed, open an existing bundle with the trusted packs
you intend to use. For example, inspect a two-group comparison without
creating a working session.

```r
wb <- scwbClient::scwb_open("example.bundle", packs = "scwbStatistics", read_only = TRUE)
wb$search("Wilcoxon")
g <- wb$guide("scwbstatistics::de_wilcox")
g$call
if (!is.null(g$example)) cat(readLines(g$example$path), sep = "\n")
wb$close()
```

Check the matrix scale, group membership, cell coverage and output meaning
before choosing values. A candidate of the correct type can still be unsuitable.
Pack examples create separate temporary bundles. Inspect a script before running
it in a fresh R process. For the core API, activate the pack with
`scworkbench::wb_operation_pack_load("scwbStatistics")` and inspect
`scworkbench::wb_op_interface("scwbstatistics::de_wilcox")`.

## Find It

From a repository checkout:

```text
inst/onboarding/
```

From an installed R package:

```r
system.file("onboarding", package = "scworkbench")
```

For example:

```r
file.path(
  system.file("onboarding", package = "scworkbench"),
  "AGENT_OPERATOR_GUIDE.md"
)
```

## Start Here

Run [First analysis](FIRST_ANALYSIS.md) to create a small bundle, promote
results and continue the analysis from a retained score.
Then run [Make and revise an RNA map](RNA_MAP_TUTORIAL.md) with real PBMC counts.

Read [SYSTEM_OVERVIEW.md](SYSTEM_OVERVIEW.md) for the current core/pack
partition, activation, twelve primitives, centralized chunking, and backend
limitations. For reusable scientific methods, use the installed
[Operation Pack SDK guide](../sdk/operation-packs/GUIDE.md), not the engine
extension loop. Run its tutorial before implementing a new method.

1. **Any scientific or computational operator:**
   `AGENT_OPERATOR_GUIDE.md`
2. **Scientific analysis role:** `AGENT_BIOLOGIST_GUIDE.md`
3. **Engine or consumer development role:** `AGENT_ENGINEER_GUIDE.md`
4. **Shared vocabulary and invariants:** `SHARED_FOUNDATION.md`
5. **Operational analysis/development loop:** `PLAYBOOK.md`
6. **Common analysis patterns:** `RECIPES.md`
All roles begin with the auditable-transformation law in the operator guide,
biologist guide, and playbook: scientific results must be recorded through
engine contracts, while reports consume rather than create evidence.

## Canonicality

Do not create project-specific copies of these guides. Local projects may link
to this directory and add data-specific constraints, but the engine operating
model belongs here.
