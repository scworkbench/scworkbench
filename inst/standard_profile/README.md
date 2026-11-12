# scworkbench standard profile (v1)

This optional source-distributed profile selects exactly seven accepted R
operation packs. The core still works by itself. Installing scworkbench or a
pack never activates it. The profile is not a marketplace, signature system,
or ambient discovery mechanism.

The profile lock names the exact source commits, package versions, original
manifest bytes and canonical manifest identities for scwbStatistics,
scwbGenePrograms, scwbRNA, scwbRepresentation, scwbTrajectory, scwbLatent and
scwbATAC. Those packs contribute 69 normal scientific operations; core
contributes five. Protocol/conformance fixtures are not part of the profile.

The source lock is the exact current tuple; this README does not maintain a
parallel set of abbreviated Git pins. Core contributes five operations and the
seven packs contribute 69, for 74 after explicit activation. Declaration help
text changes can change manifest/definition identities even when scientific
parameters and computations stay unchanged; regenerate locks and receipts from
the reviewed sources rather than reusing an older installed-instance receipt.

Networks is a separately installed optional pack with nine operations. It is
not part of standard activation, the standard profile lock or its receipt.
Build with `SCWB_OPTIONAL_NETWORKS=1` to include its source-verified installation
and `/opt/optional_networks_installation_receipt.json`. Explicitly activate it
with `scworkbench::wb_operation_pack_load("scwbNetworks")`; core plus Networks
has 14 operations, or standard activation plus Networks has 83. Installation
alone activates nothing. Optional source locks and installed instance receipts
remain separate from the seven-pack profile.

Use an existing qualified, same-architecture dependency base and fresh image and
context paths. The builder records its actual base SHA256 and final source
commits; preserve prior images and evidence. A packaging refresh does not imply
a dependency upgrade, new fit, biological rerun, full-suite pass or fresh
physical GPU qualification. Reused evidence retains its exact source/runtime
scope and inherited failures. Ordinary open checks readiness, not deep integrity.

Current typed-space opening has no default aggregate RAM admission quota.
`scworkbench.memory_budget_mb` is an explicit estimated live-reader option;
`scworkbench.max_dense_materialize_mb` remains a separate actual dense-allocation
guard. Neither is a process RSS guarantee. See
`docs/matrix_selection_contract.md` in a source checkout and installed
`help("wb_compute_profile")` for configuration and reservation lifetime.

The Latent pin retains all six current operations, scVI/G1 controls, restored
PeakVI GPU fit/project and model-bound union. Both frozen scVI query operations
now support explicit GPU model loading, encoding and decoding. CPU remains the
default; unavailable/unusable requested GPU fails without CPU fallback. Frozen
inference, supported conditioning restrictions, feature order, batching, seed,
sequential posterior-mean policy and complete fitted-gene denominator are unchanged.
Actual CPU/GPU source qualification reused a genuine retained model without new
scVI training and used device-matched direct API oracles. This is not CPU/GPU
numerical parity, training-scale or biological qualification.

From clean source worktrees at the pinned commits, prepare a clean library and
instance receipt explicitly:

```sh
Rscript --vanilla /path/to/scworkbench/inst/standard_profile/install.R \
  /path/to/scworkbench /path/to/pybench /path/to/operation_packs \
  /path/to/cpu-python /path/to/clean-r-library \
  /path/to/standard-profile-receipt.json
```

The installer checks the core ancestry, exact PyBench and seven pack Git
commits, clean source worktrees, and source manifest checksums before installing
anything. It installs core plus packs without activating them, validates each
installed pack, and atomically writes a receipt outside the R library.
`SCWB_LATENT_PYTHON` is set to the supplied interpreter for scwbLatent's CPU
dependency probe and its venv entry is bound into the installation receipt.
The interpreter must provide scvi-tools, anndata, scipy and Torch with CPU
execution support. Explicit GPU scVI training/query/decode or PeakVI fit/project requires
CUDA-enabled Torch and an allocated visible device. This step does not run any scientific operation.

In every R process that needs the full profile, opt in explicitly:

```r
.libPaths(c("/path/to/clean-r-library", .libPaths()))
library(scworkbench)
source(system.file("standard_profile", "activate.R", package = "scworkbench"))
Sys.setenv(SCWB_LATENT_PYTHON = "/path/to/cpu-python")
profile <- scwb_standard_profile_activate(
  "/path/to/standard-profile-receipt.json",
  lib.loc = "/path/to/clean-r-library")
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 74L)
```

Before registration, activation checks the installed core instance, all seven
installed pack content identities and their source/manifest receipt bindings,
the five-operation no-pack catalog, pack operation counts and collisions. It
rejects a missing/wrong pack before scientific dispatch; if a later pack
activation fails, newly activated packs are unloaded. Repeating activation
with the same exact installation is idempotent. The returned record and
`wb_operation_packs()` expose actual installed pack SHA-256 identities; every
packed operation's `source_pack` carries the same identity into run provenance.

R source-package installation generates path- and build-dependent metadata and
lazy-load files, so the installed `pack_sha256` is an **instance identity**, not
a stable digest of a Git commit. The source lock therefore pins immutable Git
and manifest identities, while the installer receipt binds the exact installed
trees. A caller-authored receipt is not a source-authenticity claim; use the
source-verifying installer rather than constructing one by hand. No signing or
host isolation is claimed.

The finite packaging matrix accepts `SCWB_PROFILE_CATALOG_ONLY=1` to skip
scientific dispatch/lifecycle fixtures while retaining source verification,
individual activation, missing/wrong pin and receipt guards, collision checks,
publication rollback and idempotence. It generates its collision fixture through
the current SDK scaffold. Omitting the switch retains the lifecycle selection;
a catalog-only pass does not claim those scientific fixtures were executed.
