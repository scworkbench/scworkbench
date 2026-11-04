# scworkbench standard profile (v1)

This optional source-distributed profile selects exactly seven accepted R
operation packs. The core still works by itself. Installing scworkbench or a
pack never activates it. The profile is not a marketplace, signature system,
or ambient discovery mechanism.

The profile lock names the exact source commits, package versions, original
manifest bytes and canonical manifest identities for scwbStatistics,
scwbGenePrograms, scwbRNA, scwbRepresentation, scwbTrajectory, scwbLatent and
scwbATAC. Those packs contribute 65 normal scientific operations; core
contributes five. Protocol/conformance fixtures are not part of the profile.

This current-contract profile selects the accepted core engine ancestry
`e5622ddb4983e61ca0c9470dd1ea352a67f77cd3` and exact seven-pack revisions in
`profile.json`, including scwbLatent 0.1.4 at
`cbe83f08775ee31c821ebe1f1cb8f7f3df3e3f11`. PyBench remains at the locked 608066e
revision. The release profile is a packaging descendant; R/src runtime code is
unchanged from the engine anchor. Generate a fresh installer receipt for this
lock; earlier receipts are invalid even when some operation definitions match.

The Latent pin retains all six current operations, scVI/G1 controls and frozen
query/decode contracts, and restores explicit PeakVI fit/project GPU selection.
CPU remains the default. An explicit GPU request must fail if CUDA is unavailable
or unusable, with no CPU fallback. A tiny source-overlay fit/project/union in the
unchanged October29 AMD64 SIF recorded actual cuda:0 training, load and inference.
That proof is separate from new-image GPU qualification and is not a numerical
CPU/GPU parity, training-scale or biological claim. No dependencies were upgraded.
For native AMD64 or ARM64 preparation over an existing dependency-complete SIF,
see `containers/apptainer/STANDARD_PROFILE.md`. Only the explicitly qualified
architecture/runtime has its corresponding execution evidence.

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
execution support. GPU scVI or PeakVI fit/project additionally requires CUDA-enabled Torch and an
allocated visible device. This step does not run any scientific operation.

In every R process that needs the full profile, opt in explicitly:

```r
.libPaths(c("/path/to/clean-r-library", .libPaths()))
library(scworkbench)
source(system.file("standard_profile", "activate.R", package = "scworkbench"))
Sys.setenv(SCWB_LATENT_PYTHON = "/path/to/cpu-python")
profile <- scwb_standard_profile_activate(
  "/path/to/standard-profile-receipt.json",
  lib.loc = "/path/to/clean-r-library")
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 70L)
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
