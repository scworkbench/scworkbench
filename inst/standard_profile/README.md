# scworkbench standard profile (v1)

This optional source-distributed profile selects exactly seven accepted R
operation packs. The core still works by itself. Installing scworkbench or a
pack never activates it. The profile is not a marketplace, signature system,
or ambient discovery mechanism.

The profile lock names the exact source commits, package versions, original
manifest bytes and canonical manifest identities for scwbStatistics,
scwbGenePrograms, scwbRNA, scwbRepresentation, scwbTrajectory, scwbLatent and
scwbATAC. Those packs contribute 68 normal scientific operations; core
contributes five. Protocol/conformance fixtures are not part of the profile.

This profile retains the required engine ancestry anchor
`e5622ddb4983e61ca0c9470dd1ea352a67f77cd3` and selects accepted staged-model source-authority core
`31e3ab26305d0b9fe305edc513cd9d0aee8c6983`, including source-table API ancestor
`d4fbc6fa669d4420a1345024bf9f0fe0f923df15`. Packaging descendants retain identical
R/src sources to the accepted staged-model source-authority core. Statistics 0.1.6 remains at
`05c49d86447ffafe966936e5c1a92f8a607e00b2`; all seven pack/PyBench pins, manifest
identities and 73 operation definitions are unchanged. This refresh changes
recovery/retirement and staged source lookup, not scientific methods.
Generate a fresh installation-instance receipt; do not reuse an earlier receipt.

scwbLatent remains intentionally pinned to qualified 0.1.5 at
`9e98f1fdfbe1f08292828bc656f2fb8aa5094abb`. Remote main
`328b67740c93272497eb66fb00eb666099b3de4f` changes only README.md.

The Latent pin retains all six current operations, scVI/G1 controls, restored
PeakVI GPU fit/project and model-bound union. Both frozen scVI query operations
now support explicit GPU model loading, encoding and decoding. CPU remains the
default; unavailable/unusable requested GPU fails without CPU fallback. Frozen
inference, supported conditioning restrictions, feature order, batching, seed,
sequential posterior-mean policy and complete fitted-gene denominator are unchanged.
Actual CPU/GPU source qualification reused a genuine retained model without new
scVI training and used device-matched direct API oracles. This is not CPU/GPU
numerical parity, training-scale or biological qualification.

The November5 AMD64 source-tables-statistics image (SHA256
`7f722b5df0ed3d1eba1178a5219a64584c46c4ed7161267be7e75c9cf6ca32e7`)
is the unchanged dependency base for the November6 recovery-validation refresh.
Keep all remaining old images/evidence unchanged and choose new output/context
paths. A profile/source selection is not proof of a newly built image: record its
own receipt, labels, checksum and focused installed recovery/fallback/corruption
qualification. Reuse accepted numerical/model/GPU/scVI/PeakVI qualification
explicitly; cheap runtime probes are not fresh full GPU scientific qualification.
The legacy model-payload atomicity fixture has a disclosed identical baseline
failure; no complete-suite or original-study speedup claim is made. See
`containers/apptainer/STANDARD_PROFILE.md` for native preparation.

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
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 73L)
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

The November 6 staged-model refresh authenticates only exact core-created linked
model projections against their committed source rows, completed native producer
occurrence/content and strict source tree. Regular private COW trees retain normal
validation. The getter does not eagerly copy model trees or admit arbitrary links.
The new dependency base is the November 6 recovery-validation AMD64 SIF, SHA256
`bfb401cb621033a930ce06dec0a3ab9c990b0cdc6be5060c47f51dadde8da52b`.
Use distinct `-staged-model` output/context names and a fresh installation receipt.
All pack, PyBench, profile, dependency and GPU assets remain pinned as above.
The earlier dependency-base paragraph documents the preceding recovery refresh.

The saved diagnostic003 model query passed with zero fits; that focused retained
execution is not a numerical oracle or full-study/replay qualification. The separate
recipient producer-binding defect remains unresolved. Private linked staging
overlays are not standalone public recipient bundles. Preserve these limits in
delivery records; no new fits or full suite are implied by this packaging refresh.
