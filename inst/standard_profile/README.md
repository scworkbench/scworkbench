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

The November 7 combined provenance profile selects accepted core
`1ed7cd166e3df7059bb275f61646d812fe83d6c5` (0.1.7). Packaging descendants
retain identical R/src files. The required ancestry anchor remains
`e5622ddb4983e61ca0c9470dd1ea352a67f77cd3`. Exact pack pins and manifest
identities are recorded in profile.json: 68 packed plus five core operations,
73 total. PyBench remains at 608066e77583a37d9187a7bb5c8a5c49c082b17d.

Representation 0.1.1 and Latent 0.1.6 accept authenticated completed staged
producers and remove execution-occurrence fields from scientific outputs.
Trajectory 0.1.3 and GenePrograms 0.1.1 apply the accepted provenance cleanup.
Scientific numerical functions, native code, Python assets and dependencies are
unchanged. Old output receipts retain their original contract and hashes.
Latent includes the README-only remote 328b677 by an ordinary merge; all other
files match accepted 3e311799a3d9f0684d0e64946fda51c70b3a76df.
Trajectory requires core >= 0.1.7; Representation and Latent require >= 0.1.6.

Use the November 6 staged-model AMD64 SIF as the dependency base, SHA256
`43bc74a107c1a2ab421f060cd47757c97b6845123b731f7959e88e9fbe959a12`.
Choose fresh `20261107-combined-provenance` output/context paths and generate
a fresh final-path installation receipt. Preserve all earlier images/evidence.
Record actual image labels, installed identities, profile checks and checksum.
Reuse accepted scientific/GPU qualification; no new fits or full-suite pass is
implied. The inherited model-payload atomicity fixture has a disclosed identical
baseline failure. Final affected replay and full-study readiness are separate
gates; source acceptance alone does not authorize the primary study launch.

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
