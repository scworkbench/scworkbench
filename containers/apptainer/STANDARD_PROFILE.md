# Native Standard-Profile Rebuild

Use an existing, working standard-profile SIF of the same architecture as the
dependency base. For Arrhenius, use the ARM64 image that already includes
ruptures and the latent Python dependencies. This rebuild replaces core,
PyBench and the seven pinned packs; it does not reinstall the scientific stack.
The same helper supports native AMD64. Cross-architecture building is not provided.

For explicit GPU scVI training/query/decode or PeakVI fit/project, the base must already contain CUDA-enabled PyTorch compatible with
the allocated node. The helper deliberately does not replace Torch. `--nv` exposes
NVIDIA drivers/devices but cannot turn CPU-only Torch into a CUDA build. A build
and activation smoke on CPU are not GPU qualification.

For a release freeze, use the accepted source revisions and verify them before
building. A moving branch alone is not a release identity:

```bash
git -C /path/to/scworkbench rev-parse HEAD
git -C /path/to/pybench rev-parse HEAD
```

Keep the seven pack repositories under one parent directory. The helper reads
their exact commits and manifest checksums from `inst/standard_profile/profile.json`
and makes detached clean clones. Those commits must be available locally. Core
and PyBench must be clean; PyBench HEAD must match the profile pin. Existing
output/context paths are never removed: choose new ones for each build.

On a native build node with fakeroot enabled:

```bash
bash /path/to/scworkbench/containers/apptainer/build_standard_profile.sh \
  /path/to/current-working-arm64-with-ruptures.sif \
  /path/to/new-standard-profile-arm64.sif \
  /path/to/pybench \
  /path/to/operation_packs \
  /path/to/new-build-context \
  > /path/to/new-standard-profile-build.log 2>&1
```

Use the existing cluster allocation/submission wrapper around this command.
Monitor with `tail -f /path/to/new-standard-profile-build.log`. The helper uses
`apptainer`, falling back to `singularity`; override with `SCWB_CONTAINER_ENGINE`.
Set `SCWB_PREPARE_ONLY=1` to inspect the source context and generated definition
without invoking the container runtime.

The context retains `standard_profile.def`, `build_sources.env`, pinned Git
clones and, after success, `image.sha256`. Labels and provenance are generated
from the actual core HEAD, profile PyBench pin, profile SHA-256 and base image
SHA-256. There is no manually maintained core self-pin. Project version labels and OCI
presentation derive from the frozen DESCRIPTION/pyproject metadata and core
commit. Inherited base labels are saved at
`/opt/scworkbench_base_image_labels.json`; their historical version, source and
license labels are not a whole-image project-version or license claim. Base
provenance uses `BaseSIFSHA256`, not an invented OCI digest. The build root's old
help file and colliding presentation labels are removed before metadata
insertion, so the new definition's help is used without `--force`. Existing
output images remain protected by the fresh-output guard.

The installer generates a fresh receipt **inside the image at final paths**;
do not copy a host receipt. Builds run dependency import checks, and the helper
then runs the focused profile activation/provenance/rollback/idempotence smoke
test. This is not scientific/performance qualification for either architecture. Existing timings
belong to their documented host runtime; fast-path eligibility can differ with
R, jsonlite and backend versions. No full scientific benchmark is run by this helper.

Activate explicitly in each analysis R process:

```r
library(scworkbench)
source(system.file("standard_profile", "activate.R", package = "scworkbench"))
scwb_standard_profile_activate("/opt/standard_profile_installation_receipt.json")
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 79L)
```

Before launching Honeybee, run the retained synthetic GPU gate inside the new
image on an allocated job with exactly one scheduler-visible CUDA device:

```bash
apptainer exec --nv --cleanenv /path/to/new-standard-profile-arm64.sif \
  env SCWB_LATENT_PYTHON=/opt/pyenv/bin/python \
  Rscript /opt/operation_packs/scwbLatent/tests/composite/run_scvi_gpu_smoke.R
```

Use the site's actual container executable and scheduler-provided device setup.
Do not seize a GPU from the Council model server. The script must end with
`SCVI_GPU_SMOKE_PASS`; CPU fallback or an unavailable-GPU stop is not a pass.

The current seven-pack lock is `inst/standard_profile/profile.json`. It pins
PyBench `f3100248ff48b07cfcf8b35652534c91958a65ac` and the following pack sources:

| Package | Version | Commit | Operations |
| --- | --- | --- | ---: |
| scwbStatistics | 0.1.10 | 8d572629770cf7285937ed333dfff2c0d0f6af7e | 14 |
| scwbGenePrograms | 0.1.2 | 4aa4523aa6758db9268e3e382484e711e2ccc416 | 12 |
| scwbRNA | 0.1.0 | b53f84b604ca6435540549ff1567cd2340249f41 | 5 |
| scwbRepresentation | 0.1.1 | a94e0cf30d94c5b5b3bb07bae60342d16c6e4f2b | 7 |
| scwbTrajectory | 0.1.6 | d6f9f51920f81669b75d0eb529cd1109a0584f49 | 27 |
| scwbLatent | 0.1.6 | 86f7a3e846658b51e5539cecfe3fb761a6a2914a | 6 |
| scwbATAC | 0.1.3 | 04e0a3a0702acceee50a09d330ae8e696fdf91b7 | 3 |

This is 74 packed operations plus five core operations, 79 total. The lock's
SHA-256 is `2e2001bec399c3c4f49c1cdfb59fc4265ddc256e605a626772be06123b315f0e`.
Core version is 0.1.14; the builder records the actual accepted core HEAD,
including documentation-only release commits. It does not substitute the
profile's historical `core_start_commit` for the release revision.

Networks is a separately installed optional pack with nine operations. Its
source is pinned by `optional_networks.json`; it is outside the standard lock
and receipt. Only an explicitly scoped build with `SCWB_OPTIONAL_NETWORKS=1`
includes its source-verified installation and
`/opt/optional_networks_installation_receipt.json`. Explicit activation with
`scworkbench::wb_operation_pack_load("scwbNetworks")` gives 14 operations with
core alone, or 88 with the standard profile. Installing never activates it.
The narrow paper release uses the seven-pack profile without optional packs.
Private analysis runtimes and unmerged pack candidates are separate release
choices and are not pulled in by this lock.

For a native AMD64 collaborator refresh, the latest qualified local dependency
base is `scworkbench-paper-release-amd64-20261119.sif`,
recorded SHA-256
`8e7425e732f6de635ca188c9e41b63ccd0ead28cc931103eb9ab7730ca2acd2a`.
Verify the actual base bytes before building. Choose fresh image/context paths,
reserve space for the unpacked base, compression temporary files and the new
image, and generate new final-path receipts. Preserve prior images and evidence.
This AMD64 artifact is separate from the historical Arrhenius ARM64/CUDA runtime;
an ARM64 refresh requires a native ARM64 builder and same-architecture base.
No scientific dependency upgrade, fit, biological rerun, full-suite pass or
physical GPU qualification is implied. Ordinary bundle open is readiness,
not a deep physical audit.

For packaging-only checks, run `tests/profile/run_standard_profile_matrix.R` with
`SCWB_PROFILE_CATALOG_ONLY=1`. This retains installer/identity/activation/negative/
rollback/idempotence checks while skipping scientific dispatch and lifecycle runs.
The default matrix still selects its scientific lifecycle checks.

## Local Statistics update, 25 November 2026

This isolated 79-operation tuple adds the reviewed membership-contrast and
grouped detection operations. It retains the paper operator/capsule guidance,
but is a new local AMD64 build rather than a replacement for the frozen
November 19 paper image or its reviewer kit. The other six packs and PyBench
are unchanged. Local source pins do not imply canonical integration or upload.
