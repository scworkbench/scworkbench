# Native Standard-Profile Rebuild

## Obtain the sources

Start in an empty working directory on a Linux build host with Git, Bash,
jq, rsync, R with jsonlite, and Singularity with fakeroot. Use full clones.
The installer checks commit ancestry and needs the pinned pack revisions.

```bash
set -e
git clone https://github.com/scworkbench/scworkbench.git
git clone https://github.com/scworkbench/pybench.git
profile=scworkbench/inst/standard_profile/profile.json
git -C pybench checkout --detach "$(jq -r .pybench_source_commit "$profile")"
mkdir operation_packs
for name in $(jq -r '.packs[].package' "$profile"); do
  git clone "https://github.com/scworkbench/$name.git" "operation_packs/$name"
done
Rscript --vanilla scworkbench/inst/ci/validate_release_metadata.R scworkbench pybench
```

## Choose a dependency base

For an existing qualified SIF, set `base` to its absolute path and skip
bootstrap. For a fresh AMD64 dependency base, the following command uses
the pinned OCI image and downloads the required scientific dependencies.
Use new output paths outside the source trees. The bootstrap helper calls
Singularity directly. Set `SCWB_PREPARE_ONLY=1` for a staging check alone
and choose a different context path for the real build.

```bash
base="$PWD/base.sif"
bash scworkbench/containers/apptainer/build_fullstack.sh \
  "$PWD/bootstrap-sandbox" "$base" "$PWD/bootstrap-context"
```

The base supplies dependencies. Install the seven pinned packs into a new
image using the same source directories. The build host must match the
architecture of the base.

```bash
bash scworkbench/containers/apptainer/build_standard_profile.sh \
  "$base" "$PWD/scworkbench.sif" "$PWD/pybench" "$PWD/operation_packs" "$PWD/profile-context"
sha256sum scworkbench.sif
```

Compare the digest with the provider's recorded checksum when transferring
a built image. Continue with the [first analysis](../../README.md#run-your-first-analysis).

## Updating an existing image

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
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 77L)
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
PyBench `2a948e6da449e657c518cf3f154d8b1048543424` and the following pack sources:

| Package | Version | Commit | Operations |
| --- | --- | --- | ---: |
| scwbStatistics | 0.1.7 | 8f77737e200c7adc162c2d6718ba0b5d6221eda1 | 12 |
| scwbGenePrograms | 0.1.2 | 4aa4523aa6758db9268e3e382484e711e2ccc416 | 12 |
| scwbRNA | 0.1.0 | b53f84b604ca6435540549ff1567cd2340249f41 | 5 |
| scwbRepresentation | 0.1.1 | a94e0cf30d94c5b5b3bb07bae60342d16c6e4f2b | 7 |
| scwbTrajectory | 0.1.6 | d6f9f51920f81669b75d0eb529cd1109a0584f49 | 27 |
| scwbLatent | 0.1.6 | 86f7a3e846658b51e5539cecfe3fb761a6a2914a | 6 |
| scwbATAC | 0.1.3 | 04e0a3a0702acceee50a09d330ae8e696fdf91b7 | 3 |

This is 72 packed operations plus five core operations, 77 total. The lock's
SHA-256 is `f91925246adcddf1f75b863f69ab7ce99ec14d4777e7625a4141eca199a661c4`.
Core version is 0.1.12; the builder records the actual accepted core HEAD,
including documentation-only release commits. It does not substitute the
profile's historical `core_start_commit` for the release revision.

Networks is a separately installed optional pack with nine operations. Its
source is pinned by `optional_networks.json`; it is outside the standard lock
and receipt. Only an explicitly scoped build with `SCWB_OPTIONAL_NETWORKS=1`
includes its source-verified installation and
`/opt/optional_networks_installation_receipt.json`. Explicit activation with
`scworkbench::wb_operation_pack_load("scwbNetworks")` gives 14 operations with
core alone, or 86 with the standard profile. Installing never activates it.
The narrow paper release uses the seven-pack profile without optional packs.
Private analysis runtimes and unmerged pack candidates are separate release
choices and are not pulled in by this lock.

For a native AMD64 collaborator refresh, the latest qualified local dependency
base is `scworkbench-generic-collaborator-amd64-20261116-chromvar-fit-apply.sif`,
recorded SHA-256
`ada501d32c57785309a8aa665ede9d7e3e94520b27bdad560f1b4e9bda80ef01`.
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
