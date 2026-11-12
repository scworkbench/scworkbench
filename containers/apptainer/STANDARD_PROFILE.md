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

Update the source repositories first:

```bash
git -C /path/to/scworkbench pull --ff-only origin master
git -C /path/to/pybench pull --ff-only origin main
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
test. This is not ARM64 scientific/performance qualification. Existing timings
belong to their documented host runtime; fast-path eligibility can differ with
R, jsonlite and backend versions. No full scientific benchmark is run by this helper.

Activate explicitly in each analysis R process:

```r
library(scworkbench)
source(system.file("standard_profile", "activate.R", package = "scworkbench"))
scwb_standard_profile_activate("/opt/standard_profile_installation_receipt.json")
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 74L)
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

The November 11 collaborator refresh packages accepted runtime core
`a5b12596f13abb07c5dd1948af4af83eeb94b038` without changing production R/src
or scientific Python bytes. Statistics is pinned to accepted 0d42 (version 0.1.7,
12 operations). The other six standard packs retain their published accepted
pins, including Representation a94, the successor to stale local 918ae.
The standard profile remains exactly seven packs: 69 packed plus five core,
74 total. PyBench remains 608066e77583a37d9187a7bb5c8a5c49c082b17d.

Networks e540 is a separately installed OPTIONAL pack with nine operations.
It is not part of standard activation, the standard profile lock or its receipt.
Build with SCWB_OPTIONAL_NETWORKS=1 to include the source-verified optional
installation and /opt/optional_networks_installation_receipt.json. Explicitly
activate it with scworkbench::wb_operation_pack_load("scwbNetworks"); core alone
then has 14 operations, or the activated standard profile plus Networks has 83.
Installing it never activates it. Its lock and receipt record exact source and
installed instance identities separately from the seven-pack standard profile.

Reuse the November 8 AMD64 CUDA-capable dependency base, SHA256
`4d9058632f53193297952c77fca551f91b4a25f6446b3b26ca5445a2ac05d197`.
Choose fresh 20261111-networks-table-batching image/context paths and generate
new final-path receipts. Preserve all prior images/evidence. No scientific
dependency upgrade, new fit, biological rerun, full-suite pass or new physical
GPU qualification is implied. Existing accepted scVI/PeakVI/query-decode and
ruptures paths remain. The inherited model-payload atomicity fixture baseline
failure remains disclosed; ordinary open is readiness, not a deep audit.

For packaging-only checks, run `tests/profile/run_standard_profile_matrix.R` with
`SCWB_PROFILE_CATALOG_ONLY=1`. This retains installer/identity/activation/negative/
rollback/idempotence checks while skipping scientific dispatch and lifecycle runs.
The default matrix still selects its scientific lifecycle checks.
