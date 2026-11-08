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
SHA-256. There is no manually maintained core self-pin.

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
stopifnot(nrow(wb_operation_packs()) == 7L, length(wb_list_ops()) == 73L)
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

The November 8 capsule/open recovery release packages accepted core
`2a5e6b515de0bedbe0556e60d2c8eb7049f79959` as version 0.1.8. Packaging
descendants retain identical R/src files. The required ancestry anchor remains
`e5622ddb4983e61ca0c9470dd1ea352a67f77cd3`. Exact pack pins, manifest bytes,
PyBench and dependency stack are unchanged: 68 packed plus five core operations.

Capsule registration uses a coherent preparation graph and shared validation
observations. Default opens inspect durable metadata and recover recognized
actual work without revalidating every completed historical payload. Explicit
content/recipient reports and authenticated consuming owners retain full audits.
Unknown, incomplete or unsafe pending contents are preserved with diagnostics;
all pending entries are preflighted before cleanup. Additional sidecar/read trees
without exact ownership closure remain preserved. No persistent cache or new
recovery protocol is introduced. Scientific functions and dependencies are unchanged.

Use the November 7 combined-provenance AMD64 SIF as the dependency base, SHA256
`d1ac36e2b72cc4b447e9359e8128bdb23cbc175bbdcd9792be6735a0e5efad50`.
Choose fresh `20261108-capsule-open-recovery` output/context paths and generate a
fresh final-path installation receipt. Preserve prior images and evidence.
Qualification covers affected recovery/capsule mechanics and default-open costs;
accepted scientific/GPU evidence is reused. No new fits or full-suite pass is
implied. The inherited model-payload atomicity fixture baseline failure remains
disclosed. Study report-only recovery, recipient verification and reproduction
remain separate reviewed gates owned by the study Controller.

For packaging-only checks, run `tests/profile/run_standard_profile_matrix.R` with
`SCWB_PROFILE_CATALOG_ONLY=1`. This retains installer/identity/activation/negative/
rollback/idempotence checks while skipping scientific dispatch and lifecycle runs.
The default matrix still selects its scientific lifecycle checks.
