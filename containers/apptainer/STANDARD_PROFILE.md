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

The current profile retains Statistics 0.1.6 at
05c49d86447ffafe966936e5c1a92f8a607e00b2, PyBench 608066e and every other pack
pin: 68 packed plus five core operations (73 total). The required engine ancestry
anchor remains e5622ddb4983e61ca0c9470dd1ea352a67f77cd3. The accepted staged-model source-authority
core is 31e3ab26305d0b9fe305edc513cd9d0aee8c6983; packaging descendants retain
identical R/src sources to that pin. Latent stays at qualified 9e98f1f rather than
README-only remote 328b677. No scientific method/dependency/GPU asset changed.

For this native AMD64 refresh, use the November5 source-tables-statistics SIF
(SHA256 7f722b5df0ed3d1eba1178a5219a64584c46c4ed7161267be7e75c9cf6ca32e7).
Preserve every remaining older image and choose new November6 output/context
names with a `-recovery-validation` suffix. Record actual new labels, checksum,
final-path receipt and installed recovery/fallback/corruption/recipient checks.
Reuse accepted numerical/model/GPU/scVI/PeakVI evidence; no new fits/full suite
or original-study speedup is implied. The unchanged old model-payload atomicity
test has a disclosed identical baseline failure, not a qualified pass.

For packaging-only checks, run `tests/profile/run_standard_profile_matrix.R` with
`SCWB_PROFILE_CATALOG_ONLY=1`. This retains installer/identity/activation/negative/
rollback/idempotence checks while skipping scientific dispatch and lifecycle runs.
The default matrix still selects its scientific lifecycle checks.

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
