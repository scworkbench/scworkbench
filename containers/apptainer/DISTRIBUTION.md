# Build a native scworkbench distribution

## Obtain the sources

Start in an empty working directory on a Linux build host with Git, Bash,
jq, rsync, R with jsonlite, and Singularity with fakeroot. Use full clones.
The installer checks commit ancestry and needs the pinned pack revisions.

```bash
set -e
git clone https://github.com/scworkbench/scworkbench.git
git clone https://github.com/scworkbench/pybench.git
distribution=scworkbench/inst/distribution/manifest.json
git -C pybench checkout --detach "$(jq -r .pybench_source_commit "$distribution")"
mkdir operation_packs
for name in $(jq -r '.packs[].package' "$distribution"); do
  git clone "https://github.com/scworkbench/$name.git" "operation_packs/$name"
done
Rscript --vanilla scworkbench/inst/ci/validate_release_metadata.R scworkbench pybench
```

## Stage enrichment dependencies

The distribution builder uses curl to fetch fastmatch 1.1-8 from CRAN and
fgsea 1.34.2 from Bioconductor for the scwbTrajectory enrichment operation.
It checks both SHA-256 digests and compiles the packages on the build host's
native architecture inside the image. For offline builds, copy the verified
`r_sources` directory from an earlier build context to the build host and
set `SCWB_R_SOURCE_DIR` to its absolute path before running the builder.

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

The base supplies dependencies. Install the pinned packs into a new
image using the same source directories. The build host must match the
architecture of the base.

```bash
bash scworkbench/containers/apptainer/build_distribution.sh \
  "$base" "$PWD/scworkbench.sif" "$PWD/pybench" "$PWD/operation_packs" "$PWD/distribution-context"
sha256sum scworkbench.sif
```

Compare the digest with the provider's recorded checksum when transferring
a built image. Continue with the [first analysis](../../README.md#run-your-first-analysis).

## Updating an existing image

Use an existing, working distribution SIF of the same architecture as the
dependency base. For Arrhenius, use the ARM64 image that already includes
ruptures and the latent Python dependencies. This rebuild replaces core,
PyBench and the pinned packs; it does not reinstall the scientific stack.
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

Keep the pack repositories under one parent directory. The helper reads
their exact commits and manifest checksums from `inst/distribution/manifest.json`
and makes detached clean clones. Those commits must be available locally. Core
and PyBench must be clean; PyBench HEAD must match the distribution pin. Existing
output/context paths are never removed: choose new ones for each build.

On a native build node with fakeroot enabled:

```bash
bash /path/to/scworkbench/containers/apptainer/build_distribution.sh \
  /path/to/current-working-arm64-with-ruptures.sif \
  /path/to/new-distribution-arm64.sif \
  /path/to/pybench \
  /path/to/operation_packs \
  /path/to/new-build-context \
  > /path/to/new-distribution-build.log 2>&1
```

Use the existing cluster allocation/submission wrapper around this command.
Monitor with `tail -f /path/to/new-distribution-build.log`. The helper uses
`apptainer`, falling back to `singularity`; override with `SCWB_CONTAINER_ENGINE`.
Set `SCWB_PREPARE_ONLY=1` to inspect the source context and generated definition
without invoking the container runtime.

The context retains `distribution.def`, `build_sources.env`, pinned Git
clones and, after success, `image.sha256`. Labels and provenance are generated
from the actual core HEAD, distribution PyBench pin, distribution SHA-256 and base image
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
then runs the focused distribution activation/provenance/rollback/idempotence smoke
test. Scientific and performance qualification require separate runs.

## Choose packs in R

Installation leaves the catalog unchanged. Load any installed pack in the
current process, for example `wb_operation_pack_load("scwbReferenceMap")`.
See [distribution installation and activation](../../inst/distribution/README.md)
for individual activation and whole-image checks. The versioned manifest
records the selected sources. Image labels and the installation receipt
record the core revision and manifest digest. Check GPU execution separately
on supported hardware.
