# AMD64 CUDA image candidates

The OCI image and Apptainer SIF share one build. The recipe stages exact Git
commits, builds and tests an OCI image, then converts its registry digest to
SIF and repeats the same smoke. The smoke uses twelve synthetic cells. It
explicitly activates packs, promotes a score vector, opens the bundle again,
uses the retained vector to select cells for an RNA operation, promotes the
results, finalizes the bundle, and inspects it in a fresh read-only process.
A separate synthetic CUDA smoke trains scVI and PeakVI, runs scVI query
encoding and decoding and PeakVI projection, and checks observed device and
batch records. Both formats then reopen those outputs read-only without a GPU.

[sources.json](sources.json) starts with the November 26 published tuple and
adds Networks at its separately published pin. Its igraph 2.3.3 dependency is
already in the shared R lock and the retained November SIF. Pack activation
derives the catalog through the installed manifests and stays explicit.
SCENIC+ uses a separate, qualified Python 3.11 environment, separately supplied
genomic resources and backend terms. It remains outside this image. The CUDA
environment uses the existing Linux AMD64 R and fullstack CUDA 12.4 Python
locks, including PyTorch 2.6.0+cu124. There is no CPU-only release profile in
this recipe. Shiny and agent clients
are separate projects. Workflow-specific references and external datasets are
user inputs.

## Build and check from a clean checkout

Use a native AMD64 Linux machine under an ordinary account with local Docker
Engine and the default Buildx Docker driver, Apptainer, crane, ORAS 1.3,
Python 3, Git, jq, curl and util-linux. The local daemon needs to see the same
scratch paths and its storage path must be accessible to the disk preflight.
Use a compatible NVIDIA driver and a Docker daemon with the NVIDIA runtime
configured. See the [NVIDIA Container Toolkit setup guide](https://docs.nvidia.com/datacenter/cloud-native/container-toolkit/install-guide.html)
or [Docker Snap GPU notes](https://github.com/canonical/docker-snap#nvidia-support)
for the relevant installation. Use one allocated device for both smoke runs.
Set `SCWB_GPU_DEVICE` to its index or GPU UUID when necessary; the script
otherwise uses the single device in `CUDA_VISIBLE_DEVICES`, or defaults to 0.
Use an approved private registry and existing read/write access. For Apptainer
with a Docker credential helper, supply authentication through its documented
environment or authfile mechanism. Git source staging uses existing SSH access
outside CI.

```sh
# Run in a clean checkout of the candidate branch.
# Both output paths must be new. Their parent must already exist.
containers/candidate/build.sh preflight /path/to/build-volume
containers/candidate/build.sh build /path/to/build-volume/evidence \
  /path/to/build-volume/job-scratch registry.example.org/private/scworkbench ci-local-001
jq . /path/to/build-volume/evidence/qualified.json
```

Use a unique candidate tag for each attempt. Start with at least 55 GiB free
on each monitored filesystem. The guard records disk headroom and stops the
candidate process group below 10 GiB. Use a dedicated local Docker daemon or a
dedicated runner to control competing storage use. A scratch job retains its
sources, smoke outputs and SIF. Evidence records both runtime measurements,
the pinned base and sources, component file identities, OS/R/Python package
versions, both registry digests and the SIF SHA-256. The base is pinned by
digest. Additional OS packages are selected from the base distribution's APT
repositories and recorded at build time. Rebuilds can resolve updated OS
packages. Release approval uses the already tested digests.
The fullstack installer has its own Docker layer so a failed pack install or
smoke can be retried without recompiling unchanged dependencies if the
builder retains its cache. A failed fullstack install does not cache that layer.

The lightweight source check is
`python3 containers/candidate/prepare.py /path/to/new-staging-directory`.
It stages sources and verifies component manifests, the shared protocol and
the fastmatch and fgsea archives without starting a container build.

### Local workstation without a candidate registry

Use `build-local` to test both products without crane, ORAS or registry
write access. The build still pulls the pinned base and fetches its pinned
sources and dependencies. It loads the Docker image into the local daemon,
tests it by image ID, and converts a saved archive of that image to SIF.
SingularityCE supports this [Docker archive input](https://docs.sylabs.io/guides/4.1/user-guide/appendix.html#docker-archive-bootstrap-agent).
Keep at least 60 GiB free on the monitored filesystems before starting.

```sh
# In the same terminal, when Docker access requires sudo:
sudo -v
export SCWB_DOCKER_SUDO=1 SCWB_SIF_ENGINE=singularity
containers/candidate/build.sh gpu-preflight-local
containers/candidate/build.sh preflight-local /path/to/build-volume
containers/candidate/build.sh build-local /path/to/build-volume/local-evidence \
  /path/to/build-volume/local-scratch
```

Leave `SCWB_DOCKER_SUDO` unset if your account can use Docker directly.
Only Docker commands use `sudo -n`; never run the whole script as root.
If credentials expire during a long build, refresh them in the same
terminal. Set `SCWB_SIF_ENGINE=apptainer` or leave it unset to use Apptainer.
The local receipt is `local-evidence/local-qualified.json`. The Docker
archive and SIF stay in `local-scratch`. The Docker image ID is not an OCI
registry digest. Neither the local image nor its receipt is submitted to the
registry approval workflow.

If Buildx finished loading the image but qualification did not finish (for
example, the sudo ticket expired), renew it in your terminal and qualify the
already built Docker image:

```sh
sudo -v
containers/candidate/build.sh resume-local /path/to/new-evidence \
  /path/to/new-scratch /path/to/previous-job
```

The previous job must contain `evidence/buildx.json` and
`scratch/source/context/source-receipt.json`. Resume checks the loaded image
ID, revision and source lock before conversion. It does not rebuild, fetch
sources, or reuse partial smoke outputs. Use a checkout with the original
source lock and the same local backend settings as for `build-local`.

## GitLab activation

The image jobs are opt-in and run for image-relevant changes pushed to the
protected default branch. For a core runtime change, land the reviewed source
commit with a corresponding update to `sources.json`. The pipeline compares
runtime source trees before building. For a separate pack, update the
component commit, version and manifest hash in the lock once the reviewed
source commit is reachable from its project. Documentation-only changes do
not schedule the image jobs. The older source/package/research gates keep
their own schedules and evidence.

1. Assign a protected, project-locked shell runner tagged
   `scworkbench-image-amd64-cuda`. Set the runner's native AMD64 Docker, Buildx,
   NVIDIA GPU configuration, unprivileged Apptainer conversion and execution
   with `--nv`, crane and ORAS versions.
   Set `SCWB_IMAGE_SCRATCH` to an existing absolute path on adequate local
   storage. Run the preflight as the runner account. Verify the runner timeout
   allows a cold build and do a small approved private OCI push, digest pull,
   SIF conversion and ORAS push/readback on that runner.
2. Confirm the project registry is restricted to project members even if the
   source project is public. Verify upload size limits, quota, OCI/ORAS
   artifact support and retention for `$CI_REGISTRY_IMAGE/candidates` and
   its `sif` child using the job token. Keep candidate tags and evidence for
   the approval window. Keep approved tags and their digests under the
   release retention policy. Quota planning should include a single SIF layer
   of several GiB, multiple retained candidates, and transient build layers.
3. Verify each GitLab source project grants the pipeline identity access to
   the pinned commit. Configure its CI job-token allowlist if required,
   including for the private ReferenceMap project. The workflow fetches
   immutable commits and uses the built-in CI job token.
4. Protect the `scworkbench-image-release` environment and restrict deployments
   to authorized approvers. Set protected `SCWB_IMAGE_CI_ENABLED=1` only after
   the runner, registry and access checks pass. The first reviewed image
   change on the protected default branch then schedules a candidate.

The approval job consumes the same pipeline's qualification evidence. It
rechecks the two digests and the SIF blob identity before tagging them
`approved-<pipeline commit>` in the project registry. A partial registry write
can be retried with the same evidence. Treat the pair as approved once
`approved.json` exists and both tags resolve to the recorded digests. A
separate authorized distribution can copy those digests as-is. See
[GitLab protected environments](https://docs.gitlab.com/ci/environments/protected_environments/),
[CI job token allowlists](https://docs.gitlab.com/ci/jobs/ci_job_token/), and
[Apptainer OCI support](https://apptainer.org/docs/user/main/docker_and_oci.html).

## Quick start

Use the OCI digest and SIF SHA-256 from the approved evidence. Set
`OCI_REF` to the full OCI repository and digest, and `SIF_PATH` to the verified
SIF file. If the SIF is in an OCI registry, use `oras pull "$SIF_REF"` from a
fresh download directory and check `sha256sum "$SIF_PATH"` against the receipt.

```sh
mkdir -p inputs outputs

docker run --rm -it --runtime=nvidia --gpus device=0 --read-only --tmpfs /tmp:rw,mode=1777 \
  --user "$(id -u):$(id -g)" -e HOME=/tmp --workdir /work \
  --mount "type=bind,src=$PWD/inputs,dst=/input,readonly" \
  --mount "type=bind,src=$PWD/outputs,dst=/work" "$OCI_REF"

apptainer exec --nv --containall --cleanenv --no-mount cwd,home --pwd /work \
  --bind "$PWD/inputs:/input:ro" --bind "$PWD/outputs:/work" \
  "$SIF_PATH" R --vanilla
```

Activate the packs in each R process that runs packed operations.

```r
library(scworkbench)
source("/opt/scworkbench-image/activate.R")
profile <- scwb_image_activate()
profile$operations
```

For scVI and PeakVI GPU operations, set `use_gpu = TRUE`. The image has CUDA
libraries, but it does not replace the host driver or change operation defaults.

The image also provides `/opt/scworkbench-image/smoke.R`. Run it with
`Rscript --vanilla` and arguments `write /work/smoke.bundle` in a fresh
writable output mount. Start a second process with the output directory
mounted read-only and arguments `read /work/smoke.bundle`.

## Future qualification

ARM64 requires a native runner, its own verified base digest, R and Python
dependency and wheel resolution, native BPCells/compiled library builds,
and the same digest conversion and CUDA smoke on actual ARM64 hardware.
