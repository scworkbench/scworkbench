#!/usr/bin/env bash
set -euo pipefail
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
root=$(cd -- "$here/../.." && pwd)
cd "$root"

docker_cmd=(docker)
sif_engine=apptainer
gpu_device=${SCWB_GPU_DEVICE:-${CUDA_VISIBLE_DEVICES:-0}}
[[ $gpu_device =~ ^([0-9]+|GPU-[a-fA-F0-9-]+|MIG-[a-fA-F0-9-]+)$ ]] ||
    { echo 'Set SCWB_GPU_DEVICE to one allocated NVIDIA GPU index or UUID.' >&2; exit 2; }
if [[ ${1:-} == *-local ]]; then
    case ${SCWB_DOCKER_SUDO:-0} in
        0) ;;
        1) docker_cmd=(sudo -n docker) ;;
        *) echo 'SCWB_DOCKER_SUDO must be 0 or 1.' >&2; exit 2 ;;
    esac
    sif_engine=${SCWB_SIF_ENGINE:-apptainer}
    case $sif_engine in
        apptainer|singularity) ;;
        *) echo 'SCWB_SIF_ENGINE must be apptainer or singularity.' >&2; exit 2 ;;
    esac
fi

preflight() {
    local mode=$1
    shift
    [[ $(uname -m) == x86_64 && $(id -u) != 0 ]] ||
        { echo 'A native AMD64 Linux runner with an ordinary user is required.' >&2; return 1; }
    local failed=0 tool path blocks required=55
    local -a required_tools=(docker "$sif_engine" python3 git jq curl flock tar sha256sum nvidia-smi)
    if [[ $mode == local ]]; then
        required=60
        if [[ ${docker_cmd[0]} == sudo ]]; then required_tools+=(sudo); fi
    else
        required_tools+=(crane oras)
    fi
    for tool in "${required_tools[@]}"; do
        command -v "$tool" >/dev/null || { echo "Missing tool: $tool" >&2; failed=1; }
    done
    (( failed == 0 )) || return "$failed"
    for path in "$@"; do
        blocks=$(df -B1 --output=avail "$path" | tail -n 1) || return 1
        printf 'Available bytes on %s: %s\n' "$path" "$blocks"
        if (( blocks < required * 1024 ** 3 )); then
            echo "$required GiB required before build: $path" >&2
            failed=1
        fi
    done
    (( failed == 0 )) || return "$failed"
    local endpoint storage
    if command -v docker >/dev/null; then
        endpoint=$("${docker_cmd[@]}" context inspect --format '{{.Endpoints.docker.Host}}') || return 1
        if [[ ${docker_cmd[0]} != sudo ]]; then endpoint=${DOCKER_HOST:-$endpoint}; fi
        [[ $endpoint == unix://* ]] || { echo 'A local Docker daemon is required.' >&2; return 1; }
        if storage=$("${docker_cmd[@]}" info --format '{{.DockerRootDir}}'); then
            [[ $("${docker_cmd[@]}" info --format '{{.OSType}}/{{.Architecture}}') == linux/x86_64 ]] ||
                { echo 'A native AMD64 Docker daemon is required.' >&2; return 1; }
            blocks=$(df -B1 --output=avail "$storage" | tail -n 1) || return 1
            printf 'Available bytes on Docker storage %s: %s\n' "$storage" "$blocks"
            if (( blocks < required * 1024 ** 3 )); then
                echo "$required GiB required before build: $storage" >&2
                return 1
            fi
            local builder
            builder=$("${docker_cmd[@]}" buildx inspect default) || return 1
            [[ $builder =~ Driver:[[:space:]]+docker[[:space:]] ]] ||
                { echo 'The local default Buildx docker driver is required.' >&2; return 1; }
        else
            failed=1
        fi
    fi
    (( failed == 0 )) && gpu_preflight
}

gpu_preflight() {
    local base
    nvidia-smi -L || return 1
    base=$(jq -er .base "$here/sources.json")
    "${docker_cmd[@]}" run --rm --network none --runtime=nvidia --gpus "device=$gpu_device" \
        -e NVIDIA_DRIVER_CAPABILITIES=compute,utility --entrypoint nvidia-smi "$base" -L ||
        { echo 'Docker cannot expose the selected NVIDIA GPU to the build qualification.' >&2; return 1; }
}

assert_digest() { [[ $1 =~ ^sha256:[0-9a-f]{64}$ ]]; }

prepare_runtime_dirs() {
    local scratch=$1
    mkdir "$scratch/tmp" "$scratch/oci-work" "$scratch/sif-work"
    export APPTAINER_TMPDIR="$scratch/tmp" APPTAINER_DISABLE_CACHE=1
    if [[ $sif_engine == singularity ]]; then
        export SINGULARITY_TMPDIR="$scratch/tmp" SINGULARITY_DISABLE_CACHE=1
    fi
}

prepare_candidate() {
    prepare_runtime_dirs "$1"
    python3 "$here/prepare.py" "$1/source"
}

build_oci() {
    local output=$1 scratch=$2
    shift 2
    local base commit plat
    base=$(jq -er .base "$here/sources.json")
    commit=$(git rev-parse HEAD)
    plat=$(jq -er .platform "$here/sources.json")
    "${docker_cmd[@]}" buildx build --builder default --platform "$plat" --pull \
        --provenance=false --sbom=false "$@" \
        --build-arg "BASE_IMAGE=$base" --build-arg "PIPELINE_COMMIT=$commit" \
        --metadata-file "$output/buildx.json" "$scratch/source/context"
}

candidate() {
    local output=$1 scratch=$2 repo=$3 tag=$4
    local commit plat oci_digest oci_ref sif_repo sif_digest sif_ref sif_sha readback_sha
    commit=$(git rev-parse HEAD)
    plat=$(jq -er .platform "$here/sources.json")
    prepare_candidate "$scratch"
    build_oci "$output" "$scratch" --push --tag "$repo:$tag"
    oci_digest=$(jq -er '."containerimage.digest"' "$output/buildx.json")
    assert_digest "$oci_digest"
    oci_ref="$repo@$oci_digest"
    [[ $(crane digest "$repo:$tag") == "$oci_digest" ]]
    crane config "$oci_ref" | jq -e '.os == "linux" and .architecture == "amd64"' >/dev/null

    docker_smoke "$oci_ref" "$scratch/oci-work" "$output"
    apptainer build --arch amd64 "$scratch/scworkbench.sif" "docker://$oci_ref"
    sif_smoke "$scratch/scworkbench.sif" "$scratch/sif-work" "$output"
    cmp "$output/oci-installed.json" "$output/sif-installed.json"
    jq -e --arg commit "$commit" '.pipeline_commit == $commit' "$output/oci-installed.json" >/dev/null
    sif_sha=$(sha256sum "$scratch/scworkbench.sif" | cut -d ' ' -f 1)
    sif_repo="$repo/sif"
    (cd "$scratch" && oras push "$sif_repo:$tag" \
        --artifact-type application/vnd.scworkbench.sif.v1 \
        --annotation "org.scworkbench.source.oci=$oci_digest" \
        scworkbench.sif:application/vnd.sylabs.sif.layer.v1.sif)
    sif_digest=$(oras manifest fetch --descriptor "$sif_repo:$tag" | jq -er .digest)
    assert_digest "$sif_digest"
    sif_ref="$sif_repo@$sif_digest"
    oras manifest fetch "$sif_ref" | jq -e --arg sha "sha256:$sif_sha" --arg oci "$oci_digest" '
        .annotations["org.scworkbench.source.oci"] == $oci and
        (.layers | length == 1 and .[0].digest == $sha and .[0].mediaType == "application/vnd.sylabs.sif.layer.v1.sif")' >/dev/null
    # Stream the registry blob back to prove storage integrity without a second SIF file.
    readback_sha=$(oras blob fetch --output - "$sif_repo@sha256:$sif_sha" | sha256sum | cut -d ' ' -f 1)
    [[ $readback_sha == "$sif_sha" ]]
    jq -n --arg commit "$commit" --arg platform "$plat" --arg oci "$oci_ref" \
        --arg sif "$sif_ref" --arg sha "$sif_sha" \
        --arg tuple "$(sha256sum "$output/oci-installed.json" | cut -d ' ' -f 1)" \
        '{status:"passed",pipeline_commit:$commit,platform:$platform,accelerator:"cuda",oci:$oci,
          sif:$sif,sif_sha256:$sha,installed_receipt_sha256:$tuple,
          smoke:{oci:"passed",sif:"passed",graph:"passed",umap:"passed",
            oci_cuda:"passed",sif_cuda:"passed"}}' > "$output/qualified.json"
}

candidate_local() {
    local output=$1 scratch=$2 commit tag image_id
    commit=$(git rev-parse HEAD)
    tag="scworkbench-local:$(printf '%s' "$scratch" | sha256sum | cut -c 1-24)"
    prepare_candidate "$scratch"
    build_oci "$output" "$scratch" --load --tag "$tag"
    image_id=$("${docker_cmd[@]}" image inspect --format '{{.Id}}' "$tag")
    qualify_local_image "$output" "$scratch" "$image_id" "$commit"
}

resume_local() {
    local output=$1 scratch=$2 prior=$3 commit image_id lock_sha
    commit=$(jq -er '.pipeline_commit | select(test("^[0-9a-f]{40}$"))' \
        "$prior/scratch/source/context/source-receipt.json")
    git merge-base --is-ancestor "$commit" HEAD
    lock_sha=$(sha256sum "$here/sources.json" | cut -d ' ' -f 1)
    jq -e --arg sha "$lock_sha" '.source_lock_sha256 == $sha' \
        "$prior/scratch/source/context/source-receipt.json" >/dev/null ||
        { echo 'Resume from a pipeline checkout with the same source lock as the built image.' >&2; return 1; }
    image_id=$(jq -er '."containerimage.config.digest"' "$prior/evidence/buildx.json")
    prepare_runtime_dirs "$scratch"
    qualify_local_image "$output" "$scratch" "$image_id" "$commit"
}

qualify_local_image() {
    local output=$1 scratch=$2 image_id=$3 commit=$4 archive lock_sha
    assert_digest "$image_id"
    [[ $("${docker_cmd[@]}" image inspect --format '{{.Os}}/{{.Architecture}}' "$image_id") == linux/amd64 ]]
    [[ $("${docker_cmd[@]}" image inspect --format '{{index .Config.Labels "org.opencontainers.image.revision"}}' "$image_id") == "$commit" ]]

    docker_smoke "$image_id" "$scratch/oci-work" "$output"
    lock_sha=$(sha256sum "$here/sources.json" | cut -d ' ' -f 1)
    jq -e --arg commit "$commit" --arg sha "$lock_sha" \
        '.pipeline_commit == $commit and .source_lock_sha256 == $sha' "$output/oci-installed.json" >/dev/null
    archive="$scratch/scworkbench.docker.tar"
    "${docker_cmd[@]}" image save "$image_id" > "$archive"
    "$sif_engine" build "$scratch/scworkbench.sif" "docker-archive:$archive"
    sif_smoke "$scratch/scworkbench.sif" "$scratch/sif-work" "$output"
    cmp "$output/oci-installed.json" "$output/sif-installed.json"
    jq -n --arg commit "$commit" --arg id "$image_id" --arg engine "$sif_engine" \
        --arg archive_sha "$(sha256sum "$archive" | cut -d ' ' -f 1)" \
        --arg sif_sha "$(sha256sum "$scratch/scworkbench.sif" | cut -d ' ' -f 1)" \
        '{status:"passed",scope:"local",pipeline_commit:$commit,accelerator:"cuda",docker_image_id:$id,
          docker_archive_sha256:$archive_sha,sif_sha256:$sif_sha,sif_engine:$engine,
          smoke:{docker:"passed",sif:"passed",graph:"passed",umap:"passed",
            docker_cuda:"passed",sif_cuda:"passed"}}' > "$output/local-qualified.json"
}

sdk_smoke() {
    local image=$1 output=$2 prefix=$3
    shift 3
    "$@" "$image" Rscript --vanilla -e '
      source(system.file("sdk", "operation-packs", "scripts", "current_graph_tutorial.R",
        package = "scworkbench", mustWork = TRUE))
    ' /work/sdk-graph | tee "$output/$prefix-sdk-graph.log"
    "$@" "$image" Rscript --vanilla -e '
      source(system.file("examples", "umap_fit_transform.R",
        package = "scwbRepresentation", mustWork = TRUE))
    ' | tee "$output/$prefix-sdk-umap.log"
}

docker_smoke() {
    local image=$1 work=$2 output=$3 mode suffix
    local -a run=("${docker_cmd[@]}" run --rm --read-only --network none --cap-drop ALL
        --user "$(id -u):$(id -g)" --tmpfs /tmp:rw,nosuid,nodev,mode=1777 -e HOME=/tmp --workdir /work)
    local image_dir=/opt/scworkbench-image
    "${run[@]}" "$image" /opt/pyenv/bin/python "$image_dir/installed.py" --verify > "$output/oci-installed.json"
    for mode in write read; do
        suffix=
        [[ $mode == write ]] || suffix=,readonly
        "${run[@]}" --mount "type=bind,src=$work,dst=/work$suffix" "$image" \
            Rscript --vanilla "$image_dir/smoke.R" "$mode" /work/smoke.bundle |
            tee "$output/oci-$mode.log"
    done
    sdk_smoke "$image" "$output" oci "${run[@]}" --mount "type=bind,src=$work,dst=/work"
    "${run[@]}" --runtime=nvidia --gpus "device=$gpu_device" -e NVIDIA_DRIVER_CAPABILITIES=compute,utility \
        --mount "type=bind,src=$work,dst=/work" "$image" \
        Rscript --vanilla "$image_dir/gpu-smoke.R" write /work/gpu-smoke 2>&1 | tee "$output/oci-cuda.log"
    "${run[@]}" --mount "type=bind,src=$work,dst=/work,readonly" "$image" \
        Rscript --vanilla "$image_dir/gpu-smoke.R" read /work/gpu-smoke | tee "$output/oci-cuda-read.log"
}

sif_smoke() {
    local image=$1 work=$2 output=$3 mode suffix
    local -a run=("$sif_engine" exec --containall --cleanenv --no-mount cwd,home --pwd /work)
    local image_dir=/opt/scworkbench-image
    "${run[@]}" "$image" /opt/pyenv/bin/python "$image_dir/installed.py" --verify > "$output/sif-installed.json"
    for mode in write read; do
        suffix=
        [[ $mode == write ]] || suffix=:ro
        "${run[@]}" --bind "$work:/work$suffix" "$image" \
            Rscript --vanilla "$image_dir/smoke.R" "$mode" /work/smoke.bundle |
            tee "$output/sif-$mode.log"
    done
    sdk_smoke "$image" "$output" sif "${run[@]}" --bind "$work:/work"
    "${run[@]}" --nv --env "CUDA_VISIBLE_DEVICES=$gpu_device" --bind "$work:/work" "$image" \
        Rscript --vanilla "$image_dir/gpu-smoke.R" write /work/gpu-smoke 2>&1 | tee "$output/sif-cuda.log"
    "${run[@]}" --bind "$work:/work:ro" "$image" \
        Rscript --vanilla "$image_dir/gpu-smoke.R" read /work/gpu-smoke | tee "$output/sif-cuda-read.log"
}

case ${1:-} in
    gpu-preflight-local)
        gpu_preflight
        ;;
    preflight|preflight-local)
        mode=registry
        if [[ $1 == preflight-local ]]; then mode=local; fi
        preflight "$mode" "${2:-.}"
        ;;
    guarded)
        shift
        candidate "$@"
        ;;
    guarded-local)
        shift
        candidate_local "$@"
        ;;
    guarded-resume-local)
        shift
        resume_local "$@"
        ;;
    build|build-local|resume-local)
        mode=registry next=guarded
        args=()
        if [[ $1 == build-local ]]; then
            [[ $# == 3 ]] || { echo "Usage: $0 build-local EVIDENCE NEW_SCRATCH" >&2; exit 2; }
            mode=local next=guarded-local
        elif [[ $1 == resume-local ]]; then
            [[ $# == 4 ]] || { echo "Usage: $0 resume-local EVIDENCE NEW_SCRATCH PREVIOUS_JOB" >&2; exit 2; }
            mode=local next=guarded-resume-local
            prior=$(realpath -e -- "$4")
            [[ -f $prior/evidence/buildx.json && -f $prior/scratch/source/context/source-receipt.json ]] ||
                { echo 'Previous job lacks its Buildx metadata or source receipt.' >&2; exit 1; }
            args=("$prior")
        else
            [[ $# == 5 ]] || { echo "Usage: $0 build EVIDENCE NEW_SCRATCH PRIVATE_OCI_REPO UNIQUE_TAG" >&2; exit 2; }
            [[ $4 =~ ^[a-zA-Z0-9.:_-]+/[a-zA-Z0-9_./-]+$ && $5 =~ ^ci-[A-Za-z0-9_.-]+$ ]]
            args=("$4" "$5")
        fi
        [[ -z $(git status --porcelain) ]] || { echo 'A clean pipeline checkout is required.' >&2; exit 1; }
        output=$(realpath -m -- "$2")
        scratch=$(realpath -m -- "$3")
        preflight "$mode" "$(dirname "$scratch")" "$(dirname "$output")"
        # Serialize local candidate builds that share a scratch parent; CI has a resource group too.
        exec 9>>"$(dirname "$scratch")/.scworkbench-image.lock"
        flock -n 9
        mkdir "$output"
        mkdir -m 700 "$scratch"
        storage=$("${docker_cmd[@]}" info --format '{{.DockerRootDir}}')
        guard_args=()
        if [[ ${docker_cmd[0]} == sudo ]]; then guard_args+=(--keep-tty); fi
        python3 "$here/guard.py" "$output/guard.json" "$scratch" "$storage" \
            "${guard_args[@]}" bash "$here/build.sh" "$next" "$output" "$scratch" "${args[@]}" 2>&1 |
            tee "$output/build.log"
        ;;
    *)
        echo "Usage: $0 preflight[-local] [SCRATCH_PARENT] | gpu-preflight-local | build-local EVIDENCE NEW_SCRATCH | resume-local EVIDENCE NEW_SCRATCH PREVIOUS_JOB | build EVIDENCE NEW_SCRATCH PRIVATE_OCI_REPO UNIQUE_TAG" >&2
        exit 2
        ;;
esac
