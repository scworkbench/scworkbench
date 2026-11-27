#!/usr/bin/env bash
set -euo pipefail
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
root=$(cd -- "$here/../.." && pwd)
cd "$root"

docker_cmd=(docker)
sif_engine=apptainer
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
    local failed=0 tool path blocks required=34
    local -a required_tools=(docker "$sif_engine" python3 git jq curl flock tar sha256sum)
    if [[ $mode == local ]]; then
        required=42
        if [[ ${docker_cmd[0]} == sudo ]]; then required_tools+=(sudo); fi
    else
        required_tools+=(crane oras)
    fi
    for tool in "${required_tools[@]}"; do
        command -v "$tool" >/dev/null || { echo "Missing tool: $tool" >&2; failed=1; }
    done
    for path in "$@"; do
        blocks=$(df -B1 --output=avail "$path" | tail -n 1) || return 1
        printf 'Available bytes on %s: %s\n' "$path" "$blocks"
        if (( blocks < required * 1024 ** 3 )); then
            echo "$required GiB required before build: $path" >&2
            failed=1
        fi
    done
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
            (( blocks >= required * 1024 ** 3 )) || failed=1
            local builder
            builder=$("${docker_cmd[@]}" buildx inspect default) || return 1
            [[ $builder =~ Driver:[[:space:]]+docker[[:space:]] ]] ||
                { echo 'The local default Buildx docker driver is required.' >&2; return 1; }
        else
            failed=1
        fi
    fi
    return "$failed"
}

assert_digest() { [[ $1 =~ ^sha256:[0-9a-f]{64}$ ]]; }

prepare_candidate() {
    local scratch=$1
    mkdir "$scratch/tmp" "$scratch/oci-work" "$scratch/sif-work"
    export APPTAINER_TMPDIR="$scratch/tmp" APPTAINER_DISABLE_CACHE=1
    if [[ $sif_engine == singularity ]]; then
        export SINGULARITY_TMPDIR="$scratch/tmp" SINGULARITY_DISABLE_CACHE=1
    fi
    python3 "$here/prepare.py" "$scratch/source"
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
        '{status:"passed",pipeline_commit:$commit,platform:$platform,oci:$oci,
          sif:$sif,sif_sha256:$sha,installed_receipt_sha256:$tuple,
          smoke:{oci:"passed",sif:"passed",graph:"passed",umap:"passed"}}' > "$output/qualified.json"
}

candidate_local() {
    local output=$1 scratch=$2 commit tag image_id archive
    commit=$(git rev-parse HEAD)
    tag="scworkbench-local:$(printf '%s' "$scratch" | sha256sum | cut -c 1-24)"
    prepare_candidate "$scratch"
    build_oci "$output" "$scratch" --load --tag "$tag"
    image_id=$("${docker_cmd[@]}" image inspect --format '{{.Id}}' "$tag")
    assert_digest "$image_id"
    [[ $("${docker_cmd[@]}" image inspect --format '{{.Os}}/{{.Architecture}}' "$image_id") == linux/amd64 ]]

    docker_smoke "$image_id" "$scratch/oci-work" "$output"
    archive="$scratch/scworkbench.docker.tar"
    "${docker_cmd[@]}" image save "$image_id" > "$archive"
    "$sif_engine" build "$scratch/scworkbench.sif" "docker-archive:$archive"
    sif_smoke "$scratch/scworkbench.sif" "$scratch/sif-work" "$output"
    cmp "$output/oci-installed.json" "$output/sif-installed.json"
    jq -e --arg commit "$commit" '.pipeline_commit == $commit' "$output/oci-installed.json" >/dev/null
    jq -n --arg commit "$commit" --arg id "$image_id" --arg engine "$sif_engine" \
        --arg archive_sha "$(sha256sum "$archive" | cut -d ' ' -f 1)" \
        --arg sif_sha "$(sha256sum "$scratch/scworkbench.sif" | cut -d ' ' -f 1)" \
        '{status:"passed",scope:"local",pipeline_commit:$commit,docker_image_id:$id,
          docker_archive_sha256:$archive_sha,sif_sha256:$sif_sha,sif_engine:$engine,
          smoke:{docker:"passed",sif:"passed",graph:"passed",umap:"passed"}}' > "$output/local-qualified.json"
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
}

case ${1:-} in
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
    build|build-local)
        mode=registry next=guarded
        args=()
        if [[ $1 == build-local ]]; then
            [[ $# == 3 ]] || { echo "Usage: $0 build-local EVIDENCE NEW_SCRATCH" >&2; exit 2; }
            mode=local next=guarded-local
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
        echo "Usage: $0 preflight[-local] [SCRATCH_PARENT] | build-local EVIDENCE NEW_SCRATCH | build EVIDENCE NEW_SCRATCH PRIVATE_OCI_REPO UNIQUE_TAG" >&2
        exit 2
        ;;
esac
