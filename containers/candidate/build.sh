#!/usr/bin/env bash
set -euo pipefail
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
root=$(cd -- "$here/../.." && pwd)
cd "$root"

preflight() {
    [[ $(uname -m) == x86_64 && $(id -u) != 0 ]] ||
        { echo 'A native AMD64 Linux runner with an ordinary user is required.' >&2; return 1; }
    local failed=0 tool path blocks
    for tool in docker apptainer crane oras python3 git jq curl flock tar sha256sum; do
        command -v "$tool" >/dev/null || { echo "Missing tool: $tool" >&2; failed=1; }
    done
    for path in "$@"; do
        blocks=$(df -B1 --output=avail "$path" | tail -n 1)
        printf 'Available bytes on %s: %s\n' "$path" "$blocks"
        if (( blocks < 34 * 1024 ** 3 )); then
            echo "34 GiB required before build: $path" >&2
            failed=1
        fi
    done
    local endpoint storage
    if command -v docker >/dev/null; then
        endpoint=${DOCKER_HOST:-$(docker context inspect --format '{{.Endpoints.docker.Host}}')}
        [[ $endpoint == unix://* ]] || { echo 'A local Docker daemon is required.' >&2; return 1; }
        if storage=$(docker info --format '{{.DockerRootDir}}'); then
            [[ $(docker info --format '{{.OSType}}/{{.Architecture}}') == linux/x86_64 ]] ||
                { echo 'A native AMD64 Docker daemon is required.' >&2; return 1; }
            blocks=$(df -B1 --output=avail "$storage" | tail -n 1)
            printf 'Available bytes on Docker storage %s: %s\n' "$storage" "$blocks"
            (( blocks >= 34 * 1024 ** 3 )) || failed=1
            local builder
            builder=$(docker buildx inspect default) || return 1
            [[ $builder =~ Driver:[[:space:]]+docker[[:space:]] ]] ||
                { echo 'The local default Buildx docker driver is required.' >&2; return 1; }
        else
            failed=1
        fi
    fi
    return "$failed"
}

assert_digest() { [[ $1 =~ ^sha256:[0-9a-f]{64}$ ]]; }

candidate() {
    local output=$1 scratch=$2 repo=$3 tag=$4
    mkdir "$scratch/tmp" "$scratch/oci-work" "$scratch/sif-work"
    export APPTAINER_TMPDIR="$scratch/tmp" APPTAINER_DISABLE_CACHE=1
    local base commit oci_digest oci_ref sif_repo sif_digest sif_ref sif_sha readback_sha
    base=$(jq -er .base "$here/sources.json")
    commit=$(git rev-parse HEAD)
    local plat
    plat=$(jq -er .platform "$here/sources.json")
    python3 "$here/prepare.py" "$scratch/source"
    docker buildx build --builder default --platform "$plat" --pull \
        --provenance=false --sbom=false --push --tag "$repo:$tag" \
        --build-arg "BASE_IMAGE=$base" --build-arg "PIPELINE_COMMIT=$commit" \
        --metadata-file "$output/buildx.json" "$scratch/source/context"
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
          smoke:{oci:"passed",sif:"passed"}}' > "$output/qualified.json"
}

docker_smoke() {
    local image=$1 work=$2 output=$3 mode suffix
    local -a run=(docker run --rm --read-only --network none --cap-drop ALL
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
}

sif_smoke() {
    local image=$1 work=$2 output=$3 mode suffix
    local -a run=(apptainer exec --containall --cleanenv --no-mount cwd,home --pwd /work)
    local image_dir=/opt/scworkbench-image
    "${run[@]}" "$image" /opt/pyenv/bin/python "$image_dir/installed.py" --verify > "$output/sif-installed.json"
    for mode in write read; do
        suffix=
        [[ $mode == write ]] || suffix=:ro
        "${run[@]}" --bind "$work:/work$suffix" "$image" \
            Rscript --vanilla "$image_dir/smoke.R" "$mode" /work/smoke.bundle |
            tee "$output/sif-$mode.log"
    done
}

case ${1:-} in
    preflight)
        preflight "${2:-.}"
        ;;
    guarded)
        shift
        candidate "$@"
        ;;
    build)
        [[ $# == 5 ]] || { echo "Usage: $0 build EVIDENCE NEW_SCRATCH PRIVATE_OCI_REPO UNIQUE_TAG" >&2; exit 2; }
        [[ -z $(git status --porcelain) ]] || { echo 'A clean pipeline checkout is required.' >&2; exit 1; }
        output=$(realpath -m -- "$2")
        scratch=$(realpath -m -- "$3")
        repo=$4 tag=$5
        [[ $repo =~ ^[a-zA-Z0-9.:_-]+/[a-zA-Z0-9_./-]+$ && $tag =~ ^ci-[A-Za-z0-9_.-]+$ ]]
        preflight "$(dirname "$scratch")" "$(dirname "$output")"
        # Serialize local candidate builds that share a scratch parent; CI has a resource group too.
        exec 9>>"$(dirname "$scratch")/.scworkbench-image.lock"
        flock -n 9
        mkdir "$output"
        mkdir -m 700 "$scratch"
        storage=$(docker info --format '{{.DockerRootDir}}')
        python3 "$here/guard.py" "$output/guard.json" "$scratch" "$storage" \
            bash "$here/build.sh" guarded "$output" "$scratch" "$repo" "$tag" 2>&1 | tee "$output/build.log"
        ;;
    *)
        echo "Usage: $0 preflight [SCRATCH_PARENT] | build EVIDENCE NEW_SCRATCH PRIVATE_OCI_REPO UNIQUE_TAG" >&2
        exit 2
        ;;
esac
