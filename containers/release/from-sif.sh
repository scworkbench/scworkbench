#!/usr/bin/env bash
# GitHub-hosted Linux runner. Only process the approved release's verified SIF.
set -euo pipefail
export LC_ALL=C
trap 'echo "Release verification failed at line $LINENO" >&2' ERR
tag=${GITHUB_REF_NAME:?}
[[ $tag =~ ^scwb-v[0-9]+\.[0-9]+\.[0-9]+-rc\.[0-9]+$ ]]
here=$(cd "$(dirname "$0")" && pwd)
[[ "$(git rev-parse "$tag^{commit}")" == "$GITHUB_SHA" ]]
digest=$(git for-each-ref --format='%(contents)' refs/review/approved | sed -n 's/^Assets-SHA256: //p')
approval=$(git for-each-ref --format='%(contents)' refs/review/approved | sed -n 's/^Evidence-SHA256: //p')
[[ $digest =~ ^[0-9a-f]{64}$ && $approval =~ ^[0-9a-f]{64}$ ]]
mkdir "$RUNNER_TEMP/preview"
cd "$RUNNER_TEMP/preview"
repo=scworkbench/scworkbench
draft=$(gh api "repos/$repo/releases" --jq ".[]|select(.draft and .tag_name==\"$tag\")|.id")
[[ $draft =~ ^[0-9]+$ ]]
gh api "repos/$repo/releases/$draft/assets?per_page=100" --jq '.[]|[.name,.id]|@tsv' >assets.tsv
get_asset() {
  echo "Retrieving $1"
  local id
  id=$(awk -v n="$1" '$1==n {print $2}' assets.tsv)
  [[ $id =~ ^[0-9]+$ ]]
  gh api -H 'Accept: application/octet-stream' "repos/$repo/releases/assets/$id" >"$1"
}
get_asset SHA256SUMS
echo "$digest  SHA256SUMS" | sha256sum -c -
while read -r hash file;do
  [[ $hash =~ ^[0-9a-f]{64}$ && $file =~ ^[a-zA-Z0-9][a-zA-Z0-9_.-]*$ ]]
  get_asset "$file"
done <SHA256SUMS
sha256sum -c SHA256SUMS
python3 "$here/compliance/check.py" compliance.tar.gz "$approval"
[[ "$(jq -r .core_source_commit receipt.json)" == "$GITHUB_SHA" ]]
rm -f ubuntu-sources-*.tar compliance.tar.gz
for part in scworkbench.sif.part-*; do cat "$part" >>runtime.sif; rm "$part"; done
echo "$(cut -d' ' -f1 image.sha256)  runtime.sif" | sha256sum -c -
sudo apt-get update -qq
sudo apt-get install -y --no-install-recommends squashfs-tools pigz skopeo
# This runner is ephemeral. Only the scratch image and temporary files are removed.
df -h .
# Hosted runners may have less free space than the extracted filesystem.
# Reclaim unused SDKs only on the fresh GitHub-hosted job VM.
if [[ ${RUNNER_ENVIRONMENT:-} == github-hosted && $(df --output=avail -BG . |tail -1|tr -dc 0-9) -lt 38 ]]; then
  sudo rm -rf -- /usr/local/lib/android/sdk /usr/share/dotnet /opt/ghc
fi
sudo unsquashfs -o 32768 -no-progress -d filesystem runtime.sif
rm runtime.sif
[[ "$(jq -r .CoreCommit filesystem/.singularity.d/labels.json)" == "$GITHUB_SHA" ]]
mkdir -p stage/.singularity.d
cp filesystem/.singularity.d/labels.json stage/.singularity.d/
mkfifo hash
sha256sum <hash >diffid &
hasher=$!
sudo tar --numeric-owner --format=gnu -cf - -C filesystem . |tee hash |pigz -p 2 -2 -n >layer.gz
wait "$hasher"
sudo rm -rf -- "$RUNNER_TEMP/preview/filesystem"
python3 "$here/oci.py"
jq -r '.manifests[0].digest' oci/index.json >oci.digest
skopeo copy oci:oci:candidate docker-daemon:scworkbench:preview
test "$(docker image inspect scworkbench:preview --format '{{index .RootFS.Layers 0}}')" = "sha256:$(cut -d' ' -f1 diffid)"
docker run --rm --network none --user 1000:1000 scworkbench:preview bash /opt/scworkbench/containers/release/qualify.sh 2>&1 |tee docker.log
diff <(tail -4 qualification.log) <(tail -4 docker.log)
docker image rm scworkbench:preview
tar cf - oci |split -b 1500M -d - scworkbench.oci.tar.part-
sha256sum docker.log oci.digest scworkbench.oci.tar.part-* >DOCKER-SHA256SUMS
gh release upload "$tag" -R "$repo" docker.log oci.digest scworkbench.oci.tar.part-* DOCKER-SHA256SUMS
export REGISTRY_AUTH_FILE="$RUNNER_TEMP/auth.json"
trap 'rm -f "$REGISTRY_AUTH_FILE"' EXIT
printf '%s' "$GH_TOKEN" | skopeo login --username "$GITHUB_ACTOR" --password-stdin ghcr.io
ref="ghcr.io/$repo:$tag"
if skopeo inspect --raw "docker://$ref" >previous.json 2>check.log;then
  [[ sha256:$(sha256sum previous.json|cut -d' ' -f1) == "$(cat oci.digest)" ]]
else
  grep -Eiq 'manifest unknown|name unknown|manifest_unknown|name_unknown' check.log || { cat check.log;exit 1; }
  skopeo copy --preserve-digests oci:oci:candidate "docker://$ref"
fi
[[ sha256:$(skopeo inspect --raw "docker://$ref"|sha256sum|cut -d' ' -f1) == "$(cat oci.digest)" ]]
