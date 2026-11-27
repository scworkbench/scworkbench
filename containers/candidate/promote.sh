#!/usr/bin/env bash
set -euo pipefail
evidence=$1
repo=$2
commit=$3
receipt="$evidence/qualified.json"
[[ $commit =~ ^[0-9a-f]{40}$ ]]
jq -e --arg commit "$commit" '
  .status == "passed" and .platform == "linux/amd64" and .pipeline_commit == $commit and
  .accelerator == "cuda" and
  .smoke == {oci:"passed",sif:"passed",graph:"passed",umap:"passed",oci_cuda:"passed",sif_cuda:"passed"} and
  (.sif_sha256 | test("^[0-9a-f]{64}$"))' "$receipt" >/dev/null
[[ $(jq -er .installed_receipt_sha256 "$receipt") == "$(sha256sum "$evidence/oci-installed.json" | cut -d ' ' -f 1)" ]]
cmp "$evidence/oci-installed.json" "$evidence/sif-installed.json"
oci=$(jq -er .oci "$receipt")
sif=$(jq -er .sif "$receipt")
oci_digest=${oci##*@}
sif_digest=${sif##*@}
sha=$(jq -er .sif_sha256 "$receipt")
[[ $oci == "$repo@$oci_digest" && $sif == "$repo/sif@$sif_digest" &&
   $oci_digest =~ ^sha256:[0-9a-f]{64}$ && $sif_digest =~ ^sha256:[0-9a-f]{64}$ ]]
[[ $(crane digest "$oci") == "$oci_digest" ]]
[[ $(oras manifest fetch --descriptor "$sif" | jq -er .digest) == "$sif_digest" ]]
oras manifest fetch "$sif" | jq -e --arg sha "sha256:$sha" --arg oci "$oci_digest" '
  .annotations["org.scworkbench.source.oci"] == $oci and
  (.layers | length == 1 and .[0].digest == $sha)' >/dev/null

tag="approved-$commit"
oci_tags=$(crane ls "$repo")
sif_tags=$(crane ls "$repo/sif")
oci_found=false
sif_found=false
if grep -Fxq "$tag" <<<"$oci_tags"; then
    [[ $(crane digest "$repo:$tag") == "$oci_digest" ]]
    oci_found=true
fi
if grep -Fxq "$tag" <<<"$sif_tags"; then
    [[ $(oras manifest fetch --descriptor "$repo/sif:$tag" | jq -er .digest) == "$sif_digest" ]]
    sif_found=true
fi
"$oci_found" || crane tag "$oci" "$tag"
"$sif_found" || oras tag "$sif" "$tag"
[[ $(crane digest "$repo:$tag") == "$oci_digest" ]]
[[ $(oras manifest fetch --descriptor "$repo/sif:$tag" | jq -er .digest) == "$sif_digest" ]]
jq --arg tag "$tag" '. + {approved_tag:$tag}' "$receipt" > "$evidence/approved.json"
