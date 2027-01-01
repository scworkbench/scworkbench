#!/usr/bin/env bash
# For use after qualification in a trusted, disposable runner.
set -euo pipefail
tag=${1:?missing tag}
[[ $tag =~ ^scwb-v[0-9]+\.[0-9]+\.[0-9]+-rc\.[0-9]+$ ]]
repo=scworkbench/scworkbench
gh release edit --help >/dev/null
gh release create --help |grep -- "--verify-tag" >/dev/null
[[ $(jq -r .core_source_commit receipt.json) == "$GITHUB_SHA" ]]
[[ $(gh api "repos/$repo/commits/$tag" --jq .sha) == "$GITHUB_SHA" ]]
(cd assets && sha256sum -c SHA256SUMS)
python3 "$(dirname "$0")/compliance/check.py" assets/compliance.tar.gz "${SCWB_REVIEWED_EVIDENCE_SHA256:-}"
image=ghcr.io/$repo
digest=$(cat assets/oci.digest)
[[ $digest =~ ^sha256:[0-9a-f]{64}$ ]]
ref="$image:$tag"
if gh release view "$tag" -R "$repo" >/dev/null 2>&1;then echo "Existing release. Refusing replacement.";exit 1;fi
if skopeo inspect --raw "docker://$ref" >previous.json 2>check.log;then
  [[ sha256:$(sha256sum previous.json|cut -d' ' -f1) == "$digest" ]]
else
  grep -Eiq 'manifest unknown|name unknown|manifest_unknown|name_unknown' check.log || { cat check.log;exit 1; }
  skopeo copy --preserve-digests oci:oci:candidate "docker://$ref"
fi
[[ sha256:$(skopeo inspect --raw "docker://$ref"|sha256sum|cut -d' ' -f1) == "$digest" ]]
cat >notes.md <<NOTES
Linux amd64 preview with $(jq '.packs|length' receipt.json) operation packs.
Core revision $GITHUB_SHA. See the attached installation receipt and dependency locks.
See compliance.tar.gz and ubuntu-sources-*.tar for package terms, source archives and checksums.
GPU and large-data qualification are separate requirements for a stable release.

Docker pull by content digest

    docker pull $image@$digest

[Download and verify the split SIF](https://github.com/$repo/blob/$GITHUB_SHA/containers/release/download.sh) using tag \`$tag\`.
The SHA256SUMS file has SHA-256 $(sha256sum assets/SHA256SUMS | cut -d' ' -f1).
NOTES
gh release create "$tag" -R "$repo" --verify-tag --draft --prerelease --title "$tag" --notes-file notes.md assets/*
gh release edit "$tag" -R "$repo" --draft=false --prerelease --latest=false
