#!/usr/bin/env bash
# Download and verify in a new directory. No GitHub token required.
set -euo pipefail
export LC_ALL=C
tag=${1:?pass scwb-vMAJOR.MINOR.PATCH-rc.N}
[[ "$tag" =~ ^scwb-v[0-9]+\.[0-9]+\.[0-9]+-rc\.[0-9]+$ ]]
mkdir "$tag"
cd "$tag"
url="https://github.com/scworkbench/scworkbench/releases/download/$tag"
curl -fLSs --retry 3 "$url/SHA256SUMS" -o SHA256SUMS
if [[ -n ${CHECKSUMS_SHA256:-} ]]; then echo "$CHECKSUMS_SHA256  SHA256SUMS" |sha256sum -c -; fi
while read -r hash file;do
  [[ "$hash" =~ ^[0-9a-f]{64}$ && "$file" =~ ^[a-zA-Z0-9][a-zA-Z0-9_.-]*$ ]]
  curl -fLSs --retry 3 "$url/$file" -o "$file"
done <SHA256SUMS
sha256sum -c SHA256SUMS
grep -Ex '[0-9a-f]{64}  scworkbench.sif' image.sha256 |head -1 >checked.sha256
cat scworkbench.sif.part-* >scworkbench.sif
sha256sum -c checked.sha256
chmod 555 scworkbench.sif
echo "Verified $tag/scworkbench.sif"
