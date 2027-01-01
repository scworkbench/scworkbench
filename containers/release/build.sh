#!/usr/bin/env bash
# Build from a verified dependency image on Linux amd64, in a fresh directory.
set -euo pipefail
export LC_ALL=C
here=$(cd "$(dirname "$0")" && pwd)
core=$(cd "$here/../.." && pwd)
base=$(realpath "${1:?base SIF required}")
out=$(realpath -m "${2:?fresh output directory required}")
[[ $(uname -m) == x86_64 && ! -e "$out" && -z $(git -C "$core" status --porcelain) ]]
mkdir -p "$out"/{sources,qual/lib,qual/log}
cd "$out"
digest=54e423d297e2da8fbcc8834621d8f6d7f90a8bc5200327616f08035d44937083
echo "$digest  $base" | sha256sum -c -
git clone --quiet --no-hardlinks --single-branch "$core" sources/scworkbench
[[ $(git -C sources/scworkbench rev-parse HEAD) == "$(git -C "$core" rev-parse HEAD)" ]]
python3 "$core/inst/release/pins.py" --fetch sources
singularity exec --cleanenv --bind "$out/sources:/sources,$out/qual:/qual" --pwd /sources "$base" \
  bash /sources/scworkbench/containers/release/install.sh
bash "$here/assemble.sh" "$base"
singularity exec --cleanenv --containall --pwd /tmp scworkbench.sif \
  bash /opt/scworkbench/containers/release/qualify.sh 2>&1 | tee qualification.log
sha256sum scworkbench.sif qualification.log manifest.json receipt.json oci/index.json >SHA256SUMS
