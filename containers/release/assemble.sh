#!/usr/bin/env bash
# Internal step. The offset and paths belong only to the base pinned in build.sh.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
base=$1
mkdir -p stage/{opt,.singularity.d,usr/local/lib/R/site-library}
cp -a qual/lib/. stage/usr/local/lib/R/site-library/
cp qual/log/receipt.json receipt.json
cp receipt.json stage/opt/distribution_installation_receipt.json
cp sources/scworkbench/inst/distribution/manifest.json manifest.json
[[ $(git -C sources/scworkbench rev-parse HEAD) == "$(jq -r .core_source_commit receipt.json)" ]]
for d in sources/*;do
  name=$(basename "$d")
  dest=stage/opt/$name
  if jq -e --arg p "$name" '.packs[]|select(.package==$p)' manifest.json >/dev/null;then
    dest=stage/opt/operation_packs/$name
  fi
  mkdir -p "$dest"
  git -C "$d" archive HEAD |tar xf - -C "$dest"
done
test -f stage/opt/scwbClient/tutorial/neighbours.tar.gz
jq --slurpfile m manifest.json '{
 Architecture:"amd64", CoreCommit:.core_source_commit,
 ClientCommit:$m[0].support.scwbClient.source_commit, PyBenchCommit:.pybench_source_commit,
 DistributionSHA256:.distribution_sha256, ScworkbenchVersion:.core_version,
 ClientVersion:$m[0].support.scwbClient.version,
 "org.opencontainers.image.source":"https://github.com/scworkbench/scworkbench",
 "org.opencontainers.image.revision":.core_source_commit
}' receipt.json >stage/.singularity.d/labels.json
mkdir pipes
mkfifo pipes/squash pipes/hash
mksquashfs - root.sqfs -tar -processors 4 -no-progress -noappend -mem 512M -comp gzip -Xcompression-level 2 <pipes/squash >squash.log &
sq=$!
sha256sum <pipes/hash >diffid &
hash=$!
unsquashfs -processors 4 -o 36864 -quiet -no-progress -pf /dev/stdout "$base" |
  python3 "$here/rootfs.py" |tee pipes/squash pipes/hash |pigz -p 4 -2 -n >layer.gz
wait "$hash"
wait "$sq"
python3 "$here/oci.py"
singularity sif new scworkbench.sif
singularity sif add scworkbench.sif stage/.singularity.d/labels.json --datatype 6 --groupid 1
singularity sif add scworkbench.sif root.sqfs --datatype 4 --parttype 2 --partfs 1 --partarch 2 --groupid 1
singularity sif dump 2 scworkbench.sif |cmp - root.sqfs
chmod 555 scworkbench.sif
rm root.sqfs
