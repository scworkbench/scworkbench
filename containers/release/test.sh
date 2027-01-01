#!/usr/bin/env bash
# Small offline packaging round trip. Does not publish or build the scientific image.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python3 -B "$here/compliance/test.py"
temp=$(mktemp -d)
trap 'rm -rf -- "$temp"' EXIT
cd "$temp"
mkdir -p stage/{.singularity.d,usr/local/lib/R/site-library/fixture} sources/{scwbClient/tutorial,scworkbench/containers/apptainer}
echo '{"Architecture":"amd64"}' >stage/.singularity.d/labels.json
printf '/ D 0 777 0 0\nopt D 0 755 0 0\nopt/scworkbench R 0 644 0 0 3 0\nopt/lib R 0 644 0 0 3 3\n#\n# START OF DATA - DO NOT MODIFY\n#\noldnew' |python3 "$here/rootfs.py" >root.tar
[[ $(tar xOf root.tar opt/lib) == new ]]
if tar tf root.tar |grep -Fx opt/scworkbench; then exit 1;fi
sha256sum root.tar >diffid
gzip -c root.tar >layer.gz
python3 "$here/oci.py"
if command -v skopeo >/dev/null;then skopeo inspect --raw oci:oci:candidate >index-check;fi
touch manifest.json receipt.json qualification.log docker.log sources/scworkbench/containers/apptainer/fullstack_{r_versions.lock.csv,python_requirements.lock}
echo "fixture" >docker.log
mkdir volumes
echo fixture >volumes/ubuntu-sources-01.tar
echo "test only" >compliance.tar.gz
if python3 "$here/compliance/check.py" compliance.tar.gz "" 2>/dev/null;then exit 1;fi
cp root.tar scworkbench.sif
sha256sum scworkbench.sif >SHA256SUMS
bash "$here/assets.sh"
# Simulate a downloader with a read-only local asset directory.
curl(){ cp "$PWD/../assets/${4##*/}" "$6"; }
export -f curl
tag=scwb-v1.2.3-rc.1
bash "$here/download.sh" "$tag"
cmp scworkbench.sif "$tag/scworkbench.sif"
echo corrupt >>assets/scworkbench.sif.part-00
if bash "$here/download.sh" scwb-v1.2.3-rc.2 >/dev/null 2>&1;then exit 1;fi
echo "Verified packaging, restoration and corrupt part rejection."
