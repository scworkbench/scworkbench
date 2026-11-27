#!/usr/bin/env bash
set -euo pipefail
base=$1
[[ $2 == amd64 && $(uname -m) == x86_64 ]]
export SCWORKBENCH_BASE_IMAGE_DIGEST="${base##*@}"
export R_MAKEVARS_USER=/opt/build-tools/containers/docker/Makevars
cp -a /build/{scworkbench,pybench,build-tools} /opt/
bash /build/install_fullstack.sh
cp -a /build/packs /tmp/candidate-packs
Rscript --vanilla -e '
  lock <- jsonlite::fromJSON("/opt/scworkbench-image/sources.json")
  for (name in names(lock$r_overlay)) {
    status <- system2("R", c("CMD", "INSTALL", file.path("/build/r-overlay", paste0(name, ".tar.gz"))))
    if (status != 0L) stop("Installation failed for ", name)
  }
  packs <- setdiff(names(lock$components), c("scworkbench", "pybench"))
  for (name in packs) {
    status <- system2("R", c("CMD", "INSTALL", file.path("/tmp/candidate-packs", name)))
    if (status != 0L) stop("Installation failed for ", name)
  }
'
/opt/pyenv/bin/python -m pip check
/opt/pyenv/bin/python /opt/scworkbench-image/installed.py --build > /opt/scworkbench-image/installed.json
rm -rf /opt/scworkbench /opt/build-tools /tmp/BPCells_python_fork_wheel /tmp/candidate-packs
