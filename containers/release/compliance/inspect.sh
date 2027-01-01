#!/usr/bin/env bash
# Run in a freshly qualified build directory. Never use a host package database.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python3 "$here/attribution.py" sources
mkdir compliance
singularity exec --cleanenv --containall --bind "$here:/collector:ro,$PWD/compliance:/evidence" --pwd /evidence scworkbench.sif \
  bash -ec 'export PYTHONDONTWRITEBYTECODE=1
    Rscript --vanilla /collector/inventory.R
    /opt/pyenv/bin/python /collector/inventory.py
    /opt/pyenv/bin/python /collector/notices.py'
