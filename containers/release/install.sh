#!/usr/bin/env bash
# Run only inside the verified dependency image with disposable source clones.
set -euo pipefail
cd /sources
export R_LIBS=/qual/lib OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
# Python implementation in this base must match the pinned public code exactly.
diff -qr --exclude=__pycache__ --exclude=protocol_assets --exclude=CITATION.cff \
  --exclude=standalone_operation_packs.md pybench/src/pybench /opt/pyenv/lib/python3.12/site-packages/pybench
for n in scwbBioc scwbSDK; do R CMD INSTALL -l /qual/lib "$n"; done
Rscript --vanilla scworkbench/inst/distribution/install.R /sources/scworkbench /sources/pybench /sources /opt/pyenv/bin/python /qual/lib /qual/log/receipt.json
R CMD INSTALL -l /qual/lib scwbClient
