#!/usr/bin/env bash
set -euo pipefail
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
root=/opt/scworkbench
Rscript --vanilla "$root/containers/release/inventory.R" /opt/distribution_installation_receipt.json
/opt/pyenv/bin/python -m pip check
/opt/pyenv/bin/python -c 'import pybench, anndata, scvi, torch'
for test in key_diagnostics save_continue staged_lookup result_keys; do
  Rscript --vanilla "/opt/scwbClient/tests/$test.R"
done
bash /opt/scwbClient/tutorial/run.sh
