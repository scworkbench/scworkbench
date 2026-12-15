#!/usr/bin/env bash
set -euo pipefail

# Qualify a candidate image against the checked-out engine. Do not replace a
# deployed image until this non-forced package gate reports Status: OK.
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
IMAGE_PATH="${1:?usage: qualify_fullstack_release.sh /path/to/candidate.sif [repo_root]}"
CHECKOUT="${2:-${REPO_ROOT}}"

test -f "${IMAGE_PATH}"
test -f "${CHECKOUT}/inst/ci/check_release_package.sh"
test -f "${CHECKOUT}/inst/onboarding/AGENT_OPERATOR_GUIDE.md"

# The graph contracts deliberately use a historical RNA fixture, separate
# from the installed distribution. Check its revision before the long run.
export SCWORKBENCH_SCWBRNA_ROOT="${SCWORKBENCH_SCWBRNA_ROOT:-${CHECKOUT}/.ci/scwbRNA}"
bash "${CHECKOUT}/inst/ci/checkout_graph_rna_fixture.sh"

echo "==> Candidate image"
sha256sum "${IMAGE_PATH}"

echo "==> Composite release metadata"
Rscript "${CHECKOUT}/inst/ci/validate_release_metadata.R" "${CHECKOUT}"

echo "==> Shipped onboarding path"
singularity exec --cleanenv "${IMAGE_PATH}" \
  /opt/scworkbench/inst/ci/check_container_source_hygiene.sh /opt/scworkbench /opt/pybench
singularity exec --cleanenv "${IMAGE_PATH}" \
  test -d /opt/scworkbench
singularity exec --cleanenv "${IMAGE_PATH}" \
  test -d /opt/pybench
singularity exec --cleanenv "${IMAGE_PATH}" \
  test ! -e /opt/scworkbenchShiny
singularity exec --cleanenv "${IMAGE_PATH}" \
  test ! -e /usr/local/bin/run-scworkbench-shiny
singularity exec --cleanenv "${IMAGE_PATH}" \
  test -f /opt/scworkbench/inst/onboarding/AGENT_OPERATOR_GUIDE.md
singularity exec --cleanenv "${IMAGE_PATH}" \
  Rscript -e 'stopifnot(nzchar(system.file("onboarding", "README.md", package = "scworkbench"))); stopifnot(nzchar(system.file("onboarding", "AGENT_OPERATOR_GUIDE.md", package = "scworkbench")))'

echo "==> Runtime license evidence"
singularity exec --cleanenv "${IMAGE_PATH}" \
  /opt/pyenv/bin/python /opt/scworkbench/inst/ci/validate_container_runtime_licenses.py \
    --license-root /opt/scworkbench_runtime_licenses \
    --profile apptainer \
    --runtime \
    --provenance /opt/scworkbench_runtime_provenance.txt
singularity exec --cleanenv "${IMAGE_PATH}" \
  cat /opt/scworkbench_runtime_licenses/runtime_license_manifest.json

echo "==> Native runtime provenance"
singularity exec --cleanenv "${IMAGE_PATH}" bash -lc '
  cat /opt/scworkbench_runtime_provenance.txt
  Rscript -e '\''cat("R=", as.character(getRversion()), "\n", sep=""); cat("BPCells=", as.character(packageVersion("BPCells")), "\n", sep=""); cat("BPCells RemoteSha=", as.character(packageDescription("BPCells")$RemoteSha), "\n", sep=""); cat("roxygen2=", as.character(packageVersion("roxygen2")), "\n", sep=""); cat("BSgenome.Hsapiens.UCSC.hg19=", as.character(packageVersion("BSgenome.Hsapiens.UCSC.hg19")), "\n", sep="")'\''
'

echo "==> GenomicRanges namespace preflight"
singularity exec --cleanenv \
  --bind "${CHECKOUT}:/work/scworkbench" \
  --pwd /work/scworkbench \
  "${IMAGE_PATH}" \
  Rscript inst/ci/check_genomicranges_runtime.R

echo "==> Declared Suggests preflight"
singularity exec --cleanenv \
  --bind "${CHECKOUT}:/work/scworkbench" \
  --pwd /work/scworkbench \
  "${IMAGE_PATH}" \
  Rscript inst/ci/check_declared_suggests.R --description DESCRIPTION

echo "==> Baked declared Suggests manifest"
singularity exec --cleanenv "${IMAGE_PATH}" \
  cat /opt/scworkbench_declared_suggests.csv

echo "==> Baked package source manifest"
singularity exec --cleanenv "${IMAGE_PATH}" \
  cat /opt/scworkbench_package_sources.csv

echo "==> Baked fresh-process package validation"
singularity exec --cleanenv "${IMAGE_PATH}" \
  cat /opt/scworkbench_package_validation.csv

echo "==> Locked R runtime"
singularity exec --cleanenv \
  --bind "${CHECKOUT}:/work/scworkbench" \
  --pwd /work/scworkbench \
  "${IMAGE_PATH}" \
  Rscript inst/ci/validate_fullstack_r_dependencies.R \
    --lock containers/apptainer/fullstack_r_dependencies.dcf \
    --description DESCRIPTION

echo "==> Locked Python runtime"
singularity exec --cleanenv \
  --bind "${CHECKOUT}:/work/scworkbench" \
  --pwd /work/scworkbench \
  "${IMAGE_PATH}" \
  /opt/pyenv/bin/python inst/ci/validate_fullstack_python_lock.py \
    --requirements containers/apptainer/fullstack_python_requirements.lock \
    --pybench /opt/pybench/pyproject.toml

echo "==> Non-forced release gate"
singularity exec --cleanenv \
  --bind "${SCWORKBENCH_SCWBRNA_ROOT}:/work/scwbRNA:ro" \
  --env SCWORKBENCH_SCWBRNA_ROOT=/work/scwbRNA \
  --env SCWORKBENCH_PYBENCH_PYTHON=/opt/pyenv/bin/python,PYBENCH_PYTHON=/opt/pyenv/bin/python,PYBENCH_PARITY_PYTHON=/opt/pyenv/bin/python,PYBENCH_PARITY_PYTHONPATH=/opt/pybench/src \
  --env OPENBLAS_NUM_THREADS=1,OMP_NUM_THREADS=1,MKL_NUM_THREADS=1 \
  --bind "${CHECKOUT}:/work/scworkbench" \
  --pwd /work/scworkbench \
  "${IMAGE_PATH}" \
  bash -lc 'inst/ci/check_release_package.sh'
