#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
DEF_FILE="${SCRIPT_DIR}/scworkbench_fullstack.def"
PYBENCH_ROOT="${SCWORKBENCH_PYBENCH_ROOT:-${REPO_ROOT}/../pybench}"
if [[ -z "${SCWORKBENCH_PYBENCH_ROOT:-}" && ! -d "$PYBENCH_ROOT" ]]; then
  PYBENCH_ROOT="${REPO_ROOT}/../../pybench"
fi

SANDBOX_PATH="${1:-/tmp/scworkbench_fullstack_sandbox}"
SIF_PATH="${2:-/tmp/scworkbench_fullstack_full.sif}"
BUILD_CONTEXT="${3:-${SANDBOX_PATH}.context}"

if [[ ! -d "${PYBENCH_ROOT}" ]]; then
  echo "Expected sibling repo at ${PYBENCH_ROOT}" >&2
  exit 1
fi

EXPECTED_PYBENCH_COMMIT="$(sed -n 's/^PyBenchCommit:[[:space:]]*//p' "${REPO_ROOT}/inst/release/composite_release.dcf")"
OBSERVED_PYBENCH_COMMIT="$(git -C "${PYBENCH_ROOT}" rev-parse HEAD)"
if [[ "${OBSERVED_PYBENCH_COMMIT}" != "${EXPECTED_PYBENCH_COMMIT}" ]]; then
  echo "PyBench checkout does not match composite release metadata: expected ${EXPECTED_PYBENCH_COMMIT}, observed ${OBSERVED_PYBENCH_COMMIT}" >&2
  exit 1
fi

SCWORKBENCH_REPO_ROOT="${REPO_ROOT}" Rscript -e '
  root <- Sys.getenv("SCWORKBENCH_REPO_ROOT")
  source(file.path(root, "inst/ci/fullstack_r_dependency_lock.R"))
  lock_path <- file.path(root, "containers/apptainer/fullstack_r_dependencies.dcf")
  lock <- read_fullstack_r_dependency_lock(lock_path)
  classes <- fullstack_source_classes(lock, file.path(root, "DESCRIPTION"))
  versions <- fullstack_read_version_lock(lock, lock_path)
  core_version <- read.dcf(file.path(root, "DESCRIPTION"))[1L, "Version"]
  if (!identical(versions$version[versions$package == "scworkbench"], as.character(core_version))) {
    stop("Fullstack R lock must match the scworkbench version in DESCRIPTION before building")
  }
  missing <- setdiff(names(classes), versions$package)
  if (length(missing)) {
    stop("Product dependencies missing from R version lock: ", paste(missing, collapse = ", "))
  }
  cat("Fullstack R dependency metadata preflight: OK\n")
'

echo "Repo root: ${REPO_ROOT}"
echo "Definition: ${DEF_FILE}"
echo "Sandbox: ${SANDBOX_PATH}"
echo "SIF: ${SIF_PATH}"
echo "Build context: ${BUILD_CONTEXT}"

mkdir -p "$(dirname "${SANDBOX_PATH}")" "$(dirname "${SIF_PATH}")" "$(dirname "${BUILD_CONTEXT}")"
for target in "$SANDBOX_PATH" "$SIF_PATH" "$BUILD_CONTEXT"; do
  if [[ -e "$target" || -L "$target" ]]; then
    echo "Choose fresh output paths. Already exists: $target" >&2
    exit 1
  fi
done

# %files cannot exclude payloads after it starts copying. Build from a compact
# sibling context so local reports, old SIFs, and IDE state never inflate a
# release image build or exhaust temporary storage.
mkdir -p "${BUILD_CONTEXT}/scworkbench" "${BUILD_CONTEXT}/pybench"
rsync -a \
  --exclude '.git' \
  --exclude '.git/' \
  --exclude '/src/*.o' \
  --exclude '/src/*.so' \
  --exclude '/.ci/' \
  --exclude '/.venv/' \
  --exclude '.Rproj.user/' \
  --exclude '.agents/' \
  --exclude '.codex/' \
  --exclude 'reports/' \
  --exclude 'scworkbench.Rcheck/' \
  --exclude 'containers/*.sif' \
  --exclude '*.tar.gz' \
  "${REPO_ROOT}/" "${BUILD_CONTEXT}/scworkbench/"
for required in pyproject.toml README.md CITATION.cff LICENSE CHANGELOG.md; do
  if [[ ! -f "${PYBENCH_ROOT}/${required}" ]]; then
    echo "Missing required pybench packaging input: ${PYBENCH_ROOT}/${required}" >&2
    exit 1
  fi
done
if [[ ! -d "${PYBENCH_ROOT}/src/pybench" ]]; then
  echo "Missing required pybench package source: ${PYBENCH_ROOT}/src/pybench" >&2
  exit 1
fi

rsync -a --exclude '.git/' --exclude '.venv/' --exclude '.deps/' --exclude '__pycache__/' \
  "${PYBENCH_ROOT}/pyproject.toml" "${PYBENCH_ROOT}/README.md" \
  "${PYBENCH_ROOT}/CITATION.cff" "${PYBENCH_ROOT}/LICENSE" \
  "${PYBENCH_ROOT}/CHANGELOG.md" "${BUILD_CONTEXT}/pybench/"
rsync -a --exclude '__pycache__/' "${PYBENCH_ROOT}/src/" "${BUILD_CONTEXT}/pybench/src/"
rsync -a --exclude '__pycache__/' "${PYBENCH_ROOT}/protocol/" "${BUILD_CONTEXT}/pybench/protocol/"
rsync -a --exclude '__pycache__/' "${PYBENCH_ROOT}/docs/" "${BUILD_CONTEXT}/pybench/docs/"
test -f "${BUILD_CONTEXT}/pybench/docs/standalone_operation_packs.md"

"${BUILD_CONTEXT}/scworkbench/inst/ci/check_container_source_hygiene.sh" \
  "${BUILD_CONTEXT}/scworkbench" "${BUILD_CONTEXT}/pybench"

for required in pyproject.toml README.md CITATION.cff LICENSE CHANGELOG.md src/pybench protocol/pybench-op-v2.schema.json; do
  if [[ ! -e "${BUILD_CONTEXT}/pybench/${required}" ]]; then
    echo "Compact context missing required pybench packaging input: ${required}" >&2
    exit 1
  fi
done

cd "${BUILD_CONTEXT}/scworkbench"

while read -r source; do
  [[ -e "$source" ]] || { echo "Missing staged input: $source" >&2; exit 1; }
done < <(awk '/^%/ { files = ($1 == "%files"); next } files && NF && $1 !~ /^#/ {print $1}' "$DEF_FILE")
if [[ ${SCWB_PREPARE_ONLY:-0} == 1 ]]; then
  echo "Full-stack inputs staged and verified."
  exit 0
fi

echo "==> Building sandbox"
singularity build --fakeroot --sandbox "${SANDBOX_PATH}" "${DEF_FILE}"

echo "==> Packing SIF"
singularity build --fakeroot "${SIF_PATH}" "${SANDBOX_PATH}"

echo "==> Smoke check"
singularity exec "${SIF_PATH}" bash -lc \
  'R --version | head -n 1 && /opt/pyenv/bin/python --version && /opt/pyenv/bin/python -c "import pybench, scvi, torch; print(\"pybench\", getattr(pybench, \"__file__\", \"loaded\")); print(\"scvi\", scvi.__version__); print(\"torch\", torch.__version__, \"cuda\", torch.version.cuda)" && /opt/scworkbench/inst/ci/check_container_source_hygiene.sh /opt/scworkbench /opt/pybench && /opt/pyenv/bin/python /opt/scworkbench/inst/ci/validate_container_runtime_licenses.py --license-root /opt/scworkbench_runtime_licenses --profile apptainer --runtime --provenance /opt/scworkbench_runtime_provenance.txt && test -d /opt/scworkbench && test -d /opt/pybench && test ! -e /opt/scworkbenchShiny && test ! -e /usr/local/bin/run-scworkbench-shiny && echo core-runtime-ok'

echo "Build complete: ${SIF_PATH}"

if [[ "${KEEP_BUILD_CONTEXT:-0}" != "1" ]]; then
  rm -rf "${BUILD_CONTEXT}"
fi
