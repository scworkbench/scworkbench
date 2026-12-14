#!/usr/bin/env bash
set -euo pipefail

DEST="${SCWORKBENCH_SCWBRNA_ROOT:-.ci/scwbRNA}"
REPO="${SCWORKBENCH_SCWBRNA_REPOSITORY:-https://github.com/scworkbench/scwbRNA.git}"
COMMIT="b53f84b604ca6435540549ff1567cd2340249f41"
if [[ ! -e "${DEST}" ]]; then
  git clone --filter=blob:none --no-checkout "${REPO}" "${DEST}"
  git -C "${DEST}" checkout --detach "${COMMIT}"
fi
[[ "$(git -C "${DEST}" rev-parse HEAD)" == "${COMMIT}" ]] || {
  echo "Graph RNA fixture must be at ${COMMIT}: ${DEST}" >&2
  exit 1
}
[[ -z "$(git -C "${DEST}" status --porcelain)" ]] || {
  echo "Graph RNA fixture must be clean: ${DEST}" >&2
  exit 1
}
echo "pinned graph RNA fixture: ${COMMIT}"
