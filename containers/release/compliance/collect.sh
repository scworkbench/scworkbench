#!/usr/bin/env bash
# Run in a freshly qualified build directory. Never use a host package database.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
bash "$here/inspect.sh"
export PYTHONDONTWRITEBYTECODE=1
python3 "$here/system_sources.py"
cp "$here/ubuntu-source.tsv" compliance/
(cd volumes && sha256sum *.tar) >compliance/ubuntu.sha256
python3 "$here/companion.py"
(cd compliance && sha256sum --quiet -c SHA256SUMS)
