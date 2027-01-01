#!/usr/bin/env bash
# Run in a qualified build directory. Split the SIF below GitHub's 2 GiB limit.
set -euo pipefail
export LC_ALL=C
sha256sum -c SHA256SUMS
test -s docker.log
test -s compliance.tar.gz
mkdir assets
cp -l volumes/*.tar assets/
split -d -b 1800M scworkbench.sif assets/scworkbench.sif.part-
cat assets/scworkbench.sif.part-* |cmp - scworkbench.sif
cp manifest.json receipt.json qualification.log assets/
cp docker.log compliance.tar.gz assets/
cp sources/scworkbench/containers/apptainer/fullstack_{r_versions.lock.csv,python_requirements.lock} assets/
tar -czf assets/lesson.tar.gz -C sources/scwbClient tutorial
sha256sum scworkbench.sif >assets/image.sha256
jq -r '.manifests[0].digest' oci/index.json >assets/oci.digest
(cd assets && sha256sum scworkbench.sif.part-* image.sha256 *.json *.log *.lock *.csv *.gz *.tar oci.digest >SHA256SUMS)
