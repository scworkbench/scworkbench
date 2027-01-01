# Distribution review

The preview uses a pinned Ubuntu 24.04 base. Run the collector from a fresh build directory after both runtime checks.

```sh
bash sources/scworkbench/containers/release/compliance/collect.sh
sha256sum compliance/SHA256SUMS
```

The optional SCWB_SOURCE_CACHE contains archives by name. SCWB_UBUNTU_CACHE holds Ubuntu source files by digest. All inputs are rehashed. The collector reads the finished image, verifies selected GPU wheel files against RECORD, indexes package notices, builds a source companion and stages Ubuntu sources in separate volumes. It needs a Linux runner with Python 3, R in the image, Git, curl, Singularity, network access or verified caches, and space for the source volumes and the release assets.

## Review before publication

1. Check changes to sources.lock and ubuntu-source.tsv against upstream. For Ubuntu check the applicable signed Noble Sources indexes and historical snapshots. Inspect source patches, third-party notices, data assets and actual build scripts. Verify that sources match the binaries and include required build material. Review the separately installed Pandoc and bundled dependencies.
2. Inspect dependencies.tsv, review.tsv, missing notice links, the R and Python inventories and vendor terms. A missing structured field can have a complete free-text notice. A successful hash check establishes file equality only.
3. Review the exact release with the person responsible for redistribution. Keep the decision and supporting records. Only after approval, set the protected distribution-preview environment variable SCWB_REVIEWED_EVIDENCE_SHA256 to the reviewed SHA-256 of compliance/SHA256SUMS. A changed input requires fresh review. Keep preapproval evidence on the private runner. Avoid uploading unreviewed materials to public CI artifacts.
4. Push an approved preview tag for the same commit. The publishing script refuses a missing or stale review, altered evidence, or missing or changed source volumes before the first image upload. Review is separate from build provenance. Changes to live upstream downloads stop collection if they differ from the lock.

These checks do not determine legal eligibility or detect every bundled library. Retain the source volumes with each downloadable binary. A matching version does not prove a correspondence between an upstream archive and a local binary. Distribute only after verifying that all applicable obligations have been met.

## Locally built previews

With no dedicated runner, the tag workflow checks a private GitHub release draft created from a locally qualified SIF. An annotated release tag must identify both the exact draft SHA256SUMS (Assets-SHA256) and the approved compliance/SHA256SUMS (Evidence-SHA256). The hosted job verifies both before using the SIF, rebuilds the OCI layout, checks the Docker runtime against the SIF tutorial and uploads a portable OCI archive. A maintainer publishes the draft after reviewing the outputs. The registry package may require a separate visibility change.
