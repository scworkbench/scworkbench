# Distribution candidates

The release unit is a core Git revision with [its pinned companions](../inst/distribution/manifest.json). A package version describes its API. Use the full Git commits for exact reproduction. The clinical or scientific validity of an analysis must be assessed separately.

From a clean checkout run `python3 inst/release/pins.py --fetch /tmp/scwb-sources` with a fresh destination. Install Git, Python 3, R, jsonlite and sha256sum first. To propose new pins, put clean checkouts named after the packages in a directory and run `python3 inst/release/pins.py --update DIRECTORY`. Review the manifest and generated lock changes together. Changes to operation declarations require separate validation before refreshing their identities.

## Installation for analysts

The [five-minute lesson](https://github.com/scworkbench/scwbClient/blob/candidate/release-01/START-HERE.md) is available now. The commands below apply **only after a preview is published**. Check [Releases](https://github.com/scworkbench/scworkbench/releases) for an actual tag and digest. Replace TAG with that tag. Use a fresh directory with room for both the parts and the reconstructed SIF.

```bash
bash containers/release/download.sh TAG
gh attestation verify TAG/scworkbench.sif --repo scworkbench/scworkbench
singularity exec --cleanenv TAG/scworkbench.sif R --vanilla
docker pull ghcr.io/scworkbench/scworkbench:TAG
docker run --rm -it -v "$PWD:/work" -w /work ghcr.io/scworkbench/scworkbench:TAG
```

Verify the SIF attestation before executing. The downloader checks the parts and complete file. Set CHECKSUMS_SHA256 from an independent trusted record for an additional check. For Docker, use the digest in the release notes for reproducibility. Keep bundles outside both images.

## Build and qualify

This preview targets Linux x86-64. The approved dependency SIF is required locally. Its SHA-256 is fixed in [build.sh](../containers/release/build.sh). Some R dependencies have local binary snapshots. These are currently a barrier to rebuilding from public sources alone. Neither this image nor its base is an ARM release. The older CPU Dockerfile builds a different core-only environment.

Use a clean checkout with full history on a dedicated Linux machine. Install SingularityCE 4.1, squashfs-tools 4.5 or later, pigz, jq, Git, GNU coreutils, tar, Python 3.10+, R with jsonlite, Docker, skopeo and GitHub CLI 2.70+. Allow at least 70 GiB of scratch for the dual build, Docker import and split assets. Use a fresh directory outside the checkout.

```bash
bash containers/release/test.sh
bash containers/release/build.sh /path/to/verified-base.sif /scratch/new-candidate
cd /scratch/new-candidate
skopeo copy oci:oci:candidate docker-daemon:scworkbench:preview
docker run --rm --network none --user 1000:1000 scworkbench:preview bash /opt/scworkbench/containers/release/qualify.sh
```

The builder installs the pinned R sources in disposable clones, checks the Python implementation against the dependency image, and emits SIF and OCI from one filesystem stream. Check the receipt for the exact core and pack revisions. A change to Python runtime code requires a refreshed base. The SIF and Docker checks activate the complete catalogue, test recovery and retention, verify the Python environment, and run the synthetic lesson in separate processes. Check both logs. No GPU is required for these checks.

## Publishing policy

Each package follows its own version sequence. Bump patch for fixes, minor for additive interfaces and major for breaking changes after 1.0. Document earlier breaking changes explicitly. Record changes to bundle and contract compatibility. Package numbers alone do not identify distribution builds. Use a new immutable distribution tag of the form `scwb-vMAJOR.MINOR.PATCH-rc.N` for every approved preview. Never move a tag.

1. Check all source workflows for the chosen commits. Before publishing, confirm redistribution rights for the base and dependencies, review the installed sources, licences and logs, and obtain approval for the public binary release. Do not include private studies or credentials.
2. Configure SCWB_RELEASE_RUNNER at repository level to select an isolated, ephemeral release runner with the verified base. Restrict its runner group to the distribution workflow. Never allow untrusted PR jobs on this runner. Configure the distribution-preview environment with required reviewers, trusted refs and SCWB_BASE_SIF pointing to that local file. Protect the preview tag pattern. Grant the repository permission to write its GHCR package.
3. Use a manual run on candidate/release-01 for qualification without publication. Push the reviewed preview tag on the checked candidate only after qualification. The workflow rechecks the build, attests the SIF and checksums, publishes the OCI digest on GHCR and uploads verified SIF parts, checksums, the lesson, logs, locks and receipts to a GitHub prerelease. It never advances latest. A failed upload may leave a draft. Inspect it before retrying.
4. Check package visibility and test a fresh anonymous pull and SIF download. Do not announce a preview until both work. Record the SHA-256 and OCI digest. Document failures and replace faulty candidates with a new tag.
5. Stable publication remains separate. Apply the [release gates](../inst/release/gate_policy.json) and retain evidence, including manual GPU and large-data checks tied to the exact artifacts. A preview is insufficient evidence for a stable release.
