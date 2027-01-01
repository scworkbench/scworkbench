# Distribution candidates

The release unit is a core Git revision with [its pinned companions](../inst/distribution/manifest.json). A package version describes its API. Use the full Git commits for exact reproduction. The clinical or scientific validity of an analysis must be assessed separately.

From a clean checkout run `python3 inst/release/pins.py --fetch /tmp/scwb-sources` with a fresh destination. Install Git, Python 3, R, jsonlite and sha256sum first. To propose new pins, put clean checkouts named after the packages in a directory and run `python3 inst/release/pins.py --update DIRECTORY`. Review the manifest and generated lock changes together. Changes to operation declarations require separate validation before refreshing their identities.
