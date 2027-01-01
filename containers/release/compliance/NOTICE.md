# Third-party notices and source materials

The packages and data retain their individual terms. Use dependencies.tsv to locate
R and Python package notices and Ubuntu copyright files under notices/. Python
paths are relative to opt/pyenv/lib/python3.12/site-packages unless the notice
is a supplement in the top-level notices directory. See notices/sources.txt.
Ubuntu copyright records refer to common texts under usr/share/common-licenses.
See system.tsv for source package names and versions. Machine-readable licence
fields are incomplete for many Debian copyright records. Consult the texts.

SOURCES includes the project repositories and selected version-matched upstream
archives. See SOURCES/sources.lock for upstream URLs and SHA-256 values.
An upstream version match alone does not establish corresponding source for a
specific binary. Consult review.tsv, gpu.tsv, and the release-specific review
before redistributing. GPU file matches refer to installed wheel RECORD entries.

Verify file integrity with `sha256sum -c SHA256SUMS` inside this directory.

The separate ubuntu-sources-*.tar volumes contain Debian-format sources,
including packaging changes where available. Match them by file name and
digest in ubuntu-source.tsv. Verify from the download directory with
`sha256sum -c compliance/ubuntu.sha256`. Pandoc is separately indexed by
upstream release. Its upstream archive does not establish build provenance.
