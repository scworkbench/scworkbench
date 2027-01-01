# Linux amd64 distribution review

This evidence applies to the dependency base with SHA-256 `54e423d297e2da8fbcc8834621d8f6d7f90a8bc5200327616f08035d44937083`. This is technical triage. See the release review record for the owner’s subsequent decision.

## Genome browser code

The Bioconductor [rtracklayer 1.68.0 source](https://bioconductor.org/packages/3.21/bioc/src/contrib/rtracklayer_1.68.0.tar.gz) contains 91 entries under src/ucsc. Its own LICENSE grants commercial use by original directory for src/lib, src/inc and src/utils, among others. Retain that text. The installed package declares Artistic-2.0 plus file LICENSE.

[kent.tsv](kent.tsv) compares each file to the [pinned Kent tree](https://github.com/ucscGenomeBrowser/kent/tree/c0e981733cbf1f24c4db8d3738a41e639cbfe12a). For each source name, strip a leading underscore and examine matches under lib, inc and utils. Two files match byte for byte. Of the 89 remaining files, os.c declares that it is an rtracklayer wrapper and _portimpl.h identifies declarations added by rtracklayer. The 87 other files have varying degrees of overlap with code in src/lib or src/inc. The two extracted utilities _portimpl.c and _cheapcgi.c name their source files. The line comparison measures the fraction of nontrivial local lines appearing upstream after stripping whitespace. Current filename matches do not establish historical origin.

Review conclusion: strong evidence for the library and header exception. No BLAT or browser CGI program identified. Obtain the historical vendor revision or an upstream confirmation for changed files before making a blanket commercial claim. The current [Kent licence](https://github.com/ucscGenomeBrowser/kent/blob/c0e981733cbf1f24c4db8d3738a41e639cbfe12a/LICENSE) is included for context. The Tcl attribution in hash.c points to license.terms. A [Tcl licence copy](https://github.com/tcltk/tcl/blob/core-8-6-16/license.terms) is included for review.

## Genome data

Preserve the versioned hg19 and mm10 BSgenome packages for scwbATAC. Both declare Artistic-2.0. Review assembly-provider restrictions separately from these package terms under [UCSC data guidance](https://www.genome.ucsc.edu/license/). JASPAR2020 0.99.10 declares GPL-2, with source included. Credit the [JASPAR database](https://jaspar.elixir.no/privacy-policy/) independently and confirm the historical 2020 data terms before release.

## GPU runtime

Check gpu.tsv alongside the actual installed notices. The comparison uses SHA-256 entries in installed Python wheel RECORDs. This checks local consistency, without authenticating the source of each wheel. A name match provides a review lead only.

* Ten NVIDIA packages carry the CUDA agreement. Review sections 1.1.2, 2.2, 2.3 and Attachment A in the [12.4.1 terms](https://docs.nvidia.com/cuda/archive/12.4.1/eula/index.html). Section 2.3 addresses unmodified components designed exclusively for Linux or FreeBSD. Check application-only access, permitted developer tools, end-user obligations and the Linux scope for each file.
* Review libcheckpoint, libnvperf_host, libnvperf_target, libpcsamplingutil, libcusolverMg and libnvJitLink. The simple name check did not locate them in the corresponding installed texts. Retain notices for NCCL. Check the versioned shared libraries and headers under the separate cuDNN and cuSPARSELt supplements.
* Review the separate copies in Triton, especially ptxas, cuobjdump, nvdisasm, CUPTI and libdevice. A permissive licence for the Python wrapper does not establish redistribution permission for those third-party binaries.
* Keep the CUDA-enabled build private pending review. If the terms do not cover the public image, publish a tested installer that obtains GPU components directly from their vendors or separately qualify a CPU image. Re-run the inventory and functionality checks after any change.

## Source correspondence

The source archives were matched by release identity and checked against the local hashes in sources.lock. Review modifications, native libraries and build information independently. Pay particular attention to the eight local R snapshots, the Pandoc upstream release, embedded igraph code, the pinned BPCells patch, and compiled Python dependencies. Ubuntu package names, source versions and file digests are indexed separately. The Ubuntu index omits externally packaged Pandoc. Confirm provenance against signed indexes and verify the source delivery route under the applicable terms, including [GPLv2 section 3](https://spdx.org/licenses/GPL-2.0.html) and [AGPLv3 section 6](https://spdx.org/licenses/AGPL-3.0.html).
