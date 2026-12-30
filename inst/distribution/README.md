# Distribution manifest

[manifest.json](manifest.json) records the source revisions, manifest digests
and operation counts for one distribution. The build pins the core revision
in its receipt. Every pack follows the same installation and activation rules.
A different build may include a different set of packs.

## Choose packs for an analysis

Start R in the image. Installation leaves the core catalog unchanged.
Load the packs you need in each R process.

```r
library(scworkbench)
wb_operation_pack_load("scwbReferenceMap")
wb_operation_pack_load("scwbRepresentation")
wb_operation_packs()
wb_list_ops()
```

The manifest is available from the installed package.

```r
path <- system.file("distribution", "manifest.json", package = "scworkbench")
manifest <- jsonlite::read_json(path)
vapply(manifest$packs, function(pack) pack$package, character(1))
```

## Verify a complete build

In a fresh process, the following checks and activates every pack listed in the
manifest. It verifies the receipt, source and installed identities, dependencies
and catalog before activation. A failed activation restores the prior registry.

```r
library(scworkbench)
source(system.file("distribution", "activate.R", package = "scworkbench"))
result <- scwb_distribution_activate("/opt/distribution_installation_receipt.json")
result$operations
```

## Install from source

Use clean Git checkouts at the manifest revisions and a Python interpreter
with the dependencies of the selected packs. Set SCWB_LATENT_PYTHON to the
same interpreter in the process verifying this build.

```sh
Rscript --vanilla inst/distribution/install.R \
  /path/to/scworkbench /path/to/pybench /path/to/operation_packs \
  /path/to/python /path/to/clean-r-library /path/to/receipt.json
```

To build a SIF, follow the source checkout's containers/apptainer/DISTRIBUTION.md.

## Pinned pack inventory

| Pack | Method area | Current methods | Contract |
| --- | --- | --- | --- |
| scwbStatistics | Statistical association | 17 | current |
| scwbGenePrograms | Gene programs and signatures | 12 | current |
| scwbRNA | RNA preprocessing and Seurat VST for genes or peaks | 5 | current |
| scwbRepresentation | Representations and neighbours | 7 | current |
| scwbTrajectory | Trajectory analysis | 39 | current |
| scwbLatent | Model-bound latent spaces | 6 | current |
| scwbATAC | TF-IDF, peak selection, motif activity and reference projection | 5 | current |
| scwbNetworks | Network analysis | 11 | current |
| scwbReferenceMap | Calibration and transfer | 2 | current |
| scwbEdgeR | Count normalization, filtering and differential expression | 8 | current |
| scwbFastMNN | Batch-corrected coordinates | 1 | current |
| scwbLimma | Linear models, contrasts and differential expression | 15 | current |
| scwbScrapper | Quality control, normalization, variable genes and pseudobulk | 4 | current |

The local candidate contains 13 packs with 132 operations and four core operations.
Use the local source snapshots for the pins in this candidate. The generic
distribution builder assumes published revisions. The candidate also needs
scwbBioc and the R dependencies recorded in its version lock.
