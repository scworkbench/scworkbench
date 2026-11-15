# Import an installed JASPAR selection

Use the public ingestion owner on an open bundle, including a finalized and
reopened recipient. The installed package supplies the data; this call downloads
nothing.

```r
wb_motif_library_import_jaspar(
  b, motif_library = "jaspar2020_vertebrate_core_latest",
  jaspar_pkg = "JASPAR2020", collection = "CORE",
  tax_group = "vertebrates", all_versions = FALSE,
  key_namespace = "jaspar2020_vertebrate_core_latest",
  organism = "Mus musculus", genome_build = "mm10"
)
wb_motif_libraries(b)
motifs <- wb_motifs(b, "jaspar2020_vertebrate_core_latest")
```

Supply `species`, `tax_group`, or both. Each filter accepts one value;
both filters together intersect. At least one is required. Species accepts native
JASPAR taxon IDs or names. Collection validation uses the installed TFBSTools
query. Empty, missing, multi-value or malformed filter values and non-scalar
version flags are rejected. `motif_ids`/`motif_names` remain postfilters.

`all_versions=FALSE` means the globally latest version of each JASPAR profile,
using native JASPAR semantics. It does not mean the latest version within the
selected species. `TRUE` requests all matching profile versions. Existing calls
with `species="10090"` and no new options retain their selection and `ID_name`
engine keys.

Engine motif keys are global. Use an explicit distinct `key_namespace` to retain
overlapping libraries independently; keys then become `namespace::ID_name`.
An existing key owned by another library is rejected atomically. No existing
motif is silently moved. Namespace accepts alphanumeric characters, dots,
underscores and hyphens, beginning with an alphanumeric character. This changes
only the engine key; external versioned JASPAR motif IDs, profile names, exact
PFMs and source experimental-species annotations remain intact. Library
organism/build labels describe intended analysis use, not the experimental
origin of every profile.

The typed `registry_manifest` ingestion artifact retains the declared query,
namespace, installed JASPAR/TFBSTools package versions and selected motif IDs.
Inspect it with `wb_art_list()` and `wb_art_load()`, or through the ingestion
run's ordinary provenance details. Registry writes and retained provenance are
one transaction; failed imports roll back together.

In the pinned JASPAR2020 0.99.10 / TFBSTools 1.46.0 environment, the example
selects 746 profiles. This is a dataset observation, not an API constant. The
mouse-only latest query selects 107; their intersection is 106 because installed
Foxn1 MA1684.1 has Mus musculus species but a plants tax_group annotation. The
strict vertebrate query preserves this source annotation and excludes that
profile. It includes EBF1/PAX5/E2F/MYC/MAX profiles without implying unique TF
activity specificity. No profile is substituted or silently added.
