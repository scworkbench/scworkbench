# Getting Started and Documentation

[Start here](../inst/onboarding/START_HERE.md) to import data, continue a bundle or recover a session. Learn how [primitives connect operations](../inst/onboarding/PRIMITIVES.md).

This is the public documentation index. It describes the current package
contracts and links only to maintained material.

## Start by Role

- **Existing analysis** — [open a bundle with scwbClient](../inst/onboarding/AGENT_OPERATOR_GUIDE.md), inspect saved results and resume an unfinished checkpoint or branch from a retained result.
- **New analysis** — run [First analysis](../inst/onboarding/FIRST_ANALYSIS.md) to create and continue a small bundle, then [Make and revise an RNA map](../inst/onboarding/RNA_MAP_TUTORIAL.md) to compare two retained PCA/UMAP branches on real counts. Use the [system overview](../inst/onboarding/SYSTEM_OVERVIEW.md) and [operator guide](../inst/onboarding/AGENT_OPERATOR_GUIDE.md) when moving to your own data.
- **Pack author:** start with the [Operation Pack SDK](operation_pack_sdk.md). Scaffold a current R pack, declare primitive exchange, implement the calculation, and test the installed lifecycle. Do not copy engine internals from an official pack.
- **Engine developer:** read [extension engineering](extension_engineering.md) and [source ownership](source_ownership.md). Add core authority only when an existing primitive/capability cannot express the exchange.
- **Recipient:** use [recipient audit](recipient_audit.md). Inspection is pack-free; running or replaying a method is not.

The [distribution manifest](../inst/distribution/README.md) records the packs shipped together.
Choose trusted packages with the `packs` argument to `scwbClient::scwb_open()` or activate them directly with `wb_operation_pack_load()`.
Dataset-specific collaborator workflows belong in their project documentation,
not in generic package onboarding.

## Installed Documentation

```r
library(scworkbench)
system.file("onboarding", "README.md", package = "scworkbench")
system.file("sdk", "operation-packs", "GUIDE.md", package = "scworkbench")
system.file("distribution", "README.md", package = "scworkbench")
wb_operation_pack_capabilities()
```

These installed resources work without a checkout. Source-distributed guides
and generated references are linked below. Backend support, trust boundaries,
and test limitations are documented in the system overview and SDK catalog.

## Reference Map

- **Getting started:** this page and the shipped [onboarding library](../inst/onboarding/README.md).
- **Bundle concepts:** [bundle_concepts.md](bundle_concepts.md).
- **Ingestion:** [ingestion.md](ingestion.md).
- **Sessions and operations:** [sessions_and_ops.md](sessions_and_ops.md).
- **Promotion and provenance:** [promotion_and_provenance.md](promotion_and_provenance.md) and [provenance_identity_schemes.md](provenance_identity_schemes.md).
- **Recipient audit:** [recipient_audit.md](recipient_audit.md).
- **Source declarations:** [source_ingestion.md](source_ingestion.md).
- **Python bridge:** [python_bridge.md](python_bridge.md) and the installed protocol schema at `system.file("protocol/pybench-op-v2.schema.json", package = "scworkbench")`.
- **Extension engineering:** [extension_engineering.md](extension_engineering.md).
- **Operation packs:** [activation and current contract](operation_packs.md) and [SDK tutorial and checks](operation_pack_sdk.md).
- **Contributing and support:** [CONTRIBUTING.md](CONTRIBUTING.md) and [SUPPORT.md](SUPPORT.md).
- **Composite releases:** [release_process.md](release_process.md) and the package [changelog](../NEWS.md).
- **Durable bundle contracts:** [bundle_state_contract.md](bundle_state_contract.md), [bundle_integrity_validation.md](bundle_integrity_validation.md), [bundle_path_containment_and_trust.md](bundle_path_containment_and_trust.md), and [bundle_writer_lock.md](bundle_writer_lock.md).
- **Lifecycle, sessions, and promotion:** [entity_lifecycle.md](entity_lifecycle.md), [durable_resumable_sessions.md](durable_resumable_sessions.md), and [promotion_and_provenance.md](promotion_and_provenance.md).
- **Matrix and reader memory scope:** [matrix_selection_contract.md](matrix_selection_contract.md).
- **Metadata and primitives:** [metadata_field_identity.md](metadata_field_identity.md), [metadata_cell_vector_diagnostics.md](metadata_cell_vector_diagnostics.md), and [tabular_primitives.md](tabular_primitives.md).
- **Python-backed operations:** [pybench_op_protocol_v2.md](pybench_op_protocol_v2.md), [scvi_train.md](scvi_train.md), [peakvi_fit.md](peakvi_fit.md), and [rna_map_ops.md](rna_map_ops.md).
- **Trajectory composition:** [trajectory_fit_family_contract.md](trajectory_fit_family_contract.md), [trajectory_segment_contract.md](trajectory_segment_contract.md), and [trajectory_segment_join_contract.md](trajectory_segment_join_contract.md).
- **Generated references:** operation, getter, primitive, artifact, parameter,
  recipe, plot, wrangler, schema, semantic, mutation, and graph catalogs listed
  in [source_ownership.md](source_ownership.md).

The package is MIT licensed. See [LICENSE.md](../LICENSE.md). It makes no
claim of CRAN or Bioconductor acceptance.
