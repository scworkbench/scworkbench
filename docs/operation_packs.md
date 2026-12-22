# Operation packs

Core exposes four operations. Each installed pack contributes methods after explicit process-local activation. A distribution manifest pins the source and operation inventory of each included pack. The installation receipt records what was installed.

The sole executable declaration is `scworkbench.operation_pack.current`, validated against installed `protocol/operation-contract.schema.json`. Packs use R entry points and callbacks of the form `function(readers, writers, params, context)`. An R-owned scientific method may invoke its own declared Python dependencies; native Python operation-pack distribution activation and historical operation ABI routing are retired. The standalone Python bridge remains separate.

Installation and namespace loading are inert. `wb_operation_pack_validate(package, lib.loc=...)` authenticates the exact installed declaration without activation; `wb_operation_pack_load(package, lib.loc=...)` explicitly activates it. `wb_operation_pack_activate(manifest, lib.loc=...)` authenticates the manifest against that installed package. `wb_operation_pack_inspect()` shows its current contract, identity, declarations and usage state. Loading a package does not grant unrelated code access to a bundle.

Public execution uses `wb_session_run_op()`. Core binds declared scientific IO, source and selected/reference axes, effective parameters, dependencies and mandatory output closure. Issued readers and writers expose only admitted capabilities. Callbacks do not receive a storage root, SQL connection or provenance writer. Output publication, native materialization, rollback, promotion and recovery remain core-owned.

Current calls retain minimal `invocation.json` facts and actual native output references. Recipients inspect existing getters, model codecs, provenance and native identities without the producer package. Manual values and no-schema producers remain unknown when they lack an actual current producer claim. Naming an operation does not manufacture that claim. Explicit current claims require their actual invocation and exact source occurrence.

Native scientific formats and hash schemes keep their established names and preimages, including graph-v2, canonical JSON v1, model source linkage and payload manifests. Their version labels do not select an operation runtime. Historical request/receipt/state transport replay is unavailable.

See the [SDK workflow](operation_pack_sdk.md) and installed [author guide](../inst/sdk/operation-packs/GUIDE.md) for current authoring, bounded matrix IO, graphs and contained models. Retained native compatibility and scientific reproducibility are distinct: the accepted scientific evidence keeps its recorded tolerances, failures and limitations.

## Moving an existing Slingshot analysis

Activate scwbTrajectory before importing a trusted Seurat object. A single
compatible fit in `misc[["slingshot"]]` can be adopted alongside its matching
two-dimensional reduction. For several matches, inspect the candidates
and select one explicitly. The adoption receipt identifies the source.
Replaying adoption verifies the retained evidence without fitting again.

The historical core entry points `wb_slingshot_adoption_model()` and
`wb_op_slingshot_adopt()` have retired. The pack operation is
`scwbtrajectory::slingshot_adopt`. A standalone native RDS, a partial axis
or a different coordinate tolerance requires the original environment.
Keep that environment for replaying historical unqualified adoption runs.
The stored primitives remain available through generic getters.

Use `wb_model_records()` for a payload-free inventory and
`wb_art_sibling()` to retrieve a companion identifier by output name.
Trajectory reports and membership weights are now available through
`scwbTrajectory::wb_list_trajectory_models()` and
`scwbTrajectory::wb_trajectory_lineage_weights()`.
