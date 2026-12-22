# scworkbench Artifact Type Catalog

<!-- Generated from wb_artifact_type_catalog_semantic(); do not edit entries by hand. -->

Artifact type count: 78

## cell_vector

### `cell_vector`

Title: Per-Cell Vector Artifact

Description: Promoted per-cell scalar/categorical vector such as pseudotime, labels, entropy, or module score.

Table type: (none)

Entity kind: cell

Use when:
- load per-cell values
- plot overlays or distributions

## cell_vector_family

### `cell_vector_family`

Title: Per-Cell Vector Family Artifact

Description: Promoted keyed family of per-cell vectors, for example UCell signatures or chromVAR deviations.

Table type: (none)

Entity kind: cell_by_key

Use when:
- select one score family key
- compare many signatures or motifs

## feature_table

### `feature_table:knn_pseudobulk`

Title: KNN Pseudobulk Feature Table

Description: Feature summaries over KNN neighborhoods.

Table type: knn_pseudobulk

Entity kind: feature

Use when:
- inspect local pseudobulk expression

### `feature_table:cell_vector_assoc`

Title: Table Type: cell_vector_assoc

Description: Promoted feature_table artifact with table_type='cell_vector_assoc'.

Table type: cell_vector_assoc

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `feature_table:de_wilcox`

Title: Table Type: de_wilcox

Description: Promoted feature_table artifact with table_type='de_wilcox'.

Table type: de_wilcox

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `feature_table:feature_trend_spearman`

Title: Table Type: feature_trend_spearman

Description: Promoted feature_table artifact with table_type='feature_trend_spearman'.

Table type: feature_trend_spearman

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `feature_table:markers_topn`

Title: Table Type: markers_topn

Description: Promoted feature_table artifact with table_type='markers_topn'.

Table type: markers_topn

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `feature_table:trajectory_branch_compare`

Title: Table Type: trajectory_branch_compare

Description: Promoted feature_table artifact with table_type='trajectory_branch_compare'.

Table type: trajectory_branch_compare

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `feature_table:trajectory_de`

Title: Table Type: trajectory_de

Description: Promoted feature_table artifact with table_type='trajectory_de'.

Table type: trajectory_de

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `feature_table:rna_qc_feature_membership`

Title: Table Type: rna_qc_feature_membership

Description: Promoted feature_table artifact with table_type='rna_qc_feature_membership'.

Table type: rna_qc_feature_membership

Entity kind: feature

Use when:
- inspect promoted table payload
- route artifact through semantic planning

## graph

### `graph`

Title: Graph Artifact

Description: Retained ordered NEI graph with independent content, binding and path-free descriptor identities; graph-isomorphism equivalence is not asserted.

Table type: (none)

Entity kind: graph

Use when:
- inspect bounded graph components without its authoring pack
- authenticate optional retained source axes

## model_ref

### `model_ref`

Title: Model Reference Artifact

Description: Promoted model reference for projection or method-specific reuse.

Table type: (none)

Entity kind: model

Use when:
- reuse fitted UMAP or trajectory models

## obs_table

### `obs_table:derived_cell_set_manifest`

Title: Derived Cell-Set Manifest

Description: Lifecycle manifest for a named derived cell set, including role, status, counts, recipe availability, source summary, and derivation metadata.

Table type: derived_cell_set_manifest

Entity kind: cell_set

Use when:
- audit derived analysis universes
- trace claim-supporting cell-set materialization

### `obs_table:derived_cell_set_rules`

Title: Derived Cell-Set Rule Table

Description: Ordered per-rule audit table for a derived cell set, including input/output counts and selector/source fields.

Table type: derived_cell_set_rules

Entity kind: cell_set_rule

Use when:
- inspect derived cell-set filters
- explain why cells entered or left an analysis universe

### `obs_table:feature_set_import_summary`

Title: Feature-Set Import Summary

Description: Summary counts for a feature-set library import into bundle namespaces.

Table type: feature_set_import_summary

Entity kind: namespace

Use when:
- audit gene-set library imports
- check imported/rejected set counts

### `obs_table:feature_set_import_manifest`

Title: Feature-Set Import Manifest

Description: One row per parsed feature set with namespace, collection, mapped-gene counts, status, and source metadata.

Table type: feature_set_import_manifest

Entity kind: feature_set

Use when:
- audit imported feature sets
- trace namespace registry mutations

### `obs_table:feature_set_import_rejected`

Title: Rejected Feature-Set Import Table

Description: Feature sets rejected during import, typically because no source genes mapped to the target matrix.

Table type: feature_set_import_rejected

Entity kind: feature_set

Use when:
- inspect missing gene sets
- debug feature-set import failures

### `obs_table:feature_set_transfer_summary`

Title: Feature-Set Transfer Summary

Description: Summary of matrix-scoped feature-set namespace transfer between comparable matrices.

Table type: feature_set_transfer_summary

Entity kind: namespace

Use when:
- audit feature-set namespace transfer
- confirm transferred/skipped/rejected set counts

### `obs_table:feature_set_transfer_manifest`

Title: Feature-Set Transfer Manifest

Description: One row per source feature set transferred or rejected between source and target matrices.

Table type: feature_set_transfer_manifest

Entity kind: feature_set

Use when:
- trace transferred feature-set registry mutations
- audit retained and dropped members after matrix transfer

### `obs_table:feature_set_transfer_rejected`

Title: Rejected Feature-Set Transfer Table

Description: Feature sets rejected during matrix namespace transfer because retained target members failed thresholds.

Table type: feature_set_transfer_rejected

Entity kind: feature_set

Use when:
- inspect lossy transfer failures
- debug feature-set transfer thresholds

### `obs_table:cell_vector_association_contingency`

Title: Cell Vector Association Contingency

Description: Observed and expected counts for categorical-by-categorical cell-vector association.

Table type: cell_vector_association_contingency

Entity kind: contingency_cell

Use when:
- inspect category balance
- diagnose sparse expected counts

### `obs_table:cell_vector_association_cells`

Title: Cell Vector Association Cells

Description: Per-cell values used in a continuous-by-continuous association.

Table type: cell_vector_association_cells

Entity kind: cell

Use when:
- inspect correlation inputs
- plot paired continuous metadata

### `obs_table:chromvar_summary`

Title: chromVAR Motif Summary

Description: Summary statistics for chromVAR motif deviations.

Table type: chromvar_summary

Entity kind: motif

Use when:
- inspect motif activity summaries

### `obs_table:knn_neighbors`

Title: KNN Neighbor Table

Description: Cell-neighbor relationships from a KNN graph/query.

Table type: knn_neighbors

Entity kind: neighbor

Use when:
- inspect local neighborhoods

### `obs_table:model_bound_latent_union_summary`

Title: Model-Bound Latent Union Summary

Description: Model identity, fitted and projected source spaces, disjoint cell counts, dimensions, and unchanged row-bind semantics for a combined latent space.

Table type: model_bound_latent_union_summary

Entity kind: space

Use when:
- audit reference-query latent integration
- verify PeakVI or scVI projection ancestry before joint UMAP

### `obs_table:attach_report`

Title: Table Type: attach_report

Description: Promoted obs_table artifact with table_type='attach_report'.

Table type: attach_report

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_suffix_label`

Title: Table Type: cell_suffix_label

Description: Promoted obs_table artifact with table_type='cell_suffix_label'.

Table type: cell_suffix_label

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_assoc_group_stats`

Title: Table Type: cell_vector_assoc_group_stats

Description: Promoted obs_table artifact with table_type='cell_vector_assoc_group_stats'.

Table type: cell_vector_assoc_group_stats

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_association_summary`

Title: Table Type: cell_vector_association_summary

Description: Promoted obs_table artifact with table_type='cell_vector_association_summary'.

Table type: cell_vector_association_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_compare`

Title: Table Type: cell_vector_compare

Description: Promoted obs_table artifact with table_type='cell_vector_compare'.

Table type: cell_vector_compare

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_compare_summary`

Title: Table Type: cell_vector_compare_summary

Description: Promoted obs_table artifact with table_type='cell_vector_compare_summary'.

Table type: cell_vector_compare_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_calibration_summary`

Title: Table Type: cell_vector_family_calibration_summary

Description: Promoted obs_table artifact with table_type='cell_vector_family_calibration_summary'.

Table type: cell_vector_family_calibration_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_qc_group_summary`

Title: Table Type: cell_vector_family_qc_group_summary

Description: Promoted obs_table artifact with table_type='cell_vector_family_qc_group_summary'.

Table type: cell_vector_family_qc_group_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_qc_key_summary`

Title: Table Type: cell_vector_family_qc_key_summary

Description: Promoted obs_table artifact with table_type='cell_vector_family_qc_key_summary'.

Table type: cell_vector_family_qc_key_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_qc_pairwise_summary`

Title: Table Type: cell_vector_family_qc_pairwise_summary

Description: Promoted obs_table artifact with table_type='cell_vector_family_qc_pairwise_summary'.

Table type: cell_vector_family_qc_pairwise_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_graph_smooth_summary`

Title: Table Type: cell_vector_family_graph_smooth_summary

Description: Promoted obs_table artifact with table_type='cell_vector_family_graph_smooth_summary'.

Table type: cell_vector_family_graph_smooth_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_reduce_decision_table`

Title: Table Type: cell_vector_family_reduce_decision_table

Description: Promoted obs_table artifact with table_type='cell_vector_family_reduce_decision_table'.

Table type: cell_vector_family_reduce_decision_table

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_family_reduce_summary`

Title: Table Type: cell_vector_family_reduce_summary

Description: Promoted obs_table artifact with table_type='cell_vector_family_reduce_summary'.

Table type: cell_vector_family_reduce_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:cell_vector_winners`

Title: Table Type: cell_vector_winners

Description: Promoted obs_table artifact with table_type='cell_vector_winners'.

Table type: cell_vector_winners

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:feature_set_overlap_qc`

Title: Table Type: feature_set_overlap_qc

Description: Promoted obs_table artifact with table_type='feature_set_overlap_qc'.

Table type: feature_set_overlap_qc

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:feature_set_overlap_qc_summary`

Title: Table Type: feature_set_overlap_qc_summary

Description: Promoted obs_table artifact with table_type='feature_set_overlap_qc_summary'.

Table type: feature_set_overlap_qc_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:generic`

Title: Table Type: generic

Description: Promoted obs_table artifact with table_type='generic'.

Table type: generic

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:ingest_report`

Title: Table Type: ingest_report

Description: Promoted obs_table artifact with table_type='ingest_report'.

Table type: ingest_report

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:matrix_log_normalize_summary`

Title: Table Type: matrix_log_normalize_summary

Description: Promoted obs_table artifact with table_type='matrix_log_normalize_summary'.

Table type: matrix_log_normalize_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:pathway_enrich`

Title: Table Type: pathway_enrich

Description: Promoted obs_table artifact with table_type='pathway_enrich'.

Table type: pathway_enrich

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:space_path_score_summary`

Title: Table Type: space_path_score_summary

Description: Promoted obs_table artifact with table_type='space_path_score_summary'.

Table type: space_path_score_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_branch_compare_summary`

Title: Table Type: trajectory_branch_compare_summary

Description: Promoted obs_table artifact with table_type='trajectory_branch_compare_summary'.

Table type: trajectory_branch_compare_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_de_summary`

Title: Table Type: trajectory_de_summary

Description: Promoted obs_table artifact with table_type='trajectory_de_summary'.

Table type: trajectory_de_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_geneset_dynamics`

Title: Table Type: trajectory_geneset_dynamics

Description: Promoted obs_table artifact with table_type='trajectory_geneset_dynamics'.

Table type: trajectory_geneset_dynamics

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_geneset_dynamics_curve`

Title: Table Type: trajectory_geneset_dynamics_curve

Description: Promoted obs_table artifact with table_type='trajectory_geneset_dynamics_curve'.

Table type: trajectory_geneset_dynamics_curve

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_geneset_dynamics_driver_curve`

Title: Table Type: trajectory_geneset_dynamics_driver_curve

Description: Promoted obs_table artifact with table_type='trajectory_geneset_dynamics_driver_curve'.

Table type: trajectory_geneset_dynamics_driver_curve

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_geneset_dynamics_drivers`

Title: Table Type: trajectory_geneset_dynamics_drivers

Description: Promoted obs_table artifact with table_type='trajectory_geneset_dynamics_drivers'.

Table type: trajectory_geneset_dynamics_drivers

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_geneset_dynamics_summary`

Title: Table Type: trajectory_geneset_dynamics_summary

Description: Promoted obs_table artifact with table_type='trajectory_geneset_dynamics_summary'.

Table type: trajectory_geneset_dynamics_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_geneset_dynamics_top`

Title: Table Type: trajectory_geneset_dynamics_top

Description: Promoted obs_table artifact with table_type='trajectory_geneset_dynamics_top'.

Table type: trajectory_geneset_dynamics_top

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_route_smooth`

Title: Table Type: trajectory_route_smooth

Description: Promoted obs_table artifact with table_type='trajectory_route_smooth'.

Table type: trajectory_route_smooth

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_route_smooth_summary`

Title: Table Type: trajectory_route_smooth_summary

Description: Promoted obs_table artifact with table_type='trajectory_route_smooth_summary'.

Table type: trajectory_route_smooth_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_signal_dynamics`

Title: Table Type: trajectory_signal_dynamics

Description: Promoted obs_table artifact with table_type='trajectory_signal_dynamics'.

Table type: trajectory_signal_dynamics

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_signal_dynamics_curve`

Title: Table Type: trajectory_signal_dynamics_curve

Description: Promoted obs_table artifact with table_type='trajectory_signal_dynamics_curve'.

Table type: trajectory_signal_dynamics_curve

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_signal_dynamics_summary`

Title: Table Type: trajectory_signal_dynamics_summary

Description: Promoted obs_table artifact with table_type='trajectory_signal_dynamics_summary'.

Table type: trajectory_signal_dynamics_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_signal_dynamics_top`

Title: Table Type: trajectory_signal_dynamics_top

Description: Promoted obs_table artifact with table_type='trajectory_signal_dynamics_top'.

Table type: trajectory_signal_dynamics_top

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_segment_manifest`

Title: Table Type: trajectory_segment_manifest

Description: Promoted obs_table artifact with table_type='trajectory_segment_manifest'.

Table type: trajectory_segment_manifest

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_segment_join_manifest`

Title: Table Type: trajectory_segment_join_manifest

Description: Promoted obs_table artifact with table_type='trajectory_segment_join_manifest'.

Table type: trajectory_segment_join_manifest

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_segment_path_join_manifest`

Title: Table Type: trajectory_segment_path_join_manifest

Description: Promoted obs_table artifact with table_type='trajectory_segment_path_join_manifest'.

Table type: trajectory_segment_path_join_manifest

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_segment_display_path_endpoint_qc`

Title: Table Type: trajectory_segment_display_path_endpoint_qc

Description: Promoted obs_table artifact with table_type='trajectory_segment_display_path_endpoint_qc'.

Table type: trajectory_segment_display_path_endpoint_qc

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_segment_local_membership`

Title: Table Type: trajectory_segment_local_membership

Description: Promoted obs_table artifact with table_type='trajectory_segment_local_membership'.

Table type: trajectory_segment_local_membership

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_signature_smooth`

Title: Table Type: trajectory_signature_smooth

Description: Promoted obs_table artifact with table_type='trajectory_signature_smooth'.

Table type: trajectory_signature_smooth

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_signature_smooth_summary`

Title: Table Type: trajectory_signature_smooth_summary

Description: Promoted obs_table artifact with table_type='trajectory_signature_smooth_summary'.

Table type: trajectory_signature_smooth_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_smooth`

Title: Table Type: trajectory_smooth

Description: Promoted obs_table artifact with table_type='trajectory_smooth'.

Table type: trajectory_smooth

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_smooth_summary`

Title: Table Type: trajectory_smooth_summary

Description: Promoted obs_table artifact with table_type='trajectory_smooth_summary'.

Table type: trajectory_smooth_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_vector_smooth`

Title: Table Type: trajectory_vector_smooth

Description: Promoted obs_table artifact with table_type='trajectory_vector_smooth'.

Table type: trajectory_vector_smooth

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:trajectory_vector_smooth_summary`

Title: Table Type: trajectory_vector_smooth_summary

Description: Promoted obs_table artifact with table_type='trajectory_vector_smooth_summary'.

Table type: trajectory_vector_smooth_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:ucell_signature_summary`

Title: Table Type: ucell_signature_summary

Description: Promoted obs_table artifact with table_type='ucell_signature_summary'.

Table type: ucell_signature_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:rna_qc_metrics_summary`

Title: Table Type: rna_qc_metrics_summary

Description: Promoted obs_table artifact with table_type='rna_qc_metrics_summary'.

Table type: rna_qc_metrics_summary

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

### `obs_table:winner_cell_set_manifest`

Title: Table Type: winner_cell_set_manifest

Description: Promoted obs_table artifact with table_type='winner_cell_set_manifest'.

Table type: winner_cell_set_manifest

Entity kind: generic

Use when:
- inspect promoted table payload
- route artifact through semantic planning

## path_2d_family

### `path_2d_family`

Title: 2D Path Family Artifact

Description: Promoted 2D trajectory or lineage curves.

Table type: (none)

Entity kind: path_point

Use when:
- draw trajectory curves
- inspect selected lineages

## relation_family

### `relation_family`

Title: Relation Family Artifact

Description: Promoted sparse long-form cell-to-key relations such as branch membership.

Table type: (none)

Entity kind: cell_relation

Use when:
- inspect branch assignment
- load fuzzy membership

## space_2d

### `space_2d`

Title: 2D Space Artifact

Description: Promoted reference to a 2D bundle space.

Table type: (none)

Entity kind: cell

Use when:
- plot embeddings
- provide spatial context to wranglers

## space_path_family

### `space_path_family`

Title: Space Path Family Artifact

Description: Promoted high-dimensional route/trajectory paths.

Table type: (none)

Entity kind: space_path_point

Use when:
- score cells against checkpoint paths
- reuse space trajectories
