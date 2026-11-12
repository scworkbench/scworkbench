# scworkbench Scientific Mutation Route Catalog

<!-- Generated from wb_mutation_catalog_semantic(); do not edit entries by hand. -->

Record count: 98

Meaningful public transformations: 56

Exported directly guarded functions: 19

Exactly-one-route invariant: PASS

## `wb_op_catalog_semantic`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_all`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_counts_by`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_filter`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_in_dataset`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_intersect`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_order_like`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_sample`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_setdiff`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_split_by`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_top_n_by`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_cells_union`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_expr_avg_by`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_expr_frac_nonzero_by`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_expr_pseudobulk_by`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_expr_slice`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_expr_vector`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_expr_zscore_by_feature`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_feature_set_import`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_op_interface`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_metadata_cell_vector`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_op_slingshot_adopt`

Category: operation_implementation

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_computation`

## `wb_set_create`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_cell_set_add`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_cell_set_remove`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_cell_set_set`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_cell_set_replace`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_cell_set_define`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_cell_set_derive`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_set_cell_set_style`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_feature_set_replace`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_feature_set_delete`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_feature_set_import_table`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_feature_set_import_list`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_feature_set_namespace_transfer`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_implementation`

Supported route: `registered_session_execution_and_promotion`

## `wb_matrix_set_genome`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_motif_library_register`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_motif_register`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_motif_library_import_jaspar`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_motif_match_replace`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_capsule_register`

Category: registry_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `exclusive_atomic_capsule_publication`

## `wb_add_space`

Category: matrix_space_model_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_register_matrix_fragment`

Category: matrix_space_model_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_attach_cell_vector`

Category: matrix_space_model_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `.wb_pybench_preregister_outputs`

Category: matrix_space_model_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `registered_session_execution_and_promotion`

## `.wb_promote_model_ref`

Category: matrix_space_model_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `wb_repair_model_ref_paths`

Category: matrix_space_model_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_init_bundle`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_define_cells`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_define_cells_from_seurat`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `.wb_write_cell_metadata`

Category: attachment_ingestion

Exported: false

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_metadata_import`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_attach_validate`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_validation`

## `wb_attach_normalize`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_validation`

## `wb_attach_apply`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_attach_to_cells`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_attach_matrix`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_attach_matrix_from_seurat`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_attach_space`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_attach_spaces_from_seurat`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_attach_metadata`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_ingest_apply`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_ingest_validate`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_validation`

## `wb_ingest_normalize`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_validation`

## `wb_ingest_report`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_validation`

## `wb_ingest_reports`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: false

Boundary: `pure`

Supported route: `direct_pure_validation`

## `wb_ingest_cells`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_low_level`

Supported route: `active_bundle_assembly_transaction`

## `wb_bundle_from_10x_mtx`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_bundle_from_h5ad`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_bundle_from_sce`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_bundle_from_seurat`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_publish_app_bundle`

Category: attachment_ingestion

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `declared_ingestion_transaction`

## `wb_refresh_manifest`

Category: guarded_derived_state_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `guarded_internal`

Supported route: `engine_guarded_internal_refresh`

## `wb_entity_supersede`

Category: lifecycle_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `explicit_entity_lifecycle_transaction`

## `wb_entity_retract`

Category: lifecycle_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `explicit_entity_lifecycle_transaction`

## `wb_entity_reject`

Category: lifecycle_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `explicit_entity_lifecycle_transaction`

## `wb_entity_mark_ephemeral`

Category: lifecycle_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `explicit_entity_lifecycle_transaction`

## `wb_art_delete`

Category: lifecycle_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `explicit_entity_lifecycle_transaction`

## `wb_unsafe_purge_ephemeral_entity`

Category: lifecycle_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `unsafe_public_transaction`

Supported route: `confirmed_unreferenced_ephemeral_purge`

## `wb_migrate_artifacts`

Category: bundle_state_coordination

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `exclusive_guarded_schema_migration`

## `wb_migrate_bundle`

Category: bundle_state_coordination

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `exclusive_guarded_schema_migration`

## `wb_finalize_recipient_bundle`

Category: bundle_state_coordination

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `exclusive_recipient_finalization`

## `.wb_entity_bind_provenance`

Category: provenance_binding_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `transaction_coupled_provenance_binding`

## `wb_promote_analysis`

Category: primitive_payload_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `provenance_promotion`

## `wb_session_promote_current`

Category: primitive_payload_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `provenance_promotion`

## `wb_client_promote`

Category: primitive_payload_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `provenance_promotion`

## `wb_target_execute_plan`

Category: primitive_payload_writer

Exported: true

Implemented: true

Durable mutation: true

Boundary: `public_transaction`

Supported route: `provenance_promotion`

## `wb_write_cell_vector`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `registered_session_execution_and_promotion`

## `wb_register_cell_vector`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `registered_session_execution_and_promotion`

## `.wb_promote_cell_vector`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_cell_vector_family`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_feature_table`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_obs_table`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_path_2d_family`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_relation_family`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_space_path_family`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_promote_space_2d_ref`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `provenance_promotion`

## `.wb_stage_prepare_materializations`

Category: primitive_payload_writer

Exported: false

Implemented: true

Durable mutation: true

Boundary: `internal`

Supported route: `registered_session_execution_and_promotion`
