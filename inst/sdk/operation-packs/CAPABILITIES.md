# Current operation-pack capabilities

Generated from operation-contract.schema.json by inst/dev/generate_operation_pack_sdk_catalog.R.
The catalogue describes the single current R contract; it supplies no access grants or scientific validation.

- `cell_vector`
- `cell_vector_family`
- `feature_table`
- `graph`
- `matrix`
- `model_ref`
- `obs_table`
- `path_2d_family`
- `relation_family`
- `space`
- `space_2d`
- `space_path_family`

Registry snapshots and cell-set admission are capabilities, not additional primitive kinds.
Axes, budgets, containment, source occurrences and mandatory siblings are admitted by the declared policies.
R callbacks may invoke their qualified scientific Python processes; native Python pack activation is not supported.
