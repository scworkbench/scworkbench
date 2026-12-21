# Sparse kNN operation-pack boundary

`knn_neighbors` and `knn_pseudobulk` are owned by the explicitly activated
`scwbRepresentation` operation pack. They are not core operations and their old
`wb_op_*` wrappers have been removed.

The current declaration resolves `query_cells` and `candidate_cells` through the core cell
selector contract before dispatch. It grants ordered, identity-bearing typed
space reads for each axis. Omitting either selector uses the ordered
cells of the input space. The pack excludes each cell from its own neighborhood
by ID unless `include_self = TRUE`. Other query cells remain eligible.
Use an explicit candidate selector for a separate reference population.

The sparse membership grant permits at most `min(k, eligible candidates)`
unique candidate rows per query. Rows are ordered by authenticated query order
and then one-based neighbor rank; distances must be finite and nonnegative.
The neighbor `obs_table` and distance `cell_vector_family` carry the same exact
edge ledger and must agree before the promotion transaction can publish either.

For pseudobulk, the accepted edge ledger additionally binds the requested
feature axis, query order, and `sum` or `mean` aggregation mode. Matrix access
is limited to authenticated candidate cells and feature chunks. The
`authenticated_pseudobulk_v1` policy uses `zero_rows_forbidden_v1`: every
authenticated query must have at least one accepted neighbor, matching the
old-core rejection of an empty eligible candidate pool. Zero-valued synthetic
sum or mean rows are not an accepted fallback.

The pseudobulk observation records only `grant_identity`,
`edge_ledger_identity`, `row_count`, `aggregate`, `status`, and
`observation_identity`. Query and feature axes and the zero-neighbor policy are
committed by the authenticated `grant_identity`; the receipt does not duplicate
those grant fields. The `feature_table` and distance family form one promotion
closure, so mismatch or partial output leaves no analytical residue.

No bundle path, database handle, SQL surface, or committed payload path crosses
this boundary. A bundle containing promoted outputs remains inspectable and
valid without the pack; new execution requires explicit pack activation.
