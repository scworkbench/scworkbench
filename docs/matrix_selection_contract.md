# Matrix selections and dense admission

`wb_slice()` and `wb_matrix_read_features()` preserve the requested order and
repeat numerical rows and columns for repeated IDs, independently of fragment
layout. They return the same values as ordinary matrix indexing of the logical
matrix. Sparse reads remain sparse. BPCells rejects repeated physical indices;
the fragment reader selects unique physical indices and expands their values
through sparse/base indexing after materializing the selected block.

This intentionally corrects the old named-position-map behavior: later repeated
positions were left as fabricated zeros (or NA in NA mode). The original test
expectation is retained in Git at parent `c6c5f7ce3030392fb47930988fc5caa76e16e3a8`,
in `tests/test_public_sparse_matrix_getter_contract.R`. A single-fragment
`wb_slice()` previously rejected repeats through BPCells while multiple fragments
returned the incorrect values. Neither result was conventional repeated indexing.

Empty selections return empty axes. `wb_slice()` still rejects unknown requested
IDs; the lower-level `wb_matrix_read_features()` retains its missing-entry fill
policy: zero by default, or NA when `missing="NA"`. Real stored zeros remain zero.
Fragment precedence, including overlapping historical fragments, is unchanged.

The NA mode returns a dense double matrix. Before allocating that output, the
reader estimates its size using floating-point dimensions and compares it with
`scworkbench.max_dense_materialize_mb` (default 256 MiB). A non-finite estimate
refuses allocation. Each selected fragment block, including repeated positions,
is a subrectangle of the admitted output, so its dense conversion cannot exceed
that per-allocation bound. This guard does not bound total RSS or the sum of live
objects. Ordinary sparse reads do not acquire a new allocation cap.

## Reader admission and dense allocation have separate scopes

Ordinary typed-space opening has no default aggregate axis-memory ceiling.
`options(scworkbench.memory_budget_mb = 512)` explicitly admits estimated
simultaneously live typed-space reader metadata, HDF buffers and reserved
response/template work within 512 MiB; `NULL` leaves that policy unconfigured.
Plans prepared together share a budget, while independent getter calls have
independent budgets. Fresh authentication accounts for its concurrent reader.
Closing a reader releases its reservations; this is estimated admission, not a
process RSS cap or accounting for arbitrary pack allocations.

`scworkbench.max_dense_materialize_mb` continues to guard each actual dense
allocation. It does not supply an aggregate metadata quota. Bounded streaming
work units, sparse delivery and graph cache/partition/collection/disk limits
retain their separate scope. `wb_compute_profile()` sets dense and feature-plan
chunk options; it neither sets nor clears the optional typed-space budget.
