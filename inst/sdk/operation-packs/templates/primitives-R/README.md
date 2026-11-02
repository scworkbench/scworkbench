# Cell-independent keyed table contrast

This package uses `scworkbench.operation_pack.current`, the same current
declaration as the matrix scaffold. Generate it with
`wb_operation_pack_scaffold(..., template="primitives")`. Installation is inert;
activate explicitly with `wb_operation_pack_load()`.

The unchanged keyed contrast callback reads `readers$left()` and
`readers$right()`, matches exact character key tuples, subtracts the selected
finite numeric column, and writes `contrast` through the granted typed writer.
Composite keys containing delimiters remain distinct. Left row/column order and
other columns survive. Duplicate/missing keys, unequal key sets and nonfinite
values reject. This method does not define subtraction of missing values.

Current table inputs/outputs are `obs_table` with scalar integer, double,
logical and character columns. The existing typed table codec preserves types,
binary double precision and typed missing values. List/matrix/attributed columns
are outside this bounded current route. `table_type` and `entity_kind` are
declared scientific output semantics. The engine infers no cell axis; bundles
with zero cells work, and explicit cell selection rejects.

Invoke through `wb_session_run_op()` with `keys` and `value`. Consume a staged
result with `wb_ref_run(run_id,"contrast")`; after promotion/discard use
`wb_ref_artifact(artifact_id,"contrast")`. The canonical run records full effective params
and exact input content/occurrences. Owned inputs honestly have no retained
producer occurrence. No copies of source tables, numerical read proofs or
request/receipt/state hierarchy are needed. Scientific output RDS supports
transient staging and retry. After the typed artifact and canonical output
association durably commit, core retires that RDS and uses the exact published
typed getter for committed inspection and recovery.

Run `wb_operation_pack_check(path,"static")`, then the installed contract test
in `tests/run_contract_tests.R`. See `scripts/tutorial.R` for staged chaining,
promotion, discard and fresh-session artifact reuse through public APIs.
Finalized recipients support pack-free inspection; new execution requires
explicit compatible pack activation. Scientific validation remains the author's
responsibility.
