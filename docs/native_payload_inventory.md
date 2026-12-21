# Scientific payload inventory

This audit covers core, PyBench and the nine operation packs in the phase 8 distribution. The target is to store and transport scientific observations in typed payloads. Versioned metadata, identities, configuration and audit records can continue to use JSON.

## Default paths

- Newly declared scalar R observation and feature tables use `scworkbench.table.sql.v1`. Every artifact has an ordered SQLite table with declared column types. Exceptional doubles use tags to preserve NA, NaN, signed zero and infinities. Ordinary values use native doubles. Readers check the table declaration, producer evidence and streamed digest. Audit callers may report an observed mismatched digest without returning any unchecked data. Unsupported inputs fail before publication. Supported tables have 1–400 uniquely named plain integer, double, character or logical columns and round-trippable metadata. Published factor and date columns use text labels. Operation inputs and source admission can still require an explicit conversion to ordinary scalar types.
- [Ordinary graphs](graph_primitive.md) use HDF5 typed arrays in staging, checkpoints and retained artifacts. SQLite carries seals and metadata.

## Remaining JSON and costs

1. Graph reads verify the complete file and materialize its columns within admission limits.
2. Lossless igraph adapters hold a typed graph carrier in memory.
3. Existing table envelopes are readable. `options(scworkbench.native_tables = FALSE)` explicitly selects the legacy R path for fixtures or replay. The scoped PyBench writer in `artifacts_payload.py` still writes row JSON. Some Python v3/v4 eager inputs, outputs and registry grants use `payload.json`. A filename alone does not distinguish metadata from a scientific payload. The SQL interoperability test covers reading R-produced tables in Python.
4. Core's `R/motif_registry.R` writes motif profile matrices and background values inside `motifs.payload_json`. The current encoder uses jsonlite's default numeric formatting. Check noninteger background values for rounding before relying on exact reconstitution. The registry mutation ledger can duplicate payloads. Treat this as a separate registry schema change.
5. The fragment manifest in `R/matrix_fragments.R` keeps ordered feature and cell ID arrays in JSON. Matrix entries reside separately. Space dimension labels are JSON metadata. Temporary SQL inputs for cell sets, vectors, spaces and selectors also use JSON arrays. In particular `wb_sel_meta(values = ...)` serializes discrete values using default numeric formatting. Test exact floating-point comparisons independently of the typed table checks.
6. Source graph closure hashing in `R/graph_source_object.R` encodes batches of vector and pseudotime observations into canonical identity tokens. Finite values are encoded as exact float64 hexadecimal strings first. Treat this separately from graph IO when profiling read costs.
7. With the operation pack repositories checked out alongside core, `../scwbLatent/R/scvi.R` writes cell metadata as JSON and `../scwbTrajectory/R/trajectory-single-changepoint.R` sends blocks of feature values and breakpoint counts as JSON. The Palantir prototype also serializes cell and trajectory arrays. scwbReferenceMap calibration model files contain annotations, scores and thresholds. These private protocols need coordinated writer, reader and fidelity tests. This review did not establish the absence of indirect carriers in the other packs.

## Reproducing targeted interoperability checks

Run from the root of an installed checkout of core with the companion PyBench checkout at `../pybench`. Use an isolated temporary directory and the Python interpreter with the project dependencies.

```sh
set -eu
export PYTHONPATH="$PWD/../pybench/src"
Rscript -e 'library(scworkbench); source("tests/test_graph_columns_contract.R"); test_graph_columns_contract()'
python3 ../pybench/tests/test_graph_columns.py
```
