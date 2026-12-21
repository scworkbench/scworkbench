# Scientific payload inventory

This audit covers core, PyBench and the nine operation packs in the phase 8 distribution. The target is to store and transport scientific observations in typed payloads. Versioned metadata, identities, configuration and audit records can continue to use JSON.

## Default paths

- Newly declared scalar R observation and feature tables use `scworkbench.table.sql.v1`. Every artifact has an ordered SQLite table with declared column types. Exceptional doubles use tags to preserve NA, NaN, signed zero and infinities. Ordinary values use native doubles. Readers check the table declaration, producer evidence and streamed digest. Audit callers may report an observed mismatched digest without returning any unchecked data. Unsupported inputs fail before publication. Supported tables have 1–400 uniquely named plain integer, double, character or logical columns and round-trippable metadata. Published factor and date columns use text labels. Operation inputs and source admission can still require an explicit conversion to ordinary scalar types.
- Staged and retained graphs use component-specific scalar columns. The schema checks shape and indexes use the fields directly. Graph attribute values keep their declared exact representation, including little-endian float64 hexadecimal tokens, int64 decimal tokens, UTF-8 strings, booleans and nulls. This avoids decimal rounding. Binding source and identity descriptors are still JSON. Individual node to axis mappings have their own columns. Existing row-JSON graph databases require their original runtime. There is no in-place conversion.
- R and PyBench exchange bounded `SCG1` frames in `graph.parts.scg`. Each partition begins with a four-byte little-endian positive size and contains NUL-delimited UTF-8 values in fixed column order with explicit scalar tags for polymorphic attribute values. PyBench scratch rows use binary frames. Frame length, shape, partition identity, descriptor and seal checks apply. The schema lives in `R/graph_frames.R`, `R/graph_native.R` and PyBench's `graph_frames.py`. Use matching versions of both runtimes.

## Remaining JSON and costs

1. The graph content identity format is unchanged. SQLite generates the **virtual** `record_json` column on demand. Paging still computes its byte length, even during native promotion. Validation, materialization, transport verification and hashing project canonicalization inputs, sometimes parsing each object. Appending also checks encoded bytes. The graph hash streams canonical tokens through a bounded temporary file removed on exit. PyBench computes canonical identity bytes too. These costs remain proportional to graph size and repeated verification can multiply them. The wider SQLite rows and computed projection may increase space or CPU cost. No speedup is established by the correctness tests.
2. The optional lossless igraph adapters in `R/graph_igraph.R` and PyBench's `graph_igraph.py` embed a complete JSON carrier in an in-memory graph attribute, subject to the collect limit.
3. Existing table envelopes are readable. `options(scworkbench.native_tables = FALSE)` explicitly selects the legacy R path for fixtures or replay. The scoped PyBench writer in `artifacts_payload.py` still writes row JSON. Some Python v3/v4 eager inputs, outputs and registry grants use `payload.json`. A filename alone does not distinguish metadata from a scientific payload. The SQL interoperability test covers reading R-produced tables in Python.
4. Core's `R/motif_registry.R` writes motif profile matrices and background values inside `motifs.payload_json`. The current encoder uses jsonlite's default numeric formatting. Check noninteger background values for rounding before relying on exact reconstitution. The registry mutation ledger can duplicate payloads. Treat this as a separate registry schema change.
5. The fragment manifest in `R/matrix_fragments.R` keeps ordered feature and cell ID arrays in JSON. Matrix entries reside separately. Space dimension labels are JSON metadata. Temporary SQL inputs for cell sets, vectors, spaces and selectors also use JSON arrays. In particular `wb_sel_meta(values = ...)` serializes discrete values using default numeric formatting. Test exact floating-point comparisons independently of the typed table checks.
6. Source graph closure hashing in `R/graph_source_object.R` encodes batches of vector and pseudotime observations into canonical identity tokens. Finite values are encoded as exact float64 hexadecimal strings first. Treat this alongside the virtual projection when profiling read costs.
7. With the operation pack repositories checked out alongside core, `../scwbLatent/R/scvi.R` writes cell metadata as JSON and `../scwbTrajectory/R/trajectory-single-changepoint.R` sends blocks of feature values and breakpoint counts as JSON. The Palantir prototype also serializes cell and trajectory arrays. scwbReferenceMap calibration model files contain annotations, scores and thresholds. These private protocols need coordinated writer, reader and fidelity tests. This review did not establish the absence of indirect carriers in the other packs.

## Reproducing targeted interoperability checks

Run from the root of an installed checkout of core with the companion PyBench checkout at `../pybench`. Use an isolated temporary directory and the Python interpreter with the project dependencies.

```sh
set -eu
root=$(mktemp -d)
export PYTHONPATH="$PWD/../pybench/src"
Rscript --vanilla scripts/reports/native_graphs/roundtrip.R write "$root"
python ../pybench/tests/check_native_graphs.py "$root"
Rscript --vanilla scripts/reports/native_graphs/roundtrip.R read "$root"
Rscript --vanilla scripts/reports/native_tables/check.R "$root/bundle"
python ../pybench/tests/check_sql_tables.py "$root/bundle"
(cd ../pybench && python -m pytest -q tests/test_*graph*.py)
```

The graph fixtures exercise both directions across all eight components. The single-package contracts additionally cover source admission, corruption diagnosis, graph identity, resource limits, promotion and rollback. Full release qualification and a representative large-graph timing comparison are separate activities.
