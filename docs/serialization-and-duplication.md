# Serialization and duplication review

This is a review standard for new storage and transport changes. It adds a focused check for existing compact metadata paths. It leaves released bundle formats, pack interfaces and the test inventory unchanged.

## Keep the record sufficient for replay

1. Identify the owner of the scientific values. Keep a single authoritative representation for each immutable version. A result link should carry the versioned identity, source association, relevant role, shape and axis identity. Preserve execution settings, seeds, method versions and lineage needed for replay. A digest alone cannot recover a missing value.
2. Keep descriptive records proportional to the number of sources and outputs. A fixed number of inputs with larger matrices should have nearly constant descriptor size. For an exact full-axis match reference the ordered axis. For subsets, permutations and repeated keys store the selection or a durable ordered mapping once and reference it. Two inputs can share identifiers while using different orders. Preserve their roles independently.
3. Choose storage by access pattern. JSON is useful for manifests, small structured values and portable exchanges. For large numeric arrays, graphs and tables evaluate typed blocks, shared axes and indexed storage. Preserve labels, key order, nulls, strings that resemble nulls, precision, signed zero, nonfinite values where supported, and the distinction between absent and empty results. Keep legacy fallbacks for unsupported carriers.
4. Distinguish publication, checkpoint, transport and cache lifetimes. Document why each extra copy exists, how large it can grow, how it is retired and what happens on interruption. Transport may need a separate copy for interoperability. A cache needs an invalidation rule. Measure temporary files and SQLite sidecars as well as the final bundle.
5. Authenticate the content and its bindings before trusting a reference. Reuse an observation only within its proven authority, lifetime and immutability guarantees. Recheck all expected claims. Exercise corruption, replacement, stale ownership, expiry and retry. Never trade away an integrity comparison for a faster benchmark.
6. Treat storage schema and scientific identity as separate contracts. Verify the established digest for the same values before and after a representation change. If a new scheme is needed, version it explicitly and test old and new readers, migration, rollback, R and Python interchange, portable export and recipient reopening. Keep changes opt-in until compatibility is demonstrated.

## Regression check

From the repository root with the candidate core installed first on the R library path, run

```sh
Rscript scripts/reports/serialization/check.R
```

The check uses real installed constructors and descriptor encoders. It compares 16 and 4,096 synthetic cells and fixed-width marker strings. A single ordinary vector descriptor, owned matrix descriptor and primitive summary envelope must each remain below 4 KiB and grow by at most 128 bytes in these fixtures. Neither synthetic axis prefix should appear in the serialized metadata. These fixture limits allow header evolution while detecting even one full repeated axis. They impose no runtime size limit on user data. The check also exercises order, changed values, type and missingness through the current identity functions. On core 401b4575 the respective sizes were 1,145 to 1,147 bytes, 1,403 to 1,405 bytes and 407 to 411 bytes.

Run this focused check alongside the relevant core, pack and interoperability suites. For new metadata paths, add a corresponding paired-size fixture with ordered and perturbed data. Document the reason and measured effect of any fixture budget change. A compact descriptor can still be expensive to construct. Record elapsed and CPU times for write, read, verification, cold resume and promotion where relevant, including payload scans and physical bytes. Report data shape, backend versions, cache state, measurement scope and trial variation. Keep performance experiments separate from deterministic identity checks.

## Scope of current evidence

At 401b4575 the v5 owned matrix descriptor and ordinary cell-vector descriptor expose order identities. Summary sanitization reduces primitives to descriptive fields. The check does not exercise complete operation requests, literal parameters, legacy object promotion or all user metadata. A caller can still supply explicit arrays in parameters.

The general object descriptor in R/provenance_json.R can carry a row_order array. R/graph_source_object.R also defines separate object metadata storage. Check the actual writer for each artifact before applying historical duplication figures to a current operation. R/table_typed_storage.R declares types but still stores JSON rows. Graph interchange partitions and SQLite graph rows are distinct costs. Keep a per-path inventory of measured data sizes and timings. An older large bundle shows a historical storage cost and does not by itself establish the cause of a current latency problem.
