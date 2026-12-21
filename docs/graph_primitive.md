# Generic graph primitive

`graph` is standalone ordered node–edge–incidence content, not a cell-bound
relation family or knowledge-graph normalization. No biological annotation or
bundle axis is mandatory. Directed, undirected and mixed ordinary/hyperedges,
loops, parallel edges, repeated participation, isolates, empty and disconnected
graphs are represented explicitly.

Stable node, edge and incidence IDs and semantic order are identity-bearing.
Incidence ordinals are dense and zero-based within each edge. Ordinary directed
edges have tail then head; ordinary undirected edges have two members. Directed
hyperedges have tails and heads; undirected hyperedges have at least one member.
Core checks structural closure; interpretation as a tree, layer, time interval,
weight, social link or reaction remains the method's responsibility.

Typed scalar attributes are ordered fields within graph/node/edge/incidence
scopes: bool, UTF-8, canonical signed int64 decimal strings and finite binary64
little-endian hex strings. Explicit null requires nullable. NaN/Inf, duplicate
fields, unknown types or lossy coercion reject. Signed zero remains distinct.

Three path-free canonical JSON v1 identities distinguish content, ordered
optional bindings, and retained descriptor. Empty bindings differ from a named
empty mapping; native omitted associations normalize to an empty array, explicit
null rejects. Multiple independent bindings may associate the same node with
different retained axes, with injectivity within each binding. Sources require
exact snapshot, membership, order and actual retained payload authentication.
Self-rehashed records do not create source authority.

Fresh schema SQLite `graph_sqlite_v1` stores ordered bounded rows and indexes.
The existing promotion transaction retains graph, artifact, lineage and output
closure together. Relocation does not change logical identity. Unsupported
schema versions fail closed; compatibility migration is separate. Getter calls
perform no migrations or durable writes.

```r
graph <- wb_prim_graph(list(list(node_id = "isolated")), list(), list(),
  direction_mode = "undirected")
wb_graph_identity(graph)
# After ordinary public session promotion:
wb_art_graph_info(bundle, artifact_id)
wb_art_graph_slice(bundle, artifact_id, component = "nodes")
```

Whole-object construction/loading and igraph conversion are budgeted
conveniences. Large graphs use public invocation-scoped reader/writer parts;
validation, hashing, source scans, seals and SQLite promotion must remain
bounded. Storage/publication/WAL/spill budgets are distinct from a lower
materialization cap and are resource policy, not graph-size validity limits.

See the installed [graph authoring guide](../inst/sdk/operation-packs/GRAPH_GUIDE.md)
and [current operation-pack contract](operation_packs.md). The optional igraph adapter
preserves ordinary graphs with homogeneous actual direction and rejects actual
mixed-direction/hypergraph/unsupported or stale carrier conversions. No silent
simplification, projection or attribute loss is permitted.

## Compact ordinary graphs

`graph_hdf5_v1` is a physical layout of the same graph. Eligible graphs are
nonempty, ordinary, undirected and unbound. The ordered node IDs are
UTF-8 without controls. Edge and incidence IDs are generated with one-based
`edge.%09d` and `incidence.%09d` ordinals. Each edge has two consecutive
member incidences in endpoint order. Both edge fields, `weight` then
`distance`, are nonnullable finite binary64. Loops, isolates, parallel
edges and signed zero are preserved. User IDs, other fields, empty graphs,
bindings, mixed directions and hyperedges remain supported through the
general graph writer. Neither profile silently projects graph content.

Native writers can offer the complete list of vectors through
`writer$write_columns(list(nodes=ids, src=i, dst=j, weight=w, distance=d))`
after opening an undirected graph. Endpoint indices are one-based integers.
A false result declines a graph above the materialization reservation before
writing and allows the existing row writer to continue. Invalid values raise
an error. A successful offer is exclusive with row writes and requires the
usual `finish()`. When present, `reader$read_columns()` consumes a fresh
reader exactly once. Generic consumers can still iterate `next_part()`.
Public info, slices and edge export retain their existing contracts.

The five HDF5 datasets are `nodes` (newline-separated UTF-8 bytes, U8),
`src`, `dst` (I32LE) and `weight`, `distance` (F64LE). The sealed invocation
uses the existing `graph.parts.scg` slot with the HDF5 observation scheme
`scworkbench.graph.hdf5.v1`. Its bytes and grant are verified on import
and durable resume. There is no separate SQLite row checkpoint. Promotion
publishes `artifact_payloads/<artifact_id>.h5` via the ordinary commit
workspace. The graph metadata profile field encodes
`graph_hdf5_v1:<sha256>:<node-count>:<edge-count>`. Scientific rows remain
absent from SQLite. Readers check the file digest even on warm metadata
hits. Identity construction feeds bounded batches of canonical bytes from
typed vectors to SHA-256, preserving the original v1 roots independently of
HDF5 layout. The portable fallback uses the existing spill budget.

Compact validation and slices admit the column vectors together under the
reader budget. The default 64 MiB reservation therefore limits eligibility.
The general profile retains its partitioned large-graph execution path.
