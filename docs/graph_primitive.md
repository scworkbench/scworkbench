# Ordinary graphs

One graph has a single direction mode, either directed or undirected. Node and edge
IDs are unique nonempty UTF-8 strings within their respective domains (up to 256
bytes). Node order, edge order and the order of the two endpoints are preserved.
Loops, parallel edges, isolated nodes, empty graphs and arbitrary labels are valid.
Mixed direction, hyperedges and independent incidences have no representation.

```r
g <- wb_prim_graph(c("a","b","isolated"), c("A","B","loop"),
                   c(1L,1L,2L), c(2L,2L,2L), "directed",
                   edge_attributes = list(list(name = "weight", type = "float64",
                     nullable = TRUE, values = c(1, NA_real_, -0))))
wb_graph_identity(g)
```

Each ordered graph, node or edge field declares a unique name, type, nullability
and aligned vector. Graph fields have one element. Use logical vectors for
`bool`, finite doubles for `float64`, strings for `utf8` or canonical signed
`int64_decimal_string`, and typed NA for null. Python uses bool, float, str
and None. No numeric parsing of identifiers occurs. Bindings carry authenticated
source references, axis identities and ordered injective mappings. A matching
name alone confers no source authority.

## Reading and publishing

In R use `wb_art_graph_columns(bundle, id)` for the whole graph,
`wb_art_graph_info` for validated metadata, `wb_art_graph_edges` for export and
`wb_art_graph_slice` for a bounded result from nodes, edges, attribute_fields,
attribute_values, bindings or binding_mappings. Offsets are zero based. Python
offers `pybench.artifact_graph_columns(bundle, id)` and
`pybench.staged_graph_columns(path, observation)`. Reads validate the complete
payload in memory, even when returning a slice. Reopen requires a matching runtime.
The optional igraph adapters verify their carrier on return and reject edits.

## One payload and logical identity

The only scientific payload is an immutable HDF5 file. Stage and retained
SQLite metadata store counts, declarations and checksums. The execution seal
records the physical file SHA-256. Promotion copies verified bytes under
`artifact_payloads/<id>.h5` and commits metadata and provenance together.
An interrupted move is subject to normal publication recovery.

R and Python hash the same ordered vectors. Each has one trailing zero sentinel.
UTF-8 values end in byte 1, with bytes 1 and 2 escaped as byte 2 followed by
ASCII a and b respectively. Endpoints are one-based signed int32. Each field has
a declaration, validity bytes and values. Missing slots contain zero or empty
text. Floating values use little-endian binary64 including the sign of zero.

A record is the dataset name, R storage type, element count and SHA-256
of the little-endian bytes joined by colons. The root hashes the scheme and
ordered records joined by LF with a final LF. Content covers format, IDs,
endpoints, counts (axis count zeroed) and fields in graph, node and edge order.
The binding root includes the content digest and ordered binding records.
The descriptor combines both digests. File layout and chunking are independent
of these logical identities. See R/graph_columns.R and pybench.graph_columns.
