# Completed staged graph inputs (native R, ABI8)

Core 0.1.4 adds one graph read contract. A registered R operation can consume
an actual completed graph output in its session through `wb_ref_run(run_id,
"result")`, before any graph promotion. ABI4 remains the retained-only contract;
its manifests, identities and full graph validation are unchanged. ABI8 uses
the same registry, executor, graph cursor, writer, promotion and recovery owners.
Python/PyBench ABI8 execution is not supported.

The owning ABI8 R manifest requires `operation_abis`, mapping every qualified
operation exactly once to `3`, `4`, `5`, `7`, or `8`. Existing operation objects
and defaults keep their selected version and definition identity scheme. The
existing registration owner authenticates the entire distribution and raw owning
manifest bytes. Mixed operations use the same entry point and session DAG; no
separate pack or scientific rewrite is needed. The R owning manifest omits
`compatibility.process_protocol`; each selected execution contract supplies its
own runtime protocol.

For an operation selecting native `8`, use the ABI4 graph declaration shape with schema_version
`scworkbench.operation_pack.v8`, pack_abi_version `8`, compatibility.pack_abi
minimum/maximum `8`, and an explicit scworkbench minimum of `0.1.4`. Add
`source_policy` to every graph input: `retained_v1` or
`completed_staged_or_retained_v1`. R callbacks keep the formals
`readers, writers, params, context`. The returned issued reader still exposes
`header` and `next_part()`. Consume it through its final NULL; an incomplete,
reused or expired reader fails. `wb_graph_collect()` is a bounded convenience
for small graphs. Large graphs use the existing component stream.

A staged read grant records the genuine producer session, run, transition,
selected output name, original receipt identity and completed output seal.
It has no source artifact ID or retained snapshot identity. A caller-created
same-shaped graph cannot replace the selected session output. Core admits the
actual finished stage, quiesces it to read-only storage and guards its custody
and file metadata during invocation. It does not rehash numerical graph bytes
for each reader part. These are ordinary trusted-code custody assumptions,
not a sandbox or a hostile filesystem guarantee.

Graph outputs keep the existing graph.write_grant.v1 and sealed_output.v1
contracts. A graph transform may select a binding from its staged graph input
using the existing `selected_graph_binding` axis source. The binding still
identifies its original real retained cell or feature source; the staged graph
itself does not acquire a fictional retained axis. Core independently checks
that source before output publication. No graph promotion workaround is needed.

Explicit full record reopen, durable recovery and recipient inspection still
decode and validate contained graph partitions. ABI8 additionally checks the
recorded immediate producer occurrence and selected seal. The existing recipient
and recovery owners validate original producer records and their actual graph
payloads; an ordinary fresh consumer does not reimport its parent graph.
It does not execute or recursively replay a dependency graph. Source loss is
reported as unavailability; graph identity alone does not recreate missing data.

An unchanged native7 ordinary table reader may consume an actual staged table
summary emitted alongside the graph by a native8 producer. The existing selected
ordinary-file seal and original producer receipt authenticate that table; this
does not grant a retained snapshot, source associations or fitted-current status.
Strict retained-reference policies continue to reject that staged summary.
