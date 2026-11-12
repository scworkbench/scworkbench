# Python computation and native pack boundaries

Current native scworkbench packs use the R-only
`scworkbench.operation_pack.current` declaration. The seven-pack standard
profile consists of R packs. Their R-owned methods may call private Python
scientific computation using their declared dependencies; that is not Python
distribution activation in the native operation catalog.

Core resolves scientific inputs and source/axis identities, issues the pack's
readers and writers, validates the submitted output closure, and owns staging,
publication, promotion, provenance and recovery. A private Python helper sees
only the typed files or checked model inputs its R method deliberately stages;
it does not acquire committed-bundle registry or publication authority.
Use `wb_session_run_op()` and the qualified activated operation, for example
`scwblatent::scvi_train`, rather than constructing protocol payloads.

## Independent bridge and standalone PyBench APIs

The existing engine bridge retains its `pybench-op-v2` wire contract and
capability-checked private stage. Its schema remains installed:

```r
system.file("protocol/pybench-op-v2.schema.json", package = "scworkbench")
```

See [the bridge contract](pybench_op_protocol_v2.md) for that boundary. It is
not an operation-pack template. PyBench also exports standalone versioned
Python pack discovery/activation/execution helpers; their installed
`standalone_operation_packs.md` and `sdk_authoring.md` references describe those
compatibility APIs and their required external issuer. For example, standalone
Python ABI3 uses `pybench-op-v4`; it is not the native R SDK backend. The current native R
pack executor does not dispatch them. Shared schemas alone do not establish
integration or executable support for a native R grant.

PyBench's bundle-native getters support explicit read-only consumers. They do
not authorize an R pack callback or helper to bypass issued inputs or read
unrelated committed storage. Preserve exact feature/cell order and missing-value
semantics across the language boundary; do not assume every private Python
method must read BPCells files directly.

For current native authoring, use the [R SDK](operation_pack_sdk.md) and its
[capability catalog](../inst/sdk/operation-packs/CAPABILITIES.md). Scientific
method tests belong to their packs. Source/installed identities, unsupported
grants and output validation failures remain errors. Serialized models are
trusted executable state; hashes do not make pickle safe. A CUDA-capable image
or CPU success does not establish observed GPU execution.
