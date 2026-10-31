# Existing and native operations in one owning R package

See [REFERENCE_CONTEXT.md](REFERENCE_CONTEXT.md) for exact public reference fields,
staged versus retained authority, and the ABI7 native-space recipe.

The ABI6 **manifest container** requires scworkbench>=0.1.2. It lets existing
ABI3 methods and native ABI5 methods share one owning package, namespace,
authenticated entry point and ordinary activation. It adds no execution protocol,
primitive kind, storage owner or publisher. Each method keeps its selected
contract's existing validator, getters, callbacks, materializers and DAG lifecycle.
ABI5 still admits only native matrix/feature_table/obs_table IO. Legacy spaces,
models and vectors remain lawful through their existing ABI3 declarations.

Generate a runnable example:

```r
wb_operation_pack_scaffold("/existing/parent/my-pack", "myPack", "mypack",
  "A Real Author", "author@example.org", template = "coexistence")
wb_operation_pack_check("/existing/parent/my-pack", "static")
wb_operation_pack_check("/existing/parent/my-pack", "contract", trusted = TRUE)
wb_operation_pack_capabilities(pack_abi_version = "6")
```

The scaffold keeps the ABI3 matrix cell-sum method and adds an ABI5 keyed table
contrast. Its contract exercises real legacy reads/writes, a staged native child,
retained summary reuse, dependency edges, both routes' rejection/rollback/retry,
promotion and a relocated read-only recipient where the package is unavailable.
Installation/namespace loading is inert; explicit activation is a trust decision,
not an R sandbox or a scientific validation certificate.

To extend an existing ABI3 R package, preserve its operation objects and scientific
runners. Change these root fields and add the new operation object:

```json
{
  "schema_version": "scworkbench.operation_pack.v6",
  "pack_abi_version": "6",
  "compatibility": {
    "scworkbench": {"minimum": "0.1.2", "maximum_exclusive": "0.2.0"},
    "pack_abi": {"minimum": "6", "maximum": "6"}
  },
  "operation_abis": {
    "mypack::existing_method": "3",
    "mypack::new_native_method": "5"
  }
}
```

Keep the original root identity scheme, namespace, package identity, R backend
and entry point. `operations` contains both original and new operation objects;
the map must name **every** qualified operation exactly once, without extras.
Add the new four-argument callback to the SAME entry point's registration list.
Keep old scientific defaults and parameter/output policies. Set the DESCRIPTION
core dependency to>=0.1.2 too. A root ABI5 relabel or a misleading ABI5 map entry
cannot convert legacy declarations: each selected old/native validator rejects
fields or primitive kinds outside its contract. ABI2/4/Python container routes
are not admitted by this finite version.

The owning container has its own manifest/pack identity. Existing operation
objects retain their original ABI3/5 definition identity schemes. At activation,
core derives a validated manifest projection per selected route. The unchanged
transition request authenticates that route projection, the actual original
installed container bytes and the actual WHOLE installed package distribution.
Changing any owning package file changes distribution authentication for both
routes; a projected route is not another package, registry or execution path.
Old frozen schemas/preimages are unchanged. Updating a package gives it a new
pack identity; no claim of identity continuity for changed distributions is made.

Native reference inputs can consume actual retained artifacts emitted by an
unchanged legacy producer. Request `current_provenance_bound_v1` when proof is
required and compare the issued actual producer occurrence and source scope.
Where that real producer emitted a fitted space, bounded `source_associations`
report its original/current identity and availability. A matching method label,
name, dimension or owned table does not establish a fit. Stable foundations may
be deliberately superseded; old artifacts can remain eligible while original
basis association/reproduction becomes unavailable. See PRIMITIVES_GUIDE.md for
reference fields and the stable-foundation trust policy. Coexistence adds no
space/model IO to ABI5 and does not assert scientific fit correctness.
