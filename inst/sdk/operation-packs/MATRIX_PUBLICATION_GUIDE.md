# Computed matrix publication: native R semantics v1

Use the existing ABI3 authenticated fragment publication for a reusable,
same-axis continuous matrix. Ordinary `writers$write_matrix()` serializes a
primitive; serialization alone does not register durable matrix storage and
does not promise promotion. This recipe adds no second publication path.

The [complete declaration](computed-matrix-v1/operation-pack.json) is a native R
example. Rename its package, namespace, qualified operation and entry point
consistently, implement a runner, and validate/install it normally. It is a
declaration example, not an installed scientific operation or scaffold option.
The SDK 1.0.0 structural interface and shared ABI3 request/receipt schemas are
unchanged. This versioned data convention supplements those existing channels.

Declare a required `r_package` dependency named `scworkbench`, with
`import_probe: "wb_matrix_layer_semantics"`. Set the manifest's minimum
scworkbench compatibility version to `0.1.1` or newer. This version floor is
the enforced older-core gate: older R preflight checks package/version
requirements but does not check the symbol named by `import_probe`.
Core rejects a new semantic binding without that version floor.
Declare this required retained parameter for the published matrix output:

```json
{"name":"matrix_layer", "source":"output_meta", "output":"matrix",
 "field":"matrix_layer_semantics_v1", "required":true}
```

The declaration is valid only for a `matrix_backed_chunked_v1` matrix with
the existing fragment policy and `authenticated_add_or_replace_v1` publication
policy. Each declared output has one such binding. Other backends are outside
this native R extension. A declaration on an ordinary matrix, an optional or
duplicate binding, or a missing required constructor probe is rejected.

Use the issued readers, source schedule and fragment writer:

```r
h <- writers$open_matrix_fragments("matrix")
cap <- context$typed_slice_reads$matrix_chunks
for (parent in h$source_fragments) {
  ids <- cap$cells[seq.int(parent$cell_start, length.out=parent$cell_count)]
  for (part in scworkbench::wb_partition_axis(ids, params$chunk_size)) {
    block <- readers$matrix_chunks(features=cap$features, cells=part)
    values <- compute_owned_block(block$values) # Pack-owned arithmetic.
    h$write_fragment(parent$ordinal, values, block$feature_id, block$cell_id)
  }
}
h$finish(semantic_metadata=list(
  matrix_layer_semantics_v1=scworkbench::wb_matrix_layer_semantics(
    "relative_expression"),
  source="my_method", description="Pack-owned scientific description"))
```

`compute_owned_block` is illustrative pack code. It must preserve the exact
issued feature/cell order and produce finite numeric values. Signed, fractional
and zero values are retained as continuous doubles; core performs no implicit
normalization or logarithm. A layer is one nonempty, single-line string chosen
by the pack. The constructor returns exactly
`list(schema="scworkbench.matrix_layer_semantics.v1", layer=...)`.
Core validates that closed object and requires its declared output binding.
It does not interpret the scientific label or certify a method's arithmetic.

The existing semantic metadata identity authenticates the object in the output
receipt. The existing retained-parameter channel preserves it with the run;
the operation definition identity authenticates its declaration. Numeric matrix
identities retain their historical meaning. Registry publication uses the
checked layer and inherits feature type/annotations from the authenticated
source mapping. Promotion checks the layer against retained output evidence.
Canonical matrix cell membership is registered from the issued selected axis
and copied during promotion. Replacement deletes old memberships in the same
registry transaction, so cells from an earlier occurrence cannot leak into it.
Receipt-owned fragment files from replaced occurrences remain retained for
historical validation; replacing a matrix does not reclaim that audit storage.
Pack-free recipient validation verifies metadata and the current producer's
registered layer; overwritten occurrences keep their historical semantics.

The writer materializes one complete feature-by-cell-part block at a time.
Memory is proportional to feature count times part cell count, plus axis and
fragment metadata. Existing source authentication and payload-tree validation
still read their required content. This is bounded fragment I/O, not a promise
of zero scans or constant total memory. The retained payload RDS contains axes,
metadata and a fragment manifest, not the numeric matrix. Recipient checks
decode that compact payload once and add no numeric-value pass.

Promote the required output closure with `wb_session_promote_current`; consume
the staged or promoted matrix through ordinary registered-operation inputs.
Finalize before transfer, then reopen read-only without activating the pack.
New execution still requires the compatible pack. Existing declarations without
this extension retain their historical normalization layer behavior.
