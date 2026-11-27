# Current family I/O

Family readers return typed primitives with row-wise fields, `kind` and
`meta`. Use tuple fields to join results. The tuple order is part of the
primitive, and an input's admitted row order can differ from the constructor
input or session order.

| Kind | Named reader and fields | Writer and output declaration |
| --- | --- | --- |
| `cell_vector_family` | `readers[[name]](keys = NULL, cells = NULL)`. The result has parallel `key`, `cell_id`, `value` and a `value_type`. No arguments reads the admitted primitive. Selection arguments are bounded by its admitted axes. | `write_terminal_primitive(name, value, semantic_metadata = list())`. Declare `value_kind` and the matching cell/key policies. An inherited complete family uses `axis_source` and e.g. `key_axis = {"source": "input_keys"}`. Sparse outputs use their applicable declared sparse axis/layout policy. |
| `relation_family` | `readers[[name]]()`. Unique ordered `key`/`cell_id` pairs with optional `weight`, `value` and `distance`. | `write_terminal_primitive(name, value, semantic_metadata = list())`. Declare `relation_family` and the appropriate source axis if inherited. For computed membership with a sealed layout, use the applicable relation policy, e.g. `sealed_relation_family_v1`. |
| `path_2d_family` | `readers[[name]]()`. `key`, integer `point`, `x` and `y`. | `write_path_2d_family(name, value, semantic_metadata = list())`. Declare `path_2d_family` and `data_dependent_family_v1` on a computed path. |
| `space_path_family` | `readers[[name]]()`. `space_id`, `path_id`, integer `point`, 1-based `dim` and `value`. | `write_space_path_family(name, value, semantic_metadata = list())`. Declare `space_path_family` and `data_dependent_family_v1` on a computed path. Dimensions belong to the one registered space named by the rows. |

The supported relation and path readers take zero arguments. Declare their
input participation and use the admitted value. Apply any additional slicing
to the returned row fields. See `protocol/operation-contract.schema.json`
at the installed package root for the policy fields.

## Sparse scores and rectangular output

Start with four long tuples in noncanonical order.

```r
signal <- wb_prim_cell_vector_family(
  c("B", "A", "A", "B"), c("cell_10", "cell_2", "cell_1", "cell_3"),
  c(10, 20, NA_real_, 40))
```

With selected cells `cell_2, cell_1, cell_3`, the selected input
`selected_signal` yields `B/cell_3, A/cell_2, A/cell_1` from
`readers$selected_signal()`. Its distinct cell axis is
`cell_3, cell_2, cell_1` and its distinct key axis is `B, A`. With a
separately declared `cell_vector_family` input `reference_signal` with
`participation = "reference"`, the explicit
reference slice below can include `cell_10` independently of the selection.

```r
reference <- readers$reference_signal(keys = c("A", "B"),
  cells = c("cell_3", "cell_1", "cell_2", "cell_10"))
```

A sparse read retains explicit `NA_real_` tuples and leaves absent tuples
absent. Use `reference$key` and `reference$cell_id` to align the values.
A request outside the admitted reference axes rejects.

For a complete rectangular output, declare its axes. Here is an inherited
output declaration for the selected input above.

```json
{
  "name": "scores",
  "kind": "cell_vector_family",
  "value_kind": "continuous",
  "axis_source": "selected_signal",
  "key_axis": {"source": "input_keys"}
}
```

Build the keys × cells matrix in that exact order. This example explicitly
places unobserved combinations at `NA_real_`. Your method decides how to
represent absent observations when it emits a complete product.

```r
selected <- readers$selected_signal()
keys <- unique(selected$key)
cells <- unique(selected$cell_id)
values <- matrix(NA_real_, length(keys), length(cells), dimnames = list(keys, cells))
values[cbind(match(selected$key, keys), match(selected$cell_id, cells))] <-
  selected$value
writers$write_terminal_primitive("scores",
  wb_prim_cell_vector_family(keys, cells, values, row_order = "key_major"))
```

Inherited rectangular outputs require `row_order = "key_major"`. The
general constructor defaults to `"cell_major"`. To inspect all retained
tuples use `wb_art_load(bundle, artifact_id)`. A retained **single-key**
getter, `wb_read_cell_vector_family(bundle, paste0("artifact:", artifact_id),
"A", c("cell_2", "cell_1", "cell_3"))`, aligns to the requested cell order
and returns `20, NA, NA`. This getter pads unavailable entries with `NA`
when reading a sparse retained family too.

## Relations and paths

The relation rows below carry weights for two pairs in the emitted order.
For inherited relation axes, use the ordered tuples admitted by the
operation's input and axis policy. For a reference relation input named
`relation`, this example declares the output as
`{"name": "membership", "kind": "relation_family", "axis_source": "relation"}`.

```r
relation <- wb_prim_relation_family(c("B", "A"), c("cell_3", "cell_2"),
  weight = c(0.25, 0.75))
writers$write_terminal_primitive("membership", relation)
```

A display path contains explicit `x, y` coordinates for each keyed point.
An analytical path stores one coordinate value per dimension of a point and
names its registered frame. Both preserve long row order. Use point IDs and,
for analytical paths, dimension indices when interpreting the geometry.

```r
display <- wb_prim_path_2d_family(c("B", "B", "A"), c(2L, 1L, 1L),
  x = c(2, 1, 3), y = c(4, 2, 6))
writers$write_path_2d_family("display", display)

path <- wb_prim_space_path_family(rep("frame", 3L), rep("B", 3L),
  rep(1L, 3L), c(3L, 1L, 2L), c(6, 2, 4))
writers$write_space_path_family("path", path)
```

Declare each path output by name, with its corresponding kind from the table
above. Then declare both dimension policies.

```json
{
  "dimension_policies": [
    {"output": "display", "policy": "data_dependent_family_v1"},
    {"output": "path", "policy": "data_dependent_family_v1"}
  ]
}
```

See [runtime-key capacity](GUIDE.md#complete-runtime-key-family-capacity) for
the limits of the declared runtime-key output pair. The sparse long and
inherited rectangular example above uses the ordinary typed family reader and
terminal writer.
