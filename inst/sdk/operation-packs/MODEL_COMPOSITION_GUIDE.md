# Current contained models and fitted axes

## Fit and project with the installed Representation pack

Install scwbRepresentation and its declared dependencies, including uwot and
rnndescent. The example activates the pack with
`wb_operation_pack_load("scwbRepresentation")`.

```sh
Rscript --vanilla -e 'source(system.file("examples", "umap_fit_transform.R", package = "scwbRepresentation"))'
```

The example registers a six-cell space with three labelled dimensions, selects
five fitted cells, and fits with `dims = c(3L, 1L)`. The transform uses three
query cells and must pass the same dimensions in that exact order. In both
operations, omission means all the corresponding source-space dimensions in
registered order. A fit with `c(3L, 1L)` therefore rejects an omitted or
reversed selection at transform. These dimension indices are in the source
frame. The projected coordinate columns are `x` and `y`.

The first transform consumes `wb_ref_run(fit$run$run_id, "model")` in the
fit's returned session. Promotion retains the `model` and its mandatory
`space_2d` sibling together. Read the model artifact ID from the promotion
row named `model`. The sibling is a native space identified by space ID.
Discard the working session and transform in a new one with
`wb_ref_artifact(model_id, "model")`. Use `wb_art_load()` to inspect the
retained descriptor and `wb_space_model()` to inspect its fitted dimensions.

## Fit declaration and callback

In the installed Representation manifest, `umap_fit` declares a selected
`space` input named `space`. These are its output and promotion declarations.
The same operation declares the source dimension selector `dims`, target ID
`space_id_out`, and authenticated 2D publication bound to its sibling model.

```json
{
  "outputs": [
    {
      "name": "model",
      "kind": "model_ref",
      "contained_model_policy": {
        "policy": "staged_contained_model_tree_v1",
        "engine": "uwot",
        "model_type": "uwot_umap",
        "primary_path": "model.uwot",
        "source_space_input": "space",
        "paired_space_output": "space_2d",
        "dimensions_parameter": "dims",
        "file_order": "utf8_path_lexicographic_v1",
        "maximum_file_count": 32,
        "maximum_total_bytes": 1073741824
      }
    },
    {
      "name": "space_2d",
      "kind": "space_2d",
      "axis_source": "space",
      "space_id_parameter": "space_id_out"
    }
  ],
  "promotion_closure": {
    "model": ["model", "space_2d"],
    "space_2d": ["model", "space_2d"]
  }
}
```

This is the essential fit callback sequence. The production runner also passes
the method's effective scientific settings and checks numerical validity.

```r
source <- readers$space()
dims <- if (is.null(params$dims)) seq_len(ncol(source$values)) else
  as.integer(unlist(params$dims, use.names = FALSE))
x <- source$values[, dims, drop = FALSE]
fitted <- uwot::umap(x, n_neighbors = params$n_neighbors,
  nn_method = params$nn_method, ret_model = TRUE)
xy <- fitted$embedding
dimnames(xy) <- list(source$cell_id, c("x", "y"))

tree <- writers$open_model_tree("model")
uwot::save_uwot(fitted, tree$path(), verbose = FALSE)
writers$write_space_2d("space_2d", wb_prim_space_2d_values(xy))
tree$finish(wb_prim_model_ref(params$space_id_out, source$space_id,
  engine = "uwot"))
```

The writer handle exposes `primary_path`, `path(relative = primary_path)`
and `finish(value, semantic_metadata = list())`. Use paths under the handle
only during the callback. `finish()` seals the model tree and takes the
`model_ref` primitive. Successful dispatch requires the complete declared
output closure with its actual fitted-cell axis and native sibling. Core records
source linkage, tree identities and the producer occurrence.

## Transform declaration and callback

The consumer declares the reference `model` input and selected `in_space`
input. The named grant replaces ordinary access to the model input.

```json
{
  "contained_model_reads": [
    {
      "name": "fitted_model",
      "input": "model",
      "engine": "uwot",
      "model_type": "uwot_umap",
      "source_space_input": "in_space",
      "dimensions_parameter": "dims"
    }
  ]
}
```

Call `readers$fitted_model()` once. It supplies `primary_path`, `entries`,
`read_bytes(path)` and `path(path)` for authenticated tree entries. This
grant also supplies `source_space_id` for the linked source. Use the same
ordered selection against `readers$in_space()$values`; the query row order
comes from the selected input.

```r
payload <- readers$fitted_model()
model <- uwot::load_uwot(payload$path(payload$primary_path), verbose = FALSE)
query <- readers$in_space()
dims <- if (is.null(params$dims)) seq_len(ncol(query$values)) else
  as.integer(unlist(params$dims, use.names = FALSE))
xy <- uwot::umap_transform(query$values[, dims, drop = FALSE], model)
dimnames(xy) <- list(query$cell_id, c("x", "y"))
writers$write_space_2d("space_2d", wb_prim_space_2d_values(xy))
writers$write_terminal_primitive("projection_membership",
  wb_prim_cell_vector(setNames(rep("projected", nrow(xy)), query$cell_id)))
```

Find the complete operation declarations under
`system.file("scworkbench", "operation-pack.json", package = "scwbRepresentation")`.
They include backend requirements, target allocation, publication modes, and the
transform's projection-membership sibling.

## Signature card for a self-linked matrix-trained model

- Declare `matrix_trained_contained_model_closure_policy` with the
  authenticated matrix input, fitted feature and cell axes, permitted tree
  engine/type, and required siblings. The fitted features and cells are
  ordered; preserve the authenticated matrix feature order and selected fit
  cell order. Optional paired latent or display axes describe coordinates.
- Use `writers$open_model_tree(output)`, `tree$path(relative = tree$primary_path)`
  and `tree$finish(model_ref, semantic_metadata = list())`. A fit with a
  latent space emits the declared latent sibling and complete closure.
- Declare `self_linked_contained_model_reads` with a named grant and the
  matching engine/model-type allowlist. Call `readers[[grant_name]]()`
  once. For a matrix-trained grant, the result includes `primary_path`,
  `entries`, `read_bytes(path)`, `runtime_private_path(path)`,
  `fitted_features`, `fitted_cells` and `model_source_linkage`.
  `latent_dimension_count` is present for a paired latent space.
- For a model without an embedding, set `paired_space_output` and
  `latent_dimensions_parameter` to JSON `null` and declare a nonempty
  string `model_id_parameter`. Finish with a model reference using that
  operational model ID as `model_space_id` and an empty `in_space_id`.
  Emit any declared `required_sibling_terminals`, which in this form
  are summary tables. There is no latent space to read or promote.

Core authenticates payloads and producer custody. Retained descriptor
inspection is independent of producer pack activation. Deserializing a model
runs trusted backend code, with any explicit trust acknowledgement required
by that backend. Keep issued entry access and paths within the callback
lifetime. Execution requires a compatible activated pack and numerical runtime.

## Transform an existing matrix-trained fit

With scwbSDK 0.6.0 declare a self-linked `model_input()` and use `matrix_model_output(..., source = "fit", derived = TRUE)` for the new model. In the native closure policy specify exactly one of `source_matrix_input` for training or `source_model_input` for transformation. Transforms support non-embedding matrix models with unchanged fitted sample and feature axes. Use a new operational ID. The source matrix identity and ordered axes come from the parent, while the parent linkage and payload digests, input role and operation are recorded under `model_source_linkage$parent_model`. Actual coefficients and parameters belong to the scientific runner and invocation record. Validate the returned axes against the authenticated input in the pack.
