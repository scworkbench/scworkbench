# Read, transform and retain a contained model

An operation can read an admitted model tree, transform its scientific state,
and finish a new model tree in the same invocation. The existing R ABI3 model
reader, writer, promotion closure and invocation DAG own this route. Existing
methods in the same package keep their declarations and callbacks.

Use `self_linked_contained_model_reads` for a model whose recorded source linkage
must be reopened. Declare exact engine/model-type pairs and file/byte limits.
Use `contained_model_sibling_closure_policy` for a new model associated with a
registered source space and genuine scientific sibling outputs. Declare their
complete promotion closure.

The closed [affine transform recipe](recipes/27-model_transform.json) is a finite
`engine = "fixture"` example. It consumes explicit little-endian coefficients,
transforms them, writes a new model and computes predictions from the original
registered coordinates. Other engines and model conversions need their own
existing contracts and evidence.

The callback follows this sequence:

```r
model <- readers$fitted_model()       # declared, no arguments, exactly once
bytes <- model$read_bytes(model$primary_path)
format <- model$read_bytes("support/format.txt")
source <- readers$source()

# Decode the declared finite format, check dimensions/source, and compute new
# coefficients, intercept and predictions.

writers$write_terminal_primitive("embedding",
  scworkbench::wb_prim_cell_vector(predictions, value_type = "continuous"))
tree <- writers$open_model_tree("model")
writeBin(new_coefficients, tree$path(tree$primary_path),
  size = 8L, endian = "little")
writeBin(new_format, tree$path("support/format.txt"))
value <- scworkbench::wb_prim_model_ref(
  paste0("affine.", context$run_id), context$input_ids$source,
  engine = "fixture")
value$model_type <- "affine_fixture_model"
tree$finish(value)
invisible(list(status = "ok"))
```

`predictions` is named by the actual source cell order. The support entry records
the finite format, generation and selected dimension labels. The example's
non-spatial model reference has a distinct logical instance identifier for each
actually produced state, derived from the issued invocation ID. Reusing one
immutable model identifier for different coefficient trees conflicts at
retention. A logical identifier does not authenticate a producer or replace the
core-allocated retained artifact ID. The source ID remains the real registered
source and the linkage comes from the existing model writer grant.

For a source-linked model read, keep the fitted input's explicit cell order.
A declared space input can supply that authenticated view when its source ID,
ordered cells and complete content match the recorded linkage, even when the
registered source's default getter uses a different cell order. This also
supports read-only model consumers with no model output. The original selected
dimensions remain bound by the model linkage and full registered-source snapshot;
a successor model policy additionally binds its declared dimension parameter.
Changing source values, axes, or identity still rejects.

A retained model also needs its recorded producer content scheme and SHA-256 to
match the admitted source's canonical provenance identity. Missing identity fields
or a contradiction reject before callback/writer issuance. Correct numerical
predictions do not waive a contradictory producer record.

Only declared model-tree entries can be read. Writer paths are private scoped
paths for this invocation, including when passed to an external library. Finish
the tree before returning. Keep the original model tree and recorded source
unchanged when writing a successor.

Compose actual completed staged outputs with
`wb_ref_run(producer$run$run_id, "model")` in that session. Retain the current
model and its actual prediction sibling with `outputs = c("model", "embedding")`.
Use run-qualified selectors when earlier models or siblings should also be kept:

```r
outputs <- list(wb_ref_run(seed$run$run_id, "model"),
  wb_ref_run(seed$run$run_id, "embedding"),
  wb_ref_run(successor$run$run_id, "model"),
  wb_ref_run(successor$run$run_id, "embedding"))
retained <- scworkbench::wb_session_promote_current(bundle,
  successor$session, outputs = outputs)
```

The selectors identify the actual retained outputs. Ancestor call records do not
imply that every ancestor payload or sibling terminal artifact was selected.
Use `wb_ref_artifact(artifact_id, "model")` in a fresh
session. These references bind actual occurrences. Each successor has its own
output occurrence and tree identity.

Inspect retained references with `wb_art_load(..., expected_kind = "model_ref")`
and certificates after relocation, even when the scientific package is absent.
Check full recipient validation separately from exact model-format/value checks.
Recorded source association, historical availability and safe deserialization
remain separate claims. Authentication of a tree is not permission to deserialize
an arbitrary RDS/pickle. This recipe uses an explicit finite binary format.
