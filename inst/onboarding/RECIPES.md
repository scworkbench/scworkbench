# Agent Recipes

[Start here](START_HERE.md)

For a complete example using only core see [First analysis](FIRST_ANALYSIS.md). For optional methods, [find the owning pack](DISCOVERY.md).


## Mount a Bundle in a Container

Writable workflow:

```bash
singularity exec --cleanenv \
  --bind "/host/project:/work/project" \
  "/path/to/scworkbench.sif" \
  Rscript --vanilla /work/project/run_analysis.R
```

Inside `run_analysis.R`, open a bundle below the mounted parent, for example
`/work/project/example.bundle`. scworkbench creates the exclusive sibling
writer lock beside the bundle, at
`/work/project/.example.bundle.scworkbench-writer-lock`.
Binding only the bundle to `/bundle` is therefore not a valid writable
scworkbench topology, even when the bind itself lacks `:ro`.

Recipient audit:

```bash
singularity exec --cleanenv \
  --bind "/host/project/example.bundle:/bundle:ro" \
  "/path/to/scworkbench.sif" \
  Rscript --vanilla -e '
    local({
      library(scworkbench)
      b <- wb_open_bundle("/bundle", read_only = TRUE, validate = TRUE)
      on.exit(wb_close_bundle(b), add = TRUE)
    })
  '
```

## Keep operation outputs

For selecting cells from a retained vector, see [Derive cells from a retained vector](PRIMITIVES.md#derive-cells-from-a-retained-vector).

Inspect `plan <- wb$plan_keep(result = ref)`. Check rows where `!plan$selected` before publication. Select any other required outputs by their exact keys in `.include`. Use `wb$receipt()` to verify the result and save the keys for a [handoff](RESULTS.md).

## Hand off a decision

Record the reason for choosing a retained output. Use the result reference as evidence and identify the actual reviewer. See [decision capsules](ANALYSIS_CAPSULES.md#retain-decision-notes).

## Recover a set

If a set was deleted but cells still exist:
- inspect `wb_op_interface("cell_set_derive")` and reconstruct through the
  registered core operation and promotion, preserving declared source inputs.
- if needed, derive from `all` minus baseline/core set or dataset filters.
- do not call a registry writer on a committed handle or silently revive an
  immutable historical identifier; use an explicit new identity/revision.
