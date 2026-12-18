# Start with a question or a saved analysis

**Have a bundle?** [Inspect it with scwbClient](AGENT_OPERATOR_GUIDE.md).
Start read-only. Check what the existing results represent and which ones
were retained. Choose the next operation after checking its inputs.

**Starting from counts?** [Make and revise an RNA map](RNA_MAP_TUTORIAL.md)
imports an example dataset, fits a map, changes one upstream decision and
checks both saved branches. It runs locally on CPU with scwbClient, scwbRNA,
scwbRepresentation, SeuratObject and SingleCellExperiment.

**Only core installed?** [First analysis](FIRST_ANALYSIS.md) creates a
12-cell example and continues from a saved score. No additional packs or
client are required. Both interfaces use the same bundle.

## Check what is available

```r
system.file("onboarding", package = "scworkbench", mustWork = TRUE)
requireNamespace("scwbClient", quietly = TRUE)
```

The [system overview](SYSTEM_OVERVIEW.md) lists the scientific methods by
pack. Choose trusted packs for the question. Installation alone does not
activate them. The active catalog supplies parameters and output names.
The client can suggest inputs, but cannot decide whether a comparison is valid.

| Task | Guide |
| --- | --- |
| Choose inputs, fit a model or continue a checkpoint | [Operator guide](AGENT_OPERATOR_GUIDE.md) |
| Define a comparison and assess evidence | [Biologist guide](AGENT_BIOLOGIST_GUIDE.md) |
| Find a method or diagnose a common error | [Recipes](RECIPES.md) |
| Add sample annotations by cell ID | [Metadata import](METADATA_IMPORT.md) |
| Preserve a custom report, decision or figure | [Analysis capsules](ANALYSIS_CAPSULES.md) |
| Validate a handoff or reproduce a target | [Playbook](PLAYBOOK.md) |
| Record which environment ran an analysis | [Runtime attestation](RUNTIME_ATTESTATION.md) |
| Understand bundle contents and provenance | [Shared foundation](SHARED_FOUNDATION.md) |
| Implement a new scientific method | [Operation pack SDK](../sdk/operation-packs/GUIDE.md) |
| Extend core or build a client | [Engineer guide](AGENT_ENGINEER_GUIDE.md) |

The auditable-transformation law in the operator guide applies to every
interface. A report should identify the retained inputs and decisions behind
each claim. Verify those references when resuming an investigation.
