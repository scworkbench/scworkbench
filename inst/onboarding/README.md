# Reference index

[Start here](START_HERE.md) to choose a task. In R use `scwbClient::scwb_help()` or `scwbClient::scwb_help("import")`.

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
| Connect operations and understand the twelve data kinds | [Primitives](PRIMITIVES.md) |
| Preserve a custom report, decision or figure | [Analysis capsules](ANALYSIS_CAPSULES.md) |
| Validate a handoff or reproduce a target | [Playbook](PLAYBOOK.md) |
| Record which environment ran an analysis | [Runtime attestation](RUNTIME_ATTESTATION.md) |
| Understand bundle contents and provenance | [Shared foundation](SHARED_FOUNDATION.md) |
| Implement a new scientific method | [Operation pack SDK](../sdk/operation-packs/GUIDE.md) |
| Extend core or build a client | [Engineer guide](AGENT_ENGINEER_GUIDE.md) |

The auditable-transformation law in the operator guide applies to every
interface. A report should identify the retained inputs and decisions behind
each claim. Verify those references when resuming an investigation.
