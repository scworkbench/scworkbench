# Use external work and handle a missing method

[Start here](START_HERE.md) · Next [prepare a handoff](SCIENTIFIC_RECORD.md)

Start by checking the [method contract](DISCOVERY.md). Write down the exact mismatch. A different fold-change definition, graph weighting or adjustment universe can change the scientific answer even when a method has the right name.

## Choose by what the next analyst needs

| Need | Route |
|---|---|
| Inspect a retained result in R or Python | [Read or export it](RESULTS.md) and record the full key, cell IDs and scale |
| Bring existing data or results into a bundle for computation | Use a supported [import](IMPORT_DATA.md) or typed adoption API for that specific object. Check its axes, origin and permitted uses |
| Preserve a study-specific final figure or report made outside the bundle | Register an analysis capsule with the retained inputs, script, parameters, command, runtime and files |
| Implement a reusable scientific calculation | Use a compatible pack or [develop a pack](PACK_DEVELOPMENT.md) with typed inputs, outputs and tests |

## Example — a final comparison figure

Two retained embeddings need a manuscript panel with study-specific annotations. Check the histories and cell IDs. Use a separate R or Python script to compose the panel from the recorded results. Save the script and figure outside the bundle first. Close the client before opening a core writer. Follow the [complete registration example](ANALYSIS_CAPSULES.md) to bind inputs and outputs with `wb_capsule_register()`. Check the registered files and state which steps ran externally.

A capsule preserves terminal evidence. It does not turn a file into a reusable operation input or verify a scientific calculation. A supported import records an external object's origin without recreating the upstream computation.

## If one step is unsupported

Record the requested method, what you checked, what differs and which claims depend on it. Leave that step open when no supported route exists. Continue independent work. For instance, an unresolved marker test can leave map coordinates, sample counts and plots of already recorded expression usable. Avoid silently substituting another statistic or hiding a reusable transformation inside a report. See the [operator policy](AGENT_OPERATOR_GUIDE.md).
