# Start here

**scworkbench is the computational record of an investigation.** A colleague opening the **bundle** should be able to trace a number in a figure back to the cells, measurements, operations and settings that produced it, then continue the analysis without your chat history.

**Save milestones and reuse them.** Before running an expensive step, check `wb$results()` and `wb$history()` for a suitable result. Once a calculation is complete, retain the outputs you need with `wb$keep()` and save their keys with `wb$keys()`. If a later table or plot fails, [reopen the saved results](SESSION_RECOVERY.md#restart-from-a-retained-fit) and retry only the failed step.

**Use scworkbench operations for every scientific data transformation.** Even a percentage on a plot depends on a population and a denominator. Compute it in the bench, keep the result and use plotting code to display it. If you cannot find a suitable operation or chain, [report the gap](EXTERNAL_ANALYSIS.md). For an operations-only assignment, stop there.

**Preserve the presentation too.** Link figures, tables, reports and their generating scripts to the retained results in an [analysis capsule](ANALYSIS_CAPSULES.md#external-analyses-and-reports). A colleague can then recover the exact files you showed.

The history records how a result was made. A **decision capsule** records why someone chose it, with links to the exact evidence. Use `wb$decide()` with retained results. For a worked example, [create, revise and reaffirm a decision](DECISION_EXAMPLES.md) or run `scwbClient::scwb_help("decision_examples")`. When taking over, read `wb$decisions()` before changing the analysis. Before handoff, check `wb$review_decisions()` for [possible changes to evidence](ANALYSIS_CAPSULES.md#review-possible-changes-to-decision-evidence).

## What do you have?

| Starting point | First action | R help topic |
|---|---|---|
| A Seurat object, counts, H5AD or 10x files | [Create a bundle and check the import](IMPORT_DATA.md) | `import` |
| A per-cell table with barcodes and sample labels | [Check and import metadata](METADATA_IMPORT.md) | `metadata` |
| A bundle from a colleague | [Inspect saved work read-only](CONTINUE_ANALYSIS.md) | `continue` |
| A running job or results missing after a restart | [Check the session before repeating work](SESSION_RECOVERY.md) | `sessions` |
| No data yet | [Try the twelve-cell example](ANALYSIS_WORKFLOW.md) | `workflow` |
| RNA and representation packs installed | [Compare two maps](RNA_MAP_TUTORIAL.md) | `tutorial` |

**Restarting after an error?** Check `scwbClient::scwb_status(path)` first. Once the writer exits, look in `wb$results()` for a retained fit before rerunning a script. [Resume at the failed step](SESSION_RECOVERY.md) with its saved key or a staged checkpoint.

**Before computing**, inspect installed operations with `wb$search()`. After activating trusted packs with `wb$activate(package)` or opening with `packs =`, inspect `wb$search(scope = "active")` to see what you can call. [Search across installed packs](DISCOVERY.md) for each transformation and check `wb$guide(operation, format = "compact")` before running it.

**Working with a result?** Ask `fit$space$methods()` what it supports. Use `fit$space$cells()` to get its cell IDs in coordinate order. Use `fit$space$next_ops()` to find operations that accept it. Pass `fit$space` directly to the chosen operation.

## How an analysis works

**Core** imports data and maintains the record. **Operation packs** supply scientific methods. **scwbClient** is the usual R interface for finding and running those methods. Use the same bundle across scripts, notebooks and agent sessions.

**Primitives are the data that flow between operations.** Pass a whole result collection to a supported named input. For example, give PCA `matrix = norm` after library normalization, then give UMAP `space = fit` after PCA. The bench selects a single compatible reference when the evidence is conclusive. Choose a named output such as `fit$space` yourself when needed. Use `wb$data(fit$space)` to read coordinates into R. Selectors limit the cells or features in scope. Parameters such as a seed configure the method.

An operation returns references to **staged** results. Inspect them and pass them to the next step. **Keep** the results you want to share, record their keys and check them after reopening. Closing the client alone leaves unfinished work in a separate session.

| What do you need next? | Read | R help topic |
|---|---|---|
| Connect results across methods and sessions | [Primitives](PRIMITIVES.md) | `primitives` |
| Run a method and save its outputs | [Analysis workflow](ANALYSIS_WORKFLOW.md) | `workflow` |
| Check a method, parameter or statistical convention | [Discover methods](DISCOVERY.md) | `discovery` |
| Get a table, plot or file | [Read results](RESULTS.md) | `results` |
| Use work from R or Python, or handle a missing method | [External analysis](EXTERNAL_ANALYSIS.md) | `external_analysis` |
| Record a judgment or review an earlier decision | [Decision capsules](ANALYSIS_CAPSULES.md) | `decisions` |
| Compare branches or hand work to a colleague | [Scientific record](SCIENTIFIC_RECORD.md) | `record` |
| Contribute a method | [Develop a pack](PACK_DEVELOPMENT.md) | `packs` |

Call `scwbClient::scwb_help("import")` to read one topic in R. Use `scwbClient::scwb_help()` to return here. With core alone, try [First analysis](FIRST_ANALYSIS.md). The [reference index](README.md) lists the longer guides.
