# Start here

**scworkbench keeps the computational record of an investigation in a bundle.** You can open a colleague’s bundle, trace a reported result back to its inputs and settings, read why they chose it and continue from there.

Use **scwbClient** in R to work with the bundle. **Operation packs** supply scientific methods. The data that pass between methods are called **primitives**. For example, a clustering method can use a graph produced by another pack. You pass the result directly.

> **Want to understand how everything fits together?** Read [Understanding scworkbench](UNDERSTANDING_SCWORKBENCH.md). Use `scwbClient::scwb_help("book")` for the worked example in R.

## Where are you starting?

| I want to… | First step | R help topic |
|---|---|---|
| Start with my own data | [Import and check the data](IMPORT_DATA.md) | `import` |
| Understand an existing bundle | [Find a result and trace its evidence](INSPECT_BUNDLE.md) | `inspect` |
| Extend a previous analysis | [Check existing results and decisions](CONTINUE_ANALYSIS.md) | `continue` |
| Recover after an interruption | [Check the session before repeating work](SESSION_RECOVERY.md) | `sessions` |
| Try a small example | [Run an analysis with twelve cells](ANALYSIS_WORKFLOW.md) | `workflow` |

For example, run `scwbClient::scwb_help("inspect")` in R. Use `scwbClient::scwb_help()` to return here.

## How to work in a bundle

1. **Check what exists.** Use `wb$results()` and `wb$history()`. Read the relevant decisions and look for reusable results before computing. If a job may still be running, check `scwbClient::scwb_status(path)` first.
2. **Choose a method.** Use `wb$search()` to see installed operations. After activating the packs you need, check `wb$search(scope = "active")`. Check `wb$guide(operation, format = "compact")` for the contract. Use operations for all scientific transformations, including summaries for figures. If a method is missing, [report the gap](EXTERNAL_ANALYSIS.md). Stop there if the assignment requires operations only.
3. **Keep a milestone.** New results are staged. Inspect them, then use `wb$keep()` to retain the outputs you need together. Save their keys with `wb$keys()` so another script can reopen them. Closing the client alone leaves staged work outside the shared record.
4. **Explain your choices.** Link a scientific judgment to the results that informed it in a decision capsule. For example, record why you chose one clustering over another. Use `wb$decide()` with retained evidence. Check `wb$review_decisions()` after revisions. Attach figures, reports and their scripts to the results they used in an analysis capsule.

## Follow a result

With an open client, use `wb$handoff()` to find reports and decisions. Follow a named input from a report or use `ref <- wb$get(key)` for a retained result.

| Question | Ask the bundle |
|---|---|
| How did we produce this result? | `ref$ancestry()` |
| Which later calculations used it? | `ref$descendants()` |
| Which methods accept it as an input? | [Check candidate operations](DISCOVERY.md) with `ref$next_ops()` |
| Which current decisions cite it directly? | `wb$decisions(for_result = ref)` |

Check the other inputs and population before using a suggested method. The latest run may be an alternative. Check which result the report actually used. [Inspect a bundle](INSPECT_BUNDLE.md) shows how.

## When you need more detail

| Task | Guide | R help topic |
|---|---|---|
| Add sample labels | [Import metadata](METADATA_IMPORT.md) | `metadata` |
| Connect results across methods | [Primitives](PRIMITIVES.md) | `primitives` |
| Check inputs, settings and outputs | [Discover methods](DISCOVERY.md) | `discovery` |
| Read, plot or export a result | [Read results](RESULTS.md) | `results` |
| Compare two maps | [RNA map tutorial](RNA_MAP_TUTORIAL.md) | `tutorial` |
| Use external results | [External analysis](EXTERNAL_ANALYSIS.md) | `external_analysis` |
| Preserve evidence and reports | [Capsules](ANALYSIS_CAPSULES.md) | `decisions` |
| Explain or revise a choice | [Decision examples](DECISION_EXAMPLES.md) | `decision_examples` |
| Prepare a handoff | [Scientific record](SCIENTIFIC_RECORD.md) | `record` |
| Contribute a method | [Develop a pack](PACK_DEVELOPMENT.md) | `packs` |

For the direct core API, see [First analysis](FIRST_ANALYSIS.md). The [reference index](README.md) lists the longer guides.
