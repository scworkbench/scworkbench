# Compare alternatives and hand off a bundle

[Inspect a bundle](INSPECT_BUNDLE.md) to trace a report or decision before revising an analysis.

[Start here](START_HERE.md) · Next [continue an analysis](CONTINUE_ANALYSIS.md)

## Leave a result you can explain

When you finish a calculation, keep the outputs you used and any alternatives that informed your choice. Give each report input a meaningful name and bind it to the exact retained result. A script can change after a report is distributed.

Record the reason for a scientific choice while it is fresh. In a [decision capsule](DECISION_EXAMPLES.md), link the evidence, explain what you chose and say what would lead you to reconsider. If you revisit the choice, keep the earlier branch and its rationale available.

## Compare two choices

Suppose a colleague wants to try a second saved embedding. Inspect both keys and their histories. Check the cell IDs, source matrix and dimensions. Decide whether the embedding was actually an input to the step you want to revisit. For example, changing a display UMAP leaves a clustering computed on the original latent space independent of that display change.

Retrieve the alternate input by key. Rerun dependent operations with that reference and distinct output IDs. Keep both versions, inspect the receipts and record which settings were held constant. The [branching tutorial](RNA_MAP_TUTORIAL.md) demonstrates this comparison. A history provides evidence of the original steps. Replacing an input does not automatically regenerate every downstream result.

## Check the handoff

1. Reopen the bundle read-only in a fresh process. Resolve each promised key with `wb$get(key)` and inspect `wb$history(ref)`. Check completion, dimensions, identifiers and saved model availability.
2. Connect figures and conclusions to exact keys, run IDs and the population analysed. Distinguish a requested setting from evidence of execution. A training summary can establish completed epochs.
3. Review `wb$decisions()` and look up each important result with `wb$decisions(for_result = ref)`. Check the bound inputs, rationale, decision maker and remaining uncertainty. After recomputation, use `wb$decisions(old_result)` to find affected judgments and `wb$decisions(include_history = TRUE)` to inspect prior versions. Compare the evidence before deciding whether to preserve a branch, reaffirm the judgment or revise it. For changes, reopen the bundle with write access. If you choose a full revision, supply the complete evidence to `wb$revise_decision(current_id, ...)` and verify the new bindings.
4. Send the complete bundle with required linked data and environment information. For unfinished work include the [checkpoint workspace](SESSION_RECOVERY.md). Test access from the recipient's location.

See the [shared foundation](SHARED_FOUNDATION.md) for storage and provenance, [runtime attestation](RUNTIME_ATTESTATION.md) for execution evidence and the [playbook](PLAYBOOK.md) for recipient checks.
