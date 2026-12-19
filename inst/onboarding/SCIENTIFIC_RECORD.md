# Compare alternatives and hand off a bundle

[Start here](START_HERE.md) · Next [continue an analysis](CONTINUE_ANALYSIS.md)

## Compare two choices

Suppose a colleague wants to try a second saved embedding. Inspect both keys and their histories. Check the cell IDs, source matrix and dimensions. Decide whether the embedding was actually an input to the step you want to revisit. For example, changing a display UMAP leaves a clustering computed on the original latent space independent of that display change.

Retrieve the alternate input by key. Rerun dependent operations with that reference and distinct output IDs. Keep both versions, inspect the receipts and record which settings were held constant. The [branching tutorial](RNA_MAP_TUTORIAL.md) demonstrates this comparison. A history provides evidence of the original steps. Replacing an input does not automatically regenerate every downstream result.

## Check the handoff

1. Reopen the bundle read-only in a fresh process. Resolve each promised key with `wb$get(key)` and inspect `wb$history(ref)`. Check completion, dimensions, identifiers and saved model availability.
2. Connect figures and conclusions to exact keys, run IDs and the population analysed. Distinguish a requested setting from evidence of execution. A training summary can establish completed epochs.
3. Review `wb$decisions()` and look up each important result with `wb$decisions(for_result = ref)`. Check the bound inputs, rationale, decision maker and remaining uncertainty. [Register a decision capsule](ANALYSIS_CAPSULES.md#retain-decision-notes) for a consequential judgment. After recomputation, use `wb$decisions(old_result)` to find affected judgments. Replace each affected decision with `wb$decide(..., supersedes = current_id)` and its complete evidence. Verify the new bindings. Inspect prior versions with `wb$decisions(include_history = TRUE)`.
4. Send the complete bundle with required linked data and environment information. For unfinished work include the [checkpoint workspace](SESSION_RECOVERY.md). Test access from the recipient's location.

See the [shared foundation](SHARED_FOUNDATION.md) for storage and provenance, [runtime attestation](RUNTIME_ATTESTATION.md) for execution evidence and the [playbook](PLAYBOOK.md) for recipient checks.
