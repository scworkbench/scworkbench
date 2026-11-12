# Authoring current operation packs

Use `wb_operation_pack_scaffold(path, package, namespace, author, email)` to create the current R matrix example in a new directory. Its parent must exist. Generation validates the declaration and publishes with a non-replacing directory rename. It performs no installation or activation. There is one template and one declaration contract: `scworkbench.operation_pack.current`.

Edit `<project>/inst/scworkbench/operation-pack.json` and the callback together. Declare named scientific inputs and outputs, parameter constraints, selected or reference participation, source axes and any mandatory promotion closure. The installed `protocol/operation-contract.schema.json` is the declaration authority. `wb_operation_pack_capabilities()` inventories all twelve primitive kinds; it does not grant execution authority. The example implements matrix scaling; support for other kinds does not imply additional scaffold templates.

For a first extension, see [declaration and execution checks](FIRST_OPERATION.md):
matrix-derived vector axes, self-inclusive output closures, exact input names,
registered fixtures and assertions that distinguish a successful process from a
successful dispatch.

Callbacks have the signature `function(readers, writers, params, context)`. Use only the issued named readers and writers. Parameters are the validated effective values. Return values do not publish outputs. Core owns input binding, bounded native access, output allocation, source checks, publication, provenance and rollback. Authors do not construct requests, receipts, hashes, storage paths or SQL updates.

Run `wb_operation_pack_check(project, "static")` first. Static checks execute no package code. `wb_operation_pack_check(project, "contract", trusted=TRUE)` installs into a private library and runs the package's declared contract tests. Installation, entry points, tests and model deserialization require trusted code. Loading a namespace is inert; use `wb_operation_pack_load(package, lib.loc=...)` for explicit process activation. `wb_operation_pack_validate()` authenticates the installed package without activating it.

Run installed `scripts/tutorial.R` for scaffold, private installation, noncanonical matrix selection, owned and streamed publication, promotion and relocated recipient inspection. Retained native outputs can be inspected without their producer pack. New execution requires the compatible producer package. See [MATRIX_SELECTIONS.md](MATRIX_SELECTIONS.md), [REFERENCE_CONTEXT.md](REFERENCE_CONTEXT.md), [GRAPH_GUIDE.md](GRAPH_GUIDE.md), [MODEL_COMPOSITION_GUIDE.md](MODEL_COMPOSITION_GUIDE.md) and [RECIPES.md](RECIPES.md).

## Session lifecycle at the author boundary

Always retain the operation-returned `$session`. In-memory promotion does not
return a session; durable promotion returns a new terminal `$session` and makes
the earlier handle stale. The shipped matrix template/tutorial uses in-memory
sessions and correctly discards its operation-returned handle. Do not replace
that handle with a durable-only promotion idiom. See the separate
[executable lifecycle examples](../../examples/public_session_lifecycles.R) and
repository `docs/sessions_and_ops.md` and `?wb_session_promote_current` for both forms, cleanup and
continuation from retained IDs. No pack callback owns this lifecycle.
