# Operation Pack SDK

Declare scientific inputs and outputs, implement the issued callbacks, and let core publish the results. The installed SDK supplies one current R package template implementing `scale_matrix`, one generated current capability inventory, and public static/contract checks.

```r
library(scworkbench)
project <- wb_operation_pack_scaffold("/existing/parent/My Pack",
  package = "myMatrixPack", namespace = "mymatrix",
  author = "Your Name", email = "you@example.org")
wb_operation_pack_check(project$path, "static")
wb_operation_pack_check(project$path, "contract", trusted = TRUE)
```

The destination must be new and its parent must exist. Scaffold publication uses a non-replacing directory rename. Static checking executes no package code. Contract checking installs in a private library and runs trusted package tests. Neither check activates a production session implicitly.

Read installed `sdk/operation-packs/GUIDE.md`, `CAPABILITIES.md`, `capabilities-current.json`, `callbacks.json` and `interface.json`, or inspect `wb_operation_pack_capabilities()`. The canonical current schema describes twelve primitive kinds and their scientific roles. The matrix template implements one of those kinds; other methods need their own current declarations and callbacks.

The installed [first-operation checklist](../inst/sdk/operation-packs/FIRST_OPERATION.md)
explains output-axis and mandatory-sibling declarations, input-name discovery,
tiny registered fixtures and explicit dispatch-success assertions. These address
common first-extension mistakes without requiring authors to inspect core
implementation or construct transport records.

Run the installed `scripts/tutorial.R` to exercise scaffold, private installation, inert namespace loading, explicit activation, owned and streamed matrix outputs, noncanonical selection, promotion and relocated recipient inspection. The separate current graph recipe requires the explicitly installed GraphPilot integration fixture. There are no template or ABI version selectors.

Callbacks use `function(readers, writers, params, context)`. Core owns grants, axes, native storage, source currentness, provenance and atomic publication. Authors do not construct receipts, hashes, paths or SQL writes. R-owned methods may use their own declared Python scientific dependencies; the SDK does not offer a native Python pack backend. See [operation packs](operation_packs.md) for current execution and recipient limits.
