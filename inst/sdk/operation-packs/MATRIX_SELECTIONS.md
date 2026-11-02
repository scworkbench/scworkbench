# Current logical matrix selections

The current R declaration names scientific matrix inputs/outputs, parameter constraints, selected or intact-reference participation, optional ordered feature selection, block size and explicit output layer. See `inst/protocol/operation-contract.schema.json` and the `current` public scaffold. The callback receives `context$inputs[[name]]$features` and `$cells`, reads ordered bounded blocks and writes owned values or a logical stream. Axes inherit automatically; explicit ordered selections stay ordered. Membership and physical fragment placement do not define logical order.

Core records actual operation/source identity, effective parameters, dependencies, output references and completion. Call/schedule observations contain no numerical read proofs. Source inputs are not compulsorily copied. The bounded pilot supports matrix IO; other kinds are migrated separately. Historical ABI9 declarations and mixed-ABI projection have retired.
