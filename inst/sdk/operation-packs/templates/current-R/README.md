# Current matrix operation example

Declare scientific IO, parameters, selected feature/cell axes and output layer in `inst/scworkbench/operation-pack.json`. The callback reads bounded logical blocks and writes owned or streamed values using core-issued readers/writers. Core retains invocation facts and scientific outputs; authors supply no paths, source-fragment ordinals, requests, receipts or read proofs. This example implements matrix IO through current R entrypoints. The canonical current contract supports twelve primitive kinds; other kinds require their own declarations and callbacks.
