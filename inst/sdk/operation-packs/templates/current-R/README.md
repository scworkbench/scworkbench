# Current matrix operation example

Declare scientific IO, parameters, selected feature/cell axes and output layer in `inst/scworkbench/operation-pack.json`. The callback reads bounded logical blocks and writes owned or streamed values using core-issued readers/writers. Core retains invocation facts and scientific outputs; authors supply no paths, source-fragment ordinals, requests, receipts or read proofs. This pilot supports one getter-backed matrix input and one matrix output per invocation through R entrypoints; other kinds are migrated separately.
