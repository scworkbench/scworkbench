# Contribute a scientific method

[Start here](START_HERE.md) · [Technical index](README.md)

First [check the existing methods](DISCOVERY.md). If a reusable calculation is missing, define the scientific question, input and output types, axes and assumptions. Use an operation pack when the existing types and readers can express the calculation. Discuss missing generic capabilities with core maintainers.

## Find the installed SDK

```r
sdk <- system.file("sdk", "operation-packs", package = "scworkbench", mustWork = TRUE)
print(file.path(sdk, c("GUIDE.md", "FIRST_OPERATION.md", "DOCUMENTATION.md")))
```

1. Follow the SDK guide to scaffold a new package with `wb_operation_pack_scaffold()`. Edit its declaration and runner together. The runner reads through issued readers and publishes through issued writers.
2. Follow FIRST_OPERATION.md to specify axes, parameters, required sibling outputs and retention behaviour. Test against a small independent reference and include invalid inputs.
3. Follow DOCUMENTATION.md for public help, examples and validation. Describe the method's scale, units, defaults, statistical conventions, computational costs, limitations and output meaning. Declare searchable capabilities only when supported.
4. Run `wb_operation_pack_check()` and the installed lifecycle checks. On a fresh client verify that discovery, guide examples, result retrieval and reopening work without reading the pack source.

The [engineer guide](AGENT_ENGINEER_GUIDE.md) covers core and client extension.
