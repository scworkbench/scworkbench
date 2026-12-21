# Documenting a scientific operation

The pack author owns the scientific explanation, the suggested choices and the
example. The engine owns validation and execution. The client can read all
three pieces without knowing the method or loading example code.

## Supply an optional walkthrough

Put a worked Markdown guide beside the declaration in
`inst/scworkbench/guides/<operation>.md`. Use the exact unqualified operation
name, including case. Put supporting figures alongside the guide and use
relative links. Describe the starting data, required packs, choices, expected
outputs and limitations. Choose examples independently of evaluation assignments.

After installation, run `g <- wb$guide(qualified_name, format = "list")` and
inspect `g$walkthrough`. It is the installed path, or `NULL` when absent.
Text and compact guides print the path. Discovery reads the declaration
without activating the pack or executing tutorial code. A walkthrough
supplements the method record and runnable example. Keep machine-readable
requirements in the contract.

For a short caution in the compact guide, place a single Markdown line
beginning with `> Tip: ` within the first five lines of the walkthrough.
The client prints the first such line as text. Accepted parameter choices
come directly from the contract.

## Write for a first analysis

In your pack’s [operation declaration](templates/current-R/inst/scworkbench/operation-pack.json), describe the question the operation
answers, its method and the main limitation affecting interpretation. Keep the
statistical choices in the declaration next to the runner they describe.

* Use `public_interface.intent` for search terms a scientist might use.
* Give every input a short label and help describing its population, scale,
  orientation, required columns or keys and any required producer. State when
  a staged reference works and when a retained artifact is necessary.
* Explain each parameter's consequence, units and selection rule. State when
  omission has a special meaning, when arguments go together and when they
  conflict. Explain a NULL-only field explicitly. Preserve parameter types.
  Put numeric bounds, enumerations and machine defaults in `params_schema`.
  Use the property's `description` when a name such as `start.clus` cannot
  appear in public interface metadata. A public help entry takes precedence.
* Give each output a description identifying its observation unit, scale,
  interpretation and downstream use. Explain which sibling results belong
  together and when missing values indicate withholding.
* For tabular outputs, add an ordered `columns` array to each matching
  `public_interface.outputs` entry. Each column has a unique `name`, a
  `type` (character, integer, double or logical), a `description` explaining
  meaning and units, and optionally `when` explaining conditional presence.
  Use `numeric` for integer or double results and `source` for inherited
  storage. Write a generated name as a template such as `estimate_{k}`
  and explain the expansion and ordering in `when`. For open projections
  use `{column}` and state which input supplies the fields. Core supplies
  common primitive views for graphs, families and two-dimensional spaces.
  The client exposes the array as a named list in its declared order.
  Describe the public data view. Keep input compatibility rules in the
  scientific contracts. Check names and types against the returned values
  in pack tests, including empty tables where supported.
* Check the explanation against the implementation and one real result.
  A spelling or placeholder check cannot establish scientific correctness.

For example, “Remove every query cell from the candidate pool. Identical sets
leave no candidates” allows the reader to predict the result of a filtering
choice. A field name alone leaves the meaning of exclusion ambiguous.

## Supply a complete example

Create an R script in `inst/examples`. Start in a fresh R process, activate
dependencies explicitly, create a temporary bundle, make the inputs and run
the operation. Use public APIs. Show how to access an output and check the
result. Declare external package requirements in the pack README. Keep small
training and permutation budgets separate from scientific recommendations.
Do not download data, run on the user's own bundle or deserialize an unverified
model in an example.

Index one example per operation in `inst/scworkbench/examples.tsv`. The header
is `operation`, `file`, `arguments` separated by tabs. See the scaffold for
the exact format. A script may cover a chain of related operations.

* Use a fully qualified operation ID and a simple R filename.
* Use a comma-separated list of additional inputs or parameters that the
  reader should choose for this worked case, or a single hyphen for none.
  For example, a two-group comparison can list `group_a,group_b`.
* The client includes these choices alongside schema-required fields. They
  do not change defaults or validation. If several valid alternatives exist,
  show one and explain the others in the help.
* Use the unqualified `wb_session_run_op` after `library(scworkbench)` so the
  example checker can observe successful calls, including calls inside helpers.

## Check the pack

```r
library(scworkbench)
report <- wb_operation_pack_check("path/to/pack", level = "static")
print(report$checks)
stopifnot(report$qualified, isTRUE(report$checks$documentation$passed))
```

For indexed packs the static check detects incomplete coverage, recognized
placeholder patterns, missing examples, R syntax errors and invalid choice names.
Existing packs without an index remain loadable. Require the documentation
result explicitly in release checks to catch a missing index. Static inspection
does not run pack code.

After installing a trusted package, run its example in a separate process.
The SDK runner executes the installed script and checks that every indexed
operation for that script returned outputs. For the generated scale example
replace MyPack with the chosen R package name.

```sh
runner=$(Rscript -e 'cat(system.file("sdk/operation-packs/run_example.R",package="scworkbench",mustWork=TRUE))')
Rscript --vanilla "$runner" MyPack scale.R
```

Check the presentation in a client with the pack activated. Read
`wb$help("scale_matrix")` and `g <- wb$guide("scale_matrix")`. Inspect
`g$call` and the script at `g$example$path`. Verify that a reader could supply
the choices from the descriptions alone. Include a regression test for any
failure that led to a new constraint or example.

## Describe a scientific method

In your pack source tree, create `methods.json` inside the
`inst/scworkbench` directory. You may document any subset of your operations.
Use qualified names as keys. Each record requires all ten text fields below
and a nonempty object of named string capabilities. The SDK and installed
pack loader validate these records. A pack without this file remains valid.
The file contributes to the installed pack identity alongside examples.
Changing notes does not change the runner or its operation declaration.

```json
{
  "example::scale_matrix": {
    "purpose": "Multiply every matrix value by one factor.",
    "assumptions": "Use numeric values and a finite multiplier.",
    "algorithm": "Scalar multiplication in R.",
    "definition": "Each output equals the corresponding input times the multiplier.",
    "outputs": "A matrix with the original feature and cell axes.",
    "computation": "Process blocks of columns on CPU.",
    "reproducibility": "No random sampling.",
    "compatibility": "Preserves input units for a dimensionless multiplier.",
    "limitations": "Does not center features or standardize variance.",
    "references": "R base Arithmetic documentation.",
    "capabilities": {"transformation": "scaling"}
  }
}
```

Declare a single unambiguous value per capability. Use lowercase keys beginning
with a letter and containing letters, digits or underscores. Reuse existing
terms such as `test`, `fold_change` and `distance` for equivalent methods.
Omit uncertain capabilities. Explicitly describe formulas, input scales,
correction populations, tie breaking, and differences from common conventions
where relevant. Keep configurable defaults in the parameter schema. Verify
claims against the runner and a small worked comparison.

After activation, call `wb_op_interface("example::scale_matrix")$method`.
The returned list includes `example`, the installed filename resolved from
`examples.tsv`. Find it with `system.file("examples", method$example,
package = package_name)` after assigning the list to `method`. The client
can display the notes without executing that example. An absent method or
capability means the pack makes no claim about it.

## Qualify the public interface

Run `wb_operation_pack_check(path)` and inspect `method_coverage`. For a documented distribution require `all(report$method_coverage$documented)` as well as a qualified report. A legacy operation with no notes has level `interface`. A complete method record with an indexed example has level `documented`. Static checks verify structure. Execute the examples and review the scientific definitions separately.

To link evidence to a method add a nonempty `validation` array inside its record. The scaffold provides a working example.

```json
"validation": [{
  "reference": "R multiplication and addition on a dense matrix",
  "scope": "Selected rows and cells in the SDK matrix fixture",
  "check": "logical_matrix_lifecycle",
  "result": "Requires exact agreement of values and axes",
  "tolerance": "Exact equality",
  "limitations": "Does not exercise nonfinite inputs"
}]
```

All fields are nonempty strings. Only `tolerance` and `limitations` are optional. Name the reference package, version and function when comparing implementations. State the tested scales, filtering rules, exceptional inputs and numerical tolerances. The `check` value must match the name of an executable case in `wb_operation_pack_sdk_cases()`. Use distinct check names within each operation.

Run `wb_operation_pack_check(path, level = "contract", trusted = TRUE)` only on trusted code. The report awards `validated` for the declared scope only when the entire contract suite qualifies and all named cases passed in that invocation. Read the assertions and preserve the report with the package identity. A reader inspecting an installed declaration sees what the author claims, without evidence that those checks ran locally. Never infer equivalence outside the tested scope.
