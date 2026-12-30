# Understanding scworkbench

*An investigation from the first measurement to the next question*

[Start here](START_HERE.md) · [Reference index](README.md) · First edition

## 1. The computational investigation

A colleague asks for the table you used at last year’s workshop. They remember that each cell had five neighbors. In your analysis directory they find a script that asks for twelve. They have two questions.

**Which calculation produced the table? And should we use the same setting for the next study?**

The first question has a factual answer. The second requires judgment. You can answer the first perfectly and still have no idea how to answer the second.

Suppose the analyst tried five neighbors, then twelve, and chose the first table for the handout. The script describes the later experiment. Both calculations were legitimate. Sorting by date would give the wrong answer about the handout.

In scworkbench you follow the handout back to the result it used. From there you can inspect the calculation, find the alternative and read the analyst's reason for choosing between them. The investigation includes all of these relationships. It can survive a change of analyst, a new R session or the loss of a chat history.

### How to use this book

Read straight through for the ideas. To follow the example, use a fresh working directory with scworkbench, scwbClient, SeuratObject, scwbRNA and scwbRepresentation installed. Run the R blocks in order through Chapter 12. Chapter 13 starts in a **fresh R session** in the same directory. It doubles as a test of what your colleague can recover.

The example uses a small teaching dataset. We will make a practical choice about a handout. We will make no claim about the best neighborhood size for a biological study.

## 2. The bundle

A **bundle** is the unit of work you can hand to another analyst. It records the measurements brought into an investigation, the results retained along the way and the relationships between them. It can also hold the decisions, reports and figures that give the calculations a purpose.

Start with a small Seurat object. It already contains more than we need. Our starting point is the RNA count layer. We will calculate our own representation of the cells.

```r
path <- "neighborhoods.bundle"
b <- scworkbench::wb_bundle_from_seurat(
  input = SeuratObject::pbmc_small, bundle_dir = path,
  assays = "RNA", layers = "counts"
)
print(scworkbench::wb_matrices(b))
scworkbench::wb_close_bundle(b)
```

The importer may print a compression warning for non-integer storage. Check the input layer and values before interpreting that message.

This is the one place in the example where we call core directly. Its importer creates the bundle. Inspect the printed matrix entry before moving on. For this dataset the matrix is called `RNA` and has **230 features and 80 cells**. A layer called `counts` and a matrix called `RNA` can describe different aspects of the same input.

Import establishes a boundary. If the cells were filtered before they reached us, the bundle cannot reconstruct the rejected cells from the surviving counts. Record what you know about upstream preparation and where the source came from. A colleague needs to know where the evidence starts.

For your own data, follow [Import data](IMPORT_DATA.md). When identifiers and sample labels come from different files, check the correspondence using [Import metadata](METADATA_IMPORT.md).

## 3. Working with scwbClient

Open the bundle and choose the packs that supply normalization and representation methods.

```r
library(scwbClient)
wb <- scwb_open(path, packs = c("scwbRNA", "scwbRepresentation"))
wb$summary()$spaces
```

The list includes the existing spaces imported with the Seurat object. We will use the count matrix to fit a new space.

In R, `wb` is your connection to this investigation. The bundle stays on disk. A second client could be working on an entirely different investigation, which is why the operation calls in this book begin with `wb$ops`.

There are three useful starting points when you sit down to work.

| Your question | Where to start |
|---|---|
| What has someone already done? | `wb$handoff()` for an overview, then `wb$results()` for retained outputs |
| What methods are available? | `wb$search()` for installed methods and `wb$search(scope = "active")` for the callable set |
| What can I do with this particular result? | `ref$methods()` for inspecting it and `ref$next_ops()` for methods that could use it |

Here `ref` stands for a result in your own analysis. You will meet one in the next chapter.

The distinction between the client and the bundle matters most at a handoff. Your colleague can open the same record through a compatible interface. They need access to the bundle and its required data. They do not need your running R process.

## 4. Primitives

We want to ask which cells resemble each other. First we normalize the counts. Then we use principal component analysis (PCA) to describe each cell by five coordinates.

```r
norm <- wb$ops$matrix_log_normalize(
  matrix = "RNA", output_matrix_id = "logrna"
)
fit <- wb$ops$pca_fit(matrix = norm, n_components = 5L, seed = 1L)
```

Look closely at `matrix = norm`. The normalization operation returns a collection of results. The PCA operation needs a matrix. The client can resolve that input when exactly one candidate satisfies the requirements and the others can be ruled out.

A **primitive** is a typed piece of scientific data. The type tells another operation what sort of object it is receiving. One calculation can yield several primitives that answer different questions.

| Question about PCA | Output |
|---|---|
| Where is each cell? | `fit$space` |
| How do features contribute to the components? | `fit$loadings` |
| How much variation does each component explain? | `fit$variance` |
| What did the fit report about the run? | `fit$fit_summary` |

`fit$space` is a **reference**. Pass it to another operation and the bench can record exactly which space that operation used. Call `fit$space$data()` when you need the coordinates in R, for example to draw a plot. For a quick look, ask for the dimensions or a preview before reading the whole object.

```r
fit$space$dimensions()
head(fit$space$cells())
```

Those first cell identifiers tell you whose coordinates you are looking at. A row number alone would only tell you where a cell happened to appear.

## 5. Operations and contracts

Imagine calling the neighbor search with the PCA loadings. The loadings are numeric and could make a perfectly plausible scatter plot. But their rows describe features. Our question concerns cells.

An operation's **contract** describes the inputs it can accept and the outputs it promises to produce. A useful contract can distinguish a space of cells from a table of feature loadings. For a table it may also require particular columns or a relationship to another input.

This is why a short call can carry a great deal of information. The author of the operation has already described what it needs. Each analyst can use that description.

- If one output is demonstrably suitable, the client can select it on a supported input.
- If several outputs qualify, choose the intended one by name.
- If the evidence is insufficient, inspect the requirements. Giving an object a new name cannot supply a missing measurement.

Compatibility answers a technical question. You still decide whether the representation captures the variation relevant to your study. A perfectly valid space could mainly describe variation in sequencing depth.

See [Primitives](PRIMITIVES.md) for the vocabulary and [Discover methods](DISCOVERY.md) for inspecting a contract.

## 6. Birth certificates and identity

You may have noticed a space named `pca` in the bundle when you opened it. The Seurat object already contained a PCA with 19 dimensions. We have just fitted a second one with five. A request to “use the PCA” is now ambiguous.

We will keep the normalized matrix and both operations' supporting results together. We’ll use `pca_space` to refer to the retained coordinates.

```r
basis <- wb$keep(normalized = norm$matrix, normalization = norm$summary,
                 pca = fit$space, loadings = fit$loadings, variance = fit$variance, summary = fit$fit_summary)
pca_space <- basis$pca
pca_space$describe()
names(pca_space$certificate())
```

A **birth certificate** is a useful way to think about the provenance certificate for a result. It brings together the recorded facts about that particular object. Three questions are especially useful.

| Question | Where to look |
|---|---|
| Which object am I holding? | The certificate's `subject` and the reference's `key` |
| Where did it come from? | `producer` and, for the operations leading to it, `pca_space$ancestry()` |
| What identity evidence is available? | `identity`, including the recorded scheme and its scope where present |

An imported space may have an excellent record of its arrival and very little evidence of its original fitting procedure. A space calculated inside the bundle has a recorded producing operation. Read what the certificate actually establishes.

Changing `pca_space` to `coordinates` in your script changes a local name. Repeating PCA with the same settings creates another run. Even if its coordinates agree, you may still need to distinguish the run the workshop used from a later reproduction.

**A key lets you find the result again.** Keep `pca_space$key` if you want to open this space in another session with `wb$get(key)`. An R reference belongs to its open client. A colleague who lacks your key file can also find the result through its connections to other records, as we will see in Chapter 13.

## 7. Selectors and the population of a result

Suppose a colleague asks for the neighbors of the cells from one sample. That leaves an important question open. May the neighbors themselves come from other samples?

Consider three requests involving the same sample.

| Request | What changes? |
|---|---|
| Show the existing neighbor lists for these cells | Only which rows the reader sees |
| Find neighbors exclusively among these cells in the original PCA | The pool of eligible neighbors |
| Estimate PCA and find neighbors within this sample | Both the coordinate system and the pool of neighbors |

The first request can use the existing table. The other two call for new calculations. Filtering the first table can leave a cell with fewer than five neighbors, even when many eligible neighbors exist a little farther away.

A **cell set** or **feature set** names a population. A **selector** specifies what to take from a primitive. An operation's contract tells you which selections it supports and where they apply. In scworkbench these sets serve a different purpose from a matrix, space or graph. The same set can guide several operations on different primitives.

In our example, both searches use all 80 cells in the same PCA. We exclude each cell from its own list. That choice leaves 79 possible neighbors per cell. For another study, check the identifiers on the actual input before promising a particular neighborhood size.

## 8. Sessions and retention

We can now ask two questions of the same coordinates. Who are the five nearest neighbors of each cell? And who are the twelve nearest?

```r
small <- wb$ops$knn_neighbors(space = pca_space, k = 5L, include_self = FALSE)
wide <- wb$ops$knn_neighbors(space = pca_space, k = 12L, include_self = FALSE)
wb$staged()
```

Both tables are **staged**. They are available for inspection and further operations in this working session. Look at the output of `wb$staged()`. Both rows can have the same operation name, output name and primitive kind. Their run identifiers distinguish them.

Save both tables together.

```r
saved <- wb$keep(local = small$neighbors, broad = wide$neighbors)
```

Save a fit with `wb$keep(fit)` and continue with the same variables. Check `wb$plan_keep(fit)` to see which companions will be saved. Other pending branches stay on the bench. To save every remaining promotable output, use `wb$keep(.all = TRUE)`. Repeating a save reuses existing bindings. Closing the client does not save pending results.

**Where should you save?** We kept PCA before exploring neighborhoods because a colleague might use the coordinates for an entirely different analysis. We kept both searches together because they form a comparison. The cost of losing work and the value of reusing it are better guides than the number of lines in a script.

If a later plot fails, first check whether the calculation is already retained. If the run was interrupted before publication, check the session. A staged checkpoint can survive locally without being part of the bundle your colleague receives. See [Session recovery](SESSION_RECOVERY.md).

## 9. Provenance

Here is the calculation so far. The two searches share an input. Neither uses the result of the other.

```text
RNA counts
    |
    v
normalized RNA
    |
    v
five-component PCA
    |
    +----> five neighbors per cell   ----> workshop handout
    |
    +----> twelve neighbors per cell
```

The handout is the intended destination. We will register it in Chapter 11.

This is a **directed acyclic graph**, or DAG. Following a computational dependency leads from an input to a result made from it. Revising an analysis adds another result. The old result can remain available as evidence of what happened before.

```r
saved$local$ancestry()
pca_space$descendants()
```

**Ancestry** starts with a result and traces its inputs. For the five-neighbor table the example returns four steps, from import through normalization and PCA to the search with `k = 5`. The twelve-neighbor search is absent. It could have run first or last without changing that answer.

**Descendants** starts with an input and follows its uses. From `pca_space` we find both searches. The earlier PCA imported from Seurat has no part in this calculation.

A useful question at a lab meeting is “What would we have to redo if we changed this?” Suppose you want eight principal components but only need an updated handout. Trace the old handout backward to see what it used. Look forward from the PCA to see what a replacement could affect. You can preserve the normalized matrix, fit the new PCA, repeat the five-neighbor search and regenerate the handout. You only need the twelve-neighbor branch if you also want an updated comparison.

That is a plan you can reason through with the graph. The traversal itself performs no recomputation. Whether an earlier interpretation still holds is a separate question.

## 10. Decision capsules

Someone looking at both tables could reasonably conclude that the workshop used five neighbors because five gave a more convincing biological result. They would be wrong.

```r
decision <- wb$decide(
  title = "Show five neighbors per cell",
  rationale = "The handout has room for five neighbors per cell. Keep the wider search for comparison.",
  evidence = list(chosen = saved$local, alternative = saved$broad),
  decided_by = "Tutorial analyst"
)
```

A **decision capsule** records a choice, its author, the reason and the evidence considered. Here the evidence has two roles. The chosen table supplied the handout. The alternative helps explain the choice. Recording both does not make the alternative a computational input to the chosen table.

A good rationale tells a future colleague **when the choice should change**. If the next workshop uses an interactive display with room for a longer list, the reason for choosing five may disappear. If the next project studies cellular neighborhoods, it will need a scientific justification of its own.

A decision is recorded immediately. A later analysis can produce new evidence without overturning that decision. Use `wb$review_decisions()` to look for evidence that may deserve attention. A reviewer can reaffirm the choice or replace it explicitly, preserving the earlier account. See [Create, revise and reaffirm a decision](DECISION_EXAMPLES.md).

## 11. Analysis capsules

The workshop participants received a file. They did not receive an R variable. To answer a question about exactly what they saw, preserve the file as well as the result it came from.

An **analysis capsule** connects a script and its outputs to declared inputs in the bundle. This is especially useful for a figure, a supplementary table or a report whose presentation took work outside the bench.

First check the catalog. In this example the neighbor calculation is already complete. The remaining task is to deliver the table. Check whether an existing operation still needs to run before preparing the handout.

```r
wb$search("neighbor")
```

Save and run a short export script. The script expects `wb` and `saved` from this session.

```r
writeLines('wb$export(saved$local, "neighbors.tsv")', "render.R")
source("render.R")
```

Now register the output. By choosing `catalog_review = "retain_as_capsule"`, you confirm your review at registration. The client fills in the catalog version and time and recognizes a TSV file as a table. The name `neighbors` identifies the input. The name `handout` identifies the file that the recipient can request.

```r
cap <- wb$capsule(
  name = "Workshop handout", inputs = list(neighbors = saved$local),
  script = "render.R",
  outputs = c(handout = "neighbors.tsv"),
  purpose = "dataset_specific_reporting",
  rationale = "Preserve the exact table distributed at the workshop.",
  catalog_review = "retain_as_capsule"
)
wb$close()
```

Registration preserves the supplied evidence. It does not establish that the script ran as claimed or that it used only the inputs listed. In this example the script also depends on the surrounding R session. A colleague can retrieve the exact file without recreating that session. To run the script independently they would need to reopen the recorded input and supply it under the expected name.

For a real analysis, keep numerical transformations in operations wherever possible. If a necessary method is missing, follow the project's [external analysis policy](EXTERNAL_ANALYSIS.md). An operations-only assignment requires you to stop and report that gap.

## 12. Operation packs

We used two packs. **scwbRNA** supplied normalization. **scwbRepresentation** supplied PCA and the neighbor search. The normalized matrix connected them.

That connection is the reason to learn the primitive vocabulary. Imagine a colleague develops a different way to represent cells. Their pack can supply a space. If the space satisfies the neighbor search's contract, the existing search can use it. The representation author does not have to implement a second neighbor search, and the search author does not have to anticipate every future representation.

There is still a scientific question. Does distance in the new space mean what the investigator intends? A search can be computationally correct and answer the wrong question about similarity.

When choosing a method, start with the question and inspect the method's inputs, outputs, assumptions and settings. Activate the trusted pack that provides it. If two packs expose the same short name, use the qualified name shown by discovery. For the neighbor search in this example, `wb$search("knn_neighbors")` shows the qualified operation name and its package.

The recipient in the next chapter can inspect the saved record without activating those two packs. Repeating the calculation requires the relevant implementations and a suitable environment. See [Develop a pack](PACK_DEVELOPMENT.md) for the author's side of this agreement.

## 13. The lifecycle of an investigation

**Start a fresh R session in the same working directory.** You are now the colleague from Chapter 1. You have the bundle and the name of the handout. You have neither the original R objects nor a separate list of result keys.

### Find the item people actually saw

```r
library(scwbClient)
wb <- scwb_open("neighborhoods.bundle", read_only = TRUE)
wb$handoff()
reports <- wb$reports()
id <- reports$capsule_id[reports$name == "Workshop handout"]
stopifnot(length(id) == 1L)
```

In a larger investigation several reports may have similar names. The check stops if the name does not identify a single report. Inspect the candidates and choose the correct capsule ID before continuing.

### Follow the evidence

```r
report <- wb$report(id)
used <- report$inputs$neighbors
used$history()$run$params$k
used$ancestry()
```

The result says **five**. Its ancestry leads through RNA normalization and the five-component PCA. Five components and five neighbors are different settings on different operations. Their values happen to agree here. The imported 19-dimensional PCA is present in the bundle but absent from this chain.

### Recover the reason and the alternative

```r
choices <- wb$decisions(for_result = used)
stopifnot(nrow(choices) == 1L)
choice <- wb$decision(choices$capsule_id)
choice$rationale
choice$evidence$alternative$history()$run$params$k
stopifnot(identical(used$key, choice$evidence$chosen$key))
```

The wider search used **twelve** neighbors. The recorded reason for choosing five was the space available on the handout. The key check establishes that the decision's chosen evidence and the report's input point to the same retained result. Matching a title or a parameter value would be weaker evidence.

### Retrieve the file

```r
readLines(report$path("handout"), n = 2L)
stopifnot(used$history()$run$params$k == 5L, choice$evidence$alternative$history()$run$params$k == 12L)
wb$close()
```

The first line names the query cell, neighbor rank, neighboring cell and distance. The next line is an actual row of the registered table. You have answered the historical question without performing either search again.

### What would you do next?

Suppose the workshop organizer asks for a table with twelve neighbors. You already have one. Check the alternative's population and settings, then use that retained result to prepare a new handout. Preserve the earlier handout so a question about last year's workshop still has an answer.

Now suppose a collaborator asks whether twelve neighbors better reflects the biology. Nothing in the handout decision settles that. Ask what biological relationship the neighborhood should capture, what independent evidence would support it and how to assess sensitivity to the choice. This is where the next investigation begins.

---

### Four questions to take into another bundle

| Question | Starting point |
|---|---|
| What exactly did the reader see? | A registered file and its declared inputs |
| How was this result made? | The result's ancestry, settings and input bindings |
| Why was it chosen? | Decisions citing the result and the alternatives they considered |
| What might need attention if it changes? | Descendants, reports and decisions that use the evidence |

A colleague should be able to disagree with your choice, recover the evidence you had and take a different path without erasing yours.

[Inspect another bundle](INSPECT_BUNDLE.md) · [Prepare a handoff](SCIENTIFIC_RECORD.md) · [Return to the beginning](START_HERE.md)
