# Rscript --vanilla space_tutorial.R [new-output-root]
library(scworkbench)
args <- commandArgs(TRUE)
root <- if (length(args)) args[[1L]] else tempfile("sdk-space-")
stopifnot(!file.exists(root))
dir.create(root)
project <- wb_operation_pack_scaffold(file.path(root, "pack"),
  "scwbSdkSpace", "sdkspace", "Example Author", "author@example.org")

.center_space <- function(readers, writers, params, context) {
  query <- readers$query()
  display <- readers$display()
  stopifnot(identical(display$cell_id, query$cell_id),
    identical(colnames(display$values), c("x", "y")),
    is.null(readers$space_role))
  grant <- context$space_reads$candidate
  parts <- scworkbench::wb_partition_axis(grant$cells, grant$requested_chunk_size)
  reference <- do.call(rbind, lapply(parts, function(cells) {
    block <- readers$candidate(cells)
    stopifnot(identical(block$cell_id, cells))
    block$values
  }))
  centered <- sweep(query$values, 2L, colMeans(reference))
  writers$write_space("result", scworkbench::wb_prim_space_values(centered))
  centered_xy <- sweep(display$values, 2L, colMeans(reference[, 1:2]))
  writers$write_space_2d("display_result",
    scworkbench::wb_prim_space_2d_values(centered_xy))
}

manifest <- file.path(project$path, "inst", "scworkbench", "operation-pack.json")
declaration <- jsonlite::read_json(manifest)
center_op <- list(name = "center_space", qualified_name = "sdkspace::center_space",
  runner = ".center_space", title = "Center a coordinate space",
  description = "Center selected cells using a separately admitted reference space.",
  inputs = list(
    list(name = "query", kind = "space", participation = "selected"),
    list(name = "display", kind = "space_2d", participation = "selected"),
    list(name = "space_role", kind = "space", participation = "reference")),
  space_reads = list(list(name = "candidate", input = "space_role", role = "candidate",
    selection = list(policy = "full_input_axis_v1"), chunk_size_parameter = "chunk_size")),
  outputs = list(
    list(name = "result", kind = "space", axis_source = "query",
      space_id_parameter = "target_id"),
    list(name = "display_result", kind = "space_2d", axis_source = "display",
      space_id_parameter = "display_id")),
  params_schema = list(type = "object", additionalProperties = FALSE,
    properties = list(target_id = list(type = "string", minLength = 1L),
      display_id = list(type = "string", minLength = 1L),
      chunk_size = list(type = "integer", minimum = 1L, default = 2L)),
    required = list("target_id", "display_id")))
# Keep help and executable examples aligned with the extended declaration.
center_op$public_interface <- list(
  intent=list("center", "coordinates"),
  inputs=list(list(name="query",label="Query",help="Coordinates of the cells to center."),
              list(name="display",label="Display",help="Two-dimensional view aligned to the query."),
              list(name="space_role",label="Reference",help="Cells used to estimate each dimension mean.")),
  parameters=list(list(name="target_id",type="string",help="New identifier for centered coordinates."),
                  list(name="display_id",type="string",help="New identifier for the two-dimensional view."),
                  list(name="chunk_size",type="int",help="Maximum reference cells read in each block.")),
  outputs=list(list(name="result",description="Coordinates centered on the reference means."),
               list(name="display_result",description="Display centered using the first two reference means.")))
cat("sdkspace::center_space\tcenter.R\t-\n",file=file.path(project$path,"inst/scworkbench/examples.tsv"),append=TRUE)
writeLines(c('library(scworkbench)','wb_operation_pack_load("scwbSdkSpace")',
  'f <- wb_operation_pack_sdk_fixture(tempfile())', 'b <- f$bundle',
  'coords <- t(f$values)', 'colnames(coords) <- c("one","two","three")',
  'xy <- coords[,1:2]', 'colnames(xy) <- c("x","y")',
  'wb_add_space(b,"frame",coords)', 'wb_add_space(b,"display",xy)',
  'result <- wb_session_run_op(wb_session_new(),b,"sdkspace::center_space",',
  ' inputs=list(query="frame",display="display",space_role="frame",cell_ids=f$cells[c(5,3,1)],',
  ' min_cells=1L,target_id="centered",display_id="centered_xy",chunk_size=2L))',
  'invisible(wb_session_discard(result$session))','wb_close_bundle(b)'),
  file.path(project$path,"inst/examples/center.R"))
declaration$operations <- c(declaration$operations, list(center_op))
jsonlite::write_json(declaration, manifest, auto_unbox = TRUE, null = "null", pretty = TRUE)
writeLines(c(
  "register_operation_pack <- function() {",
  "  scworkbench::wb_operation_pack_register(",
  '    system.file("scworkbench", "operation-pack.json", package = "scwbSdkSpace"),',
  "    list(`sdkspace::scale_matrix` = .scale_matrix, `sdkspace::center_space` = .center_space))",
  "}",
  paste(".center_space <-", paste(deparse(.center_space), collapse = "\n"))
), file.path(project$path, "R", "register.R"))

installed <- wb_operation_pack_check(project$path, "contract", trusted = TRUE)
stopifnot(installed$qualified)
runner <- system.file("sdk", "operation-packs", "run_example.R",
                      package = "scworkbench", mustWork = TRUE)
example_libs <- paste(c(installed$library, .libPaths()), collapse = .Platform$path.sep)
stopifnot(system2(file.path(R.home("bin"), "Rscript"),
  c("--vanilla", shQuote(runner), project$package, "center.R"),
  env = paste0("R_LIBS=", shQuote(example_libs))) == 0L)
.libPaths(c(installed$library, .libPaths()))
wb_operation_pack_load(project$package)

f <- wb_operation_pack_sdk_fixture(file.path(root, "spaces.bundle"))
b <- f$bundle
coords <- t(f$values)
colnames(coords) <- c("one", "two", "three")
xy <- coords[, 1:2]
colnames(xy) <- c("x", "y")
wb_add_space(b, "frame", coords)
wb_add_space(b, "display", xy)

query_cells <- f$cells[c(5L, 3L, 1L)]
run <- wb_operation_pack_sdk_run(b, "sdkspace::center_space", list(
  query = "frame", display = "display", space_role = "frame", cell_ids = query_cells,
  min_cells = 1L, target_id = "centered", display_id = "centered_xy", chunk_size = 2L))
wb_operation_pack_sdk_assert(run)
session <- run$result$session
output <- run$result$run$outputs$result
expected <- sweep(coords[query_cells, , drop = FALSE], 2L, colMeans(coords))
assert_coordinates <- function(actual, expected) {
  stopifnot(identical(dimnames(actual), dimnames(expected)),
    identical(as.numeric(actual), as.numeric(expected)))
}

stopifnot(identical(output$cell_id, query_cells), is.null(output$values))
assert_coordinates(wb_space(session$staging_bundle, output$space_id, cells = query_cells), expected)
kept <- wb_session_promote_current(b, session, outputs = c("result", "display_result"))
stopifnot(nrow(kept$promoted) == 2L, all(kept$promoted$status == "ok"),
  all(is.na(kept$promoted$artifact_id)))
invisible(wb_session_discard(session))

assert_coordinates(wb_space(b, output$space_id, cells = rev(query_cells),
  dims = c(3L, 1L)), expected[rev(query_cells), c(3L, 1L), drop = FALSE])
full <- wb_space(b, "centered_xy", cells = query_cells)
stopifnot(is.data.frame(full), identical(names(full), c("cell_id", "x", "y")),
  identical(full$cell_id, query_cells),
  identical(full, wb_space(b, "centered_xy", cells = query_cells, dims = 1:2)))
xy_expected <- expected[, 1:2, drop = FALSE]
colnames(xy_expected) <- c("x", "y")
assert_coordinates(wb_space(b, "centered_xy", cells = query_cells, dims = 2:1), xy_expected[, 2:1])
assert_coordinates(wb_space(b, "centered_xy", cells = query_cells, dims = 2L), xy_expected[, 2L, drop = FALSE])
wb_close_bundle(b)
cat("SDK_INSTALLED_SPACE_ORDINARY_ROLE_AND_GETTER_OK\n")
