# Rscript --vanilla current_graph_tutorial.R [new-output-root] [pack-library]
args <- commandArgs(TRUE)
lib <- if (length(args) > 1L) args[[2L]] else NULL
example <- system.file("examples", "edge_table.R", package = "scwbNetworks",
  lib.loc = lib)
if (!nzchar(example)) stop("Install scwbNetworks with its edge_table.R example.",
  call. = FALSE)
source(example, local = TRUE)
