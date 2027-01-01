library(scworkbench)
source(system.file("distribution","activate.R",package="scworkbench",mustWork=TRUE))
a <- scwb_distribution_activate(commandArgs(TRUE)[1])
d <- jsonlite::read_json(system.file("distribution","manifest.json",package="scworkbench"))
for (p in setdiff(names(d$support),"pybench")) {
  stopifnot(as.character(packageVersion(p)) == d$support[[p]]$version)
}
stopifnot(nrow(a$packs)==length(d$packs),
          length(a$operations)==length(d$core_operations)+d$packed_operation_count)
cat(nrow(a$packs),"packs and",length(a$operations),"operations verified\n")
