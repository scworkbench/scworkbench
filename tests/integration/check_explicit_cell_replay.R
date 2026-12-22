# Replay keeps the operator's selector and never infers it from a fitted axis.
library(scworkbench)
snapshot <- getFromNamespace(".wb_symbolic_inputs_snapshot", "scworkbench")
payload <- getFromNamespace(".wb_prov_payload_from_runs", "scworkbench")
encode <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
ids <- c("G-3","A-1","G-1")
chosen <- snapshot("metadata_cell_vector",list(cell_ids=ids))
named <- snapshot("metadata_cell_vector",list(cell_set="reviewed"))
stopifnot(identical(chosen$cell_ids,ids), is.null(named$cell_ids), named$cell_set=="reviewed")
row <- function(symbolic,user) data.frame(run_id="r",
  symbolic_inputs_json=encode(symbolic),params_json="{}",
  inputs_json=encode(list(user_inputs=user,execution_inputs=list(cell_ids=rev(ids)))))
for (mode in c("symbolic","literal")) {
  replay <- function(sym,user) payload(row(sym,user),"r",mode)[["r"]]$inputs
  stopifnot(identical(replay(chosen,chosen)$cell_ids,ids),
            identical(replay(list(cell_set="all"),list(cell_ids=ids))$cell_ids,ids),
            identical(replay(list(cell_set="all"),list(cell_ids="G-3"))$cell_ids,"G-3"),
            identical(replay(named,named)$cell_set,"reviewed"),
            is.null(replay(named,named)$cell_ids),
            is.null(replay(list(cell_set="all"),list())$cell_ids),
            identical(replay(list(other=list(cell_ids=ids)),list())$other$cell_ids,ids))
}
cat("PASS explicit, named, implicit and nested selections in symbolic and literal replay\n")
