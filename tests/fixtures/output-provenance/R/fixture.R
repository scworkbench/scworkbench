.emit <- function(readers, writers, params, context) {
  x <- readers$chunks(cells = context$effective_cells)
  scores <- t(as.matrix(x$values));cells <- as.character(x$cell_id)
  p <- as.double(scores[, 1L]);p <- if(diff(range(p)) == 0) rep(0,length(p)) else (p-min(p))/diff(range(p))
  meta <- list(trajectory_fit_id=params$fit_id,engine="slingshot")
  writers$write_terminal_primitive("signal",scworkbench::wb_prim_cell_vector_family(
    rep(x$feature_id,each=length(cells)),rep(cells,ncol(scores)),as.double(scores)))
  writers$write_terminal_primitive("pseudotime",scworkbench::wb_prim_cell_vector_family(
    rep("L",length(cells)),cells,p,meta=meta))
  writers$write_terminal_primitive("lineage_weights",scworkbench::wb_prim_cell_vector_family(
    rep("L",length(cells)),cells,rep(1,length(cells)),meta=meta))
  writers$write_path_2d_family("curves",scworkbench::wb_prim_path_2d_family(
    rep("L",length(cells)),seq_along(cells),scores[,1L],scores[,2L],meta=meta))
  writers$write_terminal_primitive("membership",scworkbench::wb_prim_cell_vector(
    stats::setNames(rep("selected",length(cells)),cells),"categorical"))
  writers$write_terminal_primitive("summary",scworkbench::wb_prim_obs_table(
    data.frame(n_cells=length(cells)),"provenance_fixture_summary","generic"))
}
register_operation_pack <- function() scworkbench::wb_operation_pack_register(
  system.file("scworkbench","operation-pack.json",package="scwbOutputProvenanceFixture"),
  list(`provenancefixture::emit`=.emit,
    `provenancefixture::retained_collection`=.retained_collection,
    `provenancefixture::completed_collection`=.completed_collection))

.collection <- function(readers, writers, params, context, reader) {
  count <- length(params$members);total <- 0
  fault <- getOption("scworkbench.output_provenance_fixture_collection_read_fault")
  if(identical(fault,"reordered"))readers[[reader]]("members",2L,"signal")
  for(i in seq_len(count)) {
    if(identical(fault,"skipped") && i==count)next
    value <- readers[[reader]]("members", i, "signal")
    total <- total + sum(value$value)
    if(identical(fault,"repeated"))readers[[reader]]("members",i,"signal")
  }
  hook <- getOption("scworkbench.output_provenance_fixture_collection_hook")
  if(is.function(hook))hook()
  writers$write_terminal_primitive("result",scworkbench::wb_prim_obs_table(
    data.frame(n_members=as.integer(count),total=as.double(total)),"collection_fixture_result","generic"))
}
.retained_collection <- function(readers,writers,params,context)
  .collection(readers,writers,params,context,"read_retained_artifact_collection_item")
.completed_collection <- function(readers,writers,params,context)
  .collection(readers,writers,params,context,"read_completed_producer_collection_item")
