register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(
    system.file("scworkbench", "operation-pack.json", package = "interfaceProbe"),
    list("interfaceprobe::umap_transform" = .summarize))
}

.summarize <- function(readers, writers, params, context) {
  tab <- data.frame(intensity = mean(as.numeric(readers$in_space_id()$value)))
  writers$write_terminal_primitive("summary",
    scworkbench::wb_prim_obs_table(tab, table_type = params$model_space, entity_kind = "measurement"))
  invisible(NULL)
}
