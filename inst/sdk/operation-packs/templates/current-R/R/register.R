register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(
    system.file("scworkbench", "operation-pack.json", package = "@PACKAGE@"),
    list(`@NAMESPACE@::scale_matrix` = .scale_matrix))
}
