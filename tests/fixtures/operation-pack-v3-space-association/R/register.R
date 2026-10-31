register_operation_pack <- function() scworkbench::wb_operation_pack_register(
  system.file("scworkbench","operation-pack.json",package="scwbFitAssociationFixture"),
  list(`fitassociationfixture::retain_fit`=.retain_fit))
