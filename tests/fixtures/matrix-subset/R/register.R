register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(
    system.file("scworkbench", "operation-pack.json", package="scwbNativeMatrixFixture"),
    list(`nativematrixfixture::transform`=.transform,
      `nativematrixfixture::matrix_only`=.matrix_only,`nativematrixfixture::subset_matrix_only`=.subset_matrix_only))
}
