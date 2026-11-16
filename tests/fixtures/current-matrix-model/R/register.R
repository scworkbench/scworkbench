register_operation_pack <- function() {
 scworkbench::wb_operation_pack_register(system.file("scworkbench","operation-pack.json",package="scwbMatrixModelTest"),list(`matrixmodeltest::scale_matrix`=.scale_matrix,`matrixmodeltest::fit_basis`=.fit_basis,`matrixmodeltest::fit_reference`=.fit_reference,`matrixmodeltest::fit_reference_only`=.fit_reference_only,`matrixmodeltest::inspect_basis`=.inspect_basis))
}
