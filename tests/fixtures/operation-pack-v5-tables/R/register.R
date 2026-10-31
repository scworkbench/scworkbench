register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(
    system.file("scworkbench", "operation-pack.json", package = "scwbNativeTablesFixture"),
    list(`nativetablesfixture::keyed_contrast` = .keyed_contrast,
      `nativetablesfixture::retain_tables` = .retain_tables,
      `nativetablesfixture::reconstruct` = .reconstruct))
}
