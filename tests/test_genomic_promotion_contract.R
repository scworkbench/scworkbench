test_genomic_promotion_contract <- function() {
  root <- tempfile("genomic-promotion-")
  b <- wb_init_bundle(root)
  on.exit(wb_close_bundle(b), add = TRUE)
  cells <- c("a", "b", "c")
  peaks <- c("chr1:1-5", "chr1:7-9")
  wb_define_cells(b, cells)
  wb_attach_matrix(b, "peaks", Matrix::Matrix(matrix(1:6, 2L,
    dimnames = list(peaks, cells)), sparse = TRUE), feature_type = "peak")
  wb_matrix_set_genome(b, "peaks", organism = "human", genome_build = "hg19",
    genome_provider = "BSgenome.Hsapiens.UCSC.hg19")
  op <- list(registry_reads = list(list(name = "regions",
    kind = "genomic_matrix_source", matrix_input = "counts")))
  selected <- cells[c(3L, 1L)]
  input <- list(counts = list(matrix_id = "peaks", cell_id = selected,
    feature_id = wb_features(b, matrix_id = "peaks")$feature_id))
  values <- .wb_pack_registry_values(b, op, input, selected)
  run <- list(genomic_cells = selected, params = list(), inputs = list(
    primitive_source_occurrences = list(counts = list(entity_id = "peaks")),
    registry_dependencies = .wb_pack_dependency_facts(op, values)))
  check <- function(x) .wb_pack_check_genomic_promotion(b, x, op)
  restored <- unserialize(serialize(run, NULL))
  stopifnot(check(restored))
  reject <- function(x) {
    err <- tryCatch(check(x), error = identity)
    stopifnot(inherits(err, "wb_operation_pack_error"),
      identical(err$code, "PRIMITIVE_SOURCE_STALE"))
  }
  restored$genomic_cells <- rev(selected)
  reject(restored)
  restored$genomic_cells <- NULL
  reject(restored)
  wb_matrix_set_genome(b, "peaks", organism = "human", genome_build = "hg19",
    genome_provider = "BSgenome.Hsapiens.UCSC.hg38")
  reject(run)
  TRUE
}
