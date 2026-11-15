# Public-route regression: finalized recipient, sparse subset attachment,
# truthful intervals, atomic rollback/retry, and relocated read-only access.
test_attach_genome_contract <- function(bundle_dir = NULL) {
  root <- tempfile('genome_attach_')
  b <- wb_init_bundle(root)
  on.exit(try(wb_close_bundle(b), silent = TRUE), add = TRUE)
  cells <- c('c3', 'c1', 'c2')
  wb_define_cells(b, cells)
  baseline <- Matrix::Matrix(matrix(c(1, 0, 2), 1,
    dimnames = list('gene_A', cells)), sparse = TRUE)
  wb_attach_matrix(b, 'baseline', baseline, feature_type = 'gene')
  stopifnot(isTRUE(wb_finalize_recipient_bundle(b)$ready))
  wb_close_bundle(b)
  b <- wb_open_bundle(root)
  ids <- c('literal-peak-A', 'literal-peak-B')
  counts <- Matrix::Matrix(matrix(c(1, 0, 3, 2), 2,
    dimnames = list(ids, cells[c(2, 1)])), sparse = TRUE)
  spec <- list(mat = counts, layer = 'counts', feature_type = 'peak',
    organism = 'Mus musculus', genome_build = 'mm10',
    genome_provider = 'BSgenome.Mmusculus.UCSC.mm10',
    feature_intervals = data.frame(feature_id = rev(ids), chr = 'chr1',
      start = c(149, 99), end = c(250, 200)),
    coordinate_system = '0-based-half-open')
  # Overlapping distinct intervals are valid; names are opaque.
  valid <- function(z) wb_attach_validate(b, matrices = list(peaks = z), strict = FALSE)$valid
  stopifnot(valid(spec), isTRUE(wb_attach_apply(b, matrices = list(peaks = spec),
    validate_only = TRUE)$validated), !'peaks' %in% wb_matrices(b)$matrix_id)
  rejects <- function(expr) stopifnot(inherits(tryCatch({force(expr); NULL},
    error = identity), 'error'))
  bad <- spec; bad$genome_build <- NA_character_; stopifnot(!valid(bad))
  bad <- spec; bad$feature_intervals <- bad$feature_intervals[1, ]; stopifnot(!valid(bad))
  bad <- spec; bad$feature_intervals$feature_id[] <- ids[1]; stopifnot(!valid(bad))
  bad <- spec; bad$feature_intervals$start[1] <- -1; stopifnot(!valid(bad))
  bad <- spec; bad$feature_intervals$end[1] <- 1.5; stopifnot(!valid(bad))
  bad <- spec; bad$coordinate_system <- NULL; stopifnot(!valid(bad))
  bad <- spec; bad$organism <- NULL; stopifnot(!valid(bad))
  stopifnot(!wb_attach_validate(b, matrices = unname(list(spec)), strict = FALSE)$valid)
  bad <- spec; bad$genom_build <- 'mm10'; stopifnot(!valid(bad))
  rejects(wb_attach_apply(b, matrices = list(peaks = spec), apply_mode = 'best_effort'))
  before <- wb_matrices(b)
  dirs <- list.files(file.path(root, 'mat'))
  dag <- wb_prov_bundle_dag(b)
  # The second payload fails in fragment registration after the first matrix
  # and its genome registry rows have actually been written in the transaction.
  rejects(wb_attach_apply(b, matrices = list(peaks = spec, baseline = baseline)))
  stopifnot(identical(before, wb_matrices(b)),
    identical(dirs, list.files(file.path(root, 'mat'))),
    identical(dag, wb_prov_bundle_dag(b)))
  wb_attach_apply(b, matrices = list(peaks = spec), source = 'owned genome fixture')
  row <- wb_matrices(b); row <- row[row$matrix_id == 'peaks', ]
  stopifnot(identical(row$genome_build, 'mm10'), identical(row$organism, 'Mus musculus'),
    identical(row$n_cells, 2L), identical(wb_cells_with_matrix(b, 'peaks'), colnames(counts)))
  peaks <- wb_features(b, 'peaks')
  stopifnot(identical(peaks$feature_id, ids), identical(peaks$start, c(100L, 150L)),
    identical(peaks$end, c(200L, 250L)),
    identical(as.matrix(wb_matrix_read_features(b, 'peaks', ids, colnames(counts))),
      as.matrix(counts)))
  missing <- wb_matrix_read_features(b, 'peaks', ids, cells, missing = 'NA')
  stopifnot(all(is.na(missing[, 'c2'])), identical(as.matrix(
    wb_matrix_read_features(b, 'baseline', 'gene_A', cells)), as.matrix(baseline)))
  bad <- spec; bad$genome_build <- 'hg38'; stopifnot(!valid(bad))
  bad <- spec; bad$feature_intervals$start[1] <- 160; stopifnot(!valid(bad))
  rejects(wb_attach_apply(b, matrices = list(peaks = spec))) # no replacement
  rejects(wb_matrix_set_genome(b, 'peaks', 'mouse', 'hg38')) # guard retained
  stopifnot(identical(as.matrix(wb_matrix_read_features(b, 'peaks', ids,
    colnames(counts))), as.matrix(counts)))
  # Genome-bearing existing matrices require atomic attachment even when the
  # caller supplies a raw count fragment without repeating genome metadata.
  one <- counts[1, 1, drop = FALSE]; colnames(one) <- 'c2'
  before_fragments <- wb_matrix_fragments(b, 'peaks')
  before_matrices <- wb_matrices(b)
  rejects(wb_attach_apply(b, matrices = list(peaks = one), apply_mode = 'best_effort'))
  stopifnot(identical(wb_features(b, 'peaks'), peaks),
    identical(wb_matrix_fragments(b, 'peaks'), before_fragments),
    identical(wb_matrices(b), before_matrices))
  rejects(wb_attach_apply(b, matrices = list(peaks = one)))
  stopifnot(identical(wb_features(b, 'peaks'), peaks),
    identical(wb_matrix_fragments(b, 'peaks'), before_fragments))
  wb_close_bundle(b)
  moved <- paste0(root, '_relocated'); stopifnot(file.rename(root, moved))
  b <- wb_open_bundle(moved, read_only = TRUE)
  stopifnot(identical(wb_features(b, 'peaks'), peaks),
    identical(wb_matrices(b)$genome_build[wb_matrices(b)$matrix_id == 'peaks'], 'mm10'),
    identical(as.matrix(wb_matrix_read_features(b, 'peaks', ids,
      colnames(counts))), as.matrix(counts)))
  TRUE
}
