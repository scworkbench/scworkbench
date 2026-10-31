# Base-R numerical fixtures only. No claim of SDK or lifecycle qualification.
# Run: Rscript oracle_fixtures.R

decoupling_oracle_fixtures <- function() {
  left <- data.frame(panel = c("p2", "p1", "p1"),
    unit = c("u2", "u1", "u2"), value = c(5.5, -2, 9))
  right <- data.frame(panel = c("p1", "p2", "p1"),
    unit = c("u2", "u2", "u1"), value = c(3, 1.25, .5))
  contrasts <- left
  contrasts$value <- c(4.25, -2.5, 6)

  features <- c("f3", "f1", "f2")
  loadings <- matrix(c(1 / sqrt(2), 1 / sqrt(2), 0, 0, 0, 1),
    nrow = 3, dimnames = list(features, c("PC2", "PC1")))
  delta <- matrix(c(2, 4, -2, 2, 3, -1), nrow = 2,
    dimnames = list(c("comparison_b", "comparison_a"), features))
  reconstructed <- matrix(c(0, 3, 0, 3, 3, -1), nrow = 2,
    dimnames = dimnames(delta))
  summary <- data.frame(fit_schema = "pca_fixture.v1", centered = TRUE,
    scaled = FALSE, n_features = 3L, n_components = 2L,
    reconstruction_mode = "contrast", feature_metric = "unweighted_euclidean",
    loading_orientation = "features_by_components")
  unsupported_summary <- summary
  unsupported_summary$scaled <- TRUE

  cells <- c("c4", "c1", "c5", "c2", "c3")
  x <- matrix(as.double(0:19), nrow = 4,
    dimnames = list(c("f4", "f1", "f3", "f2"), cells))
  transformed <- matrix(seq(-.5, 4.25, by = .25), nrow = 4,
    dimnames = dimnames(x))
  selected_expected <- matrix(c(.5, .75, 1, 1.25, 2.5, 2.75, 3, 3.25,
    3.5, 3.75, 4, 4.25), nrow = 4,
    dimnames = list(rownames(x), c("c1", "c2", "c3")))
  collision_keys <- data.frame(first = c("a\rb", "a"),
    second = c("c", "b\rc"))
  list(keyed = list(left = left, right = right, expected = contrasts),
    collision_keys = collision_keys,
    fit = list(loadings = loadings, delta = delta, expected = reconstructed,
      summary = summary, unsupported_summary = unsupported_summary),
    matrix = list(input = x, expected = transformed,
      requested_cells = cells[c(4, 2, 5)], selected_cells = cells[c(2, 4, 5)],
      selected_expected = selected_expected,
      selected_logical_tiles = list(c("c1", "c2"), "c3"),
      physical_layout_a = list(cells),
      physical_layout_b = list(cells[1:2], cells[3:5]),
      logical_tiles = list(cells[1:3], cells[4:5])))
}

fixtures <- decoupling_oracle_fixtures()
a <- fixtures$keyed
tuple_match <- function(left, right, columns) {
  vapply(seq_len(nrow(left)), function(i) {
    hits <- which(Reduce(`&`, lapply(columns, function(column)
      right[[column]] == left[[column]][[i]])))
    stopifnot(length(hits) == 1L)
    hits[[1L]]
  }, integer(1))
}
actual <- a$left
actual$value <- a$left$value - a$right$value[
  tuple_match(a$left, a$right, c("panel", "unit"))]
stopifnot(identical(actual, a$expected))
keys <- fixtures$collision_keys
stopifnot(identical(paste(keys$first, keys$second, sep = "\r"),
  rep("a\rb\rc", 2)),
  identical(tuple_match(keys, keys[2:1, ], c("first", "second")), c(2L, 1L)))
b <- fixtures$fit
actual <- b$delta %*% b$loadings %*% t(b$loadings)
stopifnot(identical(dimnames(actual), dimnames(b$expected)),
  max(abs(actual - b$expected)) < 1e-14,
  identical(b$summary$scaled, FALSE),
  identical(b$unsupported_summary$scaled, TRUE))
c <- fixtures$matrix
stopifnot(identical(c$input * .25 - .5, c$expected),
  identical(unlist(c$physical_layout_a, use.names = FALSE), colnames(c$input)),
  identical(unlist(c$physical_layout_b, use.names = FALSE), colnames(c$input)),
  identical(unlist(c$logical_tiles, use.names = FALSE), colnames(c$input)))
stopifnot(identical(c$input[, c$selected_cells, drop = FALSE] * .25 - .5,
  c$selected_expected),
  identical(colnames(c$input)[colnames(c$input) %in% c$requested_cells],
    c$selected_cells),
  identical(unlist(c$selected_logical_tiles, use.names = FALSE), c$selected_cells),
  c$selected_logical_tiles[[1]][[1]] %in% c$physical_layout_b[[1]],
  c$selected_logical_tiles[[1]][[2]] %in% c$physical_layout_b[[2]])
cat("ORACLE_FIXTURES_PASS: 3 arithmetic/layout fixtures; SDK/lifecycle untested\n")
